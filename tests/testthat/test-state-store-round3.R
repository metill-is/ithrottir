# Round-3 hardening of R/state-store.R (roundtable re-check): leak messages
# carry no private text, asserts on non-empty but incomplete state, uploads
# limited to the cells this run's fit completed, symlink-safe restore
# deletion, draft deletion by release id, --reindex from the release body,
# a health snapshot that survives pipeline_health() throwing, cache-verified
# reuse of a restored tree, declared imports, and a wider leak gate.

.r3_dir <- function(store, sport = "handball", sex = "male", date = NA) {
  state_partition_dir(store, sport, "iceland", sex, date)
}

.r3_cell <- function(root, sport = "handball", sex = "male", date = "2026-12-01") {
  base <- function(store) file.path(root, store, paste0("sport=", sport), "country=iceland", paste0("sex=", sex))
  w <- function(dir, file, df = data.frame(team = c("A", "B"), value = c(1, 2))) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    arrow::write_parquet(df, file.path(dir, file))
  }
  w(base("latest"), "part-0.parquet", data.frame(team = "A", fit_date = as.Date(date)))
  w(file.path(base("extracts"), paste0("fit_date=", date)), "predicted_matches.parquet")
  w(file.path(base("diagnostics"), paste0("fit_date=", date)), "part-0.parquet")
  if (sport != "football") w(file.path(base("archive"), paste0("fit_date=", date)), "part-0.parquet")
  invisible(root)
}

.r3_publish <- function(src, server, index_dir, tag, created_at, only = NULL) {
  parts <- state_discover_partitions(src)
  if (!is.null(only)) parts <- parts[parts$rel_dir %in% only, ]
  rows <- state_build_assets(parts, src, file.path(server, tag), tag, created_at)
  state_write_index(rows[.state_index_cols], file.path(index_dir, paste0(tag, ".csv")))
  rows
}

# A fake gh that models releases and git tags. `delete` (the old interface)
# removes the release and, like --cleanup-tag, its tag; `delete_draft`
# removes only the release with that id.
.r3_gh <- function(fail_at = NULL, tags = character()) {
  log <- new.env()
  log$calls <- character()
  log$uploaded <- character()
  log$tags <- tags
  log$releases <- character()
  step <- function(name) {
    log$calls <- c(log$calls, name)
    if (identical(fail_at, name)) stop("boom at ", name)
  }
  list(log = log, gh = list(
    create_draft = function(tag, target, title, notes_file, repo) {
      step("create_draft")
      log$releases <- c(log$releases, "101")
      log$notes <- readLines(notes_file)
    },
    release_id = function(tag, repo) {
      log$calls <- c(log$calls, "release_id")
      "101"
    },
    upload = function(tag, files, repo) {
      step("upload")
      log$uploaded <- files
    },
    list_assets = function(tag, repo) {
      log$calls <- c(log$calls, "list_assets")
      f <- log$uploaded
      tibble::tibble(
        name = basename(f), size = as.numeric(file.size(f)),
        digest = paste0("sha256:", unname(.state_sha256_file(f)))
      )
    },
    download_asset = function(tag, asset, dir, repo) stop("not expected"),
    publish = function(tag, repo) step("publish"),
    release_info = function(tag, repo) {
      log$calls <- c(log$calls, "release_info")
      list(is_draft = TRUE, published_at = NA_character_)
    },
    release_state = function(id, repo) {
      log$calls <- c(log$calls, "release_state")
      list(is_draft = TRUE, published_at = NA_character_)
    },
    delete = function(tag, repo) {
      log$calls <- c(log$calls, "delete")
      log$releases <- character()
      log$tags <- setdiff(log$tags, tag)
    },
    delete_draft = function(id, repo) {
      log$calls <- c(log$calls, "delete")
      log$releases <- setdiff(log$releases, id)
    }
  ))
}

.r3_restored <- function() {
  src <- withr::local_tempdir(.local_envir = parent.frame())
  .r3_cell(src)
  server <- withr::local_tempdir(.local_envir = parent.frame())
  idx <- withr::local_tempdir(.local_envir = parent.frame())
  .r3_publish(src, server, idx, "state-1-1", "2026-12-01T10:00:00Z")
  dest <- withr::local_tempdir(.local_envir = parent.frame())
  state_restore(.state_stores, beliefs_root = dest, index_dir = idx, base_url = paste0("file://", server))
  list(dest = dest, idx = idx, server = server)
}

.r3_completed <- function(root, rows) {
  utils::write.csv(rows, file.path(root, ".fit-completed.csv"), row.names = FALSE)
}

# ---- A. No private text in leak messages ------------------------------------------

test_that("leak hits name the partition-relative file and the rule, never the matched text", {
  root <- withr::local_tempdir()
  .r3_cell(root)
  word <- "plantedwordx"
  fb <- stats::setNames(digest::digest(word, algo = "sha256", serialize = FALSE), nchar(word))
  rel <- file.path(.r3_dir("extracts", date = "2026-12-01"), "predicted_matches.parquet")
  arrow::write_parquet(
    data.frame(note = paste0("/", "Users", "/zqxuser/sk-fake-9f8e7d ", word)),
    file.path(root, rel)
  )
  parts <- state_discover_partitions(root)
  out <- withr::local_tempdir()
  err <- NULL
  printed <- c(
    utils::capture.output(
      err <- tryCatch(state_build_assets(parts, root, out, "t", "c", forbidden = fb), error = function(e) e),
      type = "message"
    ),
    utils::capture.output(print(err))
  )
  msg <- paste(c(conditionMessage(err), printed), collapse = "\n")
  expect_match(msg, rel, fixed = TRUE)
  expect_match(msg, "forbidden word")
  for (secret in c("zqxuser", "sk-fake", word, root)) {
    expect_false(grepl(secret, msg, fixed = TRUE), info = secret)
  }
})

# ---- B. Asserts on non-empty but incomplete state -----------------------------------

test_that("the fit and health asserts need latest rows, for every cell with extracts or archive", {
  src <- withr::local_tempdir()
  .r3_cell(src)
  server <- withr::local_tempdir()
  idx <- withr::local_tempdir()
  parts <- state_discover_partitions(src)
  .r3_publish(src, server, idx, "state-1-1", "2026-12-01T10:00:00Z",
    only = parts$rel_dir[parts$store != "latest"]
  )
  dest <- withr::local_tempdir()
  for (mode in c("fit", "health")) {
    expect_error(
      state_restore(.state_stores,
        assert = mode, beliefs_root = dest, index_dir = idx,
        base_url = paste0("file://", server)
      ),
      "no latest",
      info = mode
    )
  }
  # One cell with latest, another with extracts but no latest.
  src2 <- withr::local_tempdir()
  .r3_cell(src2, "handball", "male")
  .r3_cell(src2, "basketball", "female")
  unlink(file.path(src2, "latest", "sport=basketball"), recursive = TRUE)
  idx2 <- withr::local_tempdir()
  .r3_publish(src2, server, idx2, "state-2-1", "2026-12-01T10:00:00Z")
  dest2 <- withr::local_tempdir()
  expect_error(
    state_restore(.state_stores,
      assert = "fit", beliefs_root = dest2, index_dir = idx2,
      base_url = paste0("file://", server)
    ),
    "basketball iceland female: no latest"
  )
})

test_that("the publish assert needs extracts rows", {
  src <- withr::local_tempdir()
  .r3_cell(src)
  server <- withr::local_tempdir()
  idx <- withr::local_tempdir()
  parts <- state_discover_partitions(src)
  .r3_publish(src, server, idx, "state-1-1", "2026-12-01T10:00:00Z",
    only = parts$rel_dir[parts$store == "archive"]
  )
  dest <- withr::local_tempdir()
  expect_error(
    state_restore(c("extracts", "archive"),
      scope = "window:400", assert = "publish", beliefs_root = dest,
      index_dir = idx, base_url = paste0("file://", server)
    ),
    "no extracts"
  )
})

test_that("--assert diagnostics needs a non-empty diagnostics store, and engine-reference uses it", {
  src <- withr::local_tempdir()
  .r3_cell(src)
  server <- withr::local_tempdir()
  idx <- withr::local_tempdir()
  parts <- state_discover_partitions(src)
  .r3_publish(src, server, idx, "state-1-1", "2026-12-01T10:00:00Z",
    only = parts$rel_dir[parts$store == "latest"]
  )
  dest <- withr::local_tempdir()
  expect_error(
    state_restore("diagnostics",
      scope = "all", assert = "diagnostics", beliefs_root = dest,
      index_dir = idx, base_url = paste0("file://", server)
    ),
    "diagnostics store is empty"
  )
  idx2 <- withr::local_tempdir()
  .r3_publish(src, server, idx2, "state-2-1", "2026-12-01T10:00:00Z")
  dest2 <- withr::local_tempdir()
  expect_no_error(state_restore("diagnostics",
    scope = "all", assert = "diagnostics", beliefs_root = dest2,
    index_dir = idx2, base_url = paste0("file://", server)
  ))
  wf <- readLines(test_path("..", "..", ".github", "workflows", "engine-reference.yml"))
  expect_true(any(grepl("state_restore.R --stores diagnostics --scope all --assert diagnostics", wf, fixed = TRUE)))
})

# ---- C. Upload only the cells this run's fit completed ---------------------------------

test_that("run_fit_targets reports the cells that completed, with their fit_date", {
  targets <- tibble::tibble(key = c("basketball_iceland", "handball_iceland"), sex = c("male", "female"))
  leagues <- list(
    basketball_iceland = list(sport = "basketball", country = "iceland", sexes = "male", active = TRUE),
    handball_iceland = list(sport = "handball", country = "iceland", sexes = "female", active = TRUE)
  )
  res <- suppressMessages(run_fit_targets(
    targets, leagues,
    force = FALSE, league_named = FALSE, root = tempdir(),
    fit_date = as.Date("2026-12-09"),
    fit_fn = function(static, sex, ...) if (static$sport == "basketball") stop("boom") else 1L,
    skip_fn = function(...) NULL
  ))
  expect_identical(
    as.data.frame(res$completed),
    data.frame(sport = "handball", country = "iceland", sex = "female", fit_date = "2026-12-09")
  )
  fit <- readLines(test_path("..", "..", "scripts", "03_fit.R"))
  expect_true(any(grepl("state_write_fit_completed(", fit, fixed = TRUE)))
})

test_that("a same-day refit that changed only latest, then failed, uploads nothing", {
  r <- .r3_restored()
  arrow::write_parquet(
    data.frame(team = "B", fit_date = as.Date("2026-12-01")),
    file.path(r$dest, .r3_dir("latest"), "part-0.parquet")
  )
  .r3_completed(r$dest, data.frame(sport = character(), country = character(), sex = character(), fit_date = character()))
  fake <- .r3_gh()
  expect_error(suppressWarnings(state_upload(
    beliefs_root = r$dest, index_dir = r$idx, tag = "state-2-1", target = "abc",
    repo = "o/r", gh = fake$gh
  )), "not uploaded")
  expect_identical(fake$log$uploaded, character())
  expect_false("create_draft" %in% fake$log$calls)
})

test_that("orphan extracts at a later date than the completed fit are not uploaded", {
  r <- .r3_restored()
  arrow::write_parquet(
    data.frame(team = "B", fit_date = as.Date("2026-12-01")),
    file.path(r$dest, .r3_dir("latest"), "part-0.parquet")
  )
  orphan <- file.path(r$dest, .r3_dir("extracts", date = "2026-12-02"))
  dir.create(orphan, recursive = TRUE)
  arrow::write_parquet(data.frame(a = 1), file.path(orphan, "predicted_matches.parquet"))
  .r3_completed(r$dest, data.frame(sport = "handball", country = "iceland", sex = "male", fit_date = "2026-12-01"))
  fake <- .r3_gh()
  expect_error(suppressWarnings(state_upload(
    beliefs_root = r$dest, index_dir = r$idx, tag = "state-2-1", target = "abc",
    repo = "o/r", gh = fake$gh
  )), "not uploaded")
  expect_identical(basename(fake$log$uploaded), state_asset_name("latest", "handball", "iceland", "male", "2026-12-01"))
  expect_true(file.exists(file.path(r$idx, "state-2-1.csv")))
})

test_that("without .fit-completed.csv the upload uploads nothing and fails", {
  r <- .r3_restored()
  arrow::write_parquet(
    data.frame(team = "B", fit_date = as.Date("2026-12-01")),
    file.path(r$dest, .r3_dir("latest"), "part-0.parquet")
  )
  fake <- .r3_gh()
  expect_error(state_upload(
    beliefs_root = r$dest, index_dir = r$idx, tag = "state-2-1", target = "abc",
    repo = "o/r", gh = fake$gh
  ), "fit-completed")
  expect_identical(fake$log$calls, character())
})

# ---- D. Restore deletion safety ----------------------------------------------------------

test_that("restore never deletes through a symlinked ancestor, nor an empty store dir", {
  skip_on_os("windows")
  r <- .r3_restored()
  external <- withr::local_tempdir()
  sent_dir <- file.path(external, "country=iceland/sex=male/fit_date=2026-11-01")
  dir.create(sent_dir, recursive = TRUE)
  writeLines("keep me", file.path(sent_dir, "sentinel.txt"))
  file.symlink(external, file.path(r$dest, "extracts", "sport=basketball"))
  try(state_restore(.state_stores,
    beliefs_root = r$dest, index_dir = r$idx,
    base_url = paste0("file://", r$server)
  ), silent = TRUE)
  expect_true(file.exists(file.path(sent_dir, "sentinel.txt")))

  # An index with only latest rows: the extracts store dir holds no partition.
  src <- withr::local_tempdir()
  .r3_cell(src)
  server <- withr::local_tempdir()
  idx <- withr::local_tempdir()
  parts <- state_discover_partitions(src)
  .r3_publish(src, server, idx, "state-1-1", "2026-12-01T10:00:00Z",
    only = parts$rel_dir[parts$store == "latest"]
  )
  dest <- withr::local_tempdir()
  dir.create(file.path(dest, "extracts"))
  writeLines("stray", file.path(dest, "extracts", "NOTES.txt"))
  state_restore(c("latest", "extracts"),
    beliefs_root = dest, index_dir = idx,
    base_url = paste0("file://", server)
  )
  expect_true(dir.exists(file.path(dest, "extracts")))
  expect_true(file.exists(file.path(dest, "extracts", "NOTES.txt")))
})

# ---- E. Delete only the owned draft, by id ---------------------------------------------

test_that("a failed upload deletes its draft by id and leaves a pre-existing tag alone", {
  root <- withr::local_tempdir()
  .r3_cell(root)
  idx <- file.path(withr::local_tempdir(), "index")
  fake <- .r3_gh("upload", tags = "state-1-1")
  expect_error(state_upload(
    beliefs_root = root, index_dir = idx, tag = "state-1-1", target = "abc",
    repo = "o/r", gh = fake$gh, cells = "all"
  ), "draft deleted")
  expect_identical(fake$log$tags, "state-1-1")
  expect_identical(fake$log$releases, character())

  calls <- list()
  local_mocked_bindings(.state_run = function(args, what, cmd = "gh") {
    calls[[length(calls) + 1L]] <<- args
    character()
  })
  state_gh()$delete_draft("101", "o/r")
  expect_identical(calls[[1]], c("api", "-X", "DELETE", "repos/o/r/releases/101"))
  expect_false(any(grepl("cleanup-tag", unlist(calls), fixed = TRUE)))
})

# ---- F. --reindex from the release body ---------------------------------------------------

test_that("--reindex takes created_at from the release body and never overwrites a different index", {
  root <- withr::local_tempdir()
  .r3_cell(root)
  out <- withr::local_tempdir()
  rows <- state_upload(
    beliefs_root = root, index_dir = file.path(out, "i"), tag = "state-7-1",
    dry_run_dir = out, gh = NULL, created_at = "2026-12-01T10:00:00Z", cells = "all"
  )
  body <- paste(.state_release_notes(rows), collapse = "\n")
  expect_match(body, "```state-index", fixed = TRUE)
  files <- file.path(out, "state-7-1", rows$asset)
  gh <- list(
    release_info = function(tag, repo) {
      list(is_draft = FALSE, published_at = "2026-12-01T11:00:00Z", body = body)
    },
    list_assets = function(tag, repo) {
      tibble::tibble(
        name = basename(files), size = as.numeric(file.size(files)),
        digest = paste0("sha256:", unname(.state_sha256_file(files)))
      )
    },
    download_asset = function(tag, asset, dir, repo) stop("not expected")
  )
  idx <- file.path(withr::local_tempdir(), "index")
  state_reindex("state-7-1", index_dir = idx, repo = "o/r", gh = gh)
  back <- state_read_index(idx)
  expect_identical(unique(back$created_at), "2026-12-01T10:00:00Z")
  # Same content again: fine. A different file already there: refused.
  expect_no_error(state_reindex("state-7-1", index_dir = idx, repo = "o/r", gh = gh))
  p <- file.path(idx, "state-7-1.csv")
  x <- readLines(p)
  writeLines(sub("2026-12-01T10:00:00Z", "2026-12-01T09:00:00Z", x), p)
  expect_error(state_reindex("state-7-1", index_dir = idx, repo = "o/r", gh = gh), "differs")
  # An NA timestamp is an error.
  idx2 <- file.path(withr::local_tempdir(), "index")
  body_na <- gsub("2026-12-01T10:00:00Z", "NA", body, fixed = TRUE)
  gh$release_info <- function(tag, repo) list(is_draft = FALSE, published_at = NA_character_, body = body_na)
  expect_error(state_reindex("state-7-1", index_dir = idx2, repo = "o/r", gh = gh), "created_at")
})

# ---- G. Health snapshot survives pipeline_health() throwing --------------------------------

test_that("the health snapshot keeps the restore FAIL when pipeline_health() throws", {
  h <- health_snapshot(TRUE, health_fn = function() stop("pipeline_health exploded"))
  expect_true("model_state_restore" %in% h$check)
  expect_identical(overall_health_status(h), "FAIL")
  h2 <- health_snapshot(FALSE, health_fn = function() stop("exploded"))
  expect_identical(overall_health_status(h2), "FAIL")
  hc <- readLines(test_path("..", "..", "scripts", "07_healthcheck.R"))
  expect_true(any(grepl("health_snapshot(", hc, fixed = TRUE)))
})

# ---- H. A reused tree is checked against the verified tarball, not the manifest -------------

test_that("a tampered tree with a matching manifest is restored from the cached tarball", {
  r <- .r3_restored()
  rd <- .r3_dir("extracts", date = "2026-12-01")
  f <- file.path(r$dest, rd, "predicted_matches.parquet")
  good <- tools::md5sum(f)
  arrow::write_parquet(data.frame(team = "tampered"), f)
  m <- state_read_manifest(r$dest)
  m$content_hash[m$rel_dir == rd] <- state_content_hash(r$dest, state_partition_files(r$dest, rd))
  state_write_manifest(m, r$dest)
  state_restore(.state_stores,
    beliefs_root = r$dest, index_dir = r$idx,
    download = function(url, d) stop("no network")
  )
  expect_identical(tools::md5sum(f), good)
})

test_that("the tarball cache is pruned to the selected set, and publish caches leave the manifest out", {
  src <- withr::local_tempdir()
  .r3_cell(src, date = "2026-12-01")
  server <- withr::local_tempdir()
  idx <- withr::local_tempdir()
  rows1 <- .r3_publish(src, server, idx, "state-1-1", "2026-12-01T10:00:00Z")
  .r3_cell(src, date = "2026-12-05")
  parts <- state_discover_partitions(src)
  .r3_publish(src, server, idx, "state-2-1", "2026-12-05T10:00:00Z",
    only = parts$rel_dir[grepl("2026-12-05", parts$rel_dir) | parts$store == "latest"]
  )
  dest <- withr::local_tempdir()
  base <- paste0("file://", server)
  state_restore(.state_stores, scope = "all", beliefs_root = dest, index_dir = idx, base_url = base)
  old <- rows1$sha256[rows1$store == "extracts"]
  expect_true(file.exists(file.path(dest, ".state-cache", paste0(old, ".tar.gz"))))
  state_restore(.state_stores, scope = "newest", beliefs_root = dest, index_dir = idx, base_url = base)
  expect_false(file.exists(file.path(dest, ".state-cache", paste0(old, ".tar.gz"))))
  for (wf in c("publish.yml", "republish.yml")) {
    y <- readLines(test_path("..", "..", ".github", "workflows", wf))
    expect_false(any(grepl(".state-manifest.csv", y, fixed = TRUE)), info = wf)
  }
})

# ---- I. Declared imports -------------------------------------------------------------------

test_that("every package the state code calls is in DESCRIPTION Imports", {
  desc <- read.dcf(test_path("..", "..", "DESCRIPTION"), fields = "Imports")[[1]]
  imports <- trimws(sub("\\(.*$", "", strsplit(desc, ",")[[1]]))
  src <- unlist(lapply(c("state-store.R", "health.R"), function(f) readLines(test_path("..", "..", "R", f))))
  src <- sub("#.*$", "", src)
  used <- unique(unlist(regmatches(src, gregexpr("\\b[A-Za-z][A-Za-z0-9.]*(?=::)", src, perl = TRUE))))
  expect_identical(setdiff(used, c(imports, "base")), character())
})

# ---- J. Leak gate: list names, binary and compressed files ----------------------------------

test_that("the leak gate reads list names and refuses binary or compressed non-parquet files", {
  expect_true("secretkeyname" %in% .state_strings_of(list(secretkeyname = 1), "x"))
  expect_true("secretkeyname" %in% .state_strings_of(list(list(secretkeyname = "v")), "x"))
  expect_true("secretkeyname" %in% .state_strings_of(c(secretkeyname = "v"), "x"))
  dir <- withr::local_tempdir()
  saveRDS(list(a = paste0("/", "Users", "/x")), file.path(dir, "x.rds"))
  con <- gzfile(file.path(dir, "x.gz"), "w")
  writeLines(paste0("/", "Users", "/x"), con)
  close(con)
  writeBin(as.raw(c(0, 1, 2, 255, 0, 7)), file.path(dir, "x.bin"))
  writeLines('{"ok": true}', file.path(dir, "fine.json"))
  for (f in c("x.rds", "x.gz", "x.bin")) {
    expect_match(state_leak_scan(file.path(dir, f), forbidden = character()), "unsupported", info = f)
  }
  expect_identical(state_leak_scan(file.path(dir, "fine.json"), forbidden = character()), character())
})
