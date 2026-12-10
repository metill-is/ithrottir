# Model state in GitHub releases (R/state-store.R): naming, deterministic
# tarballs, index resolution, scope selection, manifest diff, fail-closed
# restore, the leak gate and the upload order. No test touches GitHub: the
# gh wrappers and the downloader are fakes, and a local directory stands in
# for the release server.

.st_write_part <- function(root, store, sport, sex, date = NULL, files = c("part-0.parquet"),
                           fit_date_col = NULL) {
  d <- file.path(root, store, paste0("sport=", sport), "country=iceland", paste0("sex=", sex))
  if (!is.null(date)) d <- file.path(d, paste0("fit_date=", date))
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  for (f in files) {
    df <- data.frame(team = c("A", "B"), value = c(1, 2))
    if (!is.null(fit_date_col)) df$fit_date <- as.Date(fit_date_col)
    arrow::write_parquet(df, file.path(d, f))
  }
  d
}

.st_index_row <- function(tag, store, sport = "football", sex = "male", fit_date = "2026-12-01",
                          created_at = "2026-12-01T10:00:00Z", sha256 = "x", bytes = 1) {
  tibble::tibble(
    tag = tag, asset = state_asset_name(store, sport, "iceland", sex, fit_date),
    store = store, sport = sport, country = "iceland", sex = sex, fit_date = fit_date,
    sha256 = sha256, bytes = bytes, created_at = created_at
  )
}

# A fake release server: build every partition under `beliefs` into
# <server>/<tag>/<asset> (as a release download URL lays them out) and write
# the index file into `index_dir`. Bypasses the upload's complete-cell rule,
# which test-state-store-hardening.R covers.
.st_dry_upload <- function(beliefs, server, index_dir, tag, created_at) {
  parts <- state_discover_partitions(beliefs)
  rows <- state_build_assets(parts, beliefs, file.path(server, tag), tag, created_at)
  state_write_index(rows[.state_index_cols], file.path(index_dir, paste0(tag, ".csv")))
  rows[.state_index_cols]
}

# A complete football cell: football writes no archive.
.st_football_cell <- function(root, date = "2026-12-01") {
  .st_write_part(root, "latest", "football", "male", fit_date_col = date)
  .st_write_part(root, "extracts", "football", "male", date, files = "predicted_matches.parquet")
  .st_write_part(root, "diagnostics", "football", "male", date)
}

test_that("asset names round-trip and stay within GitHub's plain characters", {
  a <- state_asset_name(
    c("latest", "extracts"), c("football", "handball"), "iceland",
    c("male", "female"), c("2026-12-09", "2026-11-26")
  )
  expect_identical(a[[2]], "extracts__handball-iceland-female__2026-11-26.tar.gz")
  expect_true(all(grepl("^[A-Za-z0-9._-]+$", a)))
  p <- state_parse_asset(a)
  expect_identical(p$store, c("latest", "extracts"))
  expect_identical(p$sex, c("male", "female"))
  expect_identical(p$fit_date, c("2026-12-09", "2026-11-26"))
  expect_error(state_parse_asset("fits__football-iceland-male__2026-12-09.tar.gz"), "Not a state asset")
  expect_error(state_asset_name("extracts", "foot-ball", "iceland", "male", "2026-12-09"), "a-z0-9_")
  expect_identical(
    state_partition_dir(c("latest", "archive"), "football", "iceland", "male", "2026-12-09"),
    c(
      "latest/sport=football/country=iceland/sex=male",
      "archive/sport=football/country=iceland/sex=male/fit_date=2026-12-09"
    )
  )
})

test_that("tarballs are deterministic: same content, same sha256, whatever the mtimes", {
  root <- withr::local_tempdir()
  d <- .st_write_part(root, "extracts", "football", "male", "2026-12-09",
    files = c("predicted_matches.parquet", "team_strengths_quantiles.parquet")
  )
  # A name past ustar's 100-byte name field goes through the prefix field.
  long <- paste0(strrep("x", 90), ".parquet")
  arrow::write_parquet(data.frame(a = 1), file.path(d, long))
  rel <- state_partition_files(root, "extracts/sport=football/country=iceland/sex=male/fit_date=2026-12-09")
  expect_length(rel, 3L)
  r1 <- state_write_tarball(root, rel, file.path(root, "..", "a.tar.gz"))
  Sys.setFileTime(file.path(root, rel), as.POSIXct("2001-02-03 04:05:06", tz = "UTC"))
  r2 <- state_write_tarball(root, rev(rel), withr::local_tempfile(fileext = ".tar.gz"))
  expect_identical(r1$sha256, r2$sha256)
  expect_identical(r1$bytes, r2$bytes)

  out <- withr::local_tempdir()
  got <- state_extract_tarball(file.path(root, "..", "a.tar.gz"), out, dirname(rel[[1]]))
  expect_setequal(got, rel)
  expect_identical(unname(tools::md5sum(file.path(out, rel))), unname(tools::md5sum(file.path(root, rel))))
  # gzip and tar on the system read it too.
  skip_if(Sys.which("tar") == "", "no tar")
  listing <- system2("tar", c("-tzf", file.path(root, "..", "a.tar.gz")), stdout = TRUE)
  expect_setequal(listing, rel)
})

test_that("extraction refuses entries outside the partition and clears stale files", {
  root <- withr::local_tempdir()
  .st_write_part(root, "diagnostics", "football", "male", "2026-12-09")
  rel_dir <- "diagnostics/sport=football/country=iceland/sex=male/fit_date=2026-12-09"
  tb <- withr::local_tempfile(fileext = ".tar.gz")
  state_write_tarball(root, state_partition_files(root, rel_dir), tb)
  out <- withr::local_tempdir()
  expect_error(
    state_extract_tarball(tb, out, "diagnostics/sport=football/country=iceland/sex=female/fit_date=2026-12-09"),
    "outside"
  )
  dir.create(file.path(out, rel_dir), recursive = TRUE)
  writeLines("stale", file.path(out, rel_dir, "stale.parquet"))
  state_extract_tarball(tb, out, rel_dir)
  expect_false(file.exists(file.path(out, rel_dir, "stale.parquet")))
  expect_true(file.exists(file.path(out, rel_dir, "part-0.parquet")))
})

test_that("index resolution: last writer wins per partition, latest per cell, ties by tag", {
  idx <- dplyr::bind_rows(
    .st_index_row("state-1-1", "extracts", fit_date = "2026-12-01", created_at = "2026-12-01T08:00:00Z", sha256 = "old"),
    .st_index_row("state-2-1", "extracts", fit_date = "2026-12-01", created_at = "2026-12-01T20:00:00Z", sha256 = "new"),
    .st_index_row("state-1-1", "extracts", fit_date = "2026-11-20", created_at = "2026-12-01T08:00:00Z", sha256 = "keep"),
    .st_index_row("state-1-1", "latest", fit_date = "2026-11-20", created_at = "2026-11-20T08:00:00Z", sha256 = "lat-old"),
    .st_index_row("state-2-1", "latest", fit_date = "2026-12-01", created_at = "2026-12-01T20:00:00Z", sha256 = "lat-new"),
    .st_index_row("state-a", "diagnostics", created_at = "2026-12-01T20:00:00Z", sha256 = "tie-a"),
    .st_index_row("state-b", "diagnostics", created_at = "2026-12-01T20:00:00Z", sha256 = "tie-b")
  )
  r <- state_resolve_index(idx)
  expect_identical(nrow(r), 4L)
  ex <- r[r$store == "extracts", ]
  expect_identical(ex$sha256[ex$fit_date == "2026-12-01"], "new")
  expect_identical(ex$sha256[ex$fit_date == "2026-11-20"], "keep")
  expect_identical(r$sha256[r$store == "latest"], "lat-new")
  expect_identical(r$sha256[r$store == "diagnostics"], "tie-b")
})

test_that("the index reads per-release files and round-trips through CSV", {
  dir <- withr::local_tempdir()
  expect_identical(nrow(state_read_index(file.path(dir, "nope"))), 0L)
  rows <- .st_index_row("state-9-1", "archive", bytes = 123456789)
  state_write_index(rows, file.path(dir, "state-9-1.csv"))
  state_write_index(.st_index_row("state-10-1", "archive", fit_date = "2026-12-02"), file.path(dir, "state-10-1.csv"))
  got <- state_read_index(dir)
  expect_identical(nrow(got), 2L)
  expect_identical(names(got), .state_index_cols)
  expect_identical(got$bytes[got$tag == "state-9-1"], 123456789)
})

test_that("scope selection: newest, all, and a window with season anchors", {
  dates <- c("2025-09-01", "2025-10-01", "2026-01-15", "2026-03-01", "2026-11-30", "2026-12-08")
  res <- dplyr::bind_rows(
    lapply(dates, function(d) .st_index_row("t", "extracts", fit_date = d)),
    .st_index_row("t", "extracts", sex = "female", fit_date = "2025-05-01"),
    .st_index_row("t", "latest", fit_date = "2026-12-08")
  )
  nw <- state_select_scope(res, "newest")
  expect_setequal(
    paste(nw$store, nw$sex, nw$fit_date),
    c("extracts male 2026-12-08", "extracts female 2025-05-01", "latest male 2026-12-08")
  )
  expect_identical(nrow(state_select_scope(res, "all")), nrow(res))
  w <- state_select_scope(res, "window:14", today = as.Date("2026-12-09"))
  male <- sort(w$fit_date[w$store == "extracts" & w$sex == "male"])
  # 2025-09-01 and 2026-01-15 are the calendar-year anchors; 11-30 and 12-08
  # are in the window; 2025-10-01 and 2026-03-01 are neither.
  expect_identical(male, c("2025-09-01", "2026-01-15", "2026-11-30", "2026-12-08"))
  # A dormant cell keeps its newest however old.
  expect_identical(w$fit_date[w$sex == "female"], "2025-05-01")
  expect_error(state_select_scope(res, "recent"), "Unknown scope")
})

test_that("the manifest diff re-uploads only changed or new partitions", {
  root <- withr::local_tempdir()
  .st_write_part(root, "extracts", "football", "male", "2026-12-01")
  .st_write_part(root, "latest", "football", "male", fit_date_col = "2026-12-01")
  ch <- state_changed_partitions(root)
  expect_identical(nrow(ch), 2L)
  expect_identical(ch$fit_date[ch$store == "latest"], "2026-12-01")
  state_write_manifest(tibble::tibble(
    rel_dir = ch$rel_dir, asset = "a", tag = "t", sha256 = "s",
    content_hash = ch$content_hash
  ), root)
  expect_identical(nrow(state_changed_partitions(root)), 0L)
  # Touching mtimes changes nothing; changing a byte does.
  f <- file.path(root, ch$files[[which(ch$store == "extracts")]])
  Sys.setFileTime(f, Sys.time() - 3600)
  expect_identical(nrow(state_changed_partitions(root)), 0L)
  .st_write_part(root, "extracts", "football", "male", "2026-12-01", files = "extra.parquet")
  .st_write_part(root, "diagnostics", "football", "male", "2026-12-02")
  ch2 <- state_changed_partitions(root)
  expect_setequal(ch2$rel_dir, c(
    ch$rel_dir[ch$store == "extracts"],
    "diagnostics/sport=football/country=iceland/sex=male/fit_date=2026-12-02"
  ))
  # Never anything outside the four stores.
  .st_write_part(root, "by_round", "football", "male", "2026-12-02")
  dir.create(file.path(root, "round_predictions_history", "football"), recursive = TRUE)
  writeLines("{}", file.path(root, "round_predictions_history", "football", "x.json"))
  expect_false(any(grepl("by_round|round_predictions", state_changed_partitions(root)$rel_dir)))
})

test_that("restore fails closed on a bad hash, a wrong size or a failed download", {
  src <- withr::local_tempdir()
  server <- withr::local_tempdir()
  index <- withr::local_tempdir()
  .st_write_part(src, "extracts", "football", "male", "2026-12-01")
  .st_dry_upload(src, server, index, "state-1-1", "2026-12-01T10:00:00Z")
  base <- paste0("file://", server)

  dest <- withr::local_tempdir()
  corrupt <- function(url, d) {
    file.copy(sub("^file://", "", url), d)
    con <- file(d, "r+b")
    seek(con, 20, rw = "write")
    writeBin(as.raw(0xff), con)
    close(con)
  }
  expect_error(state_restore("extracts",
    beliefs_root = dest, index_dir = index, base_url = base,
    download = corrupt
  ), "sha256 mismatch")
  truncate <- function(url, d) writeBin(readBin(sub("^file://", "", url), "raw", 10), d)
  expect_error(state_restore("extracts",
    beliefs_root = dest, index_dir = index, base_url = base,
    download = truncate
  ), "bytes, the index says")
  expect_error(
    state_restore("extracts", beliefs_root = dest, index_dir = index, base_url = "file:///nowhere"),
    "could not download"
  )
  expect_false(dir.exists(file.path(dest, "extracts")))
  # The good path, then a second run skips what is already there.
  calls <- 0L
  counting <- function(url, d) {
    calls <<- calls + 1L
    state_download(url, d)
  }
  state_restore("extracts", beliefs_root = dest, index_dir = index, base_url = base, download = counting)
  state_restore("extracts", beliefs_root = dest, index_dir = index, base_url = base, download = counting)
  expect_identical(calls, 1L)
})

test_that("the fit assert errors when a cell's diagnostics at the last fit are not restored", {
  src <- withr::local_tempdir()
  server <- withr::local_tempdir()
  index <- withr::local_tempdir()
  .st_write_part(src, "latest", "football", "male", fit_date_col = "2026-12-01")
  .st_write_part(src, "extracts", "football", "male", "2026-12-01", files = "predicted_matches.parquet")
  .st_write_part(src, "diagnostics", "football", "male", "2026-12-01")
  .st_dry_upload(src, server, index, "state-1-1", "2026-12-01T10:00:00Z")
  base <- paste0("file://", server)
  dest <- withr::local_tempdir()
  expect_error(state_restore(c("latest", "extracts"),
    assert = "fit", beliefs_root = dest,
    index_dir = index, base_url = base
  ), "diagnostics at the last fit")
  expect_no_error(state_restore(.state_stores,
    assert = "fit", beliefs_root = dest,
    index_dir = index, base_url = base
  ))
  expect_no_error(state_assert(state_resolve_index(state_read_index(index)), dest, "publish"))
})

test_that("the leak gate catches a forbidden word in a parquet string and a home path", {
  dir <- withr::local_tempdir()
  word <- "plantedsecretword"
  forbidden <- stats::setNames(digest::digest(word, algo = "sha256", serialize = FALSE), nchar(word))
  clean <- file.path(dir, "clean.parquet")
  arrow::write_parquet(data.frame(team = c("Valur", "KR")), clean)
  dirty <- file.path(dir, "dirty.parquet")
  arrow::write_parquet(data.frame(team = c("Valur", paste("note:", toupper(word)))), dirty)
  pathy <- file.path(dir, "pathy.parquet")
  arrow::write_parquet(data.frame(stan_model = paste0("/", "Users", "/someone/model.stan")), pathy)
  colname <- file.path(dir, "col.parquet")
  arrow::write_parquet(stats::setNames(data.frame(1), word), colname)
  txt <- file.path(dir, "x.json")
  writeLines(paste0("{\"p\": \"/", "home", "/runner/x\"}"), txt)
  expect_identical(state_leak_scan(clean, forbidden = forbidden), character())
  expect_match(state_leak_scan(dirty, forbidden = forbidden), "forbidden word")
  expect_match(state_leak_scan(colname, forbidden = forbidden), "forbidden word")
  expect_match(state_leak_scan(pathy, forbidden = forbidden), "path pattern '/users/'", fixed = TRUE)
  expect_match(state_leak_scan(txt, forbidden = forbidden), "/home/", fixed = TRUE)

  # The upload refuses before building anything.
  root <- withr::local_tempdir()
  .st_football_cell(root)
  d <- file.path(root, "extracts/sport=football/country=iceland/sex=male/fit_date=2026-12-01")
  file.copy(dirty, file.path(d, "dirty.parquet"))
  out <- withr::local_tempdir()
  expect_error(state_upload(
    cells = "all",
    beliefs_root = root, index_dir = file.path(out, "idx"), tag = "t",
    dry_run_dir = out, forbidden = forbidden, gh = NULL
  ), "Leak gate")
  expect_length(list.files(out, recursive = TRUE, pattern = "tar.gz$"), 0L)
})

test_that("the leak gate's hashes are the tracked-file check's hashes", {
  src <- readLines(test_path("test-workflow-ih-tournament.R"), warn = FALSE)
  m <- regmatches(src, regexpr('"[0-9]+" = "[0-9a-f]{64}"', src))
  test_hashes <- stats::setNames(sub('.*= "([0-9a-f]{64})"', "\\1", m), sub('^"([0-9]+)".*', "\\1", m))
  expect_identical(.state_forbidden_hashes, test_hashes)
})

.st_fake_gh <- function(fail_at = NULL, log = new.env()) {
  log$calls <- character()
  log$uploaded <- character()
  step <- function(name) {
    log$calls <- c(log$calls, name)
    if (identical(fail_at, name)) stop("boom at ", name)
  }
  list(
    log = log,
    gh = list(
      create_draft = function(tag, target, title, notes_file, repo) step("create_draft"),
      upload = function(tag, files, repo) {
        step("upload")
        log$uploaded <- files
      },
      list_assets = function(tag, repo) {
        step("list_assets")
        f <- log$uploaded
        digest <- paste0("sha256:", vapply(f, function(p) digest::digest(file = p, algo = "sha256"), character(1)))
        if (identical(fail_at, "verify")) digest[[1]] <- "sha256:deadbeef"
        tibble::tibble(name = basename(f), size = file.size(f), digest = unname(digest))
      },
      download_asset = function(tag, asset, dir, repo) stop("not expected"),
      publish = function(tag, repo) step("publish"),
      release_info = function(tag, repo) list(is_draft = TRUE, published_at = NA_character_),
      release_id = function(tag, repo) "101",
      release_state = function(id, repo) list(is_draft = TRUE, published_at = NA_character_),
      delete_draft = function(id, repo) step("delete")
    )
  )
}

test_that("upload runs draft, upload, verify, publish, then index; a failure at any step writes no index", {
  for (fail in c("create_draft", "upload", "list_assets", "verify", "publish")) {
    root <- withr::local_tempdir()
    .st_football_cell(root)
    index <- file.path(withr::local_tempdir(), "index")
    fake <- .st_fake_gh(fail)
    expect_error(
      state_upload(
    cells = "all",
        beliefs_root = root, index_dir = index, tag = "state-5-1",
        target = "abc", repo = "o/r", gh = fake$gh
      ), if (fail == "create_draft") "nothing deleted" else "draft deleted",
      info = fail
    )
    expect_false(file.exists(file.path(index, "state-5-1.csv")), info = fail)
    # A draft this call created is deleted; a failed create deletes nothing.
    if (fail == "create_draft") {
      expect_false("delete" %in% fake$log$calls, info = fail)
    } else {
      expect_identical(utils::tail(fake$log$calls, 1L), "delete", info = fail)
    }
    if (fail != "publish") expect_false("publish" %in% fake$log$calls, info = fail)
    expect_identical(nrow(state_read_manifest(root)), 0L, info = fail)
  }
  root <- withr::local_tempdir()
  .st_football_cell(root)
  index <- file.path(withr::local_tempdir(), "index")
  fake <- .st_fake_gh()
  rows <- state_upload(
    cells = "all",
    beliefs_root = root, index_dir = index, tag = "state-5-1",
    target = "abc", repo = "o/r", gh = fake$gh, created_at = "2026-12-01T10:00:00Z"
  )
  expect_identical(fake$log$calls, c("create_draft", "upload", "list_assets", "publish"))
  idx <- state_read_index(index)
  expect_identical(nrow(idx), 3L)
  expect_setequal(idx$asset, c(
    "extracts__football-iceland-male__2026-12-01.tar.gz",
    "diagnostics__football-iceland-male__2026-12-01.tar.gz",
    "latest__football-iceland-male__2026-12-01.tar.gz"
  ))
  # A second run with nothing changed makes no release.
  fake2 <- .st_fake_gh()
  rows2 <- state_upload(
    cells = "all",
    beliefs_root = root, index_dir = index, tag = "state-6-1",
    target = "abc", repo = "o/r", gh = fake2$gh
  )
  expect_identical(nrow(rows2), 0L)
  expect_length(fake2$log$calls, 0L)
})

test_that("tags name the run, or the time for a local run", {
  expect_identical(state_tag("123", "2"), "state-123-2")
  expect_identical(
    state_tag("", "", now = as.POSIXct("2026-12-09 13:14:15", tz = "UTC")),
    "state-local-20261209T131415Z"
  )
})

test_that("end to end: real predecessor state survives upload and restore byte for byte", {
  src_all <- Sys.getenv("SPORTS_STATE_SMOKE_ROOT")
  skip_if(!nzchar(src_all) || !dir.exists(src_all), "SPORTS_STATE_SMOKE_ROOT not set")
  src <- withr::local_tempdir()
  # A subset: every store of one 2DT cell and of football male.
  for (cell in c("sport=handball/country=iceland/sex=male", "sport=football/country=iceland/sex=male")) {
    for (store in .state_stores) {
      from <- file.path(src_all, store, cell)
      if (!dir.exists(from)) next
      to <- file.path(src, store, dirname(cell))
      dir.create(to, recursive = TRUE, showWarnings = FALSE)
      file.copy(from, to, recursive = TRUE)
    }
  }
  server <- withr::local_tempdir()
  index <- withr::local_tempdir()
  # The real upload path (leak gate, complete-cell rule) in dry-run mode.
  rows <- state_upload(
    cells = "all",
    beliefs_root = src, index_dir = file.path(server, "unused"), tag = "state-local-e2e",
    dry_run_dir = server, created_at = "2026-12-09T00:00:00Z", gh = NULL
  )
  expect_gt(nrow(rows), 10L)
  file.copy(file.path(server, "index", "state-local-e2e.csv"), index)
  dest <- withr::local_tempdir()
  state_restore(.state_stores,
    scope = "all", assert = "fit", beliefs_root = dest,
    index_dir = index, base_url = paste0("file://", server)
  )
  a <- sort(list.files(src, recursive = TRUE), method = "radix")
  b <- sort(list.files(dest, recursive = TRUE), method = "radix")
  expect_identical(a, b)
  expect_identical(unname(tools::md5sum(file.path(src, a))), unname(tools::md5sum(file.path(dest, b))))
})
