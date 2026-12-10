# Hardening of R/state-store.R after review: fail-closed restore and assert,
# never deleting a release this call did not create, exact materialisation
# with a verified tarball cache, leak-gate coverage, the seed modes, the
# fit's diagnostics, complete-cell uploads, index robustness, gh retries,
# strict CLI parsing and the tar reader. No test touches GitHub.

# One complete cell as a fit leaves it: latest (with a fit_date column),
# extracts with predicted_matches.parquet, diagnostics, and archive.
.sh_cell <- function(root, sport = "handball", sex = "male", date = "2026-12-01",
                     archive = sport != "football", diagnostics = TRUE) {
  base <- function(store) file.path(root, store, paste0("sport=", sport), "country=iceland", paste0("sex=", sex))
  w <- function(dir, file, df = data.frame(team = c("A", "B"), value = c(1, 2))) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    arrow::write_parquet(df, file.path(dir, file))
  }
  w(base("latest"), "part-0.parquet", data.frame(team = "A", fit_date = as.Date(date)))
  w(file.path(base("extracts"), paste0("fit_date=", date)), "predicted_matches.parquet")
  if (diagnostics) w(file.path(base("diagnostics"), paste0("fit_date=", date)), "part-0.parquet")
  if (archive) w(file.path(base("archive"), paste0("fit_date=", date)), "part-0.parquet")
  invisible(root)
}

# Publish every partition under `src` to a fake release server without the
# upload's completeness rule: tarballs to <server>/<tag>/, index to index_dir.
.sh_publish <- function(src, server, index_dir, tag, created_at, stores = .state_stores,
                        only = NULL) {
  parts <- state_discover_partitions(src, stores)
  if (!is.null(only)) parts <- parts[parts$rel_dir %in% only, ]
  rows <- state_build_assets(parts, src, file.path(server, tag), tag, created_at)
  state_write_index(rows[.state_index_cols], file.path(index_dir, paste0(tag, ".csv")))
  rows
}

.sh_tree <- function(root) {
  f <- sort(list.files(root, recursive = TRUE), method = "radix")
  stats::setNames(unname(tools::md5sum(file.path(root, f))), f)
}

# ---- 1. Fail closed on empty or incomplete state --------------------------------

test_that("restore with --assert errors on an empty index unless allow_empty", {
  dest <- withr::local_tempdir()
  idx <- file.path(withr::local_tempdir(), "index")
  for (mode in c("fit", "publish", "health")) {
    expect_error(suppressWarnings(state_restore(.state_stores, assert = mode, beliefs_root = dest, index_dir = idx)),
      "index is empty",
      info = mode
    )
  }
  expect_no_error(suppressWarnings(state_restore(.state_stores,
    assert = "fit", allow_empty = TRUE,
    beliefs_root = dest, index_dir = idx
  )))
  expect_error(state_assert(.state_empty_index(), dest, "publish"), "empty")
})

test_that("the fit assert needs each latest cell's newest extracts, not just an archive", {
  src <- withr::local_tempdir()
  .sh_cell(src, "handball", "male", "2026-12-01")
  unlink(file.path(src, "extracts"), recursive = TRUE)
  server <- withr::local_tempdir()
  idx <- withr::local_tempdir()
  .sh_publish(src, server, idx, "state-1-1", "2026-12-01T10:00:00Z")
  dest <- withr::local_tempdir()
  expect_error(state_restore(.state_stores,
    assert = "fit", beliefs_root = dest, index_dir = idx,
    base_url = paste0("file://", server)
  ), "no extracts")
})

test_that("the publish assert needs predicted_matches and each cell's newest archive", {
  src <- withr::local_tempdir()
  .sh_cell(src, "handball", "male", "2026-12-01")
  ex <- file.path(src, "extracts/sport=handball/country=iceland/sex=male/fit_date=2026-12-01")
  arrow::write_parquet(data.frame(a = 1), file.path(ex, "final_positions.parquet"))
  file.remove(file.path(ex, "predicted_matches.parquet"))
  server <- withr::local_tempdir()
  idx <- withr::local_tempdir()
  .sh_publish(src, server, idx, "state-1-1", "2026-12-01T10:00:00Z")
  dest <- withr::local_tempdir()
  expect_error(
    state_restore(c("extracts", "archive"),
      scope = "window:400", assert = "publish",
      beliefs_root = dest, index_dir = idx, base_url = paste0("file://", server)
    ),
    "predicted_matches"
  )
  # Archive present in the index but not restored.
  src2 <- withr::local_tempdir()
  .sh_cell(src2, "handball", "male", "2026-12-01")
  idx2 <- withr::local_tempdir()
  .sh_publish(src2, server, idx2, "state-2-1", "2026-12-01T10:00:00Z")
  dest2 <- withr::local_tempdir()
  expect_error(
    state_restore("extracts",
      scope = "window:400", assert = "publish",
      beliefs_root = dest2, index_dir = idx2, base_url = paste0("file://", server)
    ),
    "newest archive"
  )
})

# ---- 2. Never delete a release this call did not create -------------------------

.sh_gh <- function(fail_at = NULL, draft_after_fail = TRUE, published = FALSE) {
  log <- new.env()
  log$calls <- character()
  log$uploaded <- character()
  step <- function(name) {
    log$calls <- c(log$calls, name)
    if (identical(fail_at, name)) stop("boom at ", name)
  }
  list(log = log, gh = list(
    create_draft = function(tag, target, title, notes_file, repo) step("create_draft"),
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
      list(is_draft = draft_after_fail, published_at = "2026-12-01T11:00:00Z")
    },
    release_id = function(tag, repo) "101",
    release_state = function(id, repo) {
      log$calls <- c(log$calls, "release_state")
      list(is_draft = draft_after_fail, published_at = "2026-12-01T11:00:00Z")
    },
    delete_draft = function(id, repo) log$calls <- c(log$calls, "delete")
  ))
}

test_that("a failed draft creation (existing tag) deletes nothing", {
  root <- withr::local_tempdir()
  .sh_cell(root)
  idx <- file.path(withr::local_tempdir(), "index")
  fake <- .sh_gh("create_draft")
  expect_error(state_upload(
    cells = "all",
    beliefs_root = root, index_dir = idx, tag = "state-1-1", target = "abc",
    repo = "o/r", gh = fake$gh
  ), "nothing deleted")
  expect_false("delete" %in% fake$log$calls)
  expect_false(file.exists(file.path(idx, "state-1-1.csv")))
})

test_that("a publish error on a release that did publish writes the index and deletes nothing", {
  root <- withr::local_tempdir()
  .sh_cell(root)
  idx <- file.path(withr::local_tempdir(), "index")
  fake <- .sh_gh("publish", draft_after_fail = FALSE)
  expect_warning(state_upload(
    cells = "all",
    beliefs_root = root, index_dir = idx, tag = "state-1-1", target = "abc",
    repo = "o/r", gh = fake$gh
  ), "published and verified")
  expect_false("delete" %in% fake$log$calls)
  expect_true(file.exists(file.path(idx, "state-1-1.csv")))
})

test_that("a failure while still a draft deletes that draft and writes no index", {
  root <- withr::local_tempdir()
  .sh_cell(root)
  idx <- file.path(withr::local_tempdir(), "index")
  fake <- .sh_gh("upload", draft_after_fail = TRUE)
  expect_error(state_upload(
    cells = "all",
    beliefs_root = root, index_dir = idx, tag = "state-1-1", target = "abc",
    repo = "o/r", gh = fake$gh
  ), "draft deleted")
  expect_identical(utils::tail(fake$log$calls, 2L), c("release_state", "delete"))
  expect_false(file.exists(file.path(idx, "state-1-1.csv")))
})

# ---- 3. Restore materialises exactly the selection, from a verified cache ------

test_that("a tree warmed from a newer index, restored from an older one, equals a clean restore", {
  src <- withr::local_tempdir()
  .sh_cell(src, "handball", "male", "2026-12-01")
  server <- withr::local_tempdir()
  idx_a <- withr::local_tempdir()
  .sh_publish(src, server, idx_a, "state-1-1", "2026-12-01T10:00:00Z")
  # Index B: A plus a newer fit and a rewritten latest.
  .sh_cell(src, "handball", "male", "2026-12-05")
  idx_b <- withr::local_tempdir()
  file.copy(list.files(idx_a, full.names = TRUE), idx_b)
  new <- state_discover_partitions(src)
  new <- new$rel_dir[grepl("2026-12-05", new$rel_dir) | new$store == "latest"]
  .sh_publish(src, server, idx_b, "state-2-1", "2026-12-05T10:00:00Z", only = new)
  base <- paste0("file://", server)

  warm <- withr::local_tempdir()
  state_restore(.state_stores, scope = "all", beliefs_root = warm, index_dir = idx_b, base_url = base)
  state_restore(.state_stores, scope = "all", beliefs_root = warm, index_dir = idx_a, base_url = base)
  clean <- withr::local_tempdir()
  state_restore(.state_stores, scope = "all", beliefs_root = clean, index_dir = idx_a, base_url = base)
  expect_identical(.sh_tree(warm), .sh_tree(clean))
  m <- state_read_manifest(warm)
  expect_false(any(grepl("2026-12-05", m$rel_dir)))
})

test_that("tampered files are re-extracted from the verified tarball cache, not re-downloaded", {
  src <- withr::local_tempdir()
  .sh_cell(src)
  server <- withr::local_tempdir()
  idx <- withr::local_tempdir()
  .sh_publish(src, server, idx, "state-1-1", "2026-12-01T10:00:00Z")
  dest <- withr::local_tempdir()
  state_restore(.state_stores, beliefs_root = dest, index_dir = idx, base_url = paste0("file://", server))
  expect_true(length(list.files(file.path(dest, ".state-cache"), pattern = "tar.gz$")) > 0L)
  f <- file.path(dest, "extracts/sport=handball/country=iceland/sex=male/fit_date=2026-12-01/predicted_matches.parquet")
  good <- tools::md5sum(f)
  writeLines("tampered", f)
  state_restore(.state_stores,
    beliefs_root = dest, index_dir = idx,
    download = function(url, d) stop("no network")
  )
  expect_identical(tools::md5sum(f), good)
  # A corrupted cached tarball is not trusted: it is fetched again.
  for (c in list.files(file.path(dest, ".state-cache"), full.names = TRUE)) writeLines("junk", c)
  unlink(file.path(dest, "extracts"), recursive = TRUE)
  expect_error(state_restore(.state_stores,
    beliefs_root = dest, index_dir = idx,
    download = function(url, d) stop("no network")
  ), "could not download")
})

# ---- 5. Leak gate coverage --------------------------------------------------------

test_that("the leak gate reads nested strings, nested names, metadata and refuses odd types", {
  dir <- withr::local_tempdir()
  word <- "plantedsecretword"
  fb <- stats::setNames(digest::digest(word, algo = "sha256", serialize = FALSE), nchar(word))
  nested <- data.frame(id = 1:2)
  nested$d <- list(data.frame(note = c("ok", paste("x", word))), data.frame(note = "fine"))
  arrow::write_parquet(nested, file.path(dir, "nested.parquet"))
  expect_match(state_leak_scan(file.path(dir, "nested.parquet"), forbidden = fb), "forbidden word")

  nm <- data.frame(id = 1)
  nm$s <- data.frame(x = 1)
  names(nm$s) <- word
  arrow::write_parquet(nm, file.path(dir, "nestedname.parquet"))
  expect_match(state_leak_scan(file.path(dir, "nestedname.parquet"), forbidden = fb), "forbidden word")

  tb <- arrow::arrow_table(data.frame(a = 1))
  tb$metadata$note <- paste0("built on /", "Users", "/someone")
  arrow::write_parquet(tb, file.path(dir, "meta.parquet"))
  expect_match(state_leak_scan(file.path(dir, "meta.parquet"), forbidden = fb), "/users/", fixed = TRUE)

  bin <- arrow::arrow_table(b = arrow::Array$create(list(as.raw(1:3)), type = arrow::binary()))
  arrow::write_parquet(bin, file.path(dir, "bin.parquet"))
  expect_match(state_leak_scan(file.path(dir, "bin.parquet"), forbidden = fb), "unsupported")

  writeLines(paste0("C:/", "users/x and /HOME/runner"), file.path(dir, "t.txt"))
  hits <- state_leak_scan(file.path(dir, "t.txt"), forbidden = fb)
  expect_true(any(grepl("c:/users", hits, fixed = TRUE)))
  expect_true(any(grepl("/home/", hits, fixed = TRUE) & grepl("t.txt", hits, fixed = TRUE)))
})

test_that("partition discovery and tarballs refuse symlinks and paths outside the root", {
  skip_on_os("windows")
  root <- withr::local_tempdir()
  .sh_cell(root)
  outside <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(data.frame(a = 1), outside)
  d <- file.path(root, "extracts/sport=handball/country=iceland/sex=male/fit_date=2026-12-01")
  file.symlink(outside, file.path(d, "link.parquet"))
  expect_error(state_discover_partitions(root), "symlink")
  rel <- "extracts/sport=handball/country=iceland/sex=male/fit_date=2026-12-01/link.parquet"
  expect_error(state_write_tarball(root, rel, withr::local_tempfile()), "symlink")
})

# ---- 6 / 14. Seeding in two parts -----------------------------------------------

.sh_git_repo <- function() {
  repo <- withr::local_tempdir(.local_envir = parent.frame())
  g <- function(...) {
    out <- system2("git", c("-C", shQuote(repo), ...), stdout = TRUE, stderr = TRUE)
    if (!is.null(attr(out, "status"))) stop(paste(out, collapse = "\n"))
    out
  }
  g("init", "-q")
  g("config", "user.email", "t@example.com")
  g("config", "user.name", "t")
  list(path = repo, git = g, commit = function(msg) {
    g("add", "-A")
    g("commit", "-q", "-m", shQuote(msg))
  })
}

test_that("the seeder splits head and pruned history, and takes a partition's last added/modified version", {
  skip_if(Sys.which("git") == "", "git needed")
  r <- .sh_git_repo()
  b <- file.path(r$path, "data", "beliefs")
  .sh_cell(b, "handball", "male", "2026-12-01")
  gone <- file.path(b, "extracts/sport=handball/country=iceland/sex=male/fit_date=2026-11-01")
  dir.create(file.path(gone, "nested"), recursive = TRUE)
  arrow::write_parquet(data.frame(a = 1), file.path(gone, "predicted_matches.parquet"))
  arrow::write_parquet(data.frame(a = 2), file.path(gone, "nested", "extra.parquet"))
  r$commit("one")
  file.remove(file.path(gone, "nested", "extra.parquet"))
  r$commit("drop one file")
  unlink(gone, recursive = TRUE)
  r$commit("prune")

  out <- withr::local_tempdir()
  head <- state_seed_history(r$path, out, mode = "head", ref = "HEAD")
  expect_identical(unique(head$tag), "state-seed-head-2026")
  expect_identical(unique(head$created_at), "1970-01-01T00:00:00Z")
  expect_false(any(head$fit_date == "2026-11-01"))
  expect_setequal(head$store, .state_stores)
  pruned <- state_seed_history(r$path, out, mode = "pruned", ref = "HEAD")
  expect_identical(pruned$tag, "state-history-2026")
  expect_identical(pruned$created_at, "1970-01-02T00:00:00Z")
  expect_identical(pruned$fit_date, "2026-11-01")
  # The last ADD/MODIFY commit, so both files, the nested one included.
  got <- vapply(state_read_tarball(file.path(out, "state-history-2026", pruned$asset)), `[[`, "", "name")
  expect_setequal(basename(got), c("predicted_matches.parquet", "extra.parquet"))
  expect_true(file.exists(file.path(out, "index", "state-history-2026.csv")))
  expect_error(state_seed_history(r$path, out, mode = "head", ref = "HEAD", max_assets = 2L), "1000|at most")
})

# ---- 7. Diagnostics at last_fit -------------------------------------------------

test_that("scope newest also selects the diagnostics partition at each cell's last fit", {
  res <- dplyr::bind_rows(
    tibble::tibble(
      tag = "t", store = c("latest", "extracts", "diagnostics", "diagnostics"),
      sport = "handball", country = "iceland", sex = "male",
      fit_date = c("2026-12-01", "2026-12-01", "2026-12-01", "2026-12-03"),
      sha256 = "x", bytes = 1, created_at = "c"
    )
  )
  res$asset <- state_asset_name(res$store, res$sport, res$country, res$sex, res$fit_date)
  sel <- state_select_scope(res, "newest", stores = c("latest", "extracts", "diagnostics"))
  expect_setequal(sel$fit_date[sel$store == "diagnostics"], c("2026-12-01", "2026-12-03"))
})

# ---- 8. Upload only complete cells ------------------------------------------------

test_that("upload skips an incomplete cell, uploads the complete one, then fails", {
  root <- withr::local_tempdir()
  .sh_cell(root, "handball", "male", "2026-12-01")
  .sh_cell(root, "basketball", "female", "2026-12-01", diagnostics = FALSE)
  out <- withr::local_tempdir()
  expect_error(suppressWarnings(state_upload(
    cells = "all",
    beliefs_root = root, index_dir = file.path(out, "i"), tag = "t1",
    dry_run_dir = out, gh = NULL
  )), "incomplete")
  idx <- state_read_index(file.path(out, "index"))
  expect_true(nrow(idx) > 0L)
  expect_identical(unique(idx$sport), "handball")
})

# ---- 9. Index robustness and --reindex --------------------------------------------

test_that("an index file that cannot be moved into place is an error", {
  dir <- withr::local_tempdir()
  target <- file.path(dir, "state-1-1.csv")
  dir.create(target)
  writeLines("x", file.path(target, "blocker"))
  expect_error(suppressWarnings(state_write_index(
    tibble::tibble(
      tag = "state-1-1", asset = "a", store = "latest", sport = "s", country = "c",
      sex = "m", fit_date = "2026-12-01", sha256 = "x", bytes = 1, created_at = "c"
    ),
    target
  )), "could not")
})

test_that("--reindex rebuilds a published release's index from its verified assets", {
  root <- withr::local_tempdir()
  .sh_cell(root)
  out <- withr::local_tempdir()
  rows <- state_upload(
    cells = "all",
    beliefs_root = root, index_dir = file.path(out, "i"), tag = "state-7-1",
    dry_run_dir = out, gh = NULL, created_at = "2026-12-01T10:00:00Z"
  )
  files <- file.path(out, "state-7-1", rows$asset)
  body <- paste(.state_release_notes(rows), collapse = "\n")
  gh <- list(
    release_info = function(tag, repo) {
      list(is_draft = FALSE, published_at = "2026-12-01T11:00:00Z", body = body)
    },
    list_assets = function(tag, repo) {
      tibble::tibble(
        name = basename(files), size = as.numeric(file.size(files)),
        digest = NA_character_
      )
    },
    download_asset = function(tag, asset, dir, repo) {
      file.copy(file.path(out, "state-7-1", asset), dir)
      file.path(dir, asset)
    }
  )
  idx <- file.path(withr::local_tempdir(), "index")
  got <- state_reindex("state-7-1", index_dir = idx, repo = "o/r", gh = gh)
  back <- state_read_index(idx)
  expect_setequal(back$asset, rows$asset)
  expect_identical(back$sha256[order(back$asset)], rows$sha256[order(rows$asset)])
  gh$release_info <- function(tag, repo) list(is_draft = TRUE, published_at = NA_character_)
  expect_error(state_reindex("state-7-1", index_dir = idx, repo = "o/r", gh = gh), "draft")
})

# ---- 10. gh robustness -----------------------------------------------------------

test_that("gh output keeps stderr out of parsed stdout and shows it on failure", {
  skip_on_os("windows")
  bin <- withr::local_tempdir()
  fake <- file.path(bin, "fakegh")
  writeLines(c("#!/bin/sh", "echo out-line", "echo err-line >&2", "[ \"$1\" = fail ] && exit 3", "exit 0"), fake)
  Sys.chmod(fake, "755")
  expect_identical(.state_run("ok", "test", cmd = fake), "out-line")
  expect_error(.state_run("fail", "test", cmd = fake), "err-line")
})

test_that("gh upload retries, with --clobber only on the retry", {
  calls <- list()
  n <- 0L
  local_mocked_bindings(.state_run = function(args, what, cmd = "gh") {
    n <<- n + 1L
    calls[[n]] <<- args
    if (n == 1L) stop("transient")
    "ok"
  })
  state_gh(sleep = function(s) NULL)$upload("state-1-1", "a.tar.gz", "o/r")
  expect_identical(n, 2L)
  expect_false("--clobber" %in% calls[[1]])
  expect_true("--clobber" %in% calls[[2]])
})

# ---- 11. Strict CLI parsing ------------------------------------------------------

test_that("CLI flags accept --k v and --k=v and reject unknown, valueless and empty", {
  spec <- c(stores = "value", scope = "value", "allow-empty" = "flag")
  got <- state_parse_cli(c("--stores=latest,extracts", "--scope", "newest", "--allow-empty"), spec)
  expect_identical(got$stores, "latest,extracts")
  expect_identical(got$scope, "newest")
  expect_true(got$`allow-empty`)
  expect_false(state_parse_cli(character(), spec)$`allow-empty`)
  expect_error(state_parse_cli("--bogus", spec), "Unknown")
  expect_error(state_parse_cli("--scope", spec), "needs a value")
  expect_error(state_parse_cli(c("--scope", "--stores", "x"), spec), "needs a value")
  expect_error(state_parse_cli("--stores=", spec), "needs a value")
  expect_error(state_parse_cli("stray", spec), "Unexpected")
  expect_error(
    state_restore(character(), beliefs_root = withr::local_tempdir(), index_dir = withr::local_tempdir()),
    "stores"
  )
})

# ---- 12. Tar reader and extraction -------------------------------------------------

.sh_tar <- function(entries, typeflag = "0", size_override = NULL) {
  blocks <- list()
  for (e in entries) {
    data <- charToRaw(e$data)
    h <- .state_tar_header(strrep("a", nchar(e$name, type = "bytes")), length(data))
    nm <- charToRaw(e$name)
    h[seq_along(nm)] <- nm
    h[157] <- if (identical(typeflag, "\\0")) as.raw(0) else charToRaw(typeflag)
    if (!is.null(size_override)) h[125:136] <- c(charToRaw(.state_octal(size_override, 11)), as.raw(0))
    h[149:156] <- charToRaw("        ")
    h[149:156] <- c(charToRaw(.state_octal(sum(as.integer(h)), 6)), as.raw(0), charToRaw(" "))
    blocks <- c(blocks, list(h, c(data, raw((512 - length(data) %% 512) %% 512))))
  }
  f <- withr::local_tempfile(fileext = ".tar.gz", .local_envir = parent.frame())
  writeBin(.state_gzip(c(unlist(blocks), raw(1024))), f)
  f
}

test_that("the tar reader rejects truncated, duplicate and unsafe entries and accepts a NUL typeflag", {
  rd <- "extracts/sport=a/country=b/sex=c/fit_date=2026-12-01"
  ok <- .sh_tar(list(list(name = paste0(rd, "/x.parquet"), data = "hello")), typeflag = "\\0")
  expect_length(state_read_tarball(ok), 1L)
  expect_error(
    state_read_tarball(.sh_tar(list(list(name = paste0(rd, "/x"), data = "hi")), size_override = 99999)),
    "Truncated"
  )
  dup <- .sh_tar(list(list(name = paste0(rd, "/x"), data = "1"), list(name = paste0(rd, "/x"), data = "2")))
  expect_error(state_read_tarball(dup), "Duplicate")
  for (bad in c(paste0(rd, "\\x"), paste0(rd, "/x/"), paste0("/", rd, "/x"), paste0(rd, "/../x"))) {
    expect_error(state_read_tarball(.sh_tar(list(list(name = bad, data = "1")))), "Unsafe", info = bad)
  }
})

test_that("extraction swaps a complete staged copy into place and leaves no staging dir", {
  root <- withr::local_tempdir()
  .sh_cell(root)
  rd <- "extracts/sport=handball/country=iceland/sex=male/fit_date=2026-12-01"
  tb <- withr::local_tempfile(fileext = ".tar.gz")
  state_write_tarball(root, state_partition_files(root, rd), tb)
  out <- withr::local_tempdir()
  state_extract_tarball(tb, out, rd)
  expect_length(list.files(dirname(file.path(out, rd)), all.files = TRUE, no.. = TRUE, pattern = "^\\.stage"), 0L)
  expect_true(file.exists(file.path(out, rd, "predicted_matches.parquet")))
})

# ---- 13. Empty partition directory -------------------------------------------------

test_that("an empty partition directory has no files", {
  root <- withr::local_tempdir()
  rd <- "extracts/sport=handball/country=iceland/sex=male/fit_date=2026-12-01"
  dir.create(file.path(root, rd), recursive = TRUE)
  expect_identical(state_partition_files(root, rd), character())
})

# ---- 15. Health snapshot when the restore fails ------------------------------------

test_that("a failed state restore becomes a FAIL row in the health snapshot", {
  row <- health_state_restore_row(failed = TRUE)
  expect_identical(row$status, "FAIL")
  expect_identical(overall_health_status(row), "FAIL")
  expect_identical(nrow(health_state_restore_row(failed = FALSE)), 0L)
})
