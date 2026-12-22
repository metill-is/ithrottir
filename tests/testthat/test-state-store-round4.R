# Round-4 hardening (roundtable round 3): a symlinked tarball cache is
# refused before any cache read, write or prune; the public health status
# never carries an error message; .fit-completed.csv grows target by target,
# so a run killed mid-loop still uploads the cells that finished.

.r4_cell <- function(root, sport = "handball", sex = "male", date = "2026-12-01", partial = FALSE) {
  base <- function(store) file.path(root, store, paste0("sport=", sport), "country=iceland", paste0("sex=", sex))
  w <- function(dir, file, df = data.frame(team = c("A", "B"), value = c(1, 2))) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    arrow::write_parquet(df, file.path(dir, file))
  }
  w(base("latest"), "part-0.parquet", data.frame(team = "A", fit_date = as.Date(date)))
  if (partial) {
    return(invisible(root))
  }
  w(file.path(base("extracts"), paste0("fit_date=", date)), "predicted_matches.parquet")
  w(file.path(base("diagnostics"), paste0("fit_date=", date)), "part-0.parquet")
  w(file.path(base("archive"), paste0("fit_date=", date)), "part-0.parquet")
  invisible(root)
}

test_that("a symlinked .state-cache is refused before any cache read, write or prune", {
  skip_on_os("windows")
  src <- withr::local_tempdir()
  .r4_cell(src)
  server <- withr::local_tempdir()
  idx <- withr::local_tempdir()
  parts <- state_discover_partitions(src)
  rows <- state_build_assets(parts, src, file.path(server, "state-1-1"), "state-1-1", "2026-12-01T10:00:00Z")
  state_write_index(rows[.state_index_cols], file.path(idx, "state-1-1.csv"))
  external <- withr::local_tempdir()
  writeBin(as.raw(1:10), file.path(external, "unrelated.tar.gz"))
  dest <- withr::local_tempdir()
  file.symlink(external, file.path(dest, ".state-cache"))
  expect_error(
    state_restore(.state_stores, beliefs_root = dest, index_dir = idx, base_url = paste0("file://", server)),
    "symlink"
  )
  expect_true(file.exists(file.path(external, "unrelated.tar.gz")))
  expect_identical(list.files(external), "unrelated.tar.gz")
})

test_that("the public health status says FAIL without the error's text", {
  h <- health_snapshot(FALSE, health_fn = function() stop("cannot open /Users/zqxuser/private/thing.parquet"))
  path <- file.path(withr::local_tempdir(), "status.json")
  write_health_status(h, path)
  js <- paste(readLines(path), collapse = "\n")
  expect_match(js, "FAIL")
  expect_false(grepl("zqxuser", js, fixed = TRUE))
  expect_false(grepl("/Users/", js, fixed = TRUE))
})

test_that(".fit-completed.csv grows per target, so a run killed on cell 4 uploads cells 1-3", {
  root <- withr::local_tempdir()
  sports <- c("handball", "basketball", "volleyball", "football")
  targets <- tibble::tibble(key = paste0(sports, "_iceland"), sex = "male")
  leagues <- stats::setNames(lapply(sports, function(s) {
    list(sport = s, country = "iceland", sexes = "male", active = TRUE)
  }), targets$key)
  state_write_fit_completed(
    tibble::tibble(sport = character(), country = character(), sex = character(), fit_date = character()),
    root
  )
  timeout <- structure(class = c("fake_timeout", "condition"), list(message = "timed out", call = NULL))
  res <- tryCatch(
    suppressMessages(run_fit_targets(
      targets, leagues,
      force = FALSE, league_named = FALSE, root = tempdir(),
      fit_date = as.Date("2026-12-01"),
      fit_fn = function(static, sex, fit_date) {
        if (static$sport == "football") {
          .r4_cell(root, "football", "male", "2026-12-01", partial = TRUE)
          stop(timeout)
        }
        .r4_cell(root, static$sport, sex, format(fit_date))
        1L
      },
      skip_fn = function(...) NULL,
      on_complete = function(done) state_write_fit_completed(done, root)
    )),
    fake_timeout = function(e) "killed"
  )
  expect_identical(res, "killed")
  done <- state_read_fit_completed(root)
  expect_setequal(done$sport, c("handball", "basketball", "volleyball"))

  out <- withr::local_tempdir()
  expect_error(suppressWarnings(state_upload(
    beliefs_root = root, index_dir = file.path(out, "i"), tag = "t1",
    dry_run_dir = out, gh = NULL
  )), "not uploaded")
  idx <- state_read_index(file.path(out, "index"))
  expect_setequal(unique(idx$sport), c("handball", "basketball", "volleyball"))

  fit <- readLines(test_path("..", "..", "scripts", "03_fit.R"))
  first_write <- grep("state_write_fit_completed(", fit, fixed = TRUE)[1]
  expect_lt(first_write, grep("run_fit_targets(", fit, fixed = TRUE)[1])
  expect_true(any(grepl("on_complete", fit, fixed = TRUE)))
})

test_that("the state store's directory walk lists what fs::dir_info() lists", {
  skip_on_os("windows")
  root <- withr::local_tempdir()
  .r4_cell(root)
  file.create(file.path(root, "latest", ".hidden"))
  dir.create(file.path(root, ".stage.1", "empty"), recursive = TRUE)
  outside <- withr::local_tempdir()
  file.create(file.path(outside, "unrelated"))
  file.symlink(outside, file.path(root, "link"))
  file.symlink(file.path(root, "missing"), file.path(root, "dangling"))
  key <- function(info) sort(paste(as.character(info$path), as.character(info$type)), method = "radix")
  for (recurse in c(TRUE, FALSE)) {
    expect_identical(
      key(.state_dir_info(root, recurse = recurse)),
      key(fs::dir_info(root, recurse = recurse, all = TRUE))
    )
  }
  expect_identical(nrow(.state_dir_info(file.path(root, ".stage.1", "empty"))), 0L)
})

test_that("the state store does not walk directories with fs (fs 2.1.0 can crash R there)", {
  src <- parse(test_path("..", "..", "R", "state-store.R"))
  expect_false(any(c("dir_info", "dir_ls", "dir_map", "dir_walk") %in% all.names(src)))
})
