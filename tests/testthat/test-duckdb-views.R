results_row <- function() {
  tibble::tibble(
    sport = "basketball", country = "iceland", sex = "male",
    season = 2026L, match_date = as.Date("2026-04-24"),
    home_team = "KR", away_team = "Stjarnan",
    home_score = 88L, away_score = 80L,
    division = "UD", round = 1L
  )
}

test_that("rebuild_duckdb creates a file with views over Parquet", {
  tmp <- withr::local_tempdir()
  db_path <- fs::path(tmp, "sports.duckdb")

  # Seed a small results Parquet
  write_table(results_row(), "results", root = tmp)

  rebuild_duckdb(root = tmp, db_path = db_path)

  expect_true(file.exists(db_path))

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  views <- DBI::dbGetQuery(con, "SELECT view_name FROM duckdb_views() WHERE schema_name = 'main'")$view_name
  expect_true("results" %in% views)

  n <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM results WHERE home_score > away_score")$n
  expect_equal(as.numeric(n), 1)
})

test_that("rebuild_duckdb makes no view for a store whose folder is absent", {
  tmp <- withr::local_tempdir()
  db_path <- fs::path(tmp, "sports.duckdb")
  write_table(results_row(), "results", root = tmp)

  expect_no_error(rebuild_duckdb(root = tmp, db_path = db_path))

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  views <- DBI::dbGetQuery(con, "SELECT view_name FROM duckdb_views() WHERE schema_name = 'main'")$view_name
  expect_true("results" %in% views)
  expect_false(any(c("schedules", "beliefs_latest", "beliefs_archive", "fit_diagnostics") %in% views))
})
