make_result_row <- function(...) {
  defaults <- list(
    sport = "basketball", country = "iceland", sex = "male",
    season = 2026L, match_date = as.Date("2026-04-24"),
    home_team = "KR", away_team = "Stjarnan",
    home_score = 88L, away_score = 80L,
    division = "UD", round = 1L
  )
  tibble::as_tibble(modifyList(defaults, list(...)))
}

test_that("write_table writes Parquet and round-trips via read_table", {
  tmp <- withr::local_tempdir()
  row <- make_result_row()

  write_table(row, table = "results", root = tmp)

  back <- read_table(table = "results", root = tmp)
  expect_equal(nrow(back), 1L)
  expect_equal(back$home_team, "KR")
  expect_equal(back$home_score, 88L)
})

test_that("write_table rejects rows missing a required column", {
  tmp <- withr::local_tempdir()
  row <- make_result_row()
  row$home_score <- NULL

  expect_error(write_table(row, table = "results", root = tmp),
    regexp = "home_score"
  )
})

test_that("write_table rejects wrong type for a column", {
  tmp <- withr::local_tempdir()
  row <- make_result_row(home_score = "88") # string not integer

  expect_error(write_table(row, table = "results", root = tmp),
    regexp = "home_score"
  )
})

test_that("write_table partitions by the table's partition columns", {
  tmp <- withr::local_tempdir()
  rows <- dplyr::bind_rows(
    make_result_row(sport = "basketball"),
    make_result_row(sport = "handball", home_score = 30L, away_score = 28L)
  )

  write_table(rows, table = "results", root = tmp)

  dirs <- fs::dir_ls(fs::path(tmp, "facts", "results"), type = "directory")
  expect_true(any(grepl("sport=basketball", dirs)))
  expect_true(any(grepl("sport=handball", dirs)))
})

test_that("read_table with predicate filters before materialising", {
  tmp <- withr::local_tempdir()
  rows <- dplyr::bind_rows(
    make_result_row(sport = "basketball"),
    make_result_row(sport = "handball", home_score = 30L, away_score = 28L)
  )
  write_table(rows, table = "results", root = tmp)

  b <- read_table(table = "results", root = tmp, filter = list(sport = "basketball"))
  expect_equal(nrow(b), 1L)
  expect_equal(b$sport, "basketball")
})

test_that("write_table errors clearly on unknown table", {
  expect_error(
    write_table(tibble::tibble(x = 1), "unknown"),
    regexp = "Unknown table"
  )
})

test_that("write_table preserves old partition data when arrow write fails", {
  # Atomicity: pre-2026-05-15 the bare write_table called write_dataset with
  # existing_data_behavior='overwrite', which deletes the partition's old
  # files BEFORE writing new ones. A process kill in that window would leave
  # the partition empty -- bitten by beliefs/latest/ after a SIGKILL'd Stan
  # fit. The staged-rename fix should leave existing data intact when the
  # new write fails.
  tmp <- withr::local_tempdir()
  good <- make_result_row(sport = "football", home_team = "KR", away_team = "Vikingur",
                          home_score = 2L, away_score = 1L, division = "BD")
  write_table(good, "results", root = tmp)
  expect_equal(nrow(read_table("results", root = tmp)), 1L)

  testthat::local_mocked_bindings(
    write_dataset = function(...) stop("simulated mid-write crash"),
    .package = "arrow"
  )
  bad <- make_result_row(sport = "football", home_team = "KR", away_team = "Vikingur",
                         home_score = 3L, away_score = 1L, division = "BD")
  expect_error(write_table(bad, "results", root = tmp), "simulated mid-write crash")

  back <- read_table("results", root = tmp)
  expect_equal(nrow(back), 1L)
  expect_equal(back$home_score, 2L)
})

test_that("write_table cleans up staging directory on success", {
  tmp <- withr::local_tempdir()
  df <- tibble::tibble(
    sport = "football", country = "iceland", sex = "male", season = 2026L,
    match_date = as.Date("2026-05-20"),
    home_team = "KR", away_team = "Vikingur",
    division = "BD", round = 1L, kickoff_time = "19:15"
  )
  write_table(df, "schedules", root = tmp)
  stage_siblings <- list.files(
    fs::path(tmp, "facts"),
    pattern = "\\.stage\\."
  )
  expect_length(stage_siblings, 0L)
})

test_that("beliefs_archive without fit_date errors", {
  tmp <- withr::local_tempdir()
  row <- tibble::tibble(
    sport = "basketball", country = "iceland", sex = "male",
    match_date = as.Date("2026-04-24"),
    home_team = "KR", away_team = "Stjarnan",
    draw_id = 1L, home_goals = 2.1, away_goals = 1.5
  )
  expect_error(
    write_table(row, "beliefs_archive", root = tmp),
    regexp = "fit_date"
  )
})

test_that("read_table null-fills a schema-evolved column absent from old partitions", {
  # Schema evolution: a nullable column (kickoff_time) added to the schedules
  # schema is absent from partitions written before the migration. read_table
  # must surface the column -- null-filling the old partition and preserving
  # the value in the new one -- rather than silently dropping it (arrow's
  # default first-fragment-wins inference does) or erroring.
  tmp <- withr::local_tempdir()
  parts <- table_partitions()[["schedules"]]
  dest <- fs::path(tmp, "facts", "schedules")

  # Old-style partition WITHOUT kickoff_time, written via raw arrow so it
  # bypasses write_table's now-mandatory column. basketball sorts before
  # football, so arrow's default inference reads this (column-less) fragment
  # first -- the exact case that drops the new column.
  old <- tibble::tibble(
    sport = "basketball", country = "iceland", sex = "male", season = 2024L,
    match_date = as.Date("2024-05-01"), home_team = "A", away_team = "B",
    division = "BD", round = 1L
  )
  arrow::write_dataset(old, dest, partitioning = parts)

  # New-style partition WITH kickoff_time, via the normal write path.
  new <- tibble::tibble(
    sport = "football", country = "iceland", sex = "male", season = 2026L,
    match_date = as.Date("2026-05-01"), home_team = "C", away_team = "D",
    division = "BD", round = 1L, kickoff_time = "18:00"
  )
  write_table(new, "schedules", root = tmp)

  back <- read_table("schedules", root = tmp)
  expect_true("kickoff_time" %in% names(back))
  expect_equal(nrow(back), 2L)
  expect_equal(back$kickoff_time[back$sport == "basketball"], NA_character_)
  expect_equal(back$kickoff_time[back$sport == "football"], "18:00")
})
