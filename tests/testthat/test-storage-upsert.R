make_result_row <- function(...) {
  defaults <- list(
    sport = "handball", country = "iceland", sex = "male",
    season = 2025L,
    match_date = as.Date("2025-01-15"),
    home_team = "Valur", away_team = "FH",
    home_score = 30L, away_score = 28L,
    division = "OD", round = NA_integer_
  )
  tibble::as_tibble(modifyList(defaults, list(...)))
}

test_that("upsert_table writing same frame twice does not duplicate rows", {
  tmp <- withr::local_tempdir()
  df <- dplyr::bind_rows(
    make_result_row(home_team = "Valur", away_team = "FH"),
    make_result_row(
      home_team = "Haukar", away_team = "IR",
      match_date = as.Date("2025-01-16")
    )
  )

  upsert_table(df, "results", root = tmp)
  upsert_table(df, "results", root = tmp)

  back <- read_table("results", root = tmp)
  expect_equal(nrow(back), 2L)
})

test_that("upsert_table preserves rows in partition absent from new frame", {
  tmp <- withr::local_tempdir()

  # First write: OD division + G66 division for same (sex, season) partition
  # (they share partition columns: sport/country/sex/season).
  initial <- dplyr::bind_rows(
    make_result_row(division = "OD", home_team = "Valur", away_team = "FH"),
    make_result_row(
      division = "G66", home_team = "Thor", away_team = "UMFT",
      match_date = as.Date("2025-01-20")
    )
  )
  upsert_table(initial, "results", root = tmp)

  # Second write: only OD rows — G66 row should be preserved.
  od_only <- make_result_row(
    division = "OD", home_team = "Valur", away_team = "FH"
  )
  upsert_table(od_only, "results", root = tmp)

  back <- read_table("results", root = tmp)
  expect_equal(nrow(back), 2L)
  expect_setequal(back$division, c("OD", "G66"))
})

test_that("upsert_table does not touch partitions absent from the new frame", {
  tmp <- withr::local_tempdir()

  season_2024 <- make_result_row(season = 2024L)
  season_2025 <- make_result_row(season = 2025L)

  upsert_table(dplyr::bind_rows(season_2024, season_2025), "results", root = tmp)

  # Re-write only 2025 — 2024 partition must stay intact.
  upsert_table(season_2025, "results", root = tmp)

  back <- read_table("results", root = tmp)
  expect_equal(nrow(back), 2L)
  expect_setequal(back$season, c(2024L, 2025L))
})

test_that("upsert_table dedupes on natural match key within a partition", {
  tmp <- withr::local_tempdir()

  # Initial row with one score.
  upsert_table(
    make_result_row(home_score = 25L, away_score = 22L),
    "results",
    root = tmp
  )

  # Re-upsert same match with corrected score — new row wins.
  upsert_table(
    make_result_row(home_score = 30L, away_score = 28L),
    "results",
    root = tmp
  )

  back <- read_table("results", root = tmp)
  expect_equal(nrow(back), 1L)
  expect_equal(back$home_score, 30L)
  expect_equal(back$away_score, 28L)
})

test_that("upsert_table is a no-op for a zero-row frame", {
  tmp <- withr::local_tempdir()
  upsert_table(make_result_row(), "results", root = tmp)

  empty <- make_result_row()[0, , drop = FALSE]
  expect_no_error(upsert_table(empty, "results", root = tmp))

  back <- read_table("results", root = tmp)
  expect_equal(nrow(back), 1L)
})

test_that("upsert_table round-trips schedules with matching dedup semantics", {
  make_sched <- function(...) {
    defaults <- list(
      sport = "handball", country = "iceland", sex = "male",
      season = 2025L,
      match_date = as.Date("2025-03-01"),
      home_team = "Valur", away_team = "FH",
      division = "OD", round = NA_integer_, kickoff_time = NA_character_
    )
    tibble::as_tibble(modifyList(defaults, list(...)))
  }

  tmp <- withr::local_tempdir()
  upsert_table(make_sched(), "schedules", root = tmp)
  upsert_table(make_sched(), "schedules", root = tmp)

  back <- read_table("schedules", root = tmp)
  expect_equal(nrow(back), 1L)
})

# ---- schedules snapshot retraction (reschedule ghosts) -----------------------
# A fixture's natural key includes match_date, so when the federation moves a
# match to a new date the old-dated row no longer collides on the key and the
# plain upsert keeps both forever (the "ghost fixture" bug: Fylkir-Grótta
# published at both 2026-06-10 and 2026-06-13). `snapshot_future_by` treats
# the incoming frame as the authoritative statement of future fixtures for
# every scope-combo (e.g. division) it covers: existing future rows in those
# scopes that the new frame no longer asserts are retracted.

make_sched_row <- function(...) {
  defaults <- list(
    sport = "football", country = "iceland", sex = "male",
    season = 2026L,
    match_date = as.Date("2026-06-13"),
    home_team = "Fylkir", away_team = "Grotta",
    division = "CUP", round = NA_integer_, kickoff_time = NA_character_
  )
  tibble::as_tibble(modifyList(defaults, list(...)))
}

test_that("upsert_table snapshot_future_by retracts a rescheduled fixture's old row", {
  tmp <- withr::local_tempdir()

  # Day 1 scrape: the tie is scheduled for Jun 10.
  upsert_table(
    make_sched_row(match_date = as.Date("2026-06-10")),
    "schedules",
    root = tmp
  )

  # Day 2 scrape: KSI moved the tie to Jun 13; the scrape no longer
  # asserts the Jun 10 row.
  upsert_table(
    make_sched_row(match_date = as.Date("2026-06-13")),
    "schedules",
    root = tmp,
    snapshot_future_by = "division",
    snapshot_cutoff = as.Date("2026-06-09")
  )

  back <- read_table("schedules", root = tmp)
  expect_equal(nrow(back), 1L)
  expect_equal(back$match_date, as.Date("2026-06-13"))
})

test_that("snapshot retraction keeps past rows and divisions absent from the new frame", {
  tmp <- withr::local_tempdir()

  seed <- dplyr::bind_rows(
    # Played-date CUP row (history; must survive).
    make_sched_row(match_date = as.Date("2026-06-01")),
    # Future CUP ghost (incl. a TBD placeholder fossil; must be swept).
    make_sched_row(
      match_date = as.Date("2026-06-24"),
      home_team = "Undanúrslit", away_team = "."
    ),
    # Future BD row: division not covered by the new frame; must survive.
    make_sched_row(
      match_date = as.Date("2026-06-15"),
      home_team = "KR", away_team = "Valur", division = "BD"
    )
  )
  upsert_table(seed, "schedules", root = tmp)

  upsert_table(
    make_sched_row(match_date = as.Date("2026-06-22")),
    "schedules",
    root = tmp,
    snapshot_future_by = "division",
    snapshot_cutoff = as.Date("2026-06-09")
  )

  back <- read_table("schedules", root = tmp)
  expect_equal(nrow(back), 3L)
  got <- paste(back$division, back$match_date)
  expect_setequal(
    got,
    c("CUP 2026-06-01", "BD 2026-06-15", "CUP 2026-06-22")
  )
})

test_that("snapshot retraction defaults are inert (plain upsert unchanged)", {
  tmp <- withr::local_tempdir()
  upsert_table(
    make_sched_row(match_date = as.Date("2026-06-10")),
    "schedules",
    root = tmp
  )
  upsert_table(
    make_sched_row(match_date = as.Date("2026-06-13")),
    "schedules",
    root = tmp
  )
  back <- read_table("schedules", root = tmp)
  expect_equal(nrow(back), 2L) # legacy union semantics preserved
})

test_that("upsert_table treats an unreadable partition as empty", {
  root <- withr::local_tempdir()
  write_table(make_result_row(home_team = "Valur", away_team = "FH"), "results", root = root)

  local({
    testthat::local_mocked_bindings(
      read_table = function(...) stop("unreadable results fragment")
    )
    expect_no_error(upsert_table(
      make_result_row(home_team = "Haukar", away_team = "IR"),
      "results",
      root = root
    ))
  })

  # The unreadable partition is treated as empty and
  # rewritten with the new rows (results can be re-ingested).
  back <- read_table("results", root = root)
  expect_equal(back$home_team, "Haukar")
})

test_that("a re-ingested result without regulation scores keeps the stored ones", {
  # WHY: the daily ingest re-fetches the season from the export, which has no regulation
  # scores, and the new row wins on the natural key; without this the morning's upsert
  # would blank every regulation score fetched before.
  tmp <- withr::local_tempdir()
  first <- make_result_row(sport = "basketball", division = "BD", home_score = 101L, away_score = 97L)
  first$game_id <- "6040499"
  first$home_score_reg <- 88L
  first$away_score_reg <- 88L
  upsert_table(first, "results", root = tmp)

  again <- make_result_row(sport = "basketball", division = "BD", home_score = 101L, away_score = 97L)
  upsert_table(again, "results", root = tmp)

  back <- read_table("results", root = tmp)
  expect_equal(nrow(back), 1L)
  expect_identical(back$home_score_reg, 88L)
  expect_identical(back$away_score_reg, 88L)
  expect_identical(back$game_id, "6040499")
})

test_that("a corrected final score drops the stored regulation scores", {
  tmp <- withr::local_tempdir()
  first <- make_result_row(sport = "basketball", division = "BD", home_score = 101L, away_score = 97L)
  first$home_score_reg <- 88L
  first$away_score_reg <- 88L
  upsert_table(first, "results", root = tmp)

  corrected <- make_result_row(sport = "basketball", division = "BD", home_score = 99L, away_score = 97L)
  upsert_table(corrected, "results", root = tmp)

  back <- read_table("results", root = tmp)
  expect_identical(back$home_score, 99L)
  expect_identical(back$home_score_reg, NA_integer_)
  expect_identical(back$away_score_reg, NA_integer_)
})

test_that("an empty game id in a re-ingested row does not replace the stored one", {
  tmp <- withr::local_tempdir()
  first <- make_result_row(sport = "basketball", division = "BD")
  first$game_id <- "6040499"
  upsert_table(first, "results", root = tmp)

  again <- make_result_row(sport = "basketball", division = "BD")
  again$game_id <- ""
  upsert_table(again, "results", root = tmp)

  expect_identical(read_table("results", root = tmp)$game_id, "6040499")
})
