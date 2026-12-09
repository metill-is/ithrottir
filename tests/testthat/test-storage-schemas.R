test_that("all 8 schemas are defined by name", {
  s <- schemas()
  expect_setequal(
    names(s),
    c(
      "results", "schedules",
      "beliefs_latest", "beliefs_archive", "beliefs_by_round",
      "fit_diagnostics", "forecast_archive", "engine_reference"
    )
  )
})

test_that("facts/results schema has the spec columns", {
  f <- schemas()$results$names
  expect_true(all(c(
    "sport", "country", "sex", "season", "match_date",
    "home_team", "away_team", "home_score", "away_score"
  )
  %in% f))
})

test_that("results carries the game id and the regulation-time scores as nullable columns", {
  s <- schemas()$results
  expect_true(all(c("game_id", "home_score_reg", "away_score_reg") %in% s$names))
  expect_equal(s$GetFieldByName("game_id")$type$ToString(), "string")
  expect_equal(s$GetFieldByName("home_score_reg")$type$ToString(), "int32")
  expect_equal(s$GetFieldByName("away_score_reg")$type$ToString(), "int32")
  # Writers that know nothing of them (KSI, HSI, the ETL, older fixtures) still write:
  # write_table() fills them with typed NA.
  opt <- optional_columns("results")
  expect_identical(opt$game_id, NA_character_)
  expect_identical(opt$home_score_reg, NA_integer_)
  expect_identical(opt$away_score_reg, NA_integer_)
})
