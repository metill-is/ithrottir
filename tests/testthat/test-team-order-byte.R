# Team order must not follow the session's collation. The team index sets the
# order of Stan parameters and R-INLA nodes, so a collation-dependent order
# makes tests (C), the Mac (en_US) and CI runners (glibc en_US) fit
# differently numbered models: byte order (`sort(method = "radix")`) is the
# same everywhere. sports#137 did this for fv2_build(); these are the rest.

expect_byte_order_under_both <- function(f, byte) {
  expect_identical(withr::with_collate("C", f()), byte)
  en <- suppressWarnings(withr::with_collate("en_US.UTF-8", sort(byte)))
  skip_if(identical(en, byte), "no en_US.UTF-8 collation on this machine")
  expect_identical(withr::with_collate("en_US.UTF-8", f()), byte)
}

test_that("prepare_data() numbers teams in byte order, whatever the collation", {
  rename <- c(Alpha = "KR", Bravo = "Keflav\u00edk", Charlie = "\u00de\u00f3r Ak.", Delta = "\u00cdR")
  ren <- function(x) unname(rename[x])
  results <- arrow::read_parquet(testthat::test_path("fixtures", "model", "mini_results.parquet"))
  schedules <- arrow::read_parquet(testthat::test_path("fixtures", "model", "mini_schedules.parquet"))
  for (col in c("home_team", "away_team")) {
    results[[col]] <- ren(results[[col]])
    schedules[[col]] <- ren(schedules[[col]])
  }
  root <- withr::local_tempdir()
  write_table(results, "results", root = root)
  write_table(schedules, "schedules", root = root)
  league <- list(
    sport = "basketball", country = "iceland", sexes = "male",
    stan_model = "basketball_iceland/2d_student_t_scalarsigma.stan"
  )
  byte <- sort(unname(rename), method = "radix")
  expect_byte_order_under_both(function() {
    prepare_data(league,
      sex = "male", end_date = as.Date("2026-04-24"),
      schedule_horizon_days = 60L, root = root
    )$teams$team
  }, byte)
})

nt_order_results <- function() {
  teams <- c("Czech Republic", "Czechia", "DR Congo", "Denmark", "North Macedonia", "Northern Ireland")
  pairs <- utils::combn(teams, 2)
  n <- ncol(pairs)
  data.frame(
    match_date = as.Date("2023-01-01") + seq_len(n),
    home_team = pairs[1, ], away_team = pairs[2, ],
    home_score = rep(c(1L, 0L, 2L), length.out = n), away_score = rep(c(0L, 0L, 1L), length.out = n),
    tournament = "UEFA Euro qualification", city = "X", country = "X", neutral = FALSE,
    stringsAsFactors = FALSE
  )
}

# WHY one test each: the helper skips the en_US half where that collation is
# missing, and a skip ends the whole test_that block.
nt_byte <- function(r) sort(unique(c(r$home_team, r$away_team)), method = "radix")

test_that("nt_core_teams() orders teams by byte", {
  r <- nt_order_results()
  expect_byte_order_under_both(function() nt_core_teams(r), nt_byte(r))
})

test_that("nt_prepare() numbers teams in byte order", {
  r <- nt_order_results()
  expect_byte_order_under_both(function() {
    nt_prepare(r, as.Date("2024-06-01"), window_years = 12, min_matches = 1L)$teams
  }, nt_byte(r))
})

test_that("the UEFA group table's default team order is byte order", {
  r <- nt_order_results()
  expect_byte_order_under_both(function() nt_uefa_group_stats(r)$team, nt_byte(r))
})

test_that("ih_fit() numbers nations in byte order, whatever the collation", {
  skip_if_no_inla()
  sim <- simulate_nations(n_teams = 6)
  rename <- c(N01 = "D.R. Congo", N02 = "Denmark", N03 = "Czech Republic", N04 = "Czechia",
              N05 = "T\u00fcrkiye", N06 = "Turkmenistan")
  m <- sim$matches
  m$home_team <- unname(rename[m$home_team])
  m$away_team <- unname(rename[m$away_team])
  as_of <- as.Date("2025-03-01")
  fx <- m[m$match_date >= as_of, c("match_date", "home_team", "away_team", "venue")]
  byte <- sort(unname(rename), method = "radix")
  expect_byte_order_under_both(function() {
    ih_fit(m, fx, as_of, n_draws = 20L, int_strategy = "eb")$teams
  }, byte)
})

test_that("no team-name sort in R/ follows the collation", {
  # WHY a source guard: the behavioural tests above cover today's call sites;
  # this catches a new `sort(unique(...team...))` that forgets the method.
  files <- list.files(testthat::test_path("..", "..", "R"), pattern = "[.]R$", full.names = TRUE)
  skip_if(length(files) == 0L, "package sources not available")
  hits <- unlist(lapply(files, function(f) {
    lines <- readLines(f, warn = FALSE)
    i <- grep("sort\\(unique\\(.*(home_team|away_team|\\$team[^_[:alnum:]])", lines)
    i <- i[!grepl("method = \"radix\"", lines[i], fixed = TRUE)]
    if (length(i)) paste0(basename(f), ":", i) else character()
  }))
  expect_identical(hits, character())
})
