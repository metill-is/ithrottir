test_that("pipeline_health returns the canonical health tibble shape", {
  root <- withr::local_tempdir()
  out <- pipeline_health(root = root, now = as.POSIXct("2026-05-30", tz = "UTC"), leagues = list())
  expect_true(all(c("check", "scope", "status", "value", "threshold") %in% names(out)))
  expect_true(all(out$status %in% c("OK", "WARN", "FAIL", "PAUSED")))
})

test_that("fit_freshness is PAUSED when a cell has no upcoming games", {
  root <- withr::local_tempdir()
  leagues <- list(
    football_iceland = list(sport = "football", country = "iceland", sexes = list("male"))
  )
  out <- pipeline_health(root = root, now = as.POSIXct("2026-05-30", tz = "UTC"), leagues = leagues)
  ff <- out[out$check == "fit_freshness", ]
  expect_true(any(ff$status == "PAUSED"))
})

test_that("write_health_status writes a readable status json with overall", {
  path <- withr::local_tempfile(fileext = ".json")
  h <- tibble::tibble(
    check = c("a", "b"), scope = c("x", "y"), status = c("OK", "FAIL"),
    value = c("1", "2"), threshold = c("t", "t")
  )
  write_health_status(h, path, now = as.POSIXct("2026-05-30 12:00", tz = "UTC"))
  p <- jsonlite::read_json(path)
  expect_equal(p$overall, "FAIL")
  expect_equal(p$n_fail, 1L)
  expect_equal(length(p$checks), 2L)
  expect_equal(p$checks[[2]]$status, "FAIL")
})

test_that("overall_health_status escalates to the worst row", {
  expect_equal(overall_health_status(tibble::tibble(status = c("OK", "WARN", "OK"))), "WARN")
  expect_equal(overall_health_status(tibble::tibble(status = c("OK", "WARN", "FAIL"))), "FAIL")
  expect_equal(overall_health_status(tibble::tibble(status = c("OK", "PAUSED"))), "OK")
})

.mini_sched <- function(match_date, sex = "male", home = "A", away = "B") {
  tibble::tibble(
    sport = "football", country = "iceland", sex = sex, season = 2026L,
    match_date = as.Date(match_date), home_team = home, away_team = away,
    division = "besta", round = 1L, kickoff_time = NA_character_
  )
}

.fb_league <- list(
  football_iceland = list(sport = "football", country = "iceland", sexes = list("male"))
)

# Seed the on-disk state check_fit_freshness reads: a completed result, a
# beliefs/latest partition carrying fit_date (latest_fit_date + needs_refit's
# wiped-latest guard), and an archive fit_date= partition (needs_refit's
# last_fit source). result_date <= fit_date => fit current; result_date >
# fit_date => fit behind the data.
.seed_fit <- function(root, fit_date, result_date, sex = "male",
                      division = NA_character_) {
  rd <- fs::path(
    root, "facts", "results",
    "sport=football", "country=iceland", paste0("sex=", sex), "season=2026"
  )
  fs::dir_create(rd)
  arrow::write_parquet(
    tibble::tibble(
      home_team = "A", away_team = "B",
      match_date = as.Date(result_date), home_score = 1L, away_score = 0L,
      division = division, round = NA_integer_
    ),
    fs::path(rd, "part-0.parquet")
  )
  write_table(
    tibble::tibble(
      sport = "football", country = "iceland", sex = sex,
      fit_date = as.Date(fit_date), match_date = as.Date(fit_date),
      home_team = "A", away_team = "B", draw_id = 1L,
      home_goals = 1, away_goals = 0
    ),
    "beliefs_latest",
    root = root
  )
  arch <- fs::path(
    root, "beliefs", "archive",
    "sport=football", "country=iceland", paste0("sex=", sex),
    paste0("fit_date=", fit_date)
  )
  fs::dir_create(arch)
  fs::file_create(fs::path(arch, "beliefs.parquet"))
}

test_that("fit_freshness is OK during an inter-match lull (fit current with results)", {
  root <- withr::local_tempdir()
  now <- as.POSIXct("2026-06-04 12:00", tz = "UTC")
  # Upcoming fixture five days out (has_upcoming_games uses the real clock, so
  # this must be relative, not a fixed near date).
  write_table(.mini_sched(Sys.Date() + 5L), "schedules", root = root)
  # Fit is five days old, but no result postdates it: nothing to refit.
  .seed_fit(root, fit_date = "2026-05-30", result_date = "2026-05-30")
  res <- check_fit_freshness(.fb_league, root, now, health_thresholds())
  expect_equal(res$status, "OK")
})

test_that("fit_freshness FAILs when results have moved past an old fit", {
  root <- withr::local_tempdir()
  now <- as.POSIXct("2026-06-04 12:00", tz = "UTC")
  write_table(.mini_sched(Sys.Date() + 5L), "schedules", root = root)
  # A completed result on 06-02 postdates the 05-30 fit: genuinely behind, and
  # the fit is 5 days old (> fail threshold).
  .seed_fit(root, fit_date = "2026-05-30", result_date = "2026-06-02")
  res <- check_fit_freshness(.fb_league, root, now, health_thresholds())
  expect_equal(res$status, "FAIL")
})

test_that("fit_freshness WARNs when behind but only mildly stale", {
  root <- withr::local_tempdir()
  now <- as.POSIXct("2026-06-04 12:00", tz = "UTC")
  write_table(.mini_sched(Sys.Date() + 5L), "schedules", root = root)
  # Behind (result 06-02 > fit 06-01) but the fit is only 3 days old (warn band).
  .seed_fit(root, fit_date = "2026-06-01", result_date = "2026-06-02")
  res <- check_fit_freshness(.fb_league, root, now, health_thresholds())
  expect_equal(res$status, "WARN")
})

test_that("fit_freshness applies the league's training_filter, as the fit does", {
  # The daily football fit drops results outside its training_filter, so a new
  # result it drops leaves the fit current and 03_fit.R does not refit. Health
  # built its slice without the filter, counted that result, and FAILed.
  # Dates follow the real clock: needs_refit()'s lookback window does.
  root <- withr::local_tempdir()
  today <- Sys.Date()
  now <- as.POSIXct(paste(format(today), "12:00"), tz = "UTC")
  write_table(.mini_sched(today + 5L), "schedules", root = root)
  .seed_fit(root, fit_date = today - 6L, result_date = today - 6L, division = "BD")
  arrow::write_parquet(
    tibble::tibble(
      home_team = "C", away_team = "D",
      match_date = today - 2L, home_score = 2L, away_score = 1L,
      division = "LD4", round = NA_integer_
    ),
    fs::path(
      root, "facts", "results",
      "sport=football", "country=iceland", "sex=male", "season=2026",
      "part-1.parquet"
    )
  )
  # Without a filter the LD4 result is one the fit has not seen.
  unfiltered <- check_fit_freshness(.fb_league, root, now, health_thresholds())
  expect_equal(unfiltered$status, "FAIL")

  filtered <- .fb_league
  filtered$football_iceland$training_filter <- list(
    divisions = list("BD", "LD1"), lookback_days = 365L
  )
  res <- check_fit_freshness(filtered, root, now, health_thresholds())
  expect_equal(res$status, "OK")
  expect_match(res$value, "current with results")
})

test_that("fit_freshness reports results pending fit for an unseen game dated on the fit date", {
  # The daily fit for day D runs before D's evening games; the next day's
  # scrape stores them dated D, so no result postdates the fit. Only the fit's
  # n_obs (1, the afternoon game) shows it never saw the evening one.
  root <- withr::local_tempdir()
  now <- as.POSIXct("2026-06-04 12:00", tz = "UTC")
  write_table(.mini_sched(Sys.Date() + 5L), "schedules", root = root)
  .seed_fit(root, fit_date = "2026-05-30", result_date = "2026-05-30")
  arrow::write_parquet(
    tibble::tibble(
      home_team = "C", away_team = "D",
      match_date = as.Date("2026-05-30"), home_score = 2L, away_score = 2L,
      division = NA_character_, round = NA_integer_
    ),
    fs::path(
      root, "facts", "results",
      "sport=football", "country=iceland", "sex=male", "season=2026",
      "part-1.parquet"
    )
  )
  write_table(
    tibble::tibble(
      sport = "football", country = "iceland", sex = "male",
      fit_date = as.Date("2026-05-30"), n_obs = 1L,
      n_divergent = 0L, total_iter = 4000L, div_frac = 0,
      n_max_treedepth = 0L, treedepth_frac = 0, min_ebfmi = 0.9,
      max_rhat = 1.001, min_ess_bulk = 800, min_ess_tail = 700,
      adapt_delta = 0.95, iter_sampling = 1000L, chains = 4L, passed = TRUE
    ),
    "fit_diagnostics",
    root = root
  )
  res <- check_fit_freshness(.fb_league, root, now, health_thresholds())
  expect_equal(res$value, "5d old, results pending fit")
  expect_equal(res$status, "FAIL")
})

# ---- WS12 T5: the publish and season checks are composed in ----------------
#
# Nine checks were composed before this and NOT ONE read data/publish/, which
# is how basketball and handball stayed dark for months behind a green
# pipeline.
#
# The plan claimed the proof was an overall OK -> FAIL delta on this fixture.
# MEASURED, and it is not: pre-composition this tempdir already returns FAIL,
# because fit_freshness fires on a root with no fit at all. The load-bearing
# assertion is therefore the publish_freshness row EXISTING and reporting FAIL
# with a per-cell scope -- overall is asserted only as a shape check.

.bb_health_league <- function() {
  list(basketball_iceland = list(
    sport = "basketball", country = "iceland", sexes = list("male"),
    active = TRUE,
    data_source = list(results = "kki_basketball"),
    publish_divisions = list(male = list(
      list(code = "BD", slug = "bd", label_is = "Bonusdeild", is_cup = FALSE)
    ))
  ))
}

test_that("pipeline_health composes the publish and season checks", {
  root <- withr::local_tempdir()
  # In-season: has_upcoming_games() reads Sys.Date() internally and ignores the
  # injected clock, so the fixture must use a real future date.
  write_table(
    tibble::tibble(
      sport = "basketball", country = "iceland", sex = "male", season = 2027L,
      match_date = Sys.Date() + 3L, home_team = "A", away_team = "B",
      division = "BD", round = 1L, kickoff_time = NA_character_
    ),
    "schedules",
    root = root
  )

  out <- suppressWarnings(pipeline_health(
    root = root, now = Sys.time(), leagues = .bb_health_league()
  ))

  expect_true(any(out$check == "publish_freshness"))
  expect_true(any(out$check == "season_resolution"))
  # publish_format emits no row here (nothing published to compare), which is
  # correct -- the composition is proved by the check running without erroring
  # into a check_error row rather than by it manufacturing one.
  expect_false(any(out$check == "check_error"))
  expect_equal(overall_health_status(out), "FAIL")
  expect_equal(
    out$status[out$check == "publish_freshness"], "FAIL"
  )
  # The existing shape invariant still holds.
  expect_true(all(out$status %in% c("OK", "WARN", "FAIL", "PAUSED")))
})

test_that("pipeline_health emits a publish_format row when there is one to emit", {
  root <- withr::local_tempdir()
  write_table(
    tibble::tibble(
      sport = "basketball", country = "iceland", sex = "male", season = 2027L,
      match_date = Sys.Date() + 3L, home_team = "A", away_team = "B",
      division = "BD", round = 1L, kickoff_time = NA_character_
    ),
    "schedules",
    root = root
  )
  cell <- .publish_cell_dir(root, "basketball", "male", "bd")
  dir.create(cell, recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(
    list(
      sport = "basketball", sex = "male", division = "BD", is_cup = FALSE,
      generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
      n_rounds = 6L, n_rounds_source = "schedule"
    ),
    file.path(cell, "meta.json"),
    auto_unbox = TRUE
  )
  jsonlite::write_json(
    list(season = 2027L, rows = list(
      list(team = "A"), list(team = "B"), list(team = "C"), list(team = "D")
    )),
    file.path(cell, "standings.json"),
    auto_unbox = TRUE
  )
  leagues <- .bb_health_league()
  leagues$basketball_iceland$publish_divisions$male[[1]]$expected_meetings <- 2L

  out <- suppressWarnings(pipeline_health(
    root = root, now = Sys.time(), leagues = leagues
  ))
  expect_true(any(out$check == "publish_format"))
  expect_false(any(out$check == "check_error"))
})

# ---- Rollup noise (2026-09-25 review) ----------------------------------------

.mini_diag <- function(max_rhat = 1.022, div_frac = 0.0075, sex = "male") {
  tibble::tibble(
    sport = "football", country = "iceland", sex = sex,
    fit_date = as.Date("2026-05-28"), n_obs = 100L,
    n_divergent = as.integer(round(div_frac * 4000)), total_iter = 4000L,
    div_frac = div_frac, n_max_treedepth = 0L, treedepth_frac = 0,
    min_ebfmi = 0.9, max_rhat = max_rhat, min_ess_bulk = 800,
    min_ess_tail = 700, adapt_delta = 0.95, iter_sampling = 1000L,
    chains = 4L, passed = TRUE
  )
}

test_that("check_diagnostics_drift WARNs on drift in an active cell", {
  root <- withr::local_tempdir()
  write_table(.mini_diag(), "fit_diagnostics", root = root)
  res <- check_diagnostics_drift(root, health_thresholds())
  expect_setequal(res$check, c("divergence_drift", "rhat_drift"))
  expect_true(all(res$status == "WARN"))
  expect_equal(res$value[res$check == "rhat_drift"], "1.022")
})

test_that("check_diagnostics_drift PAUSEs a cell whose fit is paused, keeping the value", {
  root <- withr::local_tempdir()
  write_table(.mini_diag(), "fit_diagnostics", root = root)
  res <- check_diagnostics_drift(
    root, health_thresholds(),
    paused_cells = "football/iceland/male"
  )
  expect_true(all(res$status == "PAUSED"))
  expect_match(res$value[res$check == "rhat_drift"], "^1\\.022; fit paused")
  expect_match(res$value[res$check == "divergence_drift"], "^0\\.750%; fit paused")
  expect_equal(overall_health_status(res), "OK")
})

test_that("check_diagnostics_drift WARNs when the fit_diagnostics store cannot be read", {
  # One corrupt shard makes the whole store unreadable. The read used to fall
  # back to an empty table: no drift rows, no signal, while needs_refit() lost
  # its row-count rule on the same read and fit_freshness with it.
  root <- withr::local_tempdir()
  write_table(.mini_diag(), "fit_diagnostics", root = root)
  bad <- fs::path(
    root, "beliefs", "diagnostics",
    "sport=football", "country=iceland", "sex=female", "fit_date=2026-05-28"
  )
  fs::dir_create(bad)
  fs::file_create(fs::path(bad, "part-0.parquet"))
  res <- check_diagnostics_drift(root, health_thresholds())
  expect_equal(nrow(res), 1L)
  expect_equal(res$check, "diagnostics_store")
  expect_equal(res$status, "WARN")
  expect_match(res$value, "^unreadable")
})

test_that(".paused_fit_cells maps fit_freshness scopes to sport/country/sex cells", {
  leagues <- list(
    football_iceland = list(sport = "football", country = "iceland"),
    handball_iceland = list(sport = "handball", country = "iceland")
  )
  fit_rows <- dplyr::bind_rows(
    health_row("fit_freshness", "football_iceland male", "PAUSED", "no upcoming games", "n/a"),
    health_row("fit_freshness", "football_iceland female", "OK", "1d old", "<= 2d"),
    health_row("fit_freshness", "handball_iceland female", "PAUSED", "no upcoming games", "n/a"),
    health_row("check_error", "handball_iceland male", "FAIL", "boom", "n/a")
  )
  expect_setequal(
    .paused_fit_cells(fit_rows, leagues),
    c("football/iceland/male", "handball/iceland/female")
  )
})

test_that("pipeline_health PAUSEs drift rows of a cell with no upcoming games", {
  root <- withr::local_tempdir()
  write_table(.mini_diag(), "fit_diagnostics", root = root)
  leagues <- list(
    football_iceland = list(sport = "football", country = "iceland", sexes = list("male"))
  )
  out <- pipeline_health(
    root = root, now = as.POSIXct("2026-05-30", tz = "UTC"), leagues = leagues
  )
  expect_equal(out$status[out$check == "fit_freshness"], "PAUSED")
  drift <- out[out$check %in% c("divergence_drift", "rhat_drift"), ]
  expect_equal(nrow(drift), 2L)
  expect_true(all(drift$status == "PAUSED"))
})
