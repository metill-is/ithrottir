# Per-target failure isolation for the fit and publish loops.
#
# The policy lives in R/ precisely so it is testable without spawning Rscript.
# The scripts keep a static guard each, because a
# thin caller that stops calling the isolating function is exactly how the
# guard would be lost.
#
# WHY IT MATTERS, in config order: basketball (config/leagues.yml) precedes
# handball, which precedes football. A bare loop means one marginal 2DT
# abort -- a diagnostics-gate breach on the first live 2DT fits in five
# months, or a single bb/hb schema breach once WS11 inverts the validation
# default to fail-closed -- takes FOOTBALL down in the same run, and football
# is live and mid-season with nine publishing cells.
#
# Both loops walk config order. Isolation is what protects the targets after
# a failure in either loop.

.iso_targets <- function() {
  tibble::tibble(
    key = c("basketball_iceland", "football_iceland"),
    sex = c("male", "male")
  )
}

.iso_leagues <- function() {
  one <- function(sport) list(
    sport = sport, country = "iceland", sexes = list("male"), active = TRUE,
    stan_model = paste0(sport, "_model"),
    data_source = list(results = "x", schedule = "x"),
    scoring = list(has_ties = FALSE)
  )
  list(
    basketball_iceland = one("basketball"),
    football_iceland = one("football")
  )
}

# ---- Task 7: publish-loop isolation ----------------------------------------

test_that("a failing publish target does not stop the next one", {
  res <- suppressMessages(run_publish_targets(
    .iso_targets(), .iso_leagues(),
    root = tempdir(),
    publish_fn = function(static, scoring, key, sex, ...) {
      if (identical(key, "basketball_iceland")) {
        stop("schema validation failed: standings.json missing required key")
      }
      invisible(NULL)
    }
  ))
  expect_equal(res$published, 1L)
  expect_equal(nrow(res$failed), 1L)
  expect_equal(res$failed$key, "basketball_iceland")
  expect_equal(res$failed$sex, "male")
  expect_match(res$failed$message, "schema validation failed")
})

test_that("an all-green publish run reports every target and no failures", {
  res <- suppressMessages(run_publish_targets(
    .iso_targets(), .iso_leagues(),
    root = tempdir(),
    publish_fn = function(...) invisible(NULL)
  ))
  expect_equal(res$published, 2L)
  expect_equal(nrow(res$failed), 0L)
  expect_named(res$failed, c("key", "sex", "message"))
})

test_that("run_publish_targets forwards end_date, validate, schema_dir and archive_forecasts by name", {
  # The plan's own gap list: nothing threads end_date into publish_one, and it
  # is correct only by accident today because production wants the Sys.Date()
  # default. Named here so a future replay caller cannot silently lose it.
  # archive_forecasts joins them for the same reason: a caller that dropped it
  # would publish without archiving and nothing would say so.
  fmls <- names(formals(run_publish_targets))
  expect_true(all(c("root", "validate", "end_date", "schema_dir", "archive_forecasts", "publish_fn") %in% fmls))
  expect_false(formals(run_publish_targets)$archive_forecasts)

  seen <- list()
  suppressMessages(run_publish_targets(
    .iso_targets()[1, ], .iso_leagues(),
    root = "/r", validate = FALSE, end_date = as.Date("2100-01-01"),
    schema_dir = "/s", archive_forecasts = TRUE,
    publish_fn = function(static, scoring, key, sex, root, validate, end_date, schema_dir, archive_forecasts) {
      seen <<- list(
        root = root, validate = validate,
        end_date = end_date, schema_dir = schema_dir,
        archive_forecasts = archive_forecasts
      )
      invisible(NULL)
    }
  ))
  expect_equal(seen$root, "/r")
  expect_false(seen$validate)
  expect_equal(seen$end_date, as.Date("2100-01-01"))
  expect_equal(seen$schema_dir, "/s")
  expect_true(seen$archive_forecasts)
})

test_that("scripts/05_publish.R delegates and exits non-zero on ANY failure", {
  # INT-2: ANY-failed, not ALL-failed. An all-failed rule makes this
  # workstream's own verification unsatisfiable (football succeeds, basketball
  # fails, exit must be non-zero) and recreates precisely the warn-and-exit-0
  # shape B4 lived in for months.
  src <- readLines(testthat::test_path("..", "..", "scripts", "05_publish.R"), warn = FALSE)
  body <- src[!grepl("^\\s*#", src)]
  expect_true(any(grepl("run_publish_targets", body, fixed = TRUE)))
  expect_true(any(grepl('quit(save = "no", status = 1L)', body, fixed = TRUE)))
  expect_false(any(grepl("publish_one(static, scoring, row$key, row$sex)", body, fixed = TRUE)))
})

# ---- Task 6: fit-loop isolation --------------------------------------------

test_that("a failing fit target does not stop the next one", {
  # THE CORE CASE. fit_model() aborts on a diagnostics-gate breach, and
  # fit_skip_reason()'s own docstring records real off-season basketball
  # R-hat/ESS breaches. The first live 2DT fits in five months are the
  # highest abort-risk event of the season. Config order puts basketball
  # first, so the abort really does precede the surviving target, and
  # isolation is what keeps a basketball abort from taking the leagues after
  # it down or hiding behind exit 0.
  res <- suppressMessages(run_fit_targets(
    .iso_targets(), .iso_leagues(),
    force = FALSE, league_named = FALSE, root = tempdir(),
    fit_fn = function(static, sex, ...) {
      if (identical(static$sport, "basketball")) {
        stop("divergent transitions after warmup")
      }
      1L
    },
    skip_fn = function(...) NULL
  ))
  expect_equal(res$fitted, 1L)
  expect_equal(res$skipped, 0L)
  expect_equal(nrow(res$failed), 1L)
  expect_equal(res$failed$key, "basketball_iceland")
  expect_match(res$failed$message, "divergent")
})

test_that("an all-green fit run counts every target", {
  res <- suppressMessages(run_fit_targets(
    .iso_targets(), .iso_leagues(),
    force = FALSE, league_named = FALSE, root = tempdir(),
    fit_fn = function(static, sex, ...) 1L,
    skip_fn = function(...) NULL
  ))
  expect_equal(res$fitted, 2L)
  expect_equal(nrow(res$failed), 0L)
})

test_that("a skip reason increments skipped and never calls fit_fn", {
  calls <- 0L
  res <- suppressMessages(run_fit_targets(
    .iso_targets(), .iso_leagues(),
    force = FALSE, league_named = FALSE, root = tempdir(),
    fit_fn = function(static, sex, ...) {
      calls <<- calls + 1L
      1L
    },
    skip_fn = function(static, sex, force, league_named, ...) {
      if (identical(static$sport, "basketball")) "no new games" else NULL
    }
  ))
  expect_equal(calls, 1L)
  expect_equal(res$skipped, 1L)
  expect_equal(res$fitted, 1L)
  expect_equal(nrow(res$failed), 0L)
})

test_that("a partial failure leaves a non-empty failed frame (INT-2)", {
  res <- suppressMessages(run_fit_targets(
    .iso_targets(), .iso_leagues(),
    force = FALSE, league_named = FALSE, root = tempdir(),
    fit_fn = function(static, sex, ...) {
      if (identical(static$sport, "basketball")) stop("boom") else 1L
    },
    skip_fn = function(...) NULL
  ))
  expect_gt(nrow(res$failed), 0L)
})

test_that("run_fit_targets hands fit_fn the league's training_filter", {
  # prepare_data() applies `league$training_filter`, and fit_league() reads it
  # only off the league it is handed. run_fit_targets() passed a whitelisted
  # slice without it, so every daily football fit since the filter landed
  # (f17db2f1d, 2026-05-21) trained on the unfiltered store: n_obs 4120 on
  # 2026-09-16 where the filter keeps 2974.
  tf <- list(divisions = list("BD", "LD1"), lookback_days = 365L)
  leagues <- .iso_leagues()
  leagues$football_iceland$training_filter <- tf

  seen <- list()
  suppressMessages(run_fit_targets(
    .iso_targets(), leagues,
    force = FALSE, league_named = FALSE, root = tempdir(),
    fit_fn = function(static, sex, ...) {
      seen[[static$sport]] <<- static
      1L
    },
    skip_fn = function(...) NULL
  ))
  expect_identical(seen$football$training_filter, tf)
  expect_null(seen$basketball$training_filter)
})

test_that("run_fit_targets hands fit_fn the league's engine", {
  # fit_league() picks its engine off the league it is handed. A slice that
  # dropped the key would fit a league switched to INLA with Stan, silently:
  # the same whitelist trap as `training_filter` above.
  leagues <- .iso_leagues()
  leagues$football_iceland$engine <- "inla"

  seen <- list()
  suppressMessages(run_fit_targets(
    .iso_targets(), leagues,
    force = FALSE, league_named = FALSE, root = tempdir(),
    fit_fn = function(static, sex, ...) {
      seen[[static$sport]] <<- static
      1L
    },
    skip_fn = function(...) NULL
  ))
  expect_identical(seen$football$engine, "inla")
  expect_null(seen$basketball$engine)
})

test_that("run_fit_targets keeps the production config's training_filter", {
  cfg <- load_leagues()
  seen <- NULL
  suppressMessages(run_fit_targets(
    tibble::tibble(key = "football_iceland", sex = "male"), cfg,
    force = FALSE, league_named = FALSE, root = tempdir(),
    fit_fn = function(static, sex, ...) {
      seen <<- static
      1L
    },
    skip_fn = function(...) NULL
  ))
  expect_identical(seen$training_filter, cfg$football_iceland$training_filter)
})

test_that("scripts/03_fit.R delegates and exits non-zero on ANY failure", {
  src <- readLines(testthat::test_path("..", "..", "scripts", "03_fit.R"), warn = FALSE)
  body <- src[!grepl("^\\s*#", src)]
  expect_true(any(grepl("run_fit_targets", body, fixed = TRUE)))
  expect_true(any(grepl('quit(save = "no", status = 1L)', body, fixed = TRUE)))
  expect_false(any(grepl("fit_one(static, row$sex)", body, fixed = TRUE)))
})

test_that("every committing workflow commits even when its step failed", {
  # Generalised from the fit.yml-only version: the review found
  # publish.yml and republish.yml had the SAME hazard and no guard, so
  # one basketball publish failure would discard football's nine published
  # cells from the same run. Basketball
  # is target #1 of 6 because resolve_targets() walks config/leagues.yml order,
  # so it is the most likely cell to fail first.
  #
  # Located by step index and scanned forward, NOT by a whole-file grep for
  # always(): a whole-file grep passes on an `if: always()` attached to any
  # other step (healthcheck.yml has one), which is the exact bug this exists
  # to catch.
  targets <- list(
    c("fit.yml", "Commit the state index"),
    c("publish.yml", "Commit if outputs changed"),
    c("republish.yml", "Commit if outputs changed")
  )
  for (t in targets) {
    yml <- readLines(
      testthat::test_path("..", "..", ".github", "workflows", t[1]),
      warn = FALSE
    )
    idx <- grep(paste0("^\\s*- name: ", t[2], "\\s*$"), yml)
    expect_length(idx, 1L)
    run_idx <- grep("^\\s*run:", yml)
    run_idx <- run_idx[run_idx > idx][1]
    expect_true(!is.na(run_idx), info = t[1])
    step <- yml[(idx + 1L):(run_idx - 1L)]
    expect_true(
      any(grepl("^\\s*if:\\s*always\\(\\)\\s*$", step)),
      info = paste(t[1], "->", t[2])
    )
  }
})

test_that("fit.yml uploads model state even when the fit step failed, never after a failed restore", {
  # Located by step index and scanned forward, NOT by a whole-file grep for
  # always(): a whole-file grep passes on an `if: always()` attached to any
  # other step, which is the exact bug this assertion exists to catch. Without
  # it, a run where football fitted and basketball aborted would throw away
  # football's posterior along with the red run. The restore guard keeps a
  # half-extracted partition from a failed restore out of the release.
  yml <- readLines(
    testthat::test_path("..", "..", ".github", "workflows", "fit.yml"),
    warn = FALSE
  )
  idx <- grep("^\\s*- name: Upload changed model state to a release\\s*$", yml)
  expect_length(idx, 1L)
  run_idx <- grep("^\\s*run:", yml)
  run_idx <- run_idx[run_idx > idx][1]
  expect_true(!is.na(run_idx))
  step <- yml[(idx + 1L):(run_idx - 1L)]
  cond <- grep("^\\s*if:", step, value = TRUE)
  expect_length(cond, 1L)
  expect_match(cond, "always()", fixed = TRUE)
  expect_match(cond, "steps.restore.outcome == 'success'", fixed = TRUE)
})

# ---- The fit.yml budget ----------------------------------------------------

test_that("fit.yml's job budget is the hosted-runner maximum", {
  # The six-target day is ~196 min of
  # football plus four 2DT fits, and 240 is already breached by football alone
  # on a slow runner (a 241-min cancel on 2026-08-19). 360 is GitHub's ceiling
  # for a hosted job; a lower value here is a decision, not a default, and
  # whoever lowers it should have to read this.
  yml <- readLines(
    testthat::test_path("..", "..", ".github", "workflows", "fit.yml"),
    warn = FALSE
  )
  budget <- grep("^\\s*timeout-minutes:", yml, value = TRUE)
  expect_length(budget, 1L)
  expect_equal(as.integer(sub(".*:\\s*", "", budget)), 360L)
})


test_that("workflow_run-triggered jobs still run on a FAILED upstream", {
  # The mirror of the always() guard above, one level up. fit.yml commits the
  # beliefs of the cells that DID fit even when another cell failed -- but
  # the publish workflow then gated its whole job on
  # `workflow_run.conclusion == 'success'`, so that committed output was never
  # published. One bad cell blocked publishing for EVERY league:
  # football_iceland male's `pred_division` NA skipped publishing on
  # 2026-09-07 and 2026-09-08 (runs 34120814324 and 34219303990).
  #
  # A workflow_run job that admits `success` must therefore also admit
  # `failure`. `cancelled` / `skipped` / `timed_out` stay excluded -- those
  # upstreams produced nothing to act on.
  ymls <- list.files(
    testthat::test_path("..", "..", ".github", "workflows"),
    pattern = "\\.ya?ml$", full.names = TRUE
  )
  triggered <- Filter(
    function(f) any(grepl("^\\s*workflow_run:", readLines(f, warn = FALSE))),
    ymls
  )
  # Guards the guard: if the trigger style is ever renamed, fail loudly rather
  # than vacuously passing over an empty set.
  expect_gt(length(triggered), 0L)

  for (f in triggered) {
    txt <- paste(readLines(f, warn = FALSE), collapse = " ")
    if (!grepl("workflow_run\\.conclusion", txt)) next
    expect_true(
      grepl("conclusion\\s*==\\s*'failure'", txt),
      info = paste(
        basename(f),
        "gates on workflow_run.conclusion but never admits 'failure' --",
        "a partially failed upstream that still committed output would be",
        "silently discarded."
      )
    )
  }
})
