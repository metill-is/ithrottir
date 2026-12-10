#' @include storage.R config.R pipeline-freshness.R
NULL

# Health thresholds live here as documented named constants rather than an
# externalised SLO config file: for a solo maintainer a 10-line block where the
# function reads them is a clearer single source of truth than a YAML + a
# lockstep-sync test (reality-check 2026-05-30). Revisit if they start churning.
#' @noRd
health_thresholds <- function() {
  list(
    fit_age_warn_days = 2,
    fit_age_fail_days = 4,
    div_frac_warn = 0.005, # half the 0.01 abort gate — the early-warning band
    rhat_warn = 1.02,
    # A published cell older than this is stale. Judgement, not measurement:
    # since 2026-12-03 publish runs after each fit, which follows each of the
    # twice-daily results scrapes, so 36h is a full day of missed runs plus
    # slack. Too tight and every quiet weekend goes red; too loose
    # and a two-day publish outage looks healthy. Revisit after the first
    # month of bb/hb publishing, citing observed inter-commit gaps.
    publish_max_age_hours = 36,
    # The weekly Stan reference fit (check_engine_reference): decision 5 of the
    # football cutover plan, handball / basketball's limits within a season
    # (set from measured differences; a row across the season break carries
    # its own looser ones, R/model-v2-hbbb-reference.R), and how old its newest
    # result may be -- a weekly run, a missed week and a day of slack.
    engine_reference_max_mean_abs_diff = FV2_REFERENCE_MAX_MEAN_ABS_DIFF,
    engine_reference_hbbb_max_mean_abs_diff = HBBB_REFERENCE_LIMITS$in_season[["result"]],
    engine_reference_hbbb_max_line_mean_abs_diff = HBBB_REFERENCE_LIMITS$in_season[["line"]],
    engine_reference_hbbb_max_fixture_abs_diff = HBBB_REFERENCE_LIMITS$in_season[["result_max"]],
    engine_reference_hbbb_max_line_fixture_abs_diff = HBBB_REFERENCE_LIMITS$in_season[["line_max"]],
    engine_reference_max_age_days = 15,
    # The international handball forecast during a championship
    # (check_ih_tournament_freshness): it is refreshed after the 10:05,
    # 16:35, 19:35 and 22:35 UTC fetches, so the longest normal gap is the
    # night, 22:35 to 10:05 (11.5 h); 14 h means one missed run past that.
    ih_forecast_max_age_hours = 14
  )
}

#' @noRd
health_row <- function(check, scope, status, value, threshold) {
  tibble::tibble(
    check = check, scope = scope, status = status,
    value = as.character(value), threshold = as.character(threshold)
  )
}

#' Health row for a failed model-state restore
#'
#' healthcheck.yml runs scripts/07_healthcheck.R with --state-restore-failed
#' when scripts/state_restore.R failed, so the committed snapshot says FAIL
#' instead of the site keeping an old green one.
#' @param failed Did the restore fail?
#' @return One FAIL row, or no rows.
#' @noRd
health_state_restore_row <- function(failed) {
  if (!isTRUE(failed)) {
    return(health_empty())
  }
  health_row(
    "model_state_restore", "all", "FAIL",
    "state restore failed (see the workflow log)", "restored and verified"
  )
}

#' Health rows for healthcheck.yml: the restore row first, then
#' pipeline_health(). An error from pipeline_health() becomes a FAIL row, so a
#' failed restore's FAIL is never lost to a crash in the checks after it. The
#' row carries a fixed message: status.json is public, and an error message
#' can hold local paths. The error itself goes to stderr (the workflow log).
#' @param restore_failed TRUE when scripts/state_restore.R failed.
#' @param health_fn Injectable; defaults to pipeline_health().
#' @noRd
health_snapshot <- function(restore_failed = FALSE, health_fn = pipeline_health) {
  restore <- health_state_restore_row(restore_failed)
  rest <- tryCatch(health_fn(), error = function(e) {
    message("pipeline_health() failed: ", conditionMessage(e))
    health_row(
      "pipeline_health", "all", "FAIL",
      "pipeline health check failed; see the workflow log", "runs without error"
    )
  })
  dplyr::bind_rows(restore, rest)
}

#' @noRd
health_empty <- function() {
  tibble::tibble(
    check = character(), scope = character(), status = character(),
    value = character(), threshold = character()
  )
}

#' @noRd
.cell_sexes <- function(lg) {
  s <- lg$sexes %||% lg$sex
  if (is.null(s)) character(0) else as.character(unlist(s))
}

#' @noRd
latest_fit_date <- function(static, sex, root) {
  bl <- tryCatch(
    read_table("beliefs_latest",
      root = root,
      filter = list(sport = static$sport, country = static$country, sex = sex)
    ),
    error = function(e) tibble::tibble()
  )
  if (nrow(bl) == 0L || !("fit_date" %in% names(bl))) {
    return(as.Date(NA))
  }
  max(as.Date(bl$fit_date), na.rm = TRUE)
}

#' Data-currency-aware fit freshness.
#'
#' A fit goes stale only when completed results exist that it has not yet
#' conditioned on -- not merely because wall-clock days pass. The previous
#' absolute-age design false-FAILed on every routine inter-match lull: women's
#' football in particular runs ~5-day gaps between fixtures, during which
#' `needs_refit()` correctly skips the refit (no new data to fit on) yet the fit
#' aged past the FAIL threshold. So staleness is gated on `needs_refit()` -- the
#' pipeline's own "the fit is behind its data" predicate (a result after the
#' fit date, a training row count at the fit date that differs from its
#' `n_obs`, or upcoming fixtures the newest fit predicted none of), reused here so the health signal stays self-consistent with what
#' `03_fit.R` acts on --
#' and fit age only sets the *severity* once the fit is genuinely behind the
#' data. Off-season cells (no upcoming games) are PAUSED, as before.
#'
#' Neither predicate is allowed to fail into a healthy answer: an error from
#' either yields a per-cell `check_error` FAIL row naming the message. Both
#' already return `FALSE` for a missing or empty partition, so an error is
#' never the benign case -- it is data this snapshot could not read, and
#' reading that as "off-season" or "current with results" is exactly the silent
#' green the check exists to prevent. The catch is per cell rather than left to
#' `pipeline_health()`'s `safe()` wrapper, which would collapse every other
#' cell's row into one `check_error` row and lose their identity.
#' @noRd
check_fit_freshness <- function(leagues, root, now, th) {
  today <- as.Date(now, tz = "UTC")
  rows <- list()
  for (key in names(leagues)) {
    lg <- leagues[[key]]
    # `training_filter` too: needs_refit() applies it, as the daily fit does
    # (run_fit_targets() hands the fit the same field). Without it health
    # counted results the fit drops and FAILed a fit 03_fit.R would not redo.
    static <- list(
      sport = lg$sport, country = lg$country,
      training_filter = lg$training_filter
    )
    for (sx in .cell_sexes(lg)) {
      scope <- paste(key, sx)
      # Captured, not coerced: `error = function(e) FALSE` made an unreadable
      # schedule partition indistinguishable from a genuine off-season, and
      # PAUSED is the one status overall_health_status() never escalates -- so
      # a corrupt partition reported as "intentionally paused" and the whole
      # snapshot stayed green.
      upcoming <- tryCatch(has_upcoming_games(static, sx, root = root),
        error = function(e) e
      )
      if (inherits(upcoming, "error")) {
        rows[[scope]] <- health_row(
          "check_error", scope, "FAIL",
          paste0("has_upcoming_games() errored: ", conditionMessage(upcoming)),
          "n/a"
        )
        next
      }
      if (!isTRUE(upcoming)) {
        rows[[scope]] <- health_row(
          "fit_freshness", scope, "PAUSED", "no upcoming games", "n/a"
        )
        next
      }
      fd <- latest_fit_date(static, sx, root)
      if (is.na(fd)) {
        rows[[scope]] <- health_row(
          "fit_freshness", scope, "FAIL", "no fit", paste0("<= ", th$fit_age_warn_days, "d")
        )
        next
      }
      age <- as.numeric(today - fd)
      # Same reason as above, and worse: `error = function(e) FALSE` landed on
      # the `!isTRUE(behind)` branch, so an unreadable results or beliefs
      # partition was reported OK with the value "current with results" -- the
      # snapshot asserted the fit was up to date on data it had just failed to
      # read. needs_refit() returns FALSE on its own for empty results, so an
      # error here is always a real read failure.
      behind <- tryCatch(needs_refit(static, sx, root = root),
        error = function(e) e
      )
      if (inherits(behind, "error")) {
        rows[[scope]] <- health_row(
          "check_error", scope, "FAIL",
          paste0("needs_refit() errored: ", conditionMessage(behind)),
          "n/a"
        )
        next
      }
      status <- if (!isTRUE(behind)) {
        "OK"
      } else if (age > th$fit_age_fail_days) {
        "FAIL"
      } else if (age > th$fit_age_warn_days) {
        "WARN"
      } else {
        "OK"
      }
      value <- if (isTRUE(behind)) {
        paste0(age, "d old, results pending fit")
      } else {
        paste0(age, "d old, current with results")
      }
      rows[[scope]] <- health_row(
        "fit_freshness", scope, status,
        value, paste0("<= ", th$fit_age_warn_days, "d")
      )
    }
  }
  if (length(rows) == 0L) health_empty() else dplyr::bind_rows(rows)
}
#' Divergence and R-hat drift of each cell's latest persisted fit.
#'
#' `paused_cells` ("sport/country/sex") are the cells whose `fit_freshness` is
#' PAUSED (no upcoming games): their rows are PAUSED, never WARN, because the
#' pipeline will not refit them, so a drifted last fit has no action behind it
#' (2026-09-25 review). The measured value is still reported.
#'
#' An unreadable store is one `diagnostics_store` WARN row, not silence. The
#' same read feeds `needs_refit()`'s row-count rule, which falls back to the
#' date rule without it, so `fit_freshness` can read "current with results"
#' while a game dated on the fit date sits unfitted. WARN, not FAIL: the fit
#' loop keeps running on the date rule.
#' @param root Data root.
#' @param th [health_thresholds()] list.
#' @param paused_cells Character vector of "sport/country/sex" cells.
#' @noRd
check_diagnostics_drift <- function(root, th, paused_cells = character(0)) {
  d <- tryCatch(read_table("fit_diagnostics", root = root), error = function(e) e)
  # WARN even when every cell is paused: unlike drift, this has a fix (restore
  # the file), and the store must be intact before the season restarts.
  if (inherits(d, "error")) {
    return(health_row(
      "diagnostics_store", "fit_diagnostics", "WARN",
      paste0(
        "unreadable, so drift is unknown and the cell holding the bad file ",
        "may lose needs_refit()'s row-count rule: ", conditionMessage(d)
      ),
      "readable"
    ))
  }
  if (nrow(d) == 0L) {
    return(health_empty())
  }
  d$fit_date <- as.Date(d$fit_date)
  d$cell <- paste(d$sport, d$country, d$sex, sep = "/")
  rows <- list()
  for (cell in unique(d$cell)) {
    sub <- d[d$cell == cell, , drop = FALSE]
    r <- sub[which.max(sub$fit_date), , drop = FALSE]
    paused <- cell %in% paused_cells
    note <- if (paused) "; fit paused (no upcoming games)" else ""
    div <- r$div_frac
    rows[[paste0(cell, ":div")]] <- health_row(
      "divergence_drift", cell,
      if (paused) {
        "PAUSED"
      } else if (!is.na(div) && div > th$div_frac_warn) {
        "WARN"
      } else {
        "OK"
      },
      paste0(if (is.na(div)) "NA" else sprintf("%.3f%%", 100 * div), note),
      sprintf("< %.1f%%", 100 * th$div_frac_warn)
    )
    rh <- r$max_rhat
    rows[[paste0(cell, ":rhat")]] <- health_row(
      "rhat_drift", cell,
      if (paused) {
        "PAUSED"
      } else if (!is.na(rh) && rh > th$rhat_warn) {
        "WARN"
      } else {
        "OK"
      },
      paste0(if (is.na(rh)) "NA" else sprintf("%.3f", rh), note),
      sprintf("< %.3f", th$rhat_warn)
    )
  }
  dplyr::bind_rows(rows)
}

#' The weekly Stan reference fit: do R-INLA and NUTS still agree?
#'
#' Reads the newest `engine_reference` row of each cell, football, handball
#' and basketball (scripts/engine_reference.R, weekly). WARN when that run did
#' not pass (a mean absolute difference in outcome probabilities above its
#' limit -- `engine_reference_max_mean_abs_diff` for football; for handball and
#' basketball the limits stored on the row, which depend on whether the row's
#' fixtures cross the season break: `threshold` on the mean result
#' difference, `line_threshold` on the mean difference on each of the spread
#' and total lines, `max_threshold` and `line_max_threshold` on any single
#' fixture's, else the in-season `engine_reference_hbbb_*` limits -- a NUTS
#' fit past `div_frac_warn` or `rhat_warn`, or an INLA fit without a mode or
#' failing its gate), or when it is older than
#' `engine_reference_max_age_days` (the weekly run stopped). PAUSED before the
#' first run (no store yet), and for a sport no run has covered yet (no row's
#' `run_sports` names it; a row without one covered its own sport): nothing to
#' judge, and not an alarm. An unreadable store, or a cell with no row while a
#' run has covered its sport, is WARN. The value names what the row's Rhat
#' covers (`nuts_rhat_scope`): the forecasts for handball and basketball, the
#' hyperparameters and states for football.
#' @noRd
check_engine_reference <- function(root, now, th) {
  cells <- expand.grid(
    sex = c("male", "female"), sport = c("football", "handball", "basketball"),
    stringsAsFactors = FALSE
  )
  scope_of <- function(sport, sx) paste0(sport, "/iceland/", sx)
  each_cell <- function(f) dplyr::bind_rows(lapply(seq_len(nrow(cells)), function(i) f(cells$sport[i], cells$sex[i])))
  src <- file.path(root, "health", "engine_reference")
  # PAUSED only before the first run, when the store does not exist. A store
  # that will not read, or a cell that never produced a row while a run has
  # covered its sport, is a reference that is not running: WARN, as for drift.
  if (!dir.exists(src)) {
    return(each_cell(function(sport, sx) {
      health_row("engine_reference", scope_of(sport, sx), "PAUSED", "no weekly reference fit yet", "n/a")
    }))
  }
  rows <- tryCatch(
    read_table("engine_reference", root = root, filter = list(country = "iceland")),
    error = function(e) structure(list(), message = conditionMessage(e))
  )
  if (!is.data.frame(rows)) {
    return(each_cell(function(sport, sx) {
      health_row(
        "engine_reference", scope_of(sport, sx), "WARN",
        paste("data/health/engine_reference/ unreadable:", attr(rows, "message")), "readable"
      )
    }))
  }
  covered <- if (nrow(rows) && "sport" %in% names(rows)) {
    runs <- if ("run_sports" %in% names(rows)) as.character(rows$run_sports) else rep(NA_character_, nrow(rows))
    runs[is.na(runs)] <- as.character(rows$sport[is.na(runs)])
    unique(trimws(unlist(strsplit(runs, ",", fixed = TRUE))))
  } else {
    character()
  }
  each_cell(function(sport, sx) {
    scope <- scope_of(sport, sx)
    mine <- if (nrow(rows) && all(c("sport", "sex") %in% names(rows))) {
      rows[rows$sport == sport & rows$sex == sx, , drop = FALSE]
    } else {
      rows[0, , drop = FALSE]
    }
    if (nrow(mine) == 0L) {
      if (!sport %in% covered) {
        return(health_row("engine_reference", scope, "PAUSED", sprintf("no weekly reference fit of %s yet", sport), "n/a"))
      }
      return(health_row(
        "engine_reference", scope, "WARN",
        "no weekly reference row for this cell, though the reference has run", "a row per cell"
      ))
    }
    mine$run_date <- as.Date(as.character(mine$run_date))
    newest <- mine[order(mine$run_date, mine$run_at, decreasing = TRUE)[1L], , drop = FALSE]
    age <- as.numeric(difftime(now, newest$run_at, units = "days"))
    rhat_scope <- if ("nuts_rhat_scope" %in% names(newest) && !is.na(newest$nuts_rhat_scope)) {
      newest$nuts_rhat_scope
    } else if (identical(sport, "football")) {
      FV2_REFERENCE_RHAT_SCOPE
    } else {
      HBBB_REFERENCE_RHAT_SCOPE
    }
    tail_of <- sprintf(
      "over %d fixtures (%s); NUTS %d divergences, Rhat %.3f (%s); INLA mode status %d",
      newest$n_fixtures, newest$fixtures, newest$nuts_divergences, newest$nuts_max_rhat, rhat_scope,
      newest$inla_mode_status
    )
    if (identical(sport, "football")) {
      breach <- !isTRUE(newest$passed) ||
        isTRUE(newest$mean_abs_diff > th$engine_reference_max_mean_abs_diff)
      what <- sprintf("%s: mean |p_INLA - p_NUTS| = %.4f %s", format(newest$run_date), newest$mean_abs_diff, tail_of)
      limits <- sprintf("<= %s", th$engine_reference_max_mean_abs_diff)
    } else {
      # The limits the row was judged by: its regime's (within a season or
      # across the season break); the in-season ones for a row without them.
      stored <- function(col, default) {
        x <- if (col %in% names(newest)) newest[[col]] else NA_real_
        if (is.na(x)) default else x
      }
      result <- stored("threshold", th$engine_reference_hbbb_max_mean_abs_diff)
      line <- stored("line_threshold", th$engine_reference_hbbb_max_line_mean_abs_diff)
      result_max <- stored("max_threshold", th$engine_reference_hbbb_max_fixture_abs_diff)
      line_max <- stored("line_max_threshold", th$engine_reference_hbbb_max_line_fixture_abs_diff)
      breach <- !isTRUE(newest$passed) ||
        isTRUE(newest$mean_abs_diff > result) ||
        isTRUE(newest$spread_mean_abs_diff > line) || isTRUE(newest$total_mean_abs_diff > line) ||
        isTRUE(newest$max_abs_diff > result_max) ||
        isTRUE(newest$spread_max_abs_diff > line_max) || isTRUE(newest$total_max_abs_diff > line_max)
      what <- sprintf(
        paste(
          "%s: mean |p_INLA - p_NUTS| = %.4f (result), %.4f (spread line), %.4f (total line);",
          "largest at one fixture %.4f, %.4f, %.4f %s"
        ),
        format(newest$run_date), newest$mean_abs_diff, newest$spread_mean_abs_diff, newest$total_mean_abs_diff,
        newest$max_abs_diff, newest$spread_max_abs_diff, newest$total_max_abs_diff, tail_of
      )
      limits <- sprintf(
        "mean: result <= %s, spread and total lines <= %s; one fixture: result <= %s, lines <= %s",
        result, line, result_max, line_max
      )
    }
    if (age > th$engine_reference_max_age_days) {
      health_row(
        "engine_reference", scope, "WARN",
        sprintf("newest reference is %.0f days old (%s)", age, what),
        sprintf("<= %s days old", th$engine_reference_max_age_days)
      )
    } else {
      health_row(
        "engine_reference", scope, if (breach) "WARN" else "OK", what,
        sprintf(
          "%s; NUTS divergences < %.1f%%, Rhat <= %s; INLA mode found and gate passed",
          limits, 100 * th$div_frac_warn, th$rhat_warn
        )
      )
    }
  })
}

#' "sport/country/sex" cells whose `fit_freshness` row is PAUSED.
#'
#' Maps [check_fit_freshness()]'s "<league_key> <sex>" scope back to the
#' "sport/country/sex" cell key [check_diagnostics_drift()] uses.
#' @param fit_rows Output of [check_fit_freshness()] (may hold check_error rows).
#' @param leagues Named league config.
#' @noRd
.paused_fit_cells <- function(fit_rows, leagues) {
  p <- fit_rows[fit_rows$check == "fit_freshness" & fit_rows$status == "PAUSED", ,
    drop = FALSE
  ]
  out <- character(0)
  for (sc in p$scope) {
    key <- sub(" [^ ]+$", "", sc)
    sx <- sub("^.* ", "", sc)
    lg <- leagues[[key]]
    if (is.null(lg)) next
    out <- c(out, paste(lg$sport, lg$country, sx, sep = "/"))
  }
  out
}
#' Read-only pipeline health snapshot.
#'
#' Composes freshness, persisted Stan-diagnostics drift, engine-reference,
#' publish-freshness, season-resolution and publish-format checks into one
#' tibble of
#' `{check, scope, status, value, threshold}`
#' rows. `status` is one of `OK` < `WARN` < `FAIL`, plus `PAUSED` for a cell
#' that is intentionally off-season (no upcoming games — reuses
#' [has_upcoming_games()] so the seasonal basketball/handball pause yields
#' `PAUSED` rather than a false `FAIL`). Every input is read via [read_table()]
#' over committed Parquet; nothing is written, so this is safe to run on CI.
#' Each sub-check is wrapped so one failure degrades to a
#' single `check_error` row rather than aborting the whole snapshot.
#'
#' `check_error` is the one check name that means "this did not run", as
#' opposed to every other name, which means "this ran and judged". Such rows
#' are always `FAIL`, never `WARN`: the sole alert channel fires on
#' `overall == "FAIL"` (see HONEST LIMIT below), so a crashed check reported as
#' `WARN` was invisible to the only thing watching. They are emitted for a
#' `load_leagues()` failure (scope `load_leagues`, which used to be swallowed
#' into an empty, green snapshot), for a per-cell read failure inside
#' [check_fit_freshness()] (scope = the cell), and by the `safe()` wrapper for
#' anything else that aborts (scope `pipeline_health`).
#'
#' The three publish-side checks were added 2026-09-04. Until then NOTHING here
#' read `data/publish/`, which is how basketball and handball published nothing
#' at all from the Plan-7 cutover to 2026-09 while every composed check stayed
#' green. `check_publish_freshness()` is the row that would have said so.
#'
#' HONEST LIMIT. The alert channel is a GitHub workflow-failure email: signal,
#' not a pager. `healthcheck.yml` runs twice daily and fails the run on
#' `overall == "FAIL"`; there is no push notification, no escalation and no
#' on-call, so a FAIL is noticed within roughly twelve hours if the maintainer
#' reads mail and not at all if they do not. Because the channel is that
#' low-bandwidth, a permanently-WARN check is worse than no check -- which is
#' why `check_season_resolution()` scopes FAIL to the league divisions and
#' reports federation-deferred cups as PAUSED. For the same reason drift rows
#' for a cell whose `fit_freshness` is PAUSED are PAUSED too: a cell with no
#' upcoming games will not be refit, so its last fit's drift is not actionable.
#'
#' @param root Data root. Default `here::here("data")`.
#' @param now Reference time (POSIXct). Default `Sys.time()`.
#' @param leagues Pre-loaded leagues list. Default `NULL` = `load_leagues()`.
#' @return A tibble with columns `check`, `scope`, `status`, `value`, `threshold`.
#' @export
pipeline_health <- function(root = here::here("data"),
                            now = Sys.time(),
                            leagues = NULL) {
  th <- health_thresholds()
  # A config that will not parse is the loudest failure in this file, not an
  # empty clean report. Coerced to `list()`, every per-league check returned
  # zero rows and overall_health_status() collapsed to "OK": the snapshot went
  # green *because* its central input was unreadable. Aborting would be worse
  # than a row -- 07_healthcheck.R would die before writing status.json, and
  # healthcheck.yml's `if: always()` alert step would then read the last
  # COMMITTED snapshot and decide on stale data -- so the message is carried
  # into a FAIL row and the root-scoped checks below still run.
  config_error <- NULL
  if (is.null(leagues)) {
    leagues <- tryCatch(load_leagues(), error = function(e) {
      config_error <<- conditionMessage(e)
      list()
    })
  }
  # A sub-check that CRASHED is not a soft signal. This used to downgrade any
  # error to WARN, but the only alert channel -- healthcheck.yml failing the run
  # on `overall == "FAIL"` so GitHub emails the maintainer -- fires on FAIL
  # alone, so a crashed check was unreachable by it: the snapshot silently lost
  # a whole check's worth of coverage and nobody was told. Crashes therefore
  # FAIL. The severity vocabulary is deliberately unchanged (OK < WARN < FAIL,
  # plus PAUSED) -- a fourth status would drop straight out of
  # 07_healthcheck.R's `status %in% c("WARN", "FAIL")` breach printer and out of
  # write_health_status()'s n_fail/n_warn counts. What separates a crash from a
  # breached threshold is the `check` column: "check_error" means the check
  # itself died, any other name means it ran and judged.
  safe <- function(expr) {
    tryCatch(expr, error = function(e) {
      health_row("check_error", "pipeline_health", "FAIL", conditionMessage(e), "n/a")
    })
  }
  # Fit freshness first: its PAUSED cells silence the drift rows below.
  fit_rows <- safe(check_fit_freshness(leagues, root, now, th))
  paused_cells <- tryCatch(.paused_fit_cells(fit_rows, leagues),
    error = function(e) character(0)
  )
  dplyr::bind_rows(
    if (is.null(config_error)) {
      NULL
    } else {
      health_row(
        "check_error", "load_leagues", "FAIL",
        paste0("load_leagues() errored: ", config_error), "config parses"
      )
    },
    fit_rows,
    safe(check_diagnostics_drift(root, th, paused_cells)),
    safe(check_engine_reference(root, now, th)),
    # The publish-side checks sort last so the new rows read as a block in the
    # printed table.
    safe(check_publish_freshness(leagues, root, now, th)),
    safe(check_season_resolution(leagues, root, now)),
    safe(check_publish_format_agreement(leagues, root)),
    safe(check_ih_tournament_freshness(root, now, th))
  )
}

#' Collapse a pipeline-health tibble to a single worst-case status.
#'
#' `FAIL` if any row failed, else `WARN` if any warned, else `OK`. `PAUSED`
#' rows do not escalate.
#'
#' @param health A tibble from [pipeline_health()].
#' @return One of `"OK"`, `"WARN"`, `"FAIL"`.
#' @export
overall_health_status <- function(health) {
  s <- health$status
  if ("FAIL" %in% s) {
    "FAIL"
  } else if ("WARN" %in% s) {
    "WARN"
  } else {
    "OK"
  }
}

#' Write a pipeline-health snapshot to JSON.
#'
#' Serialises a [pipeline_health()] tibble plus the overall status and
#' fail/warn counts to `path` (typically `data/health/status.json`) — a
#' committable, diffable, machine-readable health record a human, the
#' `/pipeline-doctor` skill, or an external consumer can poll.
#'
#' @param health A tibble from [pipeline_health()].
#' @param path Destination JSON path.
#' @param now Reference time stamped into the payload. Default `Sys.time()`.
#' @return invisible(path).
#' @export
write_health_status <- function(health, path, now = Sys.time()) {
  payload <- list(
    generated_at = format(now, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    overall = overall_health_status(health),
    n_fail = sum(health$status == "FAIL"),
    n_warn = sum(health$status == "WARN"),
    checks = health
  )
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  write_json_consistent(payload, path, pretty = TRUE, auto_unbox = TRUE)
  invisible(path)
}
