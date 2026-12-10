#!/usr/bin/env Rscript
# scripts/03_fit.R --
# Fit Stan posteriors for (league x sex) pairs that have new completed
# games since the last fit.
#
# Writes data/beliefs/latest/ (overwrite), data/beliefs/diagnostics/,
# data/beliefs/extracts/ and, for basketball + handball, data/beliefs/archive/
# (football's archive is skipped post Phase 3b, see
# R/model-league.R::fit_league). fit.yml restores that state from GitHub
# releases before this runs and uploads what changed afterwards
# (scripts/state_restore.R, scripts/state_upload.R).
#
# Usage:
#   Rscript scripts/03_fit.R                                    # all needing refit
#   Rscript scripts/03_fit.R --league football_iceland --sex male
#   Rscript scripts/03_fit.R --force                            # refit everything

invisible(Sys.setlocale("LC_ALL", "en_US.UTF-8"))
suppressPackageStartupMessages(devtools::load_all(here::here(), quiet = TRUE))
source(here::here("scripts", "_lib.R"))

opts <- parse_pipeline_args()
league_named <- !is.null(opts$league)
targets <- resolve_targets(opts)

# data/beliefs/.fit-completed.csv lists the cells whose fit finished every
# write in THIS run; scripts/state_upload.R uploads only those. It starts
# empty (replacing any earlier copy) and is rewritten atomically after each
# target that completes, so a run killed on one cell (a job timeout) still
# uploads the cells that finished before it.
beliefs_root <- here::here("data", "beliefs")
state_write_fit_completed(
  tibble::tibble(sport = character(), country = character(), sex = character(), fit_date = character()),
  beliefs_root
)

if (nrow(targets) == 0L) {
  cli::cli_alert_warning("No (league, sex) pairs match the filters; nothing to do.")
  quit(save = "no", status = 0L)
}

leagues <- load_leagues()

cli::cli_h1("Fit Stan models ({nrow(targets)} candidate (league, sex) pairs)")
# --force refits in-season leagues even without new games, but a bulk force
# still skips paused (off-season) leagues -- an explicit --league overrides
# that. See fit_skip_reason() for the full rule set, and run_fit_targets() for
# why one target's abort must not reach the next.
res <- run_fit_targets(targets, leagues,
  force = opts$force, league_named = league_named,
  on_complete = function(done) state_write_fit_completed(done, beliefs_root)
)
fitted <- res$fitted
cli::cli_alert_success(
  "Fit complete: {fitted} fitted, {res$skipped} skipped, {nrow(res$failed)} failed"
)

# No retention pass: model state lives in GitHub releases (R/state-store.R),
# one asset per partition, and nothing is deleted from it (owner decision,
# 2026-12). prune_extracts() stays for local use. Publish reads extracts AND
# archive history, so neither is the only publish input.

# Exit non-zero when ANY target failed, not only when all did. A partially
# failed fit that exits 0 is the warn-and-exit-0 shape basketball and handball
# hid in for months. fit.yml's upload step carries `if: always()` so the
# posteriors that DID fit (listed in .fit-completed.csv) are uploaded rather
# than thrown away with the run.
if (nrow(res$failed) > 0L) {
  cli::cli_alert_danger("{nrow(res$failed)} fit target{?s} failed:")
  print(as.data.frame(res$failed))
  quit(save = "no", status = 1L)
}
