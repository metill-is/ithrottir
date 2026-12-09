#' Arrow schemas for every storage table
#'
#' Referenced by every read/write primitive in R/storage.R. Column-naming
#' convention follows the spec section 3.3 (English underscore_case,
#' `home_team`/`away_team`, `match_date` not `date`, `p` for probabilities).
#'
#' @return Named list of arrow::Schema.
#' @export
schemas <- function() {
  ts <- arrow::timestamp(unit = "s", timezone = "UTC")

  list(
    results = arrow::schema(
      sport       = arrow::string(),
      country     = arrow::string(),
      sex         = arrow::string(),
      season      = arrow::int32(),
      match_date  = arrow::date32(),
      home_team   = arrow::string(),
      away_team   = arrow::string(),
      home_score  = arrow::int32(),
      away_score  = arrow::int32(),
      division    = arrow::string(),
      round       = arrow::int32(),
      # Nullable, added 2026-11-22 for basketball: the federation source's game id
      # (Baskethotel's, for KKI) and the score after regulation time, read from the
      # game's card. Basketball regulation-time scores are stored separately; the
      # final score includes overtime. Writers may omit them -- optional_columns() fills
      # typed NA -- so football, handball and all earlier history carry NA.
      game_id        = arrow::string(),
      home_score_reg = arrow::int32(),
      away_score_reg = arrow::int32()
    ),
    schedules = arrow::schema(
      sport        = arrow::string(),
      country      = arrow::string(),
      sex          = arrow::string(),
      season       = arrow::int32(),
      match_date   = arrow::date32(),
      home_team    = arrow::string(),
      away_team    = arrow::string(),
      division     = arrow::string(),
      round        = arrow::int32(),
      # Nullable "HH:MM" kick-off time posted by the federation (KSÍ since
      # 2026-05-30; KKÍ and HSÍ since 2026-12-03); NA for rows without a
      # posted time.
      kickoff_time = arrow::string()
    ),
    beliefs_latest = arrow::schema(
      sport       = arrow::string(),
      country     = arrow::string(),
      sex         = arrow::string(),
      fit_date    = arrow::date32(),
      match_date  = arrow::date32(),
      home_team   = arrow::string(),
      away_team   = arrow::string(),
      draw_id     = arrow::int32(),
      home_goals  = arrow::float64(),
      away_goals  = arrow::float64()
    ),
    beliefs_archive = arrow::schema(
      sport       = arrow::string(),
      country     = arrow::string(),
      sex         = arrow::string(),
      fit_date    = arrow::date32(),
      match_date  = arrow::date32(),
      home_team   = arrow::string(),
      away_team   = arrow::string(),
      draw_id     = arrow::int32(),
      home_goals  = arrow::float64(),
      away_goals  = arrow::float64()
    ),
    beliefs_by_round = arrow::schema(
      sport        = arrow::string(),
      country      = arrow::string(),
      sex          = arrow::string(),
      season       = arrow::int32(),
      round_cutoff = arrow::int32(),
      fit_date     = arrow::date32(),
      match_date   = arrow::date32(),
      home_team    = arrow::string(),
      away_team    = arrow::string(),
      draw_id      = arrow::int32(),
      home_goals   = arrow::float64(),
      away_goals   = arrow::float64()
    ),
    fit_diagnostics = arrow::schema(
      sport           = arrow::string(),
      country         = arrow::string(),
      sex             = arrow::string(),
      fit_date        = arrow::date32(),
      n_obs           = arrow::int32(),
      n_divergent     = arrow::int32(),
      total_iter      = arrow::int32(),
      div_frac        = arrow::float64(),
      n_max_treedepth = arrow::int32(),
      treedepth_frac  = arrow::float64(),
      min_ebfmi       = arrow::float64(),
      max_rhat        = arrow::float64(),
      min_ess_bulk    = arrow::float64(),
      min_ess_tail    = arrow::float64(),
      adapt_delta     = arrow::float64(),
      iter_sampling   = arrow::int32(),
      chains          = arrow::int32(),
      passed          = arrow::bool()
    ),
    # Every pre-match forecast the site published, append-only and never
    # pruned (R/forecast-archive.R). One row per (fit, published file, match):
    # the numbers exactly as next_games.json carried them, where they were
    # published, and what produced them. Each write is a new `batch=`
    # partition; `write_table()` refuses a write into an existing partition or
    # one that contradicts a stored row (append_only_tables()).
    forecast_archive = arrow::schema(
      sport         = arrow::string(),
      country       = arrow::string(),
      sex           = arrow::string(),
      fit_date      = arrow::date32(),
      # md5 of the fit partition's predicted_matches.parquet: tells a same-day
      # refit, which overwrites that fit_date's partition, from the first fit.
      fit_id        = arrow::string(),
      # Path under data/publish/ of the file the forecast was published in.
      published_to  = arrow::string(),
      division      = arrow::string(),
      match_date    = arrow::date32(),
      home_team     = arrow::string(),
      away_team     = arrow::string(),
      # "HH:MM" UTC (Iceland's time all year) from the schedule when the
      # forecast was first published; NA when it had none.
      kickoff_time  = arrow::string(),
      p_home_win    = arrow::float64(),
      p_draw        = arrow::float64(),
      p_away_win    = arrow::float64(),
      xg_home       = arrow::float64(),
      xg_away       = arrow::float64(),
      # From the fit partition's fit_meta: `stan` or `inla`, the Stan program
      # (NA for an INLA fit) and the model version (NA for a Stan fit).
      engine        = arrow::string(),
      stan_model    = arrow::string(),
      model_version = arrow::string(),
      # When the forecast was first published, and the commit that published
      # it (GITHUB_SHA; NA for a run outside GitHub Actions).
      published_at  = ts,
      code_commit   = arrow::string()
    ),
    # The weekly Stan reference fit's result, one row per cell (football,
    # handball, basketball) and run (R/model-v2-reference.R,
    # R/model-v2-hbbb-reference.R, scripts/engine_reference.R): how far apart
    # R-INLA's and NUTS's outcome probabilities were, and whether both fits
    # were sound. check_engine_reference() reads the newest row of each cell.
    engine_reference = arrow::schema(
      sport            = arrow::string(),
      country          = arrow::string(),
      sex              = arrow::string(),
      run_date         = arrow::date32(),
      run_at           = ts,
      # "upcoming" (the fixtures inside the horizon) or "off-season pairings".
      fixtures         = arrow::string(),
      n_fixtures       = arrow::int32(),
      n_train          = arrow::int32(),
      mean_abs_diff    = arrow::float64(),
      max_abs_diff     = arrow::float64(),
      threshold        = arrow::float64(),
      nuts_divergences = arrow::int32(),
      nuts_max_rhat    = arrow::float64(),
      inla_mode_status = arrow::int32(),
      # fv2_inla_gate() on the INLA fit, as fit_league() runs it.
      inla_gate_passed = arrow::bool(),
      passed           = arrow::bool(),
      inla_version     = arrow::string(),
      cmdstan_version  = arrow::string(),
      stan_md5         = arrow::string(),
      model_version    = arrow::string(),
      code_commit      = arrow::string(),
      # Handball / basketball (R/model-v2-hbbb-reference.R): the two engines'
      # probabilities of clearing the spread and total lines nearest each
      # fixture's expected margin and total (mean_abs_diff above is the result
      # probabilities), and the limit each mean is held to. NA on football rows;
      # optional_columns() fills them.
      spread_mean_abs_diff = arrow::float64(),
      spread_max_abs_diff  = arrow::float64(),
      total_mean_abs_diff  = arrow::float64(),
      total_max_abs_diff   = arrow::float64(),
      line_threshold       = arrow::float64(),
      # The limits on any single fixture's difference, result and each line
      # (HBBB_REFERENCE_LIMITS' result_max and line_max). NA on football rows.
      max_threshold        = arrow::float64(),
      line_max_threshold   = arrow::float64(),
      # What nuts_max_rhat covers: "forecasts" on handball / basketball rows
      # (each fixture's predictive location and the observation sd),
      # "hyperparameters and states" on football's. NA on rows written
      # before 2026-11-25, whose scope follows from the sport.
      nuts_rhat_scope      = arrow::string(),
      # The sports the run fitted, comma-separated: tells a cell its run never
      # covered (PAUSED) from one it covered and wrote nothing for (WARN). NA
      # on rows written before 2026-11-24, which covered football only.
      run_sports           = arrow::string()
    )
  )
}

#' Nullable columns a writer may omit, with the typed NA each is filled with.
#'
#' Schema evolution without touching every writer: `write_table()` and
#' `upsert_table()` add any of these a frame lacks before validating, so legacy
#' writers (test fixtures, the ETL) keep working and legacy
#' partitions merge cleanly with new rows.
#'
#' @param table Table name.
#' @return Named list: column name -> length-1 typed NA; `list()` when the
#'   table has no optional columns.
#' @noRd
optional_columns <- function(table) {
  switch(table,
    results = list(
      game_id = NA_character_,
      home_score_reg = NA_integer_,
      away_score_reg = NA_integer_
    ),
    engine_reference = list(
      spread_mean_abs_diff = NA_real_,
      spread_max_abs_diff = NA_real_,
      total_mean_abs_diff = NA_real_,
      total_max_abs_diff = NA_real_,
      line_threshold = NA_real_,
      max_threshold = NA_real_,
      line_max_threshold = NA_real_,
      nuts_rhat_scope = NA_character_,
      run_sports = NA_character_
    ),
    list()
  )
}
