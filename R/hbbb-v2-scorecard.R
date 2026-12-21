#' @include model-v2-hbbb.R v2-margin-total-predict.R storage.R config.R
NULL

# The monthly scorecard of the handball / basketball v2 models: every match
# production forecast since the shadow period began, scored by production's
# own stored forecast and by v2 fitted on the same information.
# scripts/hbbb_v2_scorecard.R runs it, and .github/workflows/hbbb-scorecard.yml
# runs that. It reads the facts, the archived forecasts and the fit
# diagnostics, and writes a report outside data/: nothing published depends on
# it, and it switches no model.
#
# Leak-free and like for like: a match is scored where production has a
# stored forecast of it (its newest fit dated strictly before the match), and
# v2 forecasts it from the results that fit had seen
# (`hbbb_production_info_dates()`). The fit uses the switch path's own fitting
# and pairing (`hbbb_v2_fit_halves()`, `hbbb_v2_pair()`), so the specification
# is the frozen one.

#' First day of the shadow period the scorecard scores.
#' @noRd
HBBB_SCORECARD_START <- as.Date("2026-11-17")

#' The per-sport gate of the shadow period: at least `min_matches`
#' scored matches; pooled margin and total log scores not worse than
#' production's by more than `worse_se` standard errors; the mean expected
#' home margin within `bias_se` standard errors of the observed one; and every
#' v2 fit through the production gate.
#' @noRd
HBBB_SCORECARD_GATE <- list(min_matches = 150L, worse_se = 1, bias_se = 1)

#' Standard error of a mean over matches, clustered by team-season.
#'
#' A match belongs to two team-seasons, its home side's and its away side's,
#' and a team-season's matches are correlated on either side. The variance of
#' the mean is the sum of the covariances of every two matches that share a
#' team-season (each match with itself included):
#' `G / (G - 1) * (sum_c S_c^2 - sum_d S_d^2) / n^2`, where `S_c` sums the
#' deviations of every match team-season `c` played, home or away, and `S_d`
#' those of the matches between the same two team-seasons, which `S_c` counts
#' twice. A non-positive sum, possible in small samples, falls back to the
#' iid variance.
#'
#' @param x Per-match values.
#' @param home,away Each match's two team-seasons.
#' @return One standard error; `NA` with fewer than two team-seasons.
#' @noRd
cluster_se_team_season <- function(x, home, away) {
  n <- length(x)
  e <- x - mean(x)
  s_c <- tapply(c(e, e), c(home, away), sum)
  g <- length(s_c)
  if (g < 2L) {
    return(NA_real_)
  }
  pair <- ifelse(home < away, paste(home, away, sep = "\r"), paste(away, home, sep = "\r"))
  s_d <- tapply(e, pair, sum)
  v <- g / (g - 1) * (sum(s_c^2) - sum(s_d^2)) / n^2
  if (!is.finite(v) || v <= 0) v <- sum(e^2) / (n * (n - 1))
  sqrt(v)
}

#' Score v2 forecasts against played results.
#'
#' Handball: the rounded predictive of the
#' margin and of the total, and the W/D/L likelihood of the plain rounded
#' margin (no shift). Basketball: the final result,
#' reached from the regulation-time predictive through the level-score shift
#' and overtime (`v2_basketball_result_probs()`): the final margin has no
#' level mass, the final total is the regulation total or, after a level
#' regulation score, that plus one overtime period. The regulation-time
#' result is returned too (`*_reg`), for the within-season comparison.
#'
#' @param comp Draws for the matches: `loc_m`, `loc_t` (draws by matches) and
#'   `sigma_m`, `sigma_t` (one per draw).
#' @param obs Played results, one row per match in the same order:
#'   `home_score`, `away_score`, and for basketball `home_score_reg`,
#'   `away_score_reg` (may be `NA`).
#' @param sport `"handball"` or `"basketball"`.
#' @param zero_shift Basketball's level-score shift, one per match.
#' @param ot `list(mean, sd)` of one overtime period's points.
#' @return Data frame, one row per match: `margin`, `total`, `ls_margin`,
#'   `ls_total`, `ll_result`, `p_home`, `p_draw`, `p_away`, `margin_reg`,
#'   `p_home_reg`, `p_draw_reg`, `p_away_reg`, `ll_result_reg`, `mean_m` (the
#'   expected regulation margin; for basketball overtime moves it by at most a
#'   few hundredths), `mean_t` (the expected final total).
#' @noRd
hbbb_v2_score_matches <- function(comp, obs, sport, zero_shift = 0, ot = NULL, ot_share = 5 / 40) {
  sport <- match.arg(sport, c("handball", "basketball"))
  loc_m <- comp$loc_m
  loc_t <- comp$loc_t
  sm <- comp$sigma_m
  st <- comp$sigma_t
  stopifnot(nrow(obs) == ncol(loc_m), identical(dim(loc_m), dim(loc_t)))
  m <- obs$home_score - obs$away_score
  t <- obs$home_score + obs$away_score
  pick3 <- function(k, o) log(ifelse(k > 0, o$p_home, ifelse(k < 0, o$p_away, o$p_draw)))
  base <- data.frame(margin = m, total = t, mean_m = colMeans(loc_m), mean_t = colMeans(loc_t))
  if (sport == "handball") {
    o <- v2_outcome_probs(loc_m, sm)
    ll <- pick3(m, o)
    return(cbind(base, data.frame(
      ls_margin = log(v2_integer_pmf(m, loc_m, sm)),
      ls_total = log(v2_integer_pmf(t, loc_t, st)),
      ll_result = ll, p_home = o$p_home, p_draw = o$p_draw, p_away = o$p_away,
      margin_reg = m, p_home_reg = o$p_home, p_draw_reg = o$p_draw, p_away_reg = o$p_away,
      ll_result_reg = ll
    )))
  }
  stopifnot(!is.null(ot))
  zero_shift <- rep_len(zero_shift, ncol(loc_m))
  r <- v2_basketball_result_probs(loc_m, sm, zero_shift = zero_shift, ot_share = ot_share)
  # The level regulation mass goes to overtime, shared out over the draws in
  # proportion to each draw's own level probability, as the result
  # probabilities share it (v2_basketball_result_probs()).
  zero <- rep(0, ncol(loc_m))
  p0_d <- v2_cdf_draws(zero + 0.5, loc_m, sm) - v2_cdf_draws(zero - 0.5, loc_m, sm)
  s_ot <- sm * sqrt(ot_share)
  l_ot <- loc_m * ot_share
  ot_d <- (v2_cdf_draws(m + 0.5, l_ot, s_ot) - v2_cdf_draws(m - 0.5, l_ot, s_ot)) /
    (1 - (v2_cdf_draws(zero + 0.5, l_ot, s_ot) - v2_cdf_draws(zero - 0.5, l_ot, s_ot)))
  w <- colSums(p0_d)
  p_ot <- ifelse(w > 0, colSums(p0_d * ot_d) / w, colMeans(ot_d))
  reg_part <- ifelse(m == 0, 0, v2_integer_pmf(m, loc_m, sm, zero_shift = zero_shift))
  p_t <- (1 - r$p_draw_reg) * v2_integer_pmf(t, loc_t, st) +
    r$p_draw_reg * v2_integer_pmf(t, loc_t + ot$mean, sqrt(st^2 + ot$sd^2))
  m_reg <- obs$home_score_reg - obs$away_score_reg
  o <- v2_outcome_probs(loc_m, sm, zero_shift = zero_shift)
  base$mean_t <- base$mean_t + r$p_draw_reg * ot$mean
  cbind(base, data.frame(
    ls_margin = log(reg_part + r$p_draw_reg * p_ot),
    ls_total = log(p_t),
    ll_result = log(ifelse(m > 0, r$p_home, r$p_away)),
    p_home = r$p_home, p_draw = 0, p_away = r$p_away,
    margin_reg = m_reg, p_home_reg = o$p_home, p_draw_reg = o$p_draw, p_away_reg = o$p_away,
    ll_result_reg = pick3(m_reg, o)
  ))
}

.hbbb_key <- function(d) paste(format(as.Date(d$match_date)), d$home_team, d$away_team)

#' Score a stored v2 fit against the results as they stand now.
#'
#' Kept apart from the fit so that a cached fit is always scored on today's
#' results: a game scored late, a corrected score or a regulation score that
#' arrived after the first run counts. Fixtures not yet played, and forfeits,
#' are left out.
#'
#' @param fit Output of `hbbb_v2_fit_info()`.
#' @param results The cell's results.
#' @return One row per played fixture: the match keys, `season`, `division`,
#'   `info_date` and the columns of `hbbb_v2_score_matches()`.
#' @noRd
hbbb_v2_score_fit <- function(fit, results) {
  res <- as.data.frame(results)
  res <- res[!is.na(res$home_score) & !is.na(res$away_score), , drop = FALSE]
  res <- res[!.is_forfeit(res, fit$sport), , drop = FALSE]
  at <- match(.hbbb_key(fit$fixtures), .hbbb_key(res))
  j <- which(!is.na(at))
  if (!length(j)) {
    return(NULL)
  }
  obs <- res[at[j], , drop = FALSE]
  if (!"home_score_reg" %in% names(obs)) {
    obs$home_score_reg <- NA_integer_
    obs$away_score_reg <- NA_integer_
  }
  comp <- list(
    loc_m = fit$loc_m[, j, drop = FALSE], loc_t = fit$loc_t[, j, drop = FALSE],
    sigma_m = fit$sigma_m, sigma_t = fit$sigma_t
  )
  scores <- hbbb_v2_score_matches(comp, obs, fit$sport,
    zero_shift = fit$zero_shift[j], ot = fit$ot, ot_share = fit$ot_share
  )
  keys <- obs[, c("match_date", "season", "division", "home_team", "away_team"), drop = FALSE]
  cbind(keys, info_date = fit$info_date %||% as.Date(NA), scores)
}

#' Production's stored forecasts of played matches, scored.
#'
#' A match's forecast is the newest archived fit (`beliefs/archive`) dated
#' strictly before it. Its draws are continuous: a margin's probability is
#' the share of draws within half a point (`v2_draws_pmf()`, half a count
#' added); a basketball final margin sets the draws within half a point of
#' level aside, since a final score cannot be level. The W/D/L split uses the
#' published one: the ±0.5 band for handball, the sign for basketball.
#'
#' @param matches Played matches: `match_date`, `home_team`, `away_team`,
#'   `home_score`, `away_score`.
#' @param lookback_days Oldest fit read, in days before the first match.
#' @return One row per match with a stored forecast: the match keys,
#'   `fit_date`, `lead_days`, `n_draws`, `ls_margin`, `ls_total`, `ll_result`,
#'   `p_home`, `p_draw`, `p_away`, `mean_m`, `mean_t`.
#' @noRd
hbbb_production_forecasts <- function(sport, sex, matches, root = here::here("data"), lookback_days = 60L) {
  dir <- file.path(root, "beliefs", "archive", paste0("sport=", sport), "country=iceland", paste0("sex=", sex))
  parts <- list.files(dir, pattern = "^fit_date=", full.names = TRUE)
  fd <- as.Date(sub("^fit_date=", "", basename(parts)))
  keep <- fd < max(matches$match_date) & fd >= min(matches$match_date) - lookback_days
  parts <- parts[keep]
  fd <- fd[keep]
  want <- .hbbb_key(matches)
  draws <- lapply(seq_along(parts), function(i) {
    a <- as.data.frame(dplyr::collect(arrow::open_dataset(parts[i])))
    a <- a[.hbbb_key(a) %in% want & a$match_date > fd[i], c("match_date", "home_team", "away_team", "home_goals", "away_goals"), drop = FALSE]
    if (nrow(a)) a$fit_date <- fd[i]
    a
  })
  draws <- do.call(rbind, draws)
  if (is.null(draws) || !nrow(draws)) {
    return(NULL)
  }
  draws$k <- .hbbb_key(draws)
  newest <- tapply(as.numeric(draws$fit_date), draws$k, max)
  draws <- draws[as.numeric(draws$fit_date) == newest[draws$k], , drop = FALSE]
  basketball <- identical(sport, "basketball")
  rows <- lapply(split(draws, draws$k), function(d) {
    obs <- matches[match(d$k[1], want), ]
    diff <- d$home_goals - d$away_goals
    tot <- d$home_goals + d$away_goals
    m <- obs$home_score - obs$away_score
    t <- obs$home_score + obs$away_score
    band <- if (basketball) 0 else 0.5
    p_home <- mean(diff > band)
    p_away <- mean(diff < -band)
    p_draw <- 1 - p_home - p_away
    data.frame(
      match_date = obs$match_date, home_team = obs$home_team, away_team = obs$away_team,
      fit_date = d$fit_date[1], lead_days = as.numeric(obs$match_date - d$fit_date[1]), n_draws = nrow(d),
      ls_margin = log(v2_draws_pmf(diff, m, ties = !basketball)),
      ls_total = log((sum(abs(tot - t) < 0.5) + 0.5) / (nrow(d) + 1)),
      ll_result = log(if (m > 0) p_home else if (m < 0) p_away else p_draw),
      p_home = p_home, p_draw = p_draw, p_away = p_away,
      mean_m = mean(diff), mean_t = mean(tot)
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' The last day of results each of production's fits had seen.
#'
#' A fit dated D trains on the results dated up to D, but which of D's games
#' it saw depends on the hour it ran: a morning fit saw none of them, a fit
#' made after the evening scrape saw them all. Its diagnostics row says how
#' many matches it trained on (`n_obs`), and that count is compared with the
#' matches it would train on to D - 1 and to D. The day is D only when the fit
#' had every one of D's games. A fit that had only some of them, or has no
#' count, gets D - 1, so v2 never has a game of D that production lacked.
#'
#' WHY: with D - 1 for every fit, v2 would forecast from a day's results less
#' than production whenever the fit ran late, as many have since December
#' 2026.
#'
#' @param fit_dates Production's fit dates.
#' @param league League config (`sport`, `country`, `training_filter`).
#' @param results The cell's results.
#' @return Date vector, one per element of `fit_dates`.
#' @noRd
hbbb_production_info_dates <- function(fit_dates, league, sex, results, root = here::here("data")) {
  fit_dates <- as.Date(fit_dates)
  results <- as.data.frame(results)
  results <- results[!is.na(results$home_score) & !is.na(results$away_score), , drop = FALSE]
  trained_to <- function(d) nrow(model_training_results(results, league, end_date = d))
  dir <- file.path(
    root, "beliefs", "diagnostics", paste0("sport=", league$sport),
    paste0("country=", league$country), paste0("sex=", sex)
  )
  saw_all_of <- function(d) {
    part <- file.path(dir, paste0("fit_date=", format(d)))
    if (!dir.exists(part)) {
      return(FALSE)
    }
    n_obs <- as.data.frame(dplyr::collect(arrow::open_dataset(part)))$n_obs
    n_day <- trained_to(d)
    length(n_obs) == 1L && !is.na(n_obs) && n_day > trained_to(d - 1L) && n_obs >= n_day
  }
  u <- unique(fit_dates)
  saw <- vapply(seq_along(u), function(i) saw_all_of(u[i]), logical(1))
  fit_dates - ifelse(saw[match(fit_dates, u)], 0, 1)
}

#' Which v2 fits to make: one per information date of production's forecasts.
#'
#' @param prod Output of `hbbb_production_forecasts()`, with the `info_date`
#'   of each forecast's fit (`hbbb_production_info_dates()`).
#' @return `list(info_date, fixtures)`: the information dates in order, and
#'   for each the fixtures (`match_date`, `home_team`, `away_team`) to
#'   forecast from it.
#' @noRd
hbbb_scorecard_plan <- function(prod) {
  info <- as.Date(prod$info_date)
  dates <- sort(unique(info))
  list(
    info_date = dates,
    fixtures = lapply(dates, function(d) {
      f <- prod[info == d, c("match_date", "home_team", "away_team"), drop = FALSE]
      rownames(f) <- NULL
      f
    })
  )
}

#' Inputs of a v2 fit at an information date: `prepare_data()` and the spec on
#' the results dated up to `info_date`, and the given fixtures' columns among
#' the prediction rows (`j`; fixtures the fit cannot forecast, a team with no
#' result yet, are dropped). `opts` replaces the frozen specification's
#' options (`hbbb_v2_options()`), as basketball's static form does
#' (`hbbb_v2_static_options()`).
#' @noRd
hbbb_v2_info_inputs <- function(league, sex, info_date, fixtures, root = here::here("data"), opts = NULL) {
  info_date <- as.Date(info_date)
  horizon <- max(1L, as.integer(max(as.Date(fixtures$match_date)) - info_date))
  prep <- prepare_data(league, sex, end_date = info_date, root = root, schedule_horizon_days = horizon)
  spec <- hbbb_v2_spec(prep, league, sex,
    end_date = info_date, root = root,
    opts = opts %||% hbbb_v2_options(league$sport, sex)
  )
  j <- match(.hbbb_key(fixtures), .hbbb_key(prep$pred_d))
  keep <- !is.na(j)
  list(
    prep = prep, spec = spec, info_date = info_date, j = j[keep],
    fixtures = as.data.frame(fixtures)[keep, c("match_date", "home_team", "away_team"), drop = FALSE]
  )
}

#' Cache key of a v2 fit: its exact inputs (the model's index data and
#' responses, the options, the overtime summary, the fixtures), the draw
#' count, the seed, the previous fit's sds (the gate's jump check), the code
#' of the fitting and composing files and the R-INLA version. The fixtures are
#' sorted, so their order does not matter.
#' @noRd
hbbb_v2_fit_key <- function(inputs, n_draws, seed, previous_sd, int_strategy = "auto") {
  code <- unname(tools::md5sum(here::here("R", c(
    "model-v2-hbbb.R", "v2-margin-total-inla.R", "v2-margin-total-predict.R",
    "v2-margin-total-data.R", "v2-margin-total-adapter.R"
  ))))
  inla <- if (requireNamespace("INLA", quietly = TRUE)) as.character(utils::packageVersion("INLA")) else NA_character_
  rlang::hash(.hbbb_canon(list(
    HBBB_V2_VERSION, inputs$spec$v, inputs$spec$y, inputs$spec$opts, inputs$spec$ot,
    sort(inputs$j), as.integer(n_draws), as.integer(seed), previous_sd, int_strategy, code, inla
  )))
}

# WHY: rlang::hash() hashes R's serialisation, and two identical() vectors can
# serialise differently (a compact 1:6 or a sorted wrapper against a plain
# vector), which made the key move with the order the fixtures came in. Plain
# text, numbers at full precision and names kept, is what gets hashed.
.hbbb_canon <- function(x) {
  if (is.list(x)) {
    return(lapply(x, .hbbb_canon))
  }
  if (is.null(x)) {
    return("NULL")
  }
  v <- if (is.double(x) && !inherits(x, "Date")) sprintf("%.17g", x) else paste0(x)
  if (!is.null(names(x))) v <- paste0(names(x), "=", v)
  paste0(class(x)[1], ":", v)
}

#' A v2 fit at an information date, as the production engine fits it.
#'
#' Runs the production gate and records it rather than aborting: the
#' scorecard counts what production would have refused.
#'
#' @param inputs Output of `hbbb_v2_info_inputs()`.
#' @return A list the scorer reads (`hbbb_v2_score_fit()`): `sport`,
#'   `info_date`, `fixtures`, `loc_m`, `loc_t` (draws by fixtures), `sigma_m`,
#'   `sigma_t`, `zero_shift`, `ot`, `ot_share`, and the record: `gate`,
#'   `hyper_sd`, `mode_status`, `zero_shift_table`.
#' @noRd
hbbb_v2_fit_info <- function(inputs, sport, n_draws = 4000L, seed = 1L, previous_sd = NULL,
                             int_strategy = "auto") {
  spec <- inputs$spec
  fits <- hbbb_v2_fit_halves(spec, sport, n_draws = n_draws, seed = seed, int_strategy = int_strategy)
  gate <- hbbb_v2_gate(fits, spec, sport, previous_sd = previous_sd)
  shift <- hbbb_v2_zero_shift(fits$margin, spec)
  comp <- hbbb_v2_pair(fits, spec, seed = seed)
  j <- inputs$j
  list(
    sport = sport, info_date = inputs$info_date, fixtures = inputs$fixtures,
    loc_m = comp$loc_m[, j, drop = FALSE], loc_t = comp$loc_t[, j, drop = FALSE],
    sigma_m = comp$sigma_m, sigma_t = comp$sigma_t, zero_shift = shift$per_fixture[j],
    ot = spec$ot, ot_share = spec$opts$ot_share,
    gate = gate, hyper_sd = hbbb_v2_hyper_sd(fits),
    mode_status = c(margin = fits$margin$mode_status, total = fits$total$mode_status),
    zero_shift_table = shift$table
  )
}

.hbbb_groups <- function(x) {
  sports <- sort(unique(x$sport))
  c(
    split(seq_len(nrow(x)), paste(x$sport, x$sex), drop = TRUE),
    stats::setNames(lapply(sports, function(s) which(x$sport == s)), paste0(sports, ", both sexes"))
  )
}

.hbbb_se <- function(d, x, ix) {
  cluster_se_team_season(d, paste(x$home_team[ix], x$season[ix]), paste(x$away_team[ix], x$season[ix]))
}

#' v2 against production, per match, in each sex and pooled per sport.
#'
#' @param x One row per match with both forecasts: `sport`, `sex`, `season`,
#'   `home_team`, `away_team` and `v2_` / `prod_` columns `ls_margin`,
#'   `ls_total`, `ll_result`.
#' @return Data frame: `group`, `sport`, `measure`, `n`, `v2`, `production`,
#'   `diff` (v2 minus production; positive favours v2), `se` (clustered by
#'   team-season), `se_iid`.
#' @noRd
hbbb_scorecard_compare <- function(x) {
  measures <- c("margin log score" = "ls_margin", "total log score" = "ls_total", "result log likelihood" = "ll_result")
  groups <- .hbbb_groups(x)
  rows <- list()
  for (g in names(groups)) {
    ix <- groups[[g]]
    for (lab in names(measures)) {
      v <- x[[paste0("v2_", measures[[lab]])]][ix]
      p <- x[[paste0("prod_", measures[[lab]])]][ix]
      d <- v - p
      rows[[length(rows) + 1L]] <- data.frame(
        group = g, sport = x$sport[ix[1]], measure = lab, n = length(ix),
        v2 = mean(v), production = mean(p), diff = mean(d), se = .hbbb_se(d, x, ix),
        se_iid = stats::sd(d) / sqrt(length(d))
      )
    }
  }
  do.call(rbind, rows)
}

#' Each forecaster's mean expected home margin against the observed one, and
#' the root mean square errors of the expected margin and total.
#' @noRd
hbbb_scorecard_accuracy <- function(x) {
  groups <- .hbbb_groups(x)
  rmse <- function(a, b) sqrt(mean((a - b)^2))
  do.call(rbind, lapply(names(groups), function(g) {
    ix <- groups[[g]]
    data.frame(
      group = g, n = length(ix),
      mean_m_prod = mean(x$prod_mean_m[ix]), mean_m_v2 = mean(x$v2_mean_m[ix]), mean_m_obs = mean(x$margin[ix]),
      rmse_m_prod = rmse(x$margin[ix], x$prod_mean_m[ix]), rmse_m_v2 = rmse(x$margin[ix], x$v2_mean_m[ix]),
      rmse_t_prod = rmse(x$total[ix], x$prod_mean_t[ix]), rmse_t_v2 = rmse(x$total[ix], x$v2_mean_t[ix])
    )
  }))
}

#' The scorecard's gate, per sport (both sexes pooled).
#'
#' @param cmp Output of `hbbb_scorecard_compare()`.
#' @param x The scored matches: `sport`, `season`, `home_team`, `away_team`,
#'   `margin` (observed) and `v2_mean_m`.
#' @param fits One row per v2 fit: `sport`, `gate` (`TRUE`, `FALSE`, or `NA`
#'   for a fit that failed outright).
#' @return Data frame: `sport`, `n`, `bias` (expected minus observed), `bias_se`,
#'   `passed`, `reasons`.
#' @noRd
hbbb_scorecard_gate <- function(cmp, x, fits, rules = HBBB_SCORECARD_GATE) {
  sports <- sort(unique(c(x$sport, fits$sport)))
  out <- lapply(sports, function(sp) {
    xs <- x[x$sport == sp, , drop = FALSE]
    n <- nrow(xs)
    reasons <- character()
    if (n < rules$min_matches) {
      reasons <- c(reasons, sprintf("%d scored matches, fewer than %d", n, rules$min_matches))
    }
    fs <- fits[fits$sport == sp, , drop = FALSE]
    failed <- sum(!(fs$gate %in% TRUE))
    if (failed > 0L) {
      reasons <- c(reasons, sprintf("%d of %d v2 fits failed the production gate", failed, nrow(fs)))
    }
    pooled <- cmp[cmp$group == paste0(sp, ", both sexes"), , drop = FALSE]
    for (lab in c("margin log score", "total log score")) {
      r <- pooled[pooled$measure == lab, , drop = FALSE]
      if (!nrow(r) || !is.finite(r$se)) {
        reasons <- c(reasons, sprintf("%s: no standard error against production", lab))
      } else if (r$diff < -rules$worse_se * r$se) {
        reasons <- c(reasons, sprintf(
          "%s: v2 minus production %+.4f (se %.4f), worse than production by more than one standard error",
          lab, r$diff, r$se
        ))
      }
    }
    bias <- NA_real_
    bias_se <- NA_real_
    if (n > 0L) {
      err <- xs$v2_mean_m - xs$margin
      bias <- mean(err)
      bias_se <- .hbbb_se(err, xs, seq_len(n))
      if (!is.finite(bias_se) || abs(bias) > rules$bias_se * bias_se) {
        reasons <- c(reasons, sprintf(
          "mean expected home margin %.2f against %.2f observed: off by %+.2f (se %.2f), more than one standard error",
          mean(xs$v2_mean_m), mean(xs$margin), bias, bias_se
        ))
      }
    }
    data.frame(sport = sp, n = n, bias = bias, bias_se = bias_se, passed = length(reasons) == 0L, reasons = paste(reasons, collapse = "; "))
  })
  do.call(rbind, out)
}

#' Basketball's static form: the frozen specification without the
#' within-season term (each team's strength constant within a season), all
#' else equal: the other side of the within-season test
#' (`hbbb_within_term_compare()`).
#' @noRd
hbbb_v2_static_options <- function(sex) {
  opts <- hbbb_v2_options("basketball", sex)
  opts$within <- "none"
  opts
}

#' The rule applied to basketball's within-season term: no pooled
#' score counts against the term (none of the three pooled differences is
#' negative), and at least one improves by more than `min_z` standard errors.
#' @noRd
HBBB_WITHIN_TERM_RULE <- list(min_z = 2)

#' The within-season term against the static form, per match.
#'
#' The within-season AR(1) was chosen on a gain of 2.21 standard errors that
#' treated matches as independent. Here both forms are fitted on the same
#' information for every scored match since the shadow period began, matches
#' that choice never saw, and compared with standard errors clustered by
#' team-season: the margin and total log scores and the regulation-time
#' result log likelihood (matches without a regulation score leave that
#' measure only).
#'
#' @param x One row per match scored by both forms: `sex`, `season`,
#'   `division`, `home_team`, `away_team` and `ar1_` / `static_` columns
#'   `ls_margin`, `ls_total`, `ll_result_reg`.
#' @return Data frame: `group` (each sex, each division and `"basketball,
#'   both sexes"`), `measure`, `n`, `ar1`, `static`, `diff` (term minus static;
#'   positive favours the term), `se` (clustered by team-season), `se_iid`,
#'   `z` (`diff / se`), `z_iid`.
#' @noRd
hbbb_within_term_compare <- function(x) {
  measures <- c(
    "margin log score" = "ls_margin", "total log score" = "ls_total",
    "regulation result log likelihood" = "ll_result_reg"
  )
  groups <- c(
    split(seq_len(nrow(x)), paste("basketball", x$sex), drop = TRUE),
    split(seq_len(nrow(x)), paste("basketball", x$division), drop = TRUE),
    list("basketball, both sexes" = seq_len(nrow(x)))
  )
  rows <- list()
  for (g in names(groups)) {
    for (lab in names(measures)) {
      a <- x[[paste0("ar1_", measures[[lab]])]][groups[[g]]]
      b <- x[[paste0("static_", measures[[lab]])]][groups[[g]]]
      ix <- groups[[g]][is.finite(a) & is.finite(b)]
      a <- x[[paste0("ar1_", measures[[lab]])]][ix]
      b <- x[[paste0("static_", measures[[lab]])]][ix]
      d <- a - b
      n <- length(d)
      se <- if (n > 1L) .hbbb_se(d, x, ix) else NA_real_
      se_iid <- if (n > 1L) stats::sd(d) / sqrt(n) else NA_real_
      rows[[length(rows) + 1L]] <- data.frame(
        group = g, measure = lab, n = n,
        ar1 = if (n) mean(a) else NA_real_, static = if (n) mean(b) else NA_real_,
        diff = if (n) mean(d) else NA_real_, se = se, se_iid = se_iid,
        z = if (n) mean(d) / se else NA_real_, z_iid = if (n) mean(d) / se_iid else NA_real_
      )
    }
  }
  do.call(rbind, rows)
}

#' The rule on the pooled comparison, with clustered and with iid
#' standard errors.
#'
#' @param cmp Output of `hbbb_within_term_compare()`.
#' @return Data frame, one row per kind of standard error (`"team-season
#'   clustered"`, `"independent matches"`): `against` (measures whose pooled
#'   difference is negative), `best_measure`, `best_z`, `passed`.
#' @noRd
hbbb_within_term_rule <- function(cmp, rule = HBBB_WITHIN_TERM_RULE) {
  pooled <- cmp[cmp$group == "basketball, both sexes", , drop = FALSE]
  one <- function(kind, z) {
    against <- pooled$measure[is.finite(pooled$diff) & pooled$diff < 0]
    ok <- is.finite(z)
    best <- if (any(ok)) which.max(ifelse(ok, z, -Inf)) else NA_integer_
    data.frame(
      se = kind, against = paste(against, collapse = "; "),
      best_measure = if (is.na(best)) NA_character_ else pooled$measure[best],
      best_z = if (is.na(best)) NA_real_ else z[best],
      passed = !is.na(best) && length(against) == 0L && z[best] > rule$min_z
    )
  }
  rbind(one("team-season clustered", pooled$z), one("independent matches", pooled$z_iid))
}

#' The within-season test's section of the note, as markdown lines.
#'
#' @param within `list(cmp, rule, fits)`: `hbbb_within_term_compare()`,
#'   `hbbb_within_term_rule()` and one row per static fit (`gate`).
#' @noRd
hbbb_within_term_note <- function(within) {
  head <- c(
    "## Basketball's within-season term",
    "",
    paste(
      "v2 basketball with its within-season term (AR(1), the frozen specification)",
      "against the static form (strength constant within a season, all else equal), both fitted on the same information,",
      "on matches played after the term was chosen. Positive differences favour the term.",
      "The rule: no pooled score counts against the term, and one improves by more than",
      sprintf("%g standard errors (the term was chosen on 2.21, with independent-match errors over 1,211 matches).", HBBB_WITHIN_TERM_RULE$min_z),
      "This informs the term only: nothing published depends on it, and the scorecard's gate does not read it."
    ),
    ""
  )
  cmp <- within$cmp
  if (is.null(cmp) || !nrow(cmp)) {
    return(c(head, "No basketball match was scored by both forms.", ""))
  }
  f4 <- function(x) ifelse(is.finite(x), formatC(x, format = "f", digits = 4), "n/a")
  f2 <- function(x) ifelse(is.finite(x), formatC(x, format = "f", digits = 2), "n/a")
  cell <- function(g, lab) {
    r <- cmp[cmp$group == g & cmp$measure == lab, ]
    if (!nrow(r) || !r$n) {
      return("n/a")
    }
    sprintf("%s ± %s (z %s)", ifelse(is.finite(r$diff), sprintf("%+.4f", r$diff), "n/a"), f4(r$se), f2(r$z))
  }
  groups <- unique(cmp$group)
  n <- vapply(groups, function(g) max(cmp$n[cmp$group == g]), integer(1))
  rule <- within$rule
  fits <- within$fits
  c(
    head,
    "| Group | Matches | Margin log score: term - static | Total log score | Regulation result log likelihood |",
    "|---|---|---|---|---|",
    sprintf(
      "| %s | %d | %s | %s | %s |", groups, n,
      vapply(groups, cell, character(1), lab = "margin log score"),
      vapply(groups, cell, character(1), lab = "total log score"),
      vapply(groups, cell, character(1), lab = "regulation result log likelihood")
    ),
    "",
    "| Standard errors | Pooled scores against the term | Best gain | Rule met |",
    "|---|---|---|---|",
    sprintf(
      "| %s | %s | %s | %s |", rule$se, ifelse(nzchar(rule$against), rule$against, "none"),
      ifelse(is.na(rule$best_measure), "n/a", sprintf("%s, z %s", rule$best_measure, f2(rule$best_z))), rule$passed
    ),
    "",
    sprintf(
      "%d static fits: %d passed the production gate. A match is compared only where both forms' fits passed; `within_term.csv` has every group and both kinds of standard error, `within_fits.csv` each static fit.",
      if (is.null(fits)) 0L else nrow(fits), if (is.null(fits)) 0L else sum(fits$gate %in% TRUE)
    ),
    ""
  )
}

#' The scorecard's note, as markdown lines.
#'
#' @param meta `list(from, to, commit, n_draws, minutes)`.
#' @param fits One row per v2 fit (`gate`).
#' @param paired The scored matches with `prod_lead_days`.
#' @param within The within-season test (`hbbb_within_term_note()`), or
#'   `NULL` to leave its section out.
#' @noRd
hbbb_scorecard_note <- function(meta, gate, cmp, accuracy, fits, paired, within = NULL) {
  f2 <- function(x) formatC(x, format = "f", digits = 2)
  f4 <- function(x) formatC(x, format = "f", digits = 4)
  pm <- function(d, se) paste0(sprintf("%+.4f", d), " ± ", ifelse(is.finite(se), f4(se), "n/a"))
  lines <- c(
    sprintf("# Handball and basketball v2: scorecard, %s to %s", format(meta$from), format(meta$to)),
    "",
    sprintf(
      "Run %s UTC at commit %s with %d draws; %d v2 fits, %.0f minutes of computing (cached fits are not refitted).",
      format(Sys.time(), tz = "UTC", "%Y-%m-%d %H:%M"), meta$commit, as.integer(meta$n_draws), nrow(fits), meta$minutes
    ),
    "",
    paste(
      "A match is scored where production has a stored forecast of it (its newest fit dated before the match).",
      "v2 is fitted, with its frozen specification, on the results that fit had seen: to the day before the fit's date,",
      "or to that date itself when the fit had all of the day's games. Positive differences favour v2.",
      "Standard errors are clustered by team-season (every two matches sharing a team-season, on either side); the iid ones are in `comparison.csv`."
    ),
    "",
    "## Gate",
    "",
    "| Sport | Scored matches | Mean expected minus observed home margin (se) | Passed | Why not |",
    "|---|---|---|---|---|",
    sprintf(
      "| %s | %d | %s (%s) | %s | %s |", gate$sport, gate$n, ifelse(is.finite(gate$bias), sprintf("%+.2f", gate$bias), "n/a"),
      ifelse(is.finite(gate$bias_se), f2(gate$bias_se), "n/a"), gate$passed, gate$reasons
    ),
    "",
    "## Against production's stored forecasts",
    ""
  )
  if (is.null(cmp) || !nrow(cmp)) {
    lines <- c(lines, "No match had a stored production forecast.", "")
  } else {
    cell <- function(g, lab) {
      r <- cmp[cmp$group == g & cmp$measure == lab, ]
      pm(r$diff, r$se)
    }
    groups <- unique(cmp$group)
    n <- vapply(groups, function(g) cmp$n[cmp$group == g][1], integer(1))
    lines <- c(
      lines,
      "| Group | Matches | Margin log score: v2 − production | Total log score | Result log likelihood |",
      "|---|---|---|---|---|",
      sprintf(
        "| %s | %d | %s | %s | %s |", groups, n,
        vapply(groups, cell, character(1), lab = "margin log score"),
        vapply(groups, cell, character(1), lab = "total log score"),
        vapply(groups, cell, character(1), lab = "result log likelihood")
      ),
      "",
      "| Group | Mean expected margin: production / v2 / observed | Margin RMSE: production / v2 | Total RMSE: production / v2 |",
      "|---|---|---|---|",
      sprintf(
        "| %s | %s / %s / %s | %s / %s | %s / %s |", accuracy$group,
        f2(accuracy$mean_m_prod), f2(accuracy$mean_m_v2), f2(accuracy$mean_m_obs),
        f2(accuracy$rmse_m_prod), f2(accuracy$rmse_m_v2), f2(accuracy$rmse_t_prod), f2(accuracy$rmse_t_v2)
      ),
      "",
      sprintf("Production's forecast was %s days old at the median; v2 had the same information.", format(stats::median(paired$prod_lead_days))),
      ""
    )
  }
  if (!is.null(within)) lines <- c(lines, hbbb_within_term_note(within))
  c(
    lines, "## Fits", "",
    sprintf(
      "%d v2 fits: %d passed the production gate, %d did not, %d failed outright. Forecasts from a fit that did not pass are not scored (production would not have published them); `fits.csv` lists each fit's breaches.",
      nrow(fits), sum(fits$gate %in% TRUE), sum(fits$gate %in% FALSE), sum(is.na(fits$gate))
    ),
    ""
  )
}

#' One cell's part of the scorecard: the v2 fits, and every match scored.
#'
#' The slow part, one cell (sport and sex) at a time so that the cells can run
#' on separate machines. Fits are kept in `cache_dir`, keyed on their exact
#' inputs and code; scores are always computed from the current results, so a
#' late or corrected result counts on the next run. A failed fit is not kept,
#' so a passing problem is retried next time.
#'
#' @param from,to First and last match day scored.
#' @param cache_dir Folder of kept fits.
#' @param max_dates Fit only the newest this many information dates (a smoke
#'   test), or `Inf`.
#' @param deadline `POSIXct` after which no new fit is started, or `NULL`.
#' @return A list the combiner reads (`hbbb_scorecard_combine()`): `sport`,
#'   `sex`, `from`, `to`, `n_draws`, `complete` (`FALSE` when the deadline
#'   stopped it), `minutes`, `n_unpaired`, `info` (the information dates and
#'   whether the fit's own day was included), and the data frames `paired`,
#'   `fits`, `within`, `within_fits` (`NULL` when empty).
#' @noRd
hbbb_scorecard_cell <- function(league, sex, from, to, cache_dir, root = here::here("data"),
                                n_draws = 4000L, seed = 1L, max_dates = Inf, deadline = NULL) {
  t_start <- Sys.time()
  sport <- league$sport
  out <- list(
    sport = sport, sex = sex, from = from, to = to, n_draws = as.integer(n_draws),
    complete = TRUE, minutes = 0, n_unpaired = 0L, info = NULL,
    paired = NULL, fits = NULL, within = NULL, within_fits = NULL
  )
  res <- as.data.frame(read_table("results", root = root, filter = list(sport = sport, country = league$country, sex = sex)))
  played <- res[!is.na(res$home_score) & !is.na(res$away_score) & res$match_date >= from & res$match_date <= to, , drop = FALSE]
  played <- played[!.is_forfeit(played, sport), , drop = FALSE]
  cli::cli_h2("{sport} {sex}: {nrow(played)} played match{?es}")
  if (!nrow(played)) {
    return(out)
  }
  prod <- hbbb_production_forecasts(sport, sex, played, root = root)
  out$n_unpaired <- nrow(played) - (if (is.null(prod)) 0L else nrow(prod))
  if (is.null(prod)) {
    return(out)
  }
  prod$info_date <- hbbb_production_info_dates(prod$fit_date, league, sex, res, root = root)
  plan <- hbbb_scorecard_plan(prod)
  use <- utils::tail(seq_along(plan$info_date), max_dates)
  cli::cli_alert_info("{length(use)} information date{?s} of {length(plan$info_date)}")

  # One fit through the cache, with its row of the fits' log.
  fit_at <- function(info, fixtures, form, previous_sd) {
    opts <- if (form == "static") hbbb_v2_static_options(sex)
    inp <- hbbb_v2_info_inputs(league, sex, info, fixtures, root = root, opts = opts)
    if (!length(inp$j)) {
      return(NULL)
    }
    ck <- hbbb_v2_fit_key(inp, n_draws = n_draws, seed = seed, previous_sd = previous_sd)
    file <- file.path(cache_dir, sprintf("%s-%s-%s-%s-%s.rds", sport, sex, form, format(info), substr(ck, 1, 16)))
    t0 <- Sys.time()
    fit <- if (file.exists(file)) {
      readRDS(file)
    } else {
      f <- tryCatch(
        suppressMessages(hbbb_v2_fit_info(inp, sport, n_draws = n_draws, seed = seed, previous_sd = previous_sd)),
        error = function(e) structure(list(message = conditionMessage(e)), class = "fit_error")
      )
      if (!inherits(f, "fit_error")) {
        # Renamed into place, so a stopped run never leaves half a file.
        saveRDS(f, paste0(file, ".part"))
        file.rename(paste0(file, ".part"), file)
      }
      f
    }
    failed <- inherits(fit, "fit_error")
    log <- data.frame(
      sport = sport, sex = sex, info_date = info, fixtures = length(inp$j),
      gate = if (failed) NA else isTRUE(fit$gate$passed),
      breaches = if (failed) paste("fit failed:", fit$message) else paste(fit$gate$breaches, collapse = "; "),
      seconds = as.numeric(difftime(Sys.time(), t0, units = "secs"))
    )
    cli::cli_alert_info("{format(info)} {form}: {round(log$seconds)} s, {if (isTRUE(log$gate)) 'passed' else 'not passed'}")
    list(fit = fit, log = log)
  }

  # As on the daily path: the next fit's jump check follows the last fit that
  # passed, and a fit that did not pass publishes nothing, so is not scored.
  previous <- list(frozen = NULL, static = NULL)
  rows <- list(fits = list(), v2 = list(), within = list(), within_fits = list())
  for (i in use) {
    if (!is.null(deadline) && Sys.time() > deadline) {
      out$complete <- FALSE
      cli::cli_alert_warning("Out of time before {format(plan$info_date[i])}; the fits made so far are kept.")
      break
    }
    a <- fit_at(plan$info_date[i], plan$fixtures[[i]], "frozen", previous$frozen)
    if (is.null(a)) next
    rows$fits[[length(rows$fits) + 1L]] <- a$log
    if (!isTRUE(a$log$gate)) next
    previous$frozen <- a$fit$hyper_sd
    s <- hbbb_v2_score_fit(a$fit, res)
    if (is.null(s)) next
    rows$v2[[length(rows$v2) + 1L]] <- s
    if (sport != "basketball") next
    b <- fit_at(plan$info_date[i], plan$fixtures[[i]], "static", previous$static)
    rows$within_fits[[length(rows$within_fits) + 1L]] <- b$log
    if (!isTRUE(b$log$gate)) next
    previous$static <- b$fit$hyper_sd
    rows$within[[length(rows$within) + 1L]] <- hbbb_within_pair(s, hbbb_v2_score_fit(b$fit, res), sex)
  }

  out$info <- unique(prod[prod$info_date %in% plan$info_date[use], c("fit_date", "info_date")])
  out$fits <- do.call(rbind, rows$fits)
  out$within <- do.call(rbind, rows$within)
  out$within_fits <- do.call(rbind, rows$within_fits)
  if (length(rows$v2)) out$paired <- hbbb_scorecard_pair(do.call(rbind, rows$v2), prod, sport, sex)
  out$minutes <- as.numeric(difftime(Sys.time(), t_start, units = "mins"))
  out
}

#' v2's scores beside production's, one row per match, prefixed `v2_` and
#' `prod_`.
#' @noRd
hbbb_scorecard_pair <- function(v2, prod, sport, sex) {
  keys <- c("match_date", "home_team", "away_team")
  scores <- c("ls_margin", "ls_total", "ll_result", "mean_m", "mean_t", "p_home", "p_draw", "p_away")
  v2$sport <- sport
  v2$sex <- sex
  names(v2)[match(scores, names(v2))] <- paste0("v2_", scores)
  p <- prod[, c(keys, "fit_date", "lead_days", scores)]
  names(p)[-(1:3)] <- paste0("prod_", names(p)[-(1:3)])
  merge(v2, p, by = keys)
}

#' One row per match both basketball forms scored: the keys and each form's
#' scores, prefixed `ar1_` and `static_`.
#' @noRd
hbbb_within_pair <- function(ar1, static, sex) {
  keys <- c("match_date", "home_team", "away_team")
  cols <- c("ls_margin", "ls_total", "ll_result_reg")
  a <- ar1[, c(keys, "season", "division", cols)]
  b <- static[, c(keys, cols)]
  names(a)[match(cols, names(a))] <- paste0("ar1_", cols)
  names(b)[match(cols, names(b))] <- paste0("static_", cols)
  out <- merge(a, b, by = keys)
  out$sex <- rep(sex, nrow(out))
  out
}

#' The scorecard from its cells' parts, written to `out_dir`.
#'
#' Writes `scorecard.md` and its CSV tables. Refuses parts that do not belong
#' together (another window or draw count, a cell twice), a part its deadline
#' cut short and a missing cell: a report on part of the matches would read as
#' the whole.
#'
#' @param parts List of `hbbb_scorecard_cell()` outputs.
#' @param cells Expected cells, `"<sport>-<sex>"`.
#' @param commit Commit the parts were computed at.
#' @return The folder, invisibly.
#' @noRd
hbbb_scorecard_combine <- function(parts, cells, out_dir, commit) {
  got <- vapply(parts, function(p) paste0(p$sport, "-", p$sex), character(1))
  if (anyDuplicated(got) || !setequal(got, cells)) {
    stop("The scorecard needs one part per cell (", paste(cells, collapse = ", "), "), got: ",
      paste(got, collapse = ", "),
      call. = FALSE
    )
  }
  cut_short <- !vapply(parts, function(p) isTRUE(p$complete), logical(1))
  if (any(cut_short)) stop("Not finished: ", paste(got[cut_short], collapse = ", "), call. = FALSE)
  window <- unique(lapply(parts, function(p) list(format(p$from), format(p$to), p$n_draws)))
  if (length(window) != 1L) stop("The parts cover different windows or draw counts.", call. = FALSE)

  stack <- function(nm) do.call(rbind, lapply(parts, `[[`, nm))
  paired <- stack("paired")
  if (is.null(paired) || !nrow(paired)) stop("No match was scored.", call. = FALSE)
  fits <- stack("fits")
  cmp <- hbbb_scorecard_compare(paired)
  accuracy <- hbbb_scorecard_accuracy(paired)
  gate <- hbbb_scorecard_gate(cmp, paired, fits)
  within_x <- stack("within")
  within <- list(cmp = if (!is.null(within_x)) hbbb_within_term_compare(within_x), fits = stack("within_fits"))
  within$rule <- if (!is.null(within$cmp)) hbbb_within_term_rule(within$cmp)
  meta <- list(
    from = parts[[1]]$from, to = parts[[1]]$to, n_draws = parts[[1]]$n_draws, commit = commit,
    minutes = sum(vapply(parts, `[[`, numeric(1), "minutes"))
  )

  info <- stack("info")
  footer <- c(
    sprintf(
      "Of production's %d fits behind these forecasts, %d had seen all of their own day's games; v2 was given them too.",
      nrow(info), sum(info$info_date == info$fit_date)
    ), "",
    sprintf(
      "%d played matches in the window had no stored production forecast and are not scored.",
      sum(vapply(parts, `[[`, integer(1), "n_unpaired"))
    ), ""
  )
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  tables <- list(
    paired_scores = paired, comparison = cmp, accuracy = accuracy, gate = gate, fits = fits,
    within_term = within$cmp, within_fits = within$fits
  )
  for (nm in names(tables)) {
    if (!is.null(tables[[nm]])) utils::write.csv(tables[[nm]], file.path(out_dir, paste0(nm, ".csv")), row.names = FALSE)
  }
  note <- hbbb_scorecard_note(meta, gate = gate, cmp = cmp, accuracy = accuracy, fits = fits, paired = paired, within = within)
  writeLines(c(note, footer), file.path(out_dir, "scorecard.md"))
  invisible(out_dir)
}
