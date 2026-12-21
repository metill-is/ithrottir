#!/usr/bin/env Rscript
# scripts/hbbb_v2_scorecard.R --
# The handball / basketball v2 scorecard: every match production forecast since
# 17 November 2026, scored by production's stored forecast and by v2 fitted on
# the same information (R/hbbb-v2-scorecard.R). Run monthly by
# .github/workflows/hbbb-scorecard.yml, one job per cell and one that puts the
# parts together. Writes nothing under data/.
#
# Usage:
#   Rscript scripts/state_restore.R --stores archive,diagnostics --scope all
#   Rscript scripts/hbbb_v2_scorecard.R --cell handball-male --to 2026-12-20 \
#     --parts DIR --cache DIR
#   Rscript scripts/hbbb_v2_scorecard.R --combine --parts DIR --out DIR
#   Options (--key value or --key=value; anything else is an error):
#     --cell S-X          compute one cell's part (handball-male, ...)
#     --combine           write the scorecard from the four parts
#     --parts D           folder of the parts (<cell>.rds)
#     --cache D           folder of kept fits, reused when a fit's inputs and
#                         code are unchanged
#     --out D             the scorecard's folder
#     --from D, --to D    match days scored (default: 2026-11-17 to yesterday)
#     --draws N           draws per fit (default 4000)
#     --max-dates N       only the newest N information dates (a smoke test)
#     --max-minutes N     start no fit after this long; the part is then
#                         incomplete and the exit status 1, and a rerun with
#                         the same cache goes on from there

invisible(Sys.setlocale("LC_ALL", "en_US.UTF-8"))
options(width = 150, warn = 1)
suppressPackageStartupMessages(devtools::load_all(here::here(), quiet = TRUE))

cells <- c("handball-male", "handball-female", "basketball-male", "basketball-female")
opt <- state_parse_cli(commandArgs(trailingOnly = TRUE), c(
  cell = "value", combine = "flag", parts = "value", cache = "value", out = "value",
  from = "value", to = "value", draws = "value", "max-dates" = "value", "max-minutes" = "value"
))
if (is.null(opt$parts) || is.null(opt$cell) == !opt$combine) {
  stop("Give --parts, and either --cell or --combine.", call. = FALSE)
}

if (opt$combine) {
  if (is.null(opt$out)) stop("--combine needs --out", call. = FALSE)
  files <- list.files(opt$parts, pattern = "[.]rds$", full.names = TRUE)
  commit <- system2("git", c("-C", shQuote(here::here()), "rev-parse", "--short", "HEAD"), stdout = TRUE)
  hbbb_scorecard_combine(lapply(files, readRDS), cells, out_dir = opt$out, commit = commit)
  cat(readLines(file.path(opt$out, "scorecard.md")), sep = "\n")
} else {
  if (!opt$cell %in% cells) stop("Unknown cell; known: ", paste(cells, collapse = ", "), call. = FALSE)
  if (is.null(opt$cache)) stop("--cell needs --cache", call. = FALSE)
  for (d in c(opt$parts, opt$cache)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  key <- strsplit(opt$cell, "-", fixed = TRUE)[[1]]
  part <- hbbb_scorecard_cell(
    load_leagues()[[paste0(key[1], "_iceland")]], key[2],
    from = as.Date(opt$from %||% format(HBBB_SCORECARD_START)),
    to = as.Date(opt$to %||% format(Sys.Date() - 1L)),
    cache_dir = opt$cache, n_draws = as.integer(opt$draws %||% "4000"),
    max_dates = as.numeric(opt$`max-dates` %||% "Inf"),
    deadline = if (!is.null(opt$`max-minutes`)) Sys.time() + 60 * as.numeric(opt$`max-minutes`)
  )
  saveRDS(part, file.path(opt$parts, paste0(opt$cell, ".rds")))
  if (!part$complete) quit(save = "no", status = 1L)
}
