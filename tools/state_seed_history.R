#!/usr/bin/env Rscript
# tools/state_seed_history.R --
# Build a seed release of model state from the predecessor repository's git,
# without uploading anything (state_seed_history() in R/state-store.R).
#
# Two parts, so the migration can be shown to preserve behaviour first:
#   --mode head    the partitions present at --ref (every store); tag
#                  state-seed-head-2026. The shadow run uses only this and
#                  must reproduce the predecessor's publish output.
#   --mode pruned  the extracts partitions that exist only in history, each
#                  at its last added/modified version; tag state-history-2026.
#                  Adding it changes football and handball xG history, so it
#                  is a separate owner decision.
#
# Output: <out>/<tag>/<asset>.tar.gz and <out>/index/<tag>.csv. Upload the
# tarballs to a release named <tag> by hand, check them, then commit the index
# file under data/state/index/.
#
# Usage:
#   Rscript tools/state_seed_history.R --from <git checkout> --out <dir> \
#     --mode head|pruned [--ref main] [--limit N]
# --limit N keeps the first N partitions per store (for smoke tests).

invisible(Sys.setlocale("LC_ALL", "en_US.UTF-8"))
suppressPackageStartupMessages(devtools::load_all(here::here(), quiet = TRUE))

status <- tryCatch(
  {
    opt <- state_parse_cli(commandArgs(trailingOnly = TRUE), c(
      from = "value", out = "value", mode = "value", ref = "value", limit = "value"
    ))
    for (k in c("from", "out", "mode")) if (is.null(opt[[k]])) stop("--", k, " is required")
    state_seed_history(
      from = opt$from, out = opt$out, mode = opt$mode, ref = opt$ref %||% "HEAD",
      limit = if (is.null(opt$limit)) NA_integer_ else as.integer(opt$limit)
    )
    0L
  },
  error = function(e) {
    cli::cli_alert_danger(conditionMessage(e))
    1L
  }
)
quit(save = "no", status = status)
