#!/usr/bin/env Rscript
# scripts/state_upload.R --
# Upload every data/beliefs/ partition (latest, extracts, archive,
# diagnostics) that this run created or changed, for cells left complete, to
# one new GitHub release; verify it, publish it, and only then write
# data/state/index/<tag>.csv for the workflow to commit. Nothing changed:
# exit 0, no release. A leak-gate hit, an incomplete cell or any failure:
# exit non-zero. A draft this run created is deleted only while it is still
# a draft; an existing release is never touched. See R/state-store.R.
#
# On GitHub Actions the index file's path is written to $GITHUB_OUTPUT as
# `index=<path>` (also when the run exits non-zero after publishing), so the
# workflow can keep it as an artifact and stage exactly that file.
#
# RECOVERING A PUBLISHED BUT UNINDEXED RELEASE (the index push failed after
# publish, or the index artifact is all that is left): with GH_TOKEN set, run
#   Rscript scripts/state_upload.R --reindex <tag>
# It rebuilds data/state/index/<tag>.csv from the release's assets (each
# sha256 from the API digest, or by download), refusing a draft. Commit that
# file. A downloaded index artifact can be committed as it is instead.
#
# Usage:
#   Rscript scripts/state_upload.R                  # needs GH_TOKEN
#   Rscript scripts/state_upload.R --dry-run DIR    # no GitHub: tarballs to
#                                                   # DIR/<tag>/, index to DIR/index/
#   Rscript scripts/state_upload.R --reindex TAG
#   Options (--key value or --key=value): --tag TAG, --beliefs-root D, --index-dir D

invisible(Sys.setlocale("LC_ALL", "en_US.UTF-8"))
suppressPackageStartupMessages(devtools::load_all(here::here(), quiet = TRUE))

status <- tryCatch(
  {
    opt <- state_parse_cli(commandArgs(trailingOnly = TRUE), c(
      "dry-run" = "value", reindex = "value", tag = "value",
      "beliefs-root" = "value", "index-dir" = "value"
    ))
    index_dir <- opt$`index-dir` %||% here::here("data", "state", "index")
    if (!is.null(opt$reindex)) {
      state_reindex(opt$reindex, index_dir = index_dir)
    } else {
      tag <- opt$tag %||% state_tag()
      index_file <- file.path(index_dir, paste0(tag, ".csv"))
      had_index <- file.exists(index_file)
      report <- function() {
        out <- Sys.getenv("GITHUB_OUTPUT", "")
        if (is.null(opt$`dry-run`) && !had_index && file.exists(index_file) && nzchar(out)) {
          cat("index=", index_file, "\n", sep = "", file = out, append = TRUE)
        }
      }
      tryCatch(
        state_upload(
          beliefs_root = opt$`beliefs-root` %||% here::here("data", "beliefs"),
          index_dir = index_dir, tag = tag, dry_run_dir = opt$`dry-run`
        ),
        finally = report()
      )
    }
    0L
  },
  error = function(e) {
    cli::cli_alert_danger(conditionMessage(e))
    1L
  }
)
quit(save = "no", status = status)
