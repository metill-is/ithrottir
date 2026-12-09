#!/usr/bin/env Rscript
# scripts/state_upload.R --
# Upload every data/beliefs/ partition (latest, extracts, archive,
# diagnostics) that this run created or changed to one new GitHub release,
# verify it, publish it, and only then write data/state/index/<tag>.csv for
# the workflow to commit. Nothing changed: exit 0, no release. A leak-gate hit
# or any failure before publish: delete the draft, exit non-zero, no index.
# See R/state-store.R.
#
# Usage:
#   Rscript scripts/state_upload.R                  # needs GH_TOKEN
#   Rscript scripts/state_upload.R --dry-run DIR    # no GitHub: tarballs to
#                                                   # DIR/<tag>/, index to DIR/index/
#   Options: --tag TAG, --beliefs-root D, --index-dir D

invisible(Sys.setlocale("LC_ALL", "en_US.UTF-8"))
suppressPackageStartupMessages(devtools::load_all(here::here(), quiet = TRUE))

args <- commandArgs(trailingOnly = TRUE)
flag <- function(name, default = NULL) {
  i <- which(args == paste0("--", name))
  if (length(i) == 0L) default else args[[i + 1L]]
}

status <- tryCatch({
  state_upload(
    beliefs_root = flag("beliefs-root", here::here("data", "beliefs")),
    index_dir = flag("index-dir", here::here("data", "state", "index")),
    tag = flag("tag", state_tag()),
    dry_run_dir = flag("dry-run")
  )
  0L
}, error = function(e) {
  cli::cli_alert_danger(conditionMessage(e))
  1L
})
quit(save = "no", status = status)
