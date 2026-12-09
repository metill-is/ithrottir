#!/usr/bin/env Rscript
# scripts/state_restore.R --
# Restore model state (data/beliefs/) from the GitHub releases listed in
# data/state/index/, verified by sha256. Fails closed: any download, size or
# hash failure, or a failed --assert, exits non-zero. See R/state-store.R.
#
# Usage:
#   Rscript scripts/state_restore.R --stores latest,extracts,archive,diagnostics \
#     --scope newest --assert fit
#   Options:
#     --stores a,b      stores to restore (default: all four)
#     --scope S         newest | window:N | all (default: newest)
#     --assert M        fit | publish | health (default: no assert)
#     --index-ref REF   read the index as committed at a git ref (e.g. FETCH_HEAD)
#     --base-url URL    download base instead of the public release URL
#                       (also STATE_BASE_URL; file:// works, for local tests)
#     --beliefs-root D, --index-dir D   override data/beliefs, data/state/index

invisible(Sys.setlocale("LC_ALL", "en_US.UTF-8"))
suppressPackageStartupMessages(devtools::load_all(here::here(), quiet = TRUE))

args <- commandArgs(trailingOnly = TRUE)
flag <- function(name, default = NULL) {
  i <- which(args == paste0("--", name))
  if (length(i) == 0L) default else args[[i + 1L]]
}
base_url <- flag("base-url", Sys.getenv("STATE_BASE_URL", ""))

status <- tryCatch({
  state_restore(
    stores = strsplit(flag("stores", paste(.state_stores, collapse = ",")), ",")[[1]],
    scope = flag("scope", "newest"),
    assert = flag("assert"),
    beliefs_root = flag("beliefs-root", here::here("data", "beliefs")),
    index_dir = flag("index-dir", here::here("data", "state", "index")),
    git_ref = flag("index-ref"),
    base_url = if (nzchar(base_url)) base_url else NULL
  )
  0L
}, error = function(e) {
  cli::cli_alert_danger(conditionMessage(e))
  1L
})
quit(save = "no", status = status)
