#!/usr/bin/env Rscript
# scripts/state_restore.R --
# Restore model state (data/beliefs/) from the GitHub releases listed in
# data/state/index/, verified by sha256. Rebuilds exactly the selected
# partitions of the given stores (others of those stores are removed) from
# verified tarballs kept in data/beliefs/.state-cache/. Fails closed: any
# download, size or hash failure, an empty index with --assert, or a failed
# --assert exits non-zero. See R/state-store.R.
#
# Usage:
#   Rscript scripts/state_restore.R --stores latest,extracts,archive,diagnostics \
#     --scope newest --assert fit
#   Options (--key value or --key=value; anything else is an error):
#     --stores a,b      stores to restore (default: all four)
#     --scope S         newest | window:N | all (default: newest)
#     --assert M        fit | publish | health | diagnostics (default: none)
#     --allow-empty     a deliberate cold bootstrap: an empty index is not an
#                       error and the assert is skipped (no workflow uses it)
#     --base-url URL    download base instead of the public release URL
#                       (also STATE_BASE_URL; file:// works, for local tests)
#     --beliefs-root D, --index-dir D   override data/beliefs, data/state/index

invisible(Sys.setlocale("LC_ALL", "en_US.UTF-8"))
suppressPackageStartupMessages(devtools::load_all(here::here(), quiet = TRUE))

status <- tryCatch(
  {
    opt <- state_parse_cli(commandArgs(trailingOnly = TRUE), c(
      stores = "value", scope = "value", assert = "value", "allow-empty" = "flag",
      "base-url" = "value", "beliefs-root" = "value", "index-dir" = "value"
    ))
    base_url <- opt$`base-url` %||% Sys.getenv("STATE_BASE_URL", "")
    state_restore(
      stores = strsplit(opt$stores %||% paste(.state_stores, collapse = ","), ",")[[1]],
      scope = opt$scope %||% "newest",
      assert = opt$assert,
      allow_empty = opt$`allow-empty`,
      beliefs_root = opt$`beliefs-root` %||% here::here("data", "beliefs"),
      index_dir = opt$`index-dir` %||% here::here("data", "state", "index"),
      base_url = if (nzchar(base_url)) base_url else NULL
    )
    0L
  },
  error = function(e) {
    cli::cli_alert_danger(conditionMessage(e))
    1L
  }
)
quit(save = "no", status = status)
