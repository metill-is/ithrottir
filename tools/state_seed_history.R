#!/usr/bin/env Rscript
# tools/state_seed_history.R --
# Build the one-off history release of model state from the predecessor
# repository's git history, without uploading anything.
#
# For every data/beliefs/extracts partition ever committed at --ref, it takes
# the partition's last version (the tree of the last commit that touched it,
# or of that commit's parent when that commit deleted it). For latest,
# archive and diagnostics it takes the partitions as they stand at --ref.
# Each partition becomes a deterministic tarball (R/state-store.R), after the
# same leak gate the upload runs, and one index file lists them all.
#
# Output: <out>/<tag>/<asset>.tar.gz and <out>/index/<tag>.csv. Upload the
# tarballs to a release named <tag> by hand, check them, then commit the index
# file under data/state/index/.
#
# Usage:
#   Rscript tools/state_seed_history.R --from <git checkout> --out <dir> \
#     [--ref main] [--tag state-history-2026] \
#     [--created-at 2026-01-01T00:00:00Z] [--limit N]
#
# --created-at is deliberately early: any partition a real fit run uploads
# for the same key supersedes the seeded one. --limit N keeps the first N
# partitions per store (for smoke tests).

invisible(Sys.setlocale("LC_ALL", "en_US.UTF-8"))
suppressPackageStartupMessages(devtools::load_all(here::here(), quiet = TRUE))

args <- commandArgs(trailingOnly = TRUE)
flag <- function(name, default = NULL) {
  i <- which(args == paste0("--", name))
  if (length(i) == 0L) default else args[[i + 1L]]
}
from <- flag("from")
out <- flag("out")
if (is.null(from) || is.null(out)) stop("--from and --out are required")
ref <- flag("ref", "HEAD")
tag <- flag("tag", "state-history-2026")
created_at <- flag("created-at", "2026-01-01T00:00:00Z")
limit <- as.integer(flag("limit", NA))

git <- function(...) {
  res <- suppressWarnings(system2("git", c("-C", shQuote(from), ...), stdout = TRUE, stderr = TRUE))
  if (!is.null(attr(res, "status"))) stop("git ", paste(c(...), collapse = " "), " failed: ", paste(res, collapse = "\n"))
  res
}

part_re <- "^data/beliefs/((latest)/sport=[a-z0-9_]+/country=[a-z0-9_]+/sex=[a-z0-9_]+|(extracts|archive|diagnostics)/sport=[a-z0-9_]+/country=[a-z0-9_]+/sex=[a-z0-9_]+/fit_date=[0-9]{4}-[0-9]{2}-[0-9]{2})/[^/]+$"
to_parts <- function(paths) {
  paths <- paths[grepl(part_re, paths)]
  unique(sub(part_re, "\\1", paths))
}

ever <- to_parts(git("log", "--format=", "--name-only", ref, "--", "data/beliefs/extracts"))
current <- to_parts(git(
  "ls-tree", "-r", "--name-only", ref, "--",
  "data/beliefs/latest", "data/beliefs/archive", "data/beliefs/diagnostics"
))
parts <- c(sort(ever, method = "radix"), sort(current, method = "radix"))
store_of <- sub("/.*$", "", parts)
if (!is.na(limit)) {
  parts <- unlist(lapply(split(parts, store_of), utils::head, n = limit), use.names = FALSE)
}
cli::cli_alert_info("{length(parts)} partition{?s} to seed ({sum(grepl('^extracts/', parts))} extracts from history).")

out_dir <- file.path(out, tag)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
rows <- list()
for (p in parts) {
  commit <- if (startsWith(p, "extracts/")) {
    c1 <- git("log", "-1", "--format=%H", ref, "--", paste0("data/beliefs/", p))[[1]]
    if (length(git("ls-tree", "-r", "--name-only", c1, "--", paste0("data/beliefs/", p)))) c1 else paste0(c1, "^")
  } else {
    ref
  }
  tree <- git("ls-tree", "-r", commit, "--", paste0("data/beliefs/", p, "/"))
  tree <- tree[grepl("^[0-9]+ blob [0-9a-f]+\t", tree)]
  if (!length(tree)) stop("No files for ", p, " at ", commit)
  stage <- tempfile("seed-")
  for (line in tree) {
    sha <- sub("^[0-9]+ blob ([0-9a-f]+)\t.*$", "\\1", line)
    path <- sub("^[^\t]+\t", "", line)
    dest <- file.path(stage, sub("^data/beliefs/", "", path))
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    st <- system2("git", c("-C", shQuote(from), "cat-file", "blob", sha), stdout = dest)
    if (st != 0L) stop("git cat-file failed for ", path)
  }
  found <- state_discover_partitions(stage, sub("/.*$", "", p))
  found <- found[found$rel_dir == p, ]
  if (nrow(found) != 1L) stop("Could not read partition ", p, " back from ", commit)
  rows[[p]] <- state_build_assets(found, stage, out_dir, tag, created_at)
  unlink(stage, recursive = TRUE)
}
index <- dplyr::bind_rows(rows)[.state_index_cols]
index_path <- file.path(out, "index", paste0(tag, ".csv"))
state_write_index(index, index_path)
cli::cli_alert_success(
  "{nrow(index)} asset{?s}, {round(sum(index$bytes) / 1024^2, 1)} MB, in {out_dir}; index {index_path}"
)
