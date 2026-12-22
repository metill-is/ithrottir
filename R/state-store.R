#' @include extracts-retention.R
NULL

# Model state (data/beliefs/) lives in GitHub releases, not in git.
#
# Unit of storage: one partition, one asset. A fit run uploads every partition
# it created or changed, for the cells its fit completed, to one new release (tag
# state-<run id>-<attempt>), and commits one index file,
# data/state/index/<tag>.csv, listing the assets. Index files are never
# edited; the resolved view takes, per partition key, the row with the
# greatest created_at (tie: the greatest tag). Restores read the resolved
# view, keep verified tarballs in data/beliefs/.state-cache/, rebuild exactly
# the selected partitions and fail closed.
#
# round_predictions_history/ stays in git and is never handled here, nor are
# fits/, fits_by_round/ or by_round/.

.state_stores <- c("latest", "extracts", "archive", "diagnostics")

.state_index_cols <- c(
  "tag", "asset", "store", "sport", "country", "sex", "fit_date",
  "sha256", "bytes", "created_at"
)

.state_manifest_cols <- c("rel_dir", "asset", "tag", "sha256", "content_hash")

.state_max_assets <- 1000L

# The same SHA-256 hashes, keyed by word length, as the tracked-file check in
# tests/testthat/test-workflow-ih-tournament.R; test-state-store.R keeps the
# two equal.
.state_forbidden_hashes <- c(
  "18" = "337f8e04bb06b8d55fac24582a84d523c39ea8a8ed191e7ce39ee489ee359254",
  "11" = "c709ad27f7e57fe146f0f755adec57696466e63159606c76ff00021b71763a48",
  "20" = "e259cd15e2a36ecf16562b55b04c016c31bede6c614862c886119ae540876706"
)

# Matched case-insensitively.
.state_leak_patterns <- c("/Users/", "/home/", "C:\\Users", "C:/Users")

# ---- CLI ---------------------------------------------------------------------

#' Strict parser for the state scripts' flags
#'
#' Accepts `--key value` and `--key=value`; errors on an unknown flag, a
#' positional argument, a value flag without a value and a repeated flag.
#' @param args Character vector (commandArgs(trailingOnly = TRUE)).
#' @param spec Named character vector: flag name -> "value" or "flag".
#' @return Named list: values for given value flags, TRUE/FALSE for every flag.
#' @noRd
state_parse_cli <- function(args, spec) {
  out <- list()
  for (nm in names(spec)[spec == "flag"]) out[[nm]] <- FALSE
  i <- 1L
  while (i <= length(args)) {
    a <- args[[i]]
    if (!startsWith(a, "--")) stop("Unexpected argument '", a, "'", call. = FALSE)
    key <- sub("^--", "", a)
    val <- NULL
    if (grepl("=", key, fixed = TRUE)) {
      val <- sub("^[^=]*=", "", key)
      key <- sub("=.*$", "", key)
    }
    if (!key %in% names(spec)) {
      stop("Unknown flag --", key, "; known: ", paste0("--", names(spec), collapse = ", "), call. = FALSE)
    }
    if (key %in% names(out) && spec[[key]] == "value") stop("--", key, " given twice", call. = FALSE)
    if (spec[[key]] == "flag") {
      if (!is.null(val)) stop("--", key, " takes no value", call. = FALSE)
      out[[key]] <- TRUE
    } else {
      if (is.null(val)) {
        if (i == length(args) || startsWith(args[[i + 1L]], "--")) {
          stop("--", key, " needs a value", call. = FALSE)
        }
        i <- i + 1L
        val <- args[[i]]
      }
      if (!nzchar(val)) stop("--", key, " needs a value", call. = FALSE)
      out[[key]] <- val
    }
    i <- i + 1L
  }
  out
}

# ---- Naming ------------------------------------------------------------------

#' Release asset name for one partition
#'
#' `<store>__<sport>-<country>-<sex>__<YYYY-MM-DD>.tar.gz`. Only
#' `[A-Za-z0-9._-]`, so GitHub never renames it.
#' @param store,sport,country,sex,fit_date Character vectors (recycled).
#' @return Character vector of asset names.
#' @noRd
state_asset_name <- function(store, sport, country, sex, fit_date) {
  stopifnot(all(store %in% .state_stores))
  key_ok <- function(x) all(grepl("^[a-z0-9_]+$", x))
  if (!key_ok(sport) || !key_ok(country) || !key_ok(sex)) {
    stop("State keys must match [a-z0-9_]+: ",
      paste(unique(c(sport, country, sex)), collapse = ", "),
      call. = FALSE
    )
  }
  fit_date <- as.character(fit_date)
  if (!all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", fit_date))) {
    stop("fit_date must be YYYY-MM-DD: ", paste(fit_date, collapse = ", "), call. = FALSE)
  }
  paste0(store, "__", sport, "-", country, "-", sex, "__", fit_date, ".tar.gz")
}

#' Parse release asset names back into partition keys
#' @param asset Character vector.
#' @return Tibble: asset, store, sport, country, sex, fit_date. Errors on a
#'   name that is not a state asset.
#' @noRd
state_parse_asset <- function(asset) {
  re <- "^(latest|extracts|archive|diagnostics)__([a-z0-9_]+)-([a-z0-9_]+)-([a-z0-9_]+)__([0-9]{4}-[0-9]{2}-[0-9]{2})\\.tar\\.gz$"
  bad <- !grepl(re, asset)
  if (any(bad)) {
    stop("Not a state asset name: ", paste(asset[bad], collapse = ", "), call. = FALSE)
  }
  tibble::tibble(
    asset = asset,
    store = sub(re, "\\1", asset),
    sport = sub(re, "\\2", asset),
    country = sub(re, "\\3", asset),
    sex = sub(re, "\\4", asset),
    fit_date = sub(re, "\\5", asset)
  )
}

#' Partition directory relative to data/beliefs/
#'
#' `latest` has no fit_date level; every other store does.
#' @noRd
state_partition_dir <- function(store, sport, country, sex, fit_date) {
  base <- paste0(store, "/sport=", sport, "/country=", country, "/sex=", sex)
  ifelse(store == "latest", base, paste0(base, "/fit_date=", fit_date))
}

.state_rel_store <- function(rel_dir) sub("/.*$", "", rel_dir)

# ---- Discovery and hashing ---------------------------------------------------

.state_sha256_file <- function(path) {
  vapply(path, function(p) digest::digest(file = p, algo = "sha256"), character(1),
    USE.NAMES = FALSE
  )
}

# Every entry under `dir`, hidden ones included, with its type; symlinks are
# listed, never followed. Used instead of fs::dir_info(): fs 2.1.0 grows its
# result list without protecting it from the garbage collector, so a directory
# walk can crash R (.state_check_cache() lists the cache once per partition,
# and that ended two scorecard runs on 2026-12-22). fs::file_info() does not
# go through that list.
.state_dir_info <- function(dir, recurse = FALSE) {
  if (file.access(dir, 5L) != 0L) stop("Could not list ", dir, call. = FALSE)
  paths <- list.files(dir, all.files = TRUE, full.names = TRUE, no.. = TRUE)
  info <- fs::file_info(paths, fail = TRUE)[c("path", "type")]
  if (!recurse) {
    return(info)
  }
  dirs <- as.character(info$path[as.character(info$type) == "directory"])
  do.call(rbind, c(list(info), lapply(dirs, .state_dir_info, recurse = TRUE)))
}

# Entries under `dir`, relative to it, without following symlinks. A symlink
# or any entry that is neither a regular file nor a directory is an error, as
# is a file whose real path leaves `root`. Hidden entries (and anything under
# a hidden directory, e.g. write_table()'s `.stage.*` trees) are left out.
.state_list_files <- function(dir, root) {
  if (!dir.exists(dir)) {
    return(character())
  }
  info <- .state_dir_info(dir, recurse = TRUE)
  rel <- as.character(fs::path_rel(info$path, dir))
  keep <- !grepl("(^|/)\\.", rel)
  info <- info[keep, ]
  rel <- rel[keep]
  odd <- !as.character(info$type) %in% c("file", "directory")
  if (any(odd)) {
    stop("Refusing model state: ", paste0(rel[odd], " is a ", info$type[odd], collapse = "; "),
      " (symlinks and special files are not allowed)",
      call. = FALSE
    )
  }
  files <- rel[as.character(info$type) == "file"]
  if (length(files)) {
    real <- normalizePath(file.path(dir, files), mustWork = TRUE)
    top <- paste0(normalizePath(root, mustWork = TRUE), "/")
    out <- !startsWith(real, top)
    if (any(out)) stop("Refusing model state: ", files[out][[1]], " resolves outside ", root, call. = FALSE)
  }
  sort(files, method = "radix")
}

#' Files of one partition, relative to the beliefs root, in C-locale order
#'
#' Hidden files and anything under a hidden directory are left out; an empty
#' directory has no files. For `latest`, only files directly in the cell dir.
#' @noRd
state_partition_files <- function(beliefs_root, rel_dir) {
  f <- .state_list_files(file.path(beliefs_root, rel_dir), beliefs_root)
  if (identical(.state_rel_store(rel_dir), "latest")) f <- f[!grepl("/", f)]
  if (!length(f)) {
    return(character())
  }
  paste0(rel_dir, "/", f)
}

#' Content hash of a partition: sha256 over "path<TAB>sha256(file)" lines
#'
#' Independent of the tarball format, mtimes and platform, so the upload's
#' change detection works whichever machine made the restored asset.
#' @noRd
state_content_hash <- function(beliefs_root, rel_files) {
  if (!length(rel_files)) {
    return(NA_character_)
  }
  rel_files <- sort(rel_files, method = "radix")
  lines <- paste0(rel_files, "\t", .state_sha256_file(file.path(beliefs_root, rel_files)))
  digest::digest(paste(lines, collapse = "\n"), algo = "sha256", serialize = FALSE)
}

.state_latest_fit_date <- function(beliefs_root, rel_files, fallback) {
  pq <- rel_files[grepl("\\.parquet$", rel_files)]
  d <- unlist(lapply(file.path(beliefs_root, pq), function(p) {
    tryCatch(
      {
        x <- arrow::read_parquet(p, col_select = "fit_date")$fit_date
        as.character(max(as.Date(x), na.rm = TRUE))
      },
      error = function(e) NA_character_
    )
  }))
  d <- d[!is.na(d) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", d)]
  if (length(d)) max(d) else as.character(fallback)
}

.state_partition_re <- function(store) {
  if (store == "latest") {
    "^sport=([a-z0-9_]+)/country=([a-z0-9_]+)/sex=([a-z0-9_]+)$"
  } else {
    "^sport=([a-z0-9_]+)/country=([a-z0-9_]+)/sex=([a-z0-9_]+)/fit_date=([0-9]{4}-[0-9]{2}-[0-9]{2})$"
  }
}

# Partition directories on disk (relative to the beliefs root), files or not.
# The walk never follows a symlink: a symlink (or special file) anywhere under
# a store, or a store dir that is itself a symlink, is an error, so a restore
# can neither delete nor write through one.
.state_partition_dirs <- function(beliefs_root, stores) {
  out <- character()
  for (store in stores) {
    sdir <- file.path(beliefs_root, store)
    if (fs::is_link(sdir)) stop("Refusing model state: ", store, "/ is a symlink", call. = FALSE)
    if (!dir.exists(sdir)) next
    info <- .state_dir_info(sdir, recurse = TRUE)
    type <- as.character(info$type)
    rel <- as.character(fs::path_rel(info$path, sdir))
    odd <- !type %in% c("file", "directory")
    if (any(odd)) {
      stop("Refusing model state: ", store, "/", rel[odd][[1]], " is a ", type[odd][[1]],
        " (symlinks and special files are not allowed)",
        call. = FALSE
      )
    }
    d <- rel[type == "directory"]
    d <- d[grepl(.state_partition_re(store), d)]
    if (length(d)) out <- c(out, paste0(store, "/", d))
  }
  sort(out, method = "radix")
}

# Remove one partition directory, after checking that it is a partition of
# its store and that its real path lies strictly inside that store.
.state_remove_partition <- function(beliefs_root, rel_dir) {
  store <- .state_rel_store(rel_dir)
  sub_dir <- substring(rel_dir, nchar(store) + 2L)
  if (!store %in% .state_stores || !grepl(.state_partition_re(store), sub_dir)) {
    stop("Refusing to delete ", rel_dir, ": not a partition directory", call. = FALSE)
  }
  target <- file.path(beliefs_root, rel_dir)
  if (!dir.exists(target)) {
    return(invisible(FALSE))
  }
  top <- paste0(normalizePath(file.path(beliefs_root, store), mustWork = TRUE), "/")
  real <- normalizePath(target, mustWork = TRUE)
  if (!startsWith(real, top) || identical(paste0(real, "/"), top)) {
    stop("Refusing to delete ", rel_dir, ": it resolves outside ", store, "/", call. = FALSE)
  }
  unlink(target, recursive = TRUE, force = TRUE)
  if (file.exists(target)) stop("Could not delete ", rel_dir, call. = FALSE)
  invisible(TRUE)
}

#' Every partition of the given stores present under the beliefs root
#'
#' Errors on a symlink, a special file or a path resolving outside the root.
#' @param beliefs_root Path to data/beliefs.
#' @param stores Subset of latest, extracts, archive, diagnostics.
#' @param today Fallback fit_date for a `latest` partition whose parquet has
#'   no readable fit_date column.
#' @return Tibble: store, sport, country, sex, fit_date, rel_dir, files (list),
#'   content_hash. Partitions with no files are left out.
#' @noRd
state_discover_partitions <- function(beliefs_root, stores = .state_stores,
                                      today = Sys.Date()) {
  stopifnot(all(stores %in% .state_stores))
  rows <- list()
  for (store in stores) {
    sdir <- file.path(beliefs_root, store)
    f <- .state_list_files(sdir, beliefs_root)
    if (!length(f)) next
    dir_of <- if (store == "latest") dirname(f) else sub("^((?:[^/]+/){3}[^/]+)/.*$", "\\1", f, perl = TRUE)
    re <- .state_partition_re(store)
    stray <- f[!grepl(re, dir_of)]
    if (length(stray)) {
      cli::cli_warn("Ignoring {length(stray)} file{?s} outside the partition layout of {store}/: {head(stray, 3)}")
    }
    d <- unique(dir_of[grepl(re, dir_of)])
    if (!length(d)) next
    is_latest_store <- store == "latest"
    rows[[store]] <- tibble::tibble(
      store = store,
      sport = sub(re, "\\1", d),
      country = sub(re, "\\2", d),
      sex = sub(re, "\\3", d),
      fit_date = if (is_latest_store) NA_character_ else sub(re, "\\4", d)
    )
  }
  out <- dplyr::bind_rows(rows)
  if (!nrow(out)) {
    return(tibble::tibble(
      store = character(), sport = character(), country = character(),
      sex = character(), fit_date = character(), rel_dir = character(),
      files = list(), content_hash = character()
    ))
  }
  out$rel_dir <- state_partition_dir(out$store, out$sport, out$country, out$sex, out$fit_date)
  out$files <- lapply(out$rel_dir, function(d) state_partition_files(beliefs_root, d))
  out <- out[lengths(out$files) > 0L, ]
  is_latest <- out$store == "latest"
  out$fit_date[is_latest] <- vapply(which(is_latest), function(i) {
    .state_latest_fit_date(beliefs_root, out$files[[i]], today)
  }, character(1))
  out$content_hash <- vapply(out$files, function(f) state_content_hash(beliefs_root, f), character(1))
  out[order(out$store, out$sport, out$country, out$sex, out$fit_date, method = "radix"), ]
}

# ---- Deterministic tarballs ----------------------------------------------------

.state_octal <- function(x, width) {
  if (x >= 8^width) stop("Value too large for a tar header field", call. = FALSE)
  s <- sprintf("%o", as.numeric(x))
  paste0(strrep("0", width - nchar(s)), s)
}

.state_field <- function(s, n) {
  b <- charToRaw(s)
  if (length(b) > n) stop("tar header field overflow: ", s, call. = FALSE)
  c(b, raw(n - length(b)))
}

.state_unsafe_name <- function(name) {
  !nzchar(name) | grepl("\\", name, fixed = TRUE) | grepl("(^/|/$|(^|/)\\.\\.?(/|$)|//)", name)
}

.state_tar_header <- function(name, size) {
  if (.state_unsafe_name(name)) stop("Unsafe tar entry name: ", name, call. = FALSE)
  nb <- nchar(name, type = "bytes")
  prefix <- ""
  if (nb > 100L) {
    slashes <- gregexpr("/", name, fixed = TRUE)[[1]]
    ok <- slashes[slashes - 1L <= 155L & nb - slashes <= 100L]
    if (!length(ok)) stop("Path too long for ustar: ", name, call. = FALSE)
    cut <- max(ok)
    prefix <- substr(name, 1L, cut - 1L)
    name <- substr(name, cut + 1L, nb)
  }
  h <- c(
    .state_field(name, 100),
    .state_field("0000644", 7), raw(1),
    .state_field("0000000", 7), raw(1),
    .state_field("0000000", 7), raw(1),
    .state_field(.state_octal(size, 11), 11), raw(1),
    .state_field("00000000000", 11), raw(1),
    charToRaw("        "),
    charToRaw("0"),
    raw(100),
    charToRaw("ustar"), raw(1), charToRaw("00"),
    raw(32), raw(32),
    .state_field("0000000", 7), raw(1),
    .state_field("0000000", 7), raw(1),
    .state_field(prefix, 155),
    raw(12)
  )
  stopifnot(length(h) == 512L)
  chk <- sum(as.integer(h))
  h[149:156] <- c(charToRaw(.state_octal(chk, 6)), raw(1), charToRaw(" "))
  h
}

.state_u32le <- function(x) {
  x <- as.numeric(x) %% 2^32
  as.raw(c(x %% 256, (x %/% 256) %% 256, (x %/% 65536) %% 256, (x %/% 16777216) %% 256))
}

# gzip framing written by hand (RFC 1952): mtime 0, no name, OS byte 3 on
# every platform, so the bytes do not depend on the machine (gzip -n leaves
# the OS byte to the platform). memCompress() gives a zlib stream; its 2-byte
# header and 4-byte Adler-32 trailer are stripped to leave raw deflate.
.state_gzip <- function(x) {
  z <- memCompress(x, type = "gzip")
  deflate <- z[3:(length(z) - 4L)]
  crc <- digest::digest(x, algo = "crc32", serialize = FALSE)
  crc <- paste0(strrep("0", 8L - nchar(crc)), crc)
  crc <- strtoi(substring(crc, c(1, 3, 5, 7), c(2, 4, 6, 8)), 16L)
  c(
    as.raw(c(0x1f, 0x8b, 0x08, 0x00, 0, 0, 0, 0, 0x00, 0x03)),
    deflate, as.raw(rev(crc)), .state_u32le(length(x))
  )
}

#' Write a deterministic .tar.gz of files relative to the beliefs root
#'
#' Sorted entries, mode 0644, uid/gid 0, mtime 0, no user names, gzip without
#' a timestamp: the same content gives the same bytes and sha256. Refuses a
#' symlink, a non-regular file or a path resolving outside the root.
#' @param beliefs_root Root the paths are relative to.
#' @param rel_files Relative file paths (become the entry names).
#' @param dest Output path.
#' @return List: sha256, bytes.
#' @noRd
state_write_tarball <- function(beliefs_root, rel_files, dest) {
  rel_files <- sort(rel_files, method = "radix")
  top <- paste0(normalizePath(beliefs_root, mustWork = TRUE), "/")
  parts <- vector("list", 2L * length(rel_files) + 1L)
  for (i in seq_along(rel_files)) {
    p <- file.path(beliefs_root, rel_files[[i]])
    type <- as.character(fs::file_info(p)$type)
    if (!identical(type, "file")) {
      stop("Refusing model state: ", rel_files[[i]], " is a ", type,
        " (symlinks and special files are not allowed)",
        call. = FALSE
      )
    }
    if (!startsWith(normalizePath(p), top)) {
      stop("Refusing model state: ", rel_files[[i]], " resolves outside ", beliefs_root, call. = FALSE)
    }
    size <- file.size(p)
    data <- readBin(p, "raw", n = size)
    pad <- (512L - size %% 512L) %% 512L
    parts[[2L * i - 1L]] <- .state_tar_header(rel_files[[i]], size)
    parts[[2L * i]] <- c(data, raw(pad))
  }
  parts[[length(parts)]] <- raw(1024L)
  gz <- .state_gzip(unlist(parts, use.names = FALSE))
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  writeBin(gz, dest)
  list(sha256 = .state_sha256_file(dest), bytes = file.size(dest))
}

.state_gunzip <- function(path) {
  con <- gzfile(path, "rb")
  on.exit(close(con))
  out <- list()
  repeat {
    chunk <- readBin(con, "raw", n = 8e6)
    if (!length(chunk)) break
    out[[length(out) + 1L]] <- chunk
  }
  unlist(out, use.names = FALSE)
}

.state_parse_octal <- function(s) {
  s <- trimws(s)
  if (!grepl("^[0-7]+$", s)) {
    return(NA_real_)
  }
  d <- as.integer(strsplit(s, "")[[1]])
  sum(d * 8^(rev(seq_along(d)) - 1))
}

#' Read a state tarball into a list of entries (name, data)
#'
#' Only regular-file entries (typeflag `0` or NUL). Every size is checked
#' against the bytes left; duplicate, absolute, `..`, backslash and
#' trailing-slash names are refused.
#' @noRd
state_read_tarball <- function(path) {
  x <- .state_gunzip(path)
  entries <- list()
  seen <- character()
  pos <- 1
  n <- length(x)
  str_at <- function(from, len) {
    b <- x[from:(from + len - 1)]
    b <- b[seq_len(match(as.raw(0), b, nomatch = len + 1L) - 1L)]
    rawToChar(b)
  }
  repeat {
    if (pos + 511 > n) stop("Truncated tarball ", basename(path), " (no end marker)", call. = FALSE)
    h <- x[pos:(pos + 511)]
    if (all(h == as.raw(0))) break
    stored <- .state_parse_octal(str_at(pos + 148, 8L))
    h2 <- h
    h2[149:156] <- charToRaw("        ")
    if (is.na(stored) || stored != sum(as.integer(h2))) {
      stop("Corrupt tar header in ", basename(path), call. = FALSE)
    }
    name <- str_at(pos, 100L)
    prefix <- str_at(pos + 345, 155L)
    if (nzchar(prefix)) name <- paste0(prefix, "/", name)
    if (.state_unsafe_name(name)) stop("Unsafe tar entry name in ", basename(path), ": ", name, call. = FALSE)
    if (name %in% seen) stop("Duplicate tar entry in ", basename(path), ": ", name, call. = FALSE)
    seen <- c(seen, name)
    type <- x[pos + 156]
    if (!type %in% c(as.raw(0), charToRaw("0"))) {
      stop("Unexpected tar entry type for ", name, " in ", basename(path), call. = FALSE)
    }
    size <- .state_parse_octal(str_at(pos + 124, 12L))
    if (is.na(size)) stop("Corrupt size for ", name, " in ", basename(path), call. = FALSE)
    if (pos + 511 + size > n) stop("Truncated tarball ", basename(path), " at ", name, call. = FALSE)
    data <- if (size > 0) x[(pos + 512):(pos + 511 + size)] else raw(0)
    entries[[length(entries) + 1L]] <- list(name = name, data = data)
    pos <- pos + 512 + 512 * ceiling(size / 512)
  }
  entries
}

#' Extract a state tarball into the beliefs root
#'
#' Every entry must sit inside `rel_dir`. The files go to a sibling
#' `.stage-<pid>-*` directory first; only when every write succeeded does it
#' replace the partition directory, so stale files cannot survive and a
#' failure leaves the old partition in place.
#' @return Relative paths written.
#' @noRd
state_extract_tarball <- function(path, beliefs_root, rel_dir) {
  entries <- state_read_tarball(path)
  names <- vapply(entries, `[[`, character(1), "name")
  ok <- startsWith(names, paste0(rel_dir, "/"))
  if (!length(entries) || !all(ok)) {
    stop("Tarball ", basename(path), " holds entries outside ", rel_dir, ": ",
      paste(utils::head(names[!ok], 3), collapse = ", "),
      call. = FALSE
    )
  }
  target <- file.path(beliefs_root, rel_dir)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
  stage <- file.path(dirname(target), paste0(".stage-", Sys.getpid(), "-", basename(target)))
  unlink(stage, recursive = TRUE, force = TRUE)
  on.exit(unlink(stage, recursive = TRUE, force = TRUE), add = TRUE)
  for (e in entries) {
    p <- file.path(stage, substring(e$name, nchar(rel_dir) + 2L))
    dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
    writeBin(e$data, p)
    if (!identical(file.size(p), as.numeric(length(e$data)))) {
      stop("Could not write ", e$name, call. = FALSE)
    }
  }
  unlink(target, recursive = TRUE, force = TRUE)
  if (!file.rename(stage, target)) stop("Could not move ", stage, " into place", call. = FALSE)
  names
}

# ---- Index -------------------------------------------------------------------

.state_empty_index <- function() {
  out <- tibble::as_tibble(stats::setNames(
    replicate(length(.state_index_cols), character(), simplify = FALSE),
    .state_index_cols
  ))
  out$bytes <- numeric()
  out
}

.state_parse_index_text <- function(text, source) {
  df <- utils::read.csv(text = text, colClasses = "character", check.names = FALSE)
  missing <- setdiff(.state_index_cols, names(df))
  if (length(missing)) {
    stop("State index ", source, " lacks column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  }
  df <- tibble::as_tibble(df[.state_index_cols])
  df$bytes <- as.numeric(df$bytes)
  df
}

#' Read every per-release index file
#'
#' @param index_dir Directory of `<tag>.csv` files (data/state/index).
#' @return Tibble with the index columns (bytes numeric, others character).
#' @noRd
state_read_index <- function(index_dir) {
  files <- if (dir.exists(index_dir)) {
    sort(list.files(index_dir, pattern = "\\.csv$", full.names = TRUE), method = "radix")
  } else {
    character()
  }
  if (!length(files)) {
    return(.state_empty_index())
  }
  texts <- lapply(files, function(f) paste(readLines(f, warn = FALSE), collapse = "\n"))
  dplyr::bind_rows(Map(.state_parse_index_text, texts, files))
}

#' Write one release's index file (atomically; an error if it cannot)
#' @noRd
state_write_index <- function(rows, path) {
  rows <- rows[.state_index_cols]
  rows$bytes <- format(rows$bytes, scientific = FALSE, trim = TRUE)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp")
  utils::write.csv(rows, tmp, row.names = FALSE, fileEncoding = "UTF-8")
  if (!isTRUE(file.rename(tmp, path))) {
    unlink(tmp)
    stop("State index: could not move ", tmp, " to ", path, call. = FALSE)
  }
  invisible(path)
}

#' Resolve the index: last writer wins per partition key
#'
#' Key (store, sport, country, sex, fit_date), and (store, sport, country,
#' sex) for `latest`. Greatest created_at wins; a tie goes to the lexically
#' greatest tag.
#' @noRd
state_resolve_index <- function(idx) {
  if (!nrow(idx)) {
    return(idx)
  }
  key_date <- ifelse(idx$store == "latest", "", idx$fit_date)
  o <- order(idx$created_at, idx$tag, decreasing = TRUE, method = "radix")
  k <- paste(idx$store, idx$sport, idx$country, idx$sex, key_date, sep = "\r")[o]
  out <- idx[o, ][!duplicated(k), ]
  out[order(out$store, out$sport, out$country, out$sex, out$fit_date, method = "radix"), ]
}

.state_cell_key <- function(x) paste(x$sport, x$country, x$sex, sep = "\r")

# Per cell: the fit's last_fit, the max fit_date over extracts and archive
# (R/pipeline-freshness.R needs_refit()).
.state_last_fit <- function(resolved) {
  fa <- resolved[resolved$store %in% c("extracts", "archive"), ]
  if (!nrow(fa)) {
    return(stats::setNames(character(), character()))
  }
  v <- tapply(fa$fit_date, .state_cell_key(fa), max)
  stats::setNames(as.character(v), names(v))
}

#' Choose which resolved partitions to restore
#'
#' @param resolved Output of state_resolve_index() (every store, so a cell's
#'   last fit can be computed).
#' @param scope `"newest"` (per store and cell, the newest fit_date),
#'   `"window:N"` (fit_date within N days of `today`, plus the newest per cell
#'   and the earliest of each calendar year per cell, the season anchor of
#'   prune_extracts()), or `"all"`. newest and window also select the
#'   diagnostics partition at each cell's last fit, which the fit's skip rule
#'   reads.
#' @param stores Stores to return.
#' @noRd
state_select_scope <- function(resolved, scope, today = Sys.Date(), stores = .state_stores) {
  if (!nrow(resolved) || identical(scope, "all")) {
    return(resolved[resolved$store %in% stores, ])
  }
  if (!identical(scope, "newest") && !grepl("^window:[0-9]+$", scope)) {
    stop("Unknown scope '", scope, "': use newest, window:N or all", call. = FALSE)
  }
  cell <- paste(resolved$store, .state_cell_key(resolved), sep = "\r")
  d <- as.Date(resolved$fit_date)
  keep <- stats::ave(as.numeric(d), cell, FUN = max) == as.numeric(d)
  if (!identical(scope, "newest")) {
    n <- as.integer(sub("^window:", "", scope))
    season <- .extract_partition_season(d)
    anchor <- stats::ave(as.numeric(d), cell, season, FUN = min) == as.numeric(d)
    keep <- keep | anchor | d >= as.Date(today) - n
  }
  last_fit <- .state_last_fit(resolved)
  at_last <- resolved$store == "diagnostics" &
    resolved$fit_date == unname(last_fit[.state_cell_key(resolved)])
  keep <- keep | (!is.na(at_last) & at_last)
  resolved[keep & resolved$store %in% stores, ]
}

# ---- Manifest and tarball cache -------------------------------------------------

.state_manifest_path <- function(beliefs_root) file.path(beliefs_root, ".state-manifest.csv")
.state_cache_dir <- function(beliefs_root) file.path(beliefs_root, ".state-cache")

# The tarball cache must be a real directory of regular files under the
# beliefs root: a symlinked cache (or entry) would make restores read, write
# and prune files elsewhere. Checked before any cache access.
.state_check_cache <- function(beliefs_root) {
  cache <- .state_cache_dir(beliefs_root)
  if (fs::is_link(cache)) stop("Refusing model state: .state-cache is a symlink", call. = FALSE)
  if (!file.exists(cache)) {
    return(invisible(cache))
  }
  if (!dir.exists(cache)) stop("Refusing model state: .state-cache is not a directory", call. = FALSE)
  info <- .state_dir_info(cache)
  odd <- !as.character(info$type) %in% "file"
  if (any(odd)) {
    stop("Refusing model state: .state-cache/", basename(info$path[odd][[1]]), " is a ",
      as.character(info$type[odd][[1]]), " (symlinks and special files are not allowed)",
      call. = FALSE
    )
  }
  invisible(cache)
}

#' Local record of the partitions restored or uploaded
#' @noRd
state_read_manifest <- function(beliefs_root) {
  p <- .state_manifest_path(beliefs_root)
  if (!file.exists(p)) {
    return(tibble::as_tibble(stats::setNames(
      replicate(length(.state_manifest_cols), character(), simplify = FALSE),
      .state_manifest_cols
    )))
  }
  m <- utils::read.csv(p, colClasses = "character")
  tibble::as_tibble(m[.state_manifest_cols])
}

#' @noRd
state_write_manifest <- function(manifest, beliefs_root) {
  dir.create(beliefs_root, recursive = TRUE, showWarnings = FALSE)
  manifest <- manifest[order(manifest$rel_dir, method = "radix"), .state_manifest_cols]
  p <- .state_manifest_path(beliefs_root)
  utils::write.csv(manifest, paste0(p, ".tmp"), row.names = FALSE)
  if (!isTRUE(file.rename(paste0(p, ".tmp"), p))) stop("Could not write ", p, call. = FALSE)
  invisible(p)
}

.state_manifest_upsert <- function(manifest, rows) {
  manifest <- manifest[!manifest$rel_dir %in% rows$rel_dir, ]
  dplyr::bind_rows(manifest, rows[.state_manifest_cols])
}

#' Partitions on disk whose content differs from the manifest, or that it lacks
#' @noRd
state_changed_partitions <- function(beliefs_root, stores = .state_stores, today = Sys.Date()) {
  parts <- state_discover_partitions(beliefs_root, stores, today = today)
  m <- state_read_manifest(beliefs_root)
  known <- m$content_hash[match(parts$rel_dir, m$rel_dir)]
  parts[is.na(known) | known != parts$content_hash, ]
}

# A cached tarball is used only when its size and sha256 match the index.
.state_cached_ok <- function(path, row) {
  file.exists(path) && identical(as.numeric(file.size(path)), as.numeric(row$bytes)) &&
    identical(.state_sha256_file(path), row$sha256)
}

# ---- Leak gate -----------------------------------------------------------------

.state_words <- function(text) {
  low <- tolower(iconv(text, "latin1", "ASCII", sub = " "))
  unique(c(unlist(strsplit(low, "[^a-z0-9_-]+")), unlist(strsplit(low, "[^a-z0-9]+"))))
}

.state_unsupported <- function(msg) {
  structure(class = c("state_leak_unsupported", "error", "condition"), list(message = msg, call = NULL))
}

.state_names_of <- function(x) {
  nm <- names(x)
  nm[!is.na(nm) & nzchar(nm)]
}

# Every string in an R value converted from Arrow: data frame (struct) names
# and columns, list (list/map) elements and their names, names of named
# vectors, factor levels, character values. Numbers, logicals, dates and
# times carry no text; anything else (binary, unknown classes) is refused.
# Messages never quote the data: the column path is left out too.
.state_strings_of <- function(x, where = "") {
  if (is.null(x)) {
    return(character())
  }
  if (is.data.frame(x)) {
    return(c(names(x), unlist(lapply(x, .state_strings_of), use.names = FALSE)))
  }
  nm <- .state_names_of(x)
  if (is.factor(x)) {
    return(c(nm, levels(x)))
  }
  if (is.character(x)) {
    return(unique(c(nm, x[!is.na(x)])))
  }
  if (inherits(x, c("Date", "POSIXt", "difftime", "hms", "integer64")) || is.numeric(x) || is.logical(x)) {
    return(nm)
  }
  if (inherits(x, c("arrow_binary", "arrow_large_binary", "arrow_fixed_size_binary", "blob")) || is.raw(x)) {
    stop(.state_unsupported("unsupported (binary) column"))
  }
  if (is.list(x)) {
    el <- unclass(x)
    if (length(el) && all(vapply(el, function(e) is.atomic(e) && !is.raw(e) && !is.factor(e), logical(1)))) {
      inner <- unlist(lapply(el, .state_names_of), use.names = FALSE)
      return(unique(c(nm, inner, .state_strings_of(unlist(el, use.names = FALSE)))))
    }
    return(unique(c(nm, unlist(lapply(el, .state_strings_of), use.names = FALSE))))
  }
  stop(.state_unsupported(paste0("unsupported column type ", paste(class(x), collapse = "/"))))
}

.state_meta_strings <- function(md) {
  if (is.null(md) || !length(md)) {
    return(character())
  }
  c(names(md), unlist(lapply(md, function(v) {
    if (is.list(v)) .state_meta_strings(v) else as.character(v)
  }), use.names = FALSE))
}

# Plain-text files a partition may hold; anything else that is not parquet
# (.rds, .gz, .zip, unknown binary) is refused, as is a text file holding NUL
# bytes or invalid UTF-8.
.state_text_ext <- c("json", "csv", "txt", "yml", "yaml", "md")

.state_file_strings <- function(path) {
  ext <- tolower(tools::file_ext(path))
  if (identical(ext, "parquet")) {
    tbl <- arrow::read_parquet(path, as_data_frame = FALSE)
    md <- .state_meta_strings(tbl$metadata)
    return(c(md, .state_strings_of(as.data.frame(tbl))))
  }
  if (!ext %in% .state_text_ext) {
    stop(.state_unsupported(paste0("unsupported file type '.", ext, "' (only parquet and plain text)")))
  }
  b <- readBin(path, "raw", n = file.size(path))
  txt <- if (any(b == as.raw(0))) NA_character_ else rawToChar(b)
  if (is.na(txt) || !validUTF8(txt)) stop(.state_unsupported("unsupported file (binary content in a text file)"))
  txt
}

#' Scan files for forbidden words (by hash) and home-directory paths
#'
#' Parquet: column names and every string value at any nesting depth (struct
#' field names, list and map elements and names), and the key-value metadata;
#' a column type with no known text form (binary, or anything unrecognised) is
#' a hit, so the gate fails closed. Plain-text files (.json, .csv, .txt, .yml,
#' .yaml, .md): their text. Any other file is a hit. Path patterns match
#' case-insensitively.
#'
#' A hit names the file (by its label) and the rule only: never the matched
#' text, a snippet of it, or an error message that might quote it.
#' @param paths Files to scan.
#' @param labels How each file is named in a hit: the partition-relative path,
#'   never a local absolute one.
#' @param forbidden Named character vector of SHA-256 hashes keyed by word
#'   length.
#' @return Character vector of "label: rule" hits (empty when clean).
#' @noRd
state_leak_scan <- function(paths, labels = paths, forbidden = .state_forbidden_hashes,
                            patterns = .state_leak_patterns) {
  hits <- character()
  lens <- as.integer(names(forbidden))
  for (i in seq_along(paths)) {
    label <- labels[[i]]
    s <- tryCatch(.state_file_strings(paths[[i]]),
      state_leak_unsupported = function(e) {
        hits <<- c(hits, paste0(label, ": ", conditionMessage(e)))
        NULL
      },
      error = function(e) {
        hits <<- c(hits, paste0(label, ": unreadable (the leak gate fails closed)"))
        NULL
      }
    )
    if (is.null(s)) next
    s <- iconv(enc2utf8(s), "UTF-8", "UTF-8", sub = " ")
    s <- s[!is.na(s)]
    low <- tolower(s)
    for (pat in tolower(patterns)) {
      if (any(grepl(pat, low, fixed = TRUE))) hits <- c(hits, paste0(label, ": matches path pattern '", pat, "'"))
    }
    w <- .state_words(s)
    w <- w[nchar(w) %in% lens]
    if (length(w)) {
      h <- vapply(w, digest::digest, character(1), algo = "sha256", serialize = FALSE)
      if (any(h %in% forbidden)) hits <- c(hits, paste0(label, ": names a forbidden word"))
    }
  }
  hits
}

# ---- Transport -----------------------------------------------------------------

#' Public download URL of a release asset
#' @noRd
state_asset_url <- function(tag, asset, repo = state_repo(), base_url = NULL) {
  base <- base_url %||% paste0("https://github.com/", repo, "/releases/download")
  paste0(sub("/$", "", base), "/", tag, "/", asset)
}

#' @noRd
state_repo <- function() {
  r <- Sys.getenv("GITHUB_REPOSITORY", "")
  if (nzchar(r)) r else "metill-is/ithrottir"
}

#' Download one URL to a file, with retries
#'
#' `file://` URLs are copied (the local fake release server used by tests and
#' smoke runs); anything else goes through httr2 with retries. Errors on
#' failure.
#' @noRd
state_download <- function(url, dest, tries = 5L) {
  if (startsWith(url, "file://")) {
    src <- sub("^file://", "", url)
    if (!file.exists(src) || !file.copy(src, dest, overwrite = TRUE)) {
      stop("Download failed: ", url, call. = FALSE)
    }
    return(invisible(dest))
  }
  httr2::request(url) |>
    httr2::req_retry(
      max_tries = tries, backoff = function(i) 2^i,
      is_transient = function(resp) httr2::resp_status(resp) %in% c(403, 429, 500, 502, 503, 504)
    ) |>
    httr2::req_timeout(300) |>
    httr2::req_perform(path = dest)
  invisible(dest)
}

# Runs gh; stdout is returned, stderr goes to a temp file and is shown only
# on failure, so it never mixes into parsed output.
.state_run <- function(args, what, cmd = "gh") {
  err <- tempfile("gh-stderr-")
  on.exit(unlink(err), add = TRUE)
  out <- suppressWarnings(system2(cmd, shQuote(args), stdout = TRUE, stderr = err))
  status <- attr(out, "status") %||% 0L
  if (status != 0L) {
    msg <- if (file.exists(err)) readLines(err, warn = FALSE) else character()
    stop("gh ", what, " failed (exit ", status, "): ", paste(c(msg, out), collapse = "\n"), call. = FALSE)
  }
  as.character(out)
}

.state_retry <- function(f, tries = 4L, sleep = Sys.sleep) {
  for (i in seq_len(tries)) {
    res <- tryCatch(list(ok = TRUE, value = f(i)), error = function(e) list(ok = FALSE, error = e))
    if (res$ok) {
      return(res$value)
    }
    if (i == tries) stop(res$error)
    sleep(2^i)
  }
}

#' Thin wrappers around the gh CLI for state releases
#'
#' A list of functions, so tests can pass a fake. All take the repo as
#' `owner/name`; GH_TOKEN must be set. upload, list_assets and publish retry
#' with backoff; upload passes --clobber only on a retry (it is only ever
#' called on a draft this run created).
#' @noRd
state_gh <- function(sleep = Sys.sleep) {
  list(
    create_draft = function(tag, target, title, notes_file, repo) {
      .state_run(
        c(
          "release", "create", tag, "--repo", repo, "--draft", "--latest=false",
          "--target", target, "--title", title, "--notes-file", notes_file
        ),
        "release create"
      )
    },
    upload = function(tag, files, repo) {
      for (f in files) {
        .state_retry(function(i) {
          .state_run(c("release", "upload", tag, f, "--repo", repo, if (i > 1L) "--clobber"), "release upload")
        }, sleep = sleep)
      }
      invisible(TRUE)
    },
    list_assets = function(tag, repo) {
      .state_retry(function(i) {
        id <- .state_run(c(
          "release", "view", tag, "--repo", repo, "--json", "databaseId",
          "--jq", ".databaseId"
        ), "release view")
        js <- .state_run(
          c(
            "api", "--paginate", "--slurp",
            paste0("repos/", repo, "/releases/", trimws(id[[1]]), "/assets?per_page=100")
          ),
          "api assets"
        )
        pages <- jsonlite::fromJSON(paste(js, collapse = "\n"), simplifyVector = FALSE)
        a <- unlist(pages, recursive = FALSE)
        tibble::tibble(
          name = vapply(a, function(x) x$name, character(1)),
          size = vapply(a, function(x) as.numeric(x$size), numeric(1)),
          digest = vapply(a, function(x) x$digest %||% NA_character_, character(1))
        )
      }, sleep = sleep)
    },
    download_asset = function(tag, asset, dir, repo) {
      .state_run(c(
        "release", "download", tag, "--repo", repo, "--pattern", asset,
        "--dir", dir, "--clobber"
      ), "release download")
      file.path(dir, asset)
    },
    publish = function(tag, repo) {
      .state_retry(function(i) {
        .state_run(c("release", "edit", tag, "--repo", repo, "--draft=false"), "release edit")
      }, sleep = sleep)
    },
    release_info = function(tag, repo) {
      js <- .state_run(c("release", "view", tag, "--repo", repo, "--json", "isDraft,publishedAt,body"), "release view")
      x <- jsonlite::fromJSON(paste(js, collapse = "\n"))
      list(
        is_draft = isTRUE(x$isDraft), published_at = x$publishedAt %||% NA_character_,
        body = x$body %||% ""
      )
    },
    # The id of the release this call just created (drafts included).
    release_id = function(tag, repo) {
      .state_retry(function(i) {
        id <- .state_run(c(
          "release", "view", tag, "--repo", repo, "--json", "databaseId",
          "--jq", ".databaseId"
        ), "release view")
        id <- trimws(id[[1]])
        if (!grepl("^[0-9]+$", id)) stop("unexpected release id '", id, "'", call. = FALSE)
        id
      }, sleep = sleep)
    },
    release_state = function(id, repo) {
      js <- .state_run(c("api", paste0("repos/", repo, "/releases/", id)), "api release")
      x <- jsonlite::fromJSON(paste(js, collapse = "\n"))
      list(is_draft = isTRUE(x$draft), published_at = x$published_at %||% NA_character_)
    },
    # Deletes the release with this id only: never its tag, which may have
    # existed before this run.
    delete_draft = function(id, repo) {
      .state_run(c("api", "-X", "DELETE", paste0("repos/", repo, "/releases/", id)), "api delete release")
    }
  )
}

#' Tag for this run's state release
#' @noRd
state_tag <- function(run_id = Sys.getenv("GITHUB_RUN_ID"),
                      attempt = Sys.getenv("GITHUB_RUN_ATTEMPT", "1"),
                      now = Sys.time()) {
  if (nzchar(run_id)) {
    paste0("state-", run_id, "-", if (nzchar(attempt)) attempt else "1")
  } else {
    paste0("state-local-", format(now, "%Y%m%dT%H%M%SZ", tz = "UTC"))
  }
}

.state_now <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# ---- Restore -----------------------------------------------------------------

# Content hash of a tarball's own entries, as state_content_hash() computes
# it for the extracted files.
.state_tarball_content_hash <- function(path) {
  entries <- state_read_tarball(path)
  if (!length(entries)) {
    return(NA_character_)
  }
  nm <- vapply(entries, `[[`, character(1), "name")
  sha <- vapply(entries, function(e) digest::digest(e$data, algo = "sha256", serialize = FALSE), character(1))
  o <- order(nm, method = "radix")
  digest::digest(paste(paste0(nm[o], "\t", sha[o]), collapse = "\n"), algo = "sha256", serialize = FALSE)
}

# Is the partition on disk exactly the content of the row's asset? Checked
# against the verified tarball in .state-cache/ (size and sha256 match the
# index), never against the manifest alone: without a verified tarball the
# answer is no, and the restore fetches it.
.state_present <- function(row, beliefs_root) {
  .state_check_cache(beliefs_root)
  cached <- file.path(.state_cache_dir(beliefs_root), paste0(row$sha256, ".tar.gz"))
  if (!.state_cached_ok(cached, row)) {
    return(FALSE)
  }
  rel_dir <- state_partition_dir(row$store, row$sport, row$country, row$sex, row$fit_date)
  files <- state_partition_files(beliefs_root, rel_dir)
  length(files) > 0L &&
    identical(state_content_hash(beliefs_root, files), .state_tarball_content_hash(cached))
}

#' Restore model state from releases into data/beliefs
#'
#' Rebuilds exactly the selected partitions of `stores`: partitions of those
#' stores outside the selection are removed (with their manifest rows); the
#' walk that finds them never follows a symlink, and a symlink under a
#' restored store is an error. A partition whose files equal the content of
#' its verified tarball in `.state-cache/` (size and sha256 match the index)
#' is left alone; otherwise it is extracted from that tarball, downloading it
#' first when the cache has no such tarball. Tarballs outside the selection
#' leave the cache. Fails
#' closed: a download, size or hash failure, an empty index when `assert` is
#' set (unless `allow_empty`), or a failed assert, is an error.
#'
#' @param stores Stores to restore.
#' @param scope See state_select_scope().
#' @param assert NULL, or one of "fit", "publish", "health", "diagnostics"
#'   (state_assert()).
#' @param allow_empty TRUE for a deliberate cold bootstrap: an empty index is
#'   then a warning and the assert is skipped. No workflow sets it.
#' @param beliefs_root,index_dir Paths.
#' @param repo,base_url Where assets are downloaded from.
#' @param download Function(url, dest) that downloads or errors.
#' @param today Date for the window scope.
#' @return Invisibly, tibble of the selected rows with a `restored` flag.
#' @noRd
state_restore <- function(stores = .state_stores, scope = "newest", assert = NULL,
                          allow_empty = FALSE,
                          beliefs_root = here::here("data", "beliefs"),
                          index_dir = here::here("data", "state", "index"),
                          repo = state_repo(), base_url = NULL,
                          download = state_download, today = Sys.Date()) {
  if (!length(stores) || any(!nzchar(stores))) stop("--stores needs at least one store", call. = FALSE)
  if (!all(stores %in% .state_stores)) {
    stop("Unknown store(s): ", paste(setdiff(stores, .state_stores), collapse = ", "), call. = FALSE)
  }
  resolved <- state_resolve_index(state_read_index(index_dir))
  empty <- !nrow(resolved)
  if (empty) {
    if (!is.null(assert) && !isTRUE(allow_empty)) {
      stop("State restore (", assert, ") failed: the state index is empty (", index_dir,
        "). Use --allow-empty only for a deliberate cold bootstrap.",
        call. = FALSE
      )
    }
    cli::cli_warn("The state index is empty: nothing to restore.")
  }
  sel <- state_select_scope(resolved, scope, today = today, stores = stores)
  sel_dirs <- state_partition_dir(sel$store, sel$sport, sel$country, sel$sex, sel$fit_date)
  manifest <- state_read_manifest(beliefs_root)
  dir.create(beliefs_root, recursive = TRUE, showWarnings = FALSE)
  .state_check_cache(beliefs_root)

  stale <- setdiff(.state_partition_dirs(beliefs_root, stores), sel_dirs)
  for (d in stale) .state_remove_partition(beliefs_root, d)
  manifest <- manifest[!(.state_rel_store(manifest$rel_dir) %in% stores & !manifest$rel_dir %in% sel_dirs), ]
  state_write_manifest(manifest, beliefs_root)

  cache <- .state_cache_dir(beliefs_root)
  dir.create(cache, showWarnings = FALSE)
  sel$restored <- FALSE
  downloaded <- 0L
  for (i in seq_len(nrow(sel))) {
    row <- sel[i, ]
    if (.state_present(row, beliefs_root)) {
      # Keep the manifest (the upload's change detection) in step with the
      # verified tree.
      m <- match(sel_dirs[[i]], manifest$rel_dir)
      ch <- state_content_hash(beliefs_root, state_partition_files(beliefs_root, sel_dirs[[i]]))
      if (is.na(m) || !identical(manifest$sha256[[m]], row$sha256) ||
        !identical(manifest$tag[[m]], row$tag) || !identical(manifest$content_hash[[m]], ch)) {
        manifest <- .state_manifest_upsert(manifest, tibble::tibble(
          rel_dir = sel_dirs[[i]], asset = row$asset, tag = row$tag, sha256 = row$sha256,
          content_hash = ch
        ))
        state_write_manifest(manifest, beliefs_root)
      }
      next
    }
    cached <- file.path(cache, paste0(row$sha256, ".tar.gz"))
    if (!.state_cached_ok(cached, row)) {
      url <- state_asset_url(row$tag, row$asset, repo = repo, base_url = base_url)
      tmp <- paste0(cached, ".part")
      unlink(tmp)
      tryCatch(download(url, tmp), error = function(e) {
        unlink(tmp)
        stop("State restore failed: could not download ", url, ": ", conditionMessage(e), call. = FALSE)
      })
      size <- file.size(tmp)
      if (is.na(size) || size != row$bytes) {
        unlink(tmp)
        stop("State restore failed: ", row$asset, " (", row$tag, ") is ", size,
          " bytes, the index says ", row$bytes,
          call. = FALSE
        )
      }
      sha <- .state_sha256_file(tmp)
      if (!identical(sha, row$sha256)) {
        unlink(tmp)
        stop("State restore failed: sha256 mismatch for ", row$asset, " (", row$tag,
          "): got ", sha, ", the index says ", row$sha256,
          call. = FALSE
        )
      }
      if (!file.rename(tmp, cached)) stop("Could not move ", tmp, " into the cache", call. = FALSE)
      downloaded <- downloaded + 1L
    }
    files <- state_extract_tarball(cached, beliefs_root, sel_dirs[[i]])
    manifest <- .state_manifest_upsert(manifest, tibble::tibble(
      rel_dir = sel_dirs[[i]], asset = row$asset, tag = row$tag, sha256 = row$sha256,
      content_hash = state_content_hash(beliefs_root, files)
    ))
    state_write_manifest(manifest, beliefs_root)
    sel$restored[i] <- TRUE
  }
  # Tarballs outside the selection (superseded, or not restored) leave the cache.
  .state_check_cache(beliefs_root)
  old <- list.files(cache, pattern = "\\.tar\\.gz$")
  unlink(file.path(cache, old[!sub("\\.tar\\.gz$", "", old) %in% sel$sha256]))
  cli::cli_alert_success(paste0(
    "State restore: {nrow(sel)} partition{?s} selected, {sum(sel$restored)} extracted ",
    "({downloaded} downloaded), {length(stale)} unselected removed."
  ))
  if (!is.null(assert) && !(empty && isTRUE(allow_empty))) state_assert(resolved, beliefs_root, assert)
  invisible(sel)
}

#' Assert the minimum restored state a consumer needs
#'
#' fit / health: at least one `latest` row, a `latest` row for every cell
#' with extracts or archive, and for every cell with a `latest` row, its
#' latest partition, its newest extracts partition (with
#' predicted_matches.parquet), the archive's newest partition when that is
#' the cell's last fit, and the diagnostics partition at the last fit.
#' publish: at least one extracts row; for every cell with extracts, its
#' newest extracts partition with predicted_matches.parquet, and for every
#' cell with archive, its newest archive partition. diagnostics: at least one
#' diagnostics row, and each cell's newest diagnostics partition. An empty
#' index, or anything missing, is an error.
#' @noRd
state_assert <- function(resolved, beliefs_root, mode = c("fit", "publish", "health", "diagnostics")) {
  mode <- match.arg(mode)
  if (!nrow(resolved)) stop("State assert (", mode, ") failed: the state index is empty", call. = FALSE)
  problems <- character()
  need <- function(rows, why) {
    for (i in seq_len(nrow(rows))) {
      if (!.state_present(rows[i, ], beliefs_root)) {
        problems <<- c(problems, paste0(rows$asset[[i]], " (", why, ")"))
      }
    }
  }
  need_pm <- function(ex) {
    pm <- file.path(
      beliefs_root, state_partition_dir("extracts", ex$sport, ex$country, ex$sex, ex$fit_date),
      "predicted_matches.parquet"
    )
    if (!file.exists(pm)) problems <<- c(problems, paste0(ex$asset, " (no predicted_matches.parquet)"))
  }
  of_cell <- function(store, cell) resolved[resolved$store == store & .state_cell_key(resolved) == cell, ]
  newest_of <- function(store, cell) {
    r <- of_cell(store, cell)
    if (!nrow(r)) {
      return(r)
    }
    r[r$fit_date == max(r$fit_date), ][1L, ]
  }
  if (mode %in% c("fit", "health")) {
    lat <- resolved[resolved$store == "latest", ]
    if (!nrow(lat)) problems <- c(problems, "no latest partition in the index")
    fa <- resolved[resolved$store %in% c("extracts", "archive"), ]
    orphan <- setdiff(unique(.state_cell_key(fa)), .state_cell_key(lat))
    problems <- c(problems, paste0(gsub("\r", " ", orphan), ": no latest partition in the index")[seq_along(orphan)])
    for (j in seq_len(nrow(lat))) {
      cell <- .state_cell_key(lat[j, ])
      label <- gsub("\r", " ", cell)
      need(lat[j, ], "latest")
      ex <- newest_of("extracts", cell)
      ar <- newest_of("archive", cell)
      if (!nrow(ex)) {
        problems <- c(problems, paste0(label, ": no extracts partition in the index"))
        next
      }
      need(ex, "newest extracts")
      need_pm(ex)
      last_fit <- max(c(ex$fit_date, ar$fit_date))
      if (nrow(ar) && ar$fit_date == last_fit) need(ar, "newest archive")
      dg <- of_cell("diagnostics", cell)
      dg <- dg[dg$fit_date == last_fit, ]
      if (!nrow(dg)) {
        problems <- c(problems, paste0(label, ": no diagnostics partition at the last fit ", last_fit))
      } else {
        need(dg, "diagnostics at the last fit")
      }
    }
  } else if (mode == "diagnostics") {
    dg <- resolved[resolved$store == "diagnostics", ]
    if (!nrow(dg)) {
      stop("State assert (diagnostics) failed: the diagnostics store is empty in the index", call. = FALSE)
    }
    for (cell in unique(.state_cell_key(dg))) need(newest_of("diagnostics", cell), "newest diagnostics")
  } else {
    ex <- resolved[resolved$store == "extracts", ]
    if (!nrow(ex)) problems <- c(problems, "no extracts partition in the index")
    for (cell in unique(.state_cell_key(ex))) {
      e <- newest_of("extracts", cell)
      need(e, "newest extracts")
      need_pm(e)
    }
    ar <- resolved[resolved$store == "archive", ]
    for (cell in unique(.state_cell_key(ar))) need(newest_of("archive", cell), "newest archive")
  }
  if (length(problems)) {
    stop("State assert (", mode, ") failed; missing:\n  ",
      paste(problems, collapse = "\n  "),
      call. = FALSE
    )
  }
  cli::cli_alert_success("State assert ({mode}) passed.")
  invisible(TRUE)
}

# ---- Upload ------------------------------------------------------------------

# GitHub caps a release body at 125,000 characters.
.state_max_notes_chars <- 120000L

# Release notes: one line, then a fenced `state-index` CSV block (asset,
# sha256, bytes, created_at) that state_reindex() rebuilds the index from.
.state_release_notes <- function(rows) {
  block <- data.frame(
    asset = rows$asset, sha256 = rows$sha256,
    bytes = format(as.numeric(rows$bytes), scientific = FALSE, trim = TRUE),
    created_at = rows$created_at
  )
  csv <- utils::capture.output(utils::write.csv(block, row.names = FALSE, quote = FALSE))
  c(
    "Model state partitions (data/beliefs/) written by this run. The block below",
    "is each asset's index row; scripts/state_upload.R --reindex reads it.", "",
    "```state-index", csv, "```"
  )
}

# The `state-index` block of a release body, or NULL when it has none.
.state_notes_index <- function(body) {
  lines <- unlist(strsplit(body %||% "", "\r?\n"))
  a <- match("```state-index", trimws(lines))
  if (is.na(a)) {
    return(NULL)
  }
  rest <- seq.int(a + 1L, length.out = max(0L, length(lines) - a))
  b <- rest[trimws(lines[rest]) == "```"][1L]
  if (is.na(b) || b == a + 1L) stop("Malformed state-index block in the release notes", call. = FALSE)
  df <- utils::read.csv(text = paste(lines[(a + 1L):(b - 1L)], collapse = "\n"), colClasses = "character")
  need <- c("asset", "sha256", "bytes", "created_at")
  if (!all(need %in% names(df))) stop("The state-index block lacks a column", call. = FALSE)
  df <- tibble::as_tibble(df[need])
  df$bytes <- as.numeric(df$bytes)
  df
}

# ---- Cells completed by this run's fit (scripts/03_fit.R) ------------------------

.state_fit_completed_path <- function(beliefs_root) file.path(beliefs_root, ".fit-completed.csv")

#' Record the cells whose fit finished every write in this run
#'
#' scripts/03_fit.R removes the file when it starts and writes it (possibly
#' with no rows) when the fit loop ends; state_upload() reads it.
#' @param completed Tibble sport, country, sex, fit_date (run_fit_targets()).
#' @noRd
state_write_fit_completed <- function(completed, beliefs_root) {
  dir.create(beliefs_root, recursive = TRUE, showWarnings = FALSE)
  df <- data.frame(
    sport = as.character(completed$sport), country = as.character(completed$country),
    sex = as.character(completed$sex), fit_date = as.character(completed$fit_date)
  )
  p <- .state_fit_completed_path(beliefs_root)
  utils::write.csv(df, paste0(p, ".tmp"), row.names = FALSE)
  if (!isTRUE(file.rename(paste0(p, ".tmp"), p))) stop("Could not write ", p, call. = FALSE)
  invisible(p)
}

#' @return Tibble sport, country, sex, fit_date; NULL when there is no file.
#' @noRd
state_read_fit_completed <- function(beliefs_root) {
  p <- .state_fit_completed_path(beliefs_root)
  if (!file.exists(p)) {
    return(NULL)
  }
  df <- utils::read.csv(p, colClasses = "character")
  need <- c("sport", "country", "sex", "fit_date")
  if (!all(need %in% names(df))) stop(p, " lacks a column", call. = FALSE)
  tibble::as_tibble(df[need])
}

# Mirrors fit_league() (R/model-league.R): every Iceland league but football
# writes the per-draw archive.
.state_writes_archive <- function(sport, country) !(sport == "football" & country == "iceland")

#' Is a cell's state complete, as a successful fit leaves it?
#'
#' latest present with fit_date D; extracts at D with predicted_matches.parquet;
#' diagnostics at D; archive at D where the sport writes archive.
#' @return Character: "" when complete, else what is missing.
#' @noRd
state_cell_missing <- function(beliefs_root, sport, country, sex, today = Sys.Date()) {
  lat <- state_partition_files(beliefs_root, state_partition_dir("latest", sport, country, sex, NA))
  if (!length(lat)) {
    return("latest")
  }
  d <- .state_latest_fit_date(beliefs_root, lat, NA)
  if (is.na(d)) {
    return("latest fit_date")
  }
  miss <- character()
  ex <- state_partition_dir("extracts", sport, country, sex, d)
  if (!file.exists(file.path(beliefs_root, ex, "predicted_matches.parquet"))) miss <- c(miss, paste0("extracts ", d))
  if (!length(state_partition_files(beliefs_root, state_partition_dir("diagnostics", sport, country, sex, d)))) {
    miss <- c(miss, paste0("diagnostics ", d))
  }
  if (.state_writes_archive(sport, country) &&
    !length(state_partition_files(beliefs_root, state_partition_dir("archive", sport, country, sex, d)))) {
    miss <- c(miss, paste0("archive ", d))
  }
  paste(miss, collapse = ", ")
}

#' Build tarballs and index rows for a set of partitions
#'
#' Runs the leak gate first and refuses on a hit.
#' @return Tibble with the index columns plus `path` (local tarball) and the
#'   partition's `rel_dir` and `content_hash`.
#' @noRd
state_build_assets <- function(parts, beliefs_root, out_dir, tag, created_at,
                               forbidden = .state_forbidden_hashes) {
  files <- unlist(parts$files, use.names = FALSE)
  hits <- state_leak_scan(file.path(beliefs_root, files), labels = files, forbidden = forbidden)
  if (length(hits)) {
    stop("Leak gate: refusing to upload model state:\n  ", paste(hits, collapse = "\n  "), call. = FALSE)
  }
  if (nrow(parts) > .state_max_assets) {
    stop("A release holds at most ", .state_max_assets, " assets; ", nrow(parts), " partitions given", call. = FALSE)
  }
  parts$asset <- state_asset_name(parts$store, parts$sport, parts$country, parts$sex, parts$fit_date)
  if (anyDuplicated(parts$asset)) stop("Two partitions map to one asset name", call. = FALSE)
  res <- lapply(seq_len(nrow(parts)), function(i) {
    state_write_tarball(beliefs_root, parts$files[[i]], file.path(out_dir, parts$asset[[i]]))
  })
  tibble::tibble(
    tag = tag, asset = parts$asset, store = parts$store, sport = parts$sport,
    country = parts$country, sex = parts$sex, fit_date = parts$fit_date,
    sha256 = vapply(res, `[[`, character(1), "sha256"),
    bytes = vapply(res, function(r) as.numeric(r$bytes), numeric(1)),
    created_at = rep(created_at, nrow(parts)),
    path = file.path(out_dir, parts$asset),
    rel_dir = parts$rel_dir, content_hash = parts$content_hash
  )
}

.state_asset_sha <- function(a, gh, tag, repo, dl) {
  if (!is.na(a$digest) && startsWith(a$digest, "sha256:")) {
    sub("^sha256:", "", a$digest)
  } else {
    .state_sha256_file(gh$download_asset(tag, a$name, dl, repo))
  }
}

.state_verify_assets <- function(rows, assets, gh, tag, repo) {
  extra <- setdiff(assets$name, rows$asset)
  if (length(extra)) stop("Unexpected assets on ", tag, ": ", paste(extra, collapse = ", "), call. = FALSE)
  dl <- tempfile("state-verify-")
  dir.create(dl)
  on.exit(unlink(dl, recursive = TRUE), add = TRUE)
  for (i in seq_len(nrow(rows))) {
    a <- assets[assets$name == rows$asset[[i]], ]
    if (nrow(a) != 1L) stop("Asset missing from ", tag, ": ", rows$asset[[i]], call. = FALSE)
    if (a$size != rows$bytes[[i]]) {
      stop("Asset ", rows$asset[[i]], " on ", tag, " is ", a$size, " bytes, expected ",
        rows$bytes[[i]],
        call. = FALSE
      )
    }
    sha <- .state_asset_sha(a, gh, tag, repo, dl)
    if (!identical(sha, rows$sha256[[i]])) {
      stop("Asset ", rows$asset[[i]], " on ", tag, " has sha256 ", sha, ", expected ",
        rows$sha256[[i]],
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

#' Upload changed model state to one new release, then write its index file
#'
#' Only partitions of cells this run's fit completed are uploaded: for each
#' row of `.fit-completed.csv` (state_write_fit_completed()), the cell's
#' changed partitions whose fit_date equals the completed fit_date (its
#' `latest` included). Changed partitions of any other cell, or at another
#' date, are left out with a warning, and the call errors after uploading the
#' rest. Without `.fit-completed.csv` nothing is uploaded and the call errors,
#' unless `cells = "all"` (seed and smoke tooling, with a dry run). Cells
#' that are not complete (state_cell_missing()) are skipped the same way.
#' Order: build tarballs (after the leak gate), create a draft release,
#' upload, verify every asset's size and sha256, publish, write
#' `<index_dir>/<tag>.csv`, update the local manifest.
#'
#' On a failure, a release this call did not create is never touched. A
#' draft it created is deleted by its release id (never its tag, which may
#' predate the run), and only after confirming it is still a draft. If
#' publish reports an error but the release turns out published with every
#' asset verified, the index is written as normal.
#'
#' @param cells NULL (read `.fit-completed.csv`) or "all".
#' @param dry_run_dir When set, nothing touches GitHub: tarballs go to
#'   `<dir>/<tag>/` (the layout of a release download URL) and the index to
#'   `<dir>/index/<tag>.csv`; the manifest is left alone.
#' @param gh List of gh wrappers (state_gh()).
#' @return Invisibly, the index rows (empty tibble when nothing changed).
#' @noRd
state_upload <- function(beliefs_root = here::here("data", "beliefs"),
                         index_dir = here::here("data", "state", "index"),
                         tag = state_tag(), target = NULL, repo = state_repo(),
                         gh = state_gh(), dry_run_dir = NULL,
                         created_at = .state_now(), today = Sys.Date(),
                         forbidden = .state_forbidden_hashes, cells = NULL) {
  if (!is.null(cells) && !identical(cells, "all")) stop("cells must be NULL or \"all\"", call. = FALSE)
  completed <- NULL
  if (is.null(cells)) {
    completed <- state_read_fit_completed(beliefs_root)
    if (is.null(completed)) {
      stop("State upload: no ", .state_fit_completed_path(beliefs_root),
        " (scripts/03_fit.R writes it); uploading nothing.",
        call. = FALSE
      )
    }
  }
  parts <- state_changed_partitions(beliefs_root, today = today)
  if (!nrow(parts)) {
    cli::cli_alert_info("No model state changed; no release.")
    return(invisible(.state_empty_index()))
  }
  left_out <- character()
  if (!is.null(completed)) {
    m <- match(.state_cell_key(parts), .state_cell_key(completed))
    ok <- !is.na(m) & parts$fit_date == completed$fit_date[m]
    ok[is.na(ok)] <- FALSE
    if (any(!ok)) {
      left_out <- parts$rel_dir[!ok]
      cli::cli_warn("Not uploading {length(left_out)} changed partition{?s} this run's fit did not complete: {left_out}")
      parts <- parts[ok, ]
    }
  }
  incomplete <- character()
  if (nrow(parts)) {
    cl <- unique(parts[c("sport", "country", "sex")])
    cl$missing <- vapply(seq_len(nrow(cl)), function(i) {
      state_cell_missing(beliefs_root, cl$sport[[i]], cl$country[[i]], cl$sex[[i]], today)
    }, character(1))
    bad <- cl[nzchar(cl$missing), ]
    if (nrow(bad)) {
      incomplete <- paste0(bad$sport, " ", bad$country, " ", bad$sex, " (missing ", bad$missing, ")")
      cli::cli_warn("Not uploading incomplete cell{?s}: {incomplete}")
      parts <- parts[!.state_cell_key(parts) %in% .state_cell_key(bad), ]
    }
  }
  fail_skipped <- function() {
    msg <- c(
      if (length(left_out)) {
        paste0(
          length(left_out), " changed partition(s) not uploaded (not completed by this run's fit): ",
          paste(left_out, collapse = ", ")
        )
      },
      if (length(incomplete)) paste0("skipped incomplete cell(s): ", paste(incomplete, collapse = "; "))
    )
    if (length(msg)) stop("State upload ", paste(msg, collapse = "; "), call. = FALSE)
  }
  if (!nrow(parts)) {
    fail_skipped()
    cli::cli_alert_info("No changed model state to upload.")
    return(invisible(.state_empty_index()))
  }

  out_dir <- if (is.null(dry_run_dir)) tempfile("state-up-") else file.path(dry_run_dir, tag)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  rows <- state_build_assets(parts, beliefs_root, out_dir, tag, created_at, forbidden = forbidden)
  index_rows <- rows[.state_index_cols]
  notes_lines <- .state_release_notes(rows)
  if (sum(nchar(notes_lines) + 1L) > .state_max_notes_chars) {
    stop("State upload: the release notes' index block would exceed ", .state_max_notes_chars,
      " characters (", nrow(rows), " assets)",
      call. = FALSE
    )
  }

  if (!is.null(dry_run_dir)) {
    state_write_index(index_rows, file.path(dry_run_dir, "index", paste0(tag, ".csv")))
    cli::cli_alert_success("Dry run: {nrow(rows)} asset{?s} written to {out_dir}.")
    fail_skipped()
    return(invisible(index_rows))
  }
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  target <- target %||% trimws(system2("git", c("rev-parse", "HEAD"), stdout = TRUE))
  notes <- tempfile(fileext = ".md")
  writeLines(notes_lines, notes)
  title <- paste0("Model state: run ", sub("^state-", "", tag))

  created <- FALSE
  id <- NULL
  outcome <- tryCatch(
    {
      gh$create_draft(tag, target, title, notes, repo)
      created <- TRUE
      id <- gh$release_id(tag, repo)
      gh$upload(tag, rows$path, repo)
      .state_verify_assets(rows, gh$list_assets(tag, repo), gh, tag, repo)
      gh$publish(tag, repo)
      NULL
    },
    error = function(e) e
  )
  if (!is.null(outcome)) {
    msg <- conditionMessage(outcome)
    if (!created) {
      stop("State upload to ", tag, " failed; no release created by this call, nothing deleted: ", msg, call. = FALSE)
    }
    info <- if (is.null(id)) NULL else tryCatch(gh$release_state(id, repo), error = function(e) NULL)
    if (!is.null(info) && isFALSE(info$is_draft)) {
      ok <- tryCatch(
        {
          .state_verify_assets(rows, gh$list_assets(tag, repo), gh, tag, repo)
          TRUE
        },
        error = function(e) FALSE
      )
      if (!ok) {
        stop("State upload: ", tag, " is published but could not be verified; nothing deleted. ",
          "Check it, then run scripts/state_upload.R --reindex ", tag, ". Error: ", msg,
          call. = FALSE
        )
      }
      cli::cli_warn("gh reported an error ({msg}), but {tag} is published and verified; writing its index.")
    } else if (!is.null(info) && isTRUE(info$is_draft)) {
      try(gh$delete_draft(id, repo), silent = TRUE)
      stop("State upload to ", tag, " failed before publish (draft deleted): ", msg, call. = FALSE)
    } else {
      stop("State upload to ", tag, " failed and its state could not be read; nothing deleted: ", msg, call. = FALSE)
    }
  }

  state_write_index(index_rows, file.path(index_dir, paste0(tag, ".csv")))
  manifest <- .state_manifest_upsert(state_read_manifest(beliefs_root), rows)
  state_write_manifest(manifest, beliefs_root)
  cli::cli_alert_success("Published {tag} with {nrow(rows)} asset{?s}.")
  fail_skipped()
  invisible(index_rows)
}

#' Rebuild the index file of a published release from its notes and assets
#'
#' For a release that published but whose index file was lost (the push
#' failed after publish). The release notes' `state-index` block, written at
#' upload, gives every asset's sha256, size and created_at; each asset on the
#' release must match it (sha256 from the API digest, or a download). A
#' missing block, an NA or malformed created_at, or an existing index file
#' with different content is an error; an identical one is left as it is.
#' @noRd
state_reindex <- function(tag, index_dir = here::here("data", "state", "index"),
                          repo = state_repo(), gh = state_gh()) {
  info <- gh$release_info(tag, repo)
  if (!isFALSE(info$is_draft)) stop("Release ", tag, " is a draft (or unknown); not indexing it", call. = FALSE)
  block <- .state_notes_index(info$body)
  if (is.null(block)) stop("Release ", tag, " has no state-index block in its notes", call. = FALSE)
  bad_ts <- is.na(block$created_at) | !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$", block$created_at)
  if (any(bad_ts)) stop("Release ", tag, ": NA or malformed created_at in its state-index block", call. = FALSE)
  if (anyNA(block$bytes) || anyDuplicated(block$asset)) stop("Release ", tag, ": malformed state-index block", call. = FALSE)
  assets <- gh$list_assets(tag, repo)
  if (!nrow(assets)) stop("Release ", tag, " has no assets", call. = FALSE)
  if (!setequal(assets$name, block$asset)) {
    stop("Release ", tag, ": its assets and its state-index block list different files", call. = FALSE)
  }
  block <- block[match(assets$name, block$asset), ]
  keys <- state_parse_asset(block$asset)
  dl <- tempfile("state-reindex-")
  dir.create(dl)
  on.exit(unlink(dl, recursive = TRUE), add = TRUE)
  for (i in seq_len(nrow(assets))) {
    if (assets$size[[i]] != block$bytes[[i]]) stop("Size mismatch for ", assets$name[[i]], call. = FALSE)
    s <- .state_asset_sha(assets[i, ], gh, tag, repo, dl)
    f <- file.path(dl, assets$name[[i]])
    if (file.exists(f) && file.size(f) != assets$size[[i]]) stop("Size mismatch for ", assets$name[[i]], call. = FALSE)
    if (!identical(s, block$sha256[[i]])) stop("sha256 mismatch for ", assets$name[[i]], call. = FALSE)
  }
  rows <- tibble::tibble(
    tag = tag, asset = keys$asset, store = keys$store, sport = keys$sport,
    country = keys$country, sex = keys$sex, fit_date = keys$fit_date,
    sha256 = block$sha256, bytes = block$bytes, created_at = block$created_at
  )
  rows <- rows[order(rows$asset, method = "radix"), ]
  path <- file.path(index_dir, paste0(tag, ".csv"))
  if (file.exists(path)) {
    fresh <- tempfile(fileext = ".csv")
    on.exit(unlink(fresh), add = TRUE)
    state_write_index(rows, fresh)
    old <- .state_parse_index_text(paste(readLines(path, warn = FALSE), collapse = "\n"), path)
    new <- .state_parse_index_text(paste(readLines(fresh, warn = FALSE), collapse = "\n"), fresh)
    o1 <- order(old$asset, method = "radix")
    o2 <- order(new$asset, method = "radix")
    if (!identical(as.data.frame(old[o1, ]), as.data.frame(new[o2, ]))) {
      stop("State index ", path, " already exists and differs from ", tag, "'s release; not overwriting it", call. = FALSE)
    }
    cli::cli_alert_info("{path} already matches {tag}; left as it is.")
    return(invisible(rows))
  }
  state_write_index(rows, path)
  cli::cli_alert_success("Rebuilt {path} from {nrow(rows)} asset{?s} of {tag}.")
  invisible(rows)
}

# ---- History seed ----------------------------------------------------------------

#' Build a seed release of model state from a predecessor repository's git
#'
#' mode "head": the partitions present in the `ref` tree (every store), tag
#' `state-seed-head-2026`, created_at 1970-01-01. mode "pruned": the extracts
#' partitions that exist only in history (committed at some point, absent at
#' `ref`), each at the tree of the last commit that added or modified it, tag
#' `state-history-2026`, created_at 1970-01-02. Both created_at values sort
#' before any real upload, which therefore supersedes them. Runs the leak
#' gate; writes tarballs to `<out>/<tag>/` and `<out>/index/<tag>.csv`;
#' uploads nothing.
#' @param limit Keep the first N partitions per store (smoke tests).
#' @param max_assets Refuse a seed with more assets than this (GitHub's
#'   per-release limit).
#' @return Invisibly, the index rows.
#' @noRd
state_seed_history <- function(from, out, mode = c("head", "pruned"), ref = "HEAD",
                               limit = NA_integer_, max_assets = .state_max_assets) {
  mode <- match.arg(mode)
  git <- function(...) {
    res <- suppressWarnings(system2("git", c("-C", shQuote(from), shQuote(c(...))), stdout = TRUE, stderr = TRUE))
    if (!is.null(attr(res, "status"))) {
      stop("git ", paste(c(...), collapse = " "), " failed: ", paste(res, collapse = "\n"), call. = FALSE)
    }
    res
  }
  part_re <- paste0(
    "^data/beliefs/((latest)/sport=[a-z0-9_]+/country=[a-z0-9_]+/sex=[a-z0-9_]+/[^/]+",
    "|(extracts|archive|diagnostics)/sport=[a-z0-9_]+/country=[a-z0-9_]+/sex=[a-z0-9_]+/fit_date=[0-9]{4}-[0-9]{2}-[0-9]{2}/.+)$"
  )
  to_parts <- function(paths) {
    paths <- paths[grepl(part_re, paths)]
    p <- sub("^data/beliefs/", "", paths)
    unique(ifelse(startsWith(p, "latest/"), dirname(p), sub("^((?:[^/]+/){4}[^/]+)/.*$", "\\1", p, perl = TRUE)))
  }
  at_ref <- to_parts(git("ls-tree", "-r", "--name-only", ref, "--", "data/beliefs/"))
  at_ref <- at_ref[.state_rel_store(at_ref) %in% .state_stores]
  if (mode == "head") {
    parts <- sort(at_ref, method = "radix")
    tag <- "state-seed-head-2026"
    created_at <- "1970-01-01T00:00:00Z"
  } else {
    ever <- to_parts(git("log", "--format=", "--name-only", ref, "--", "data/beliefs/extracts"))
    parts <- sort(setdiff(ever, at_ref), method = "radix")
    tag <- "state-history-2026"
    created_at <- "1970-01-02T00:00:00Z"
  }
  if (!is.na(limit)) {
    parts <- unlist(lapply(split(parts, .state_rel_store(parts)), utils::head, n = limit), use.names = FALSE)
  }
  if (length(parts) > max_assets) {
    stop(tag, ": ", length(parts), " partitions, but a release holds at most ", max_assets, " assets", call. = FALSE)
  }
  cli::cli_alert_info("{tag}: {length(parts)} partition{?s} to seed.")
  out_dir <- file.path(out, tag)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  rows <- list()
  for (p in parts) {
    commit <- if (mode == "head") {
      ref
    } else {
      c1 <- git("log", "-1", "--diff-filter=AM", "--format=%H", ref, "--", paste0("data/beliefs/", p, "/"))
      if (!length(c1) || !nzchar(c1[[1]])) stop("No add/modify commit for ", p, call. = FALSE)
      c1[[1]]
    }
    tree <- git("ls-tree", "-r", commit, "--", paste0("data/beliefs/", p, "/"))
    tree <- tree[grepl("^[0-9]+ blob [0-9a-f]+\t", tree)]
    if (!length(tree)) stop("No files for ", p, " at ", commit, call. = FALSE)
    stage <- tempfile("seed-")
    for (line in tree) {
      sha <- sub("^[0-9]+ blob ([0-9a-f]+)\t.*$", "\\1", line)
      path <- sub("^[^\t]+\t", "", line)
      dest <- file.path(stage, sub("^data/beliefs/", "", path))
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      st <- system2("git", c("-C", shQuote(from), "cat-file", "blob", shQuote(sha)), stdout = dest)
      if (st != 0L) stop("git cat-file failed for ", path, call. = FALSE)
    }
    found <- state_discover_partitions(stage, .state_rel_store(p))
    found <- found[found$rel_dir == p, ]
    if (nrow(found) != 1L) stop("Could not read partition ", p, " back from ", commit, call. = FALSE)
    rows[[p]] <- state_build_assets(found, stage, out_dir, tag, created_at)
    unlink(stage, recursive = TRUE)
  }
  index <- dplyr::bind_rows(rows)
  index <- if (nrow(index)) index[.state_index_cols] else .state_empty_index()
  index_path <- file.path(out, "index", paste0(tag, ".csv"))
  state_write_index(index, index_path)
  cli::cli_alert_success(
    "{nrow(index)} asset{?s}, {round(sum(index$bytes) / 1024^2, 1)} MB, in {out_dir}; index {index_path}"
  )
  invisible(index)
}
