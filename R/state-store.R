#' @include extracts-retention.R
NULL

# Model state (data/beliefs/) lives in GitHub releases, not in git.
#
# Unit of storage: one partition, one asset. A fit run uploads every partition
# it created or changed to one new release (tag state-<run id>-<attempt>), and
# commits one index file, data/state/index/<tag>.csv, listing the assets. The
# index files are never edited; the resolved view takes, per partition key, the
# row with the greatest created_at (tie: the greatest tag). Restores read the
# resolved view, download from the public release URL, check size and sha256
# and fail closed.
#
# round_predictions_history/ stays in git and is never handled here, nor are
# fits/, fits_by_round/ or by_round/.

.state_stores <- c("latest", "extracts", "archive", "diagnostics")

.state_index_cols <- c(
  "tag", "asset", "store", "sport", "country", "sex", "fit_date",
  "sha256", "bytes", "created_at"
)

.state_manifest_cols <- c("rel_dir", "asset", "tag", "sha256", "content_hash")

# The same SHA-256 hashes, keyed by word length, as the tracked-file check in
# tests/testthat/test-workflow-ih-tournament.R; test-state-store.R keeps the
# two equal.
.state_forbidden_hashes <- c(
  "18" = "337f8e04bb06b8d55fac24582a84d523c39ea8a8ed191e7ce39ee489ee359254",
  "11" = "c709ad27f7e57fe146f0f755adec57696466e63159606c76ff00021b71763a48",
  "20" = "e259cd15e2a36ecf16562b55b04c016c31bede6c614862c886119ae540876706"
)

.state_leak_patterns <- c("/Users/", "/home/", "C:\\Users")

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

# ---- Discovery and hashing ---------------------------------------------------

.state_sha256_file <- function(path) {
  vapply(path, function(p) digest::digest(file = p, algo = "sha256"), character(1),
    USE.NAMES = FALSE
  )
}

#' Files of one partition, relative to the beliefs root, in C-locale order
#'
#' Hidden files and anything under a hidden directory (write_table()'s
#' `.stage.*` trees) are left out.
#' @noRd
state_partition_files <- function(beliefs_root, rel_dir) {
  full <- file.path(beliefs_root, rel_dir)
  if (!dir.exists(full)) {
    return(character())
  }
  f <- list.files(full, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  f <- f[!grepl("(^|/)\\.", f)]
  if (identical(sub("/.*$", "", rel_dir), "latest")) {
    f <- f[!grepl("/", f)]
  }
  sort(paste0(rel_dir, "/", f), method = "radix")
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

#' Every partition of the given stores present under the beliefs root
#'
#' @param beliefs_root Path to data/beliefs.
#' @param stores Subset of latest, extracts, archive, diagnostics.
#' @param today Fallback fit_date for a `latest` partition whose parquet has
#'   no readable fit_date column.
#' @return Tibble: store, sport, country, sex, fit_date, rel_dir, files (list),
#'   content_hash.
#' @noRd
state_discover_partitions <- function(beliefs_root, stores = .state_stores,
                                      today = Sys.Date()) {
  stopifnot(all(stores %in% .state_stores))
  rows <- list()
  for (store in stores) {
    sdir <- file.path(beliefs_root, store)
    if (!dir.exists(sdir)) next
    f <- list.files(sdir, recursive = TRUE, all.files = TRUE, no.. = TRUE)
    f <- f[!grepl("(^|/)\\.", f)]
    re <- if (store == "latest") {
      "^sport=([a-z0-9_]+)/country=([a-z0-9_]+)/sex=([a-z0-9_]+)/[^/]+$"
    } else {
      "^sport=([a-z0-9_]+)/country=([a-z0-9_]+)/sex=([a-z0-9_]+)/fit_date=([0-9]{4}-[0-9]{2}-[0-9]{2})/.+$"
    }
    stray <- f[!grepl(re, f)]
    if (length(stray)) {
      cli::cli_warn("Ignoring {length(stray)} file{?s} outside the partition layout of {store}/: {head(stray, 3)}")
    }
    f <- f[grepl(re, f)]
    if (!length(f)) next
    is_latest_store <- store == "latest"
    key <- tibble::tibble(
      store = store,
      sport = sub(re, "\\1", f),
      country = sub(re, "\\2", f),
      sex = sub(re, "\\3", f),
      fit_date = if (is_latest_store) NA_character_ else sub(re, "\\4", f)
    ) |> dplyr::distinct()
    rows[[store]] <- key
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
  is_latest <- out$store == "latest"
  out$fit_date[is_latest] <- vapply(which(is_latest), function(i) {
    .state_latest_fit_date(beliefs_root, out$files[[i]], today)
  }, character(1))
  out$content_hash <- vapply(out$files, function(f) state_content_hash(beliefs_root, f), character(1))
  out[order(out$store, out$sport, out$country, out$sex, out$fit_date, method = "radix"), ]
}

# ---- Deterministic tarballs ----------------------------------------------------

.state_octal <- function(x, width) {
  s <- sprintf("%o", as.numeric(x))
  if (x >= 8^width) stop("Value too large for a tar header field", call. = FALSE)
  paste0(strrep("0", width - nchar(s)), s)
}

.state_field <- function(s, n) {
  b <- charToRaw(s)
  if (length(b) > n) stop("tar header field overflow: ", s, call. = FALSE)
  c(b, raw(n - length(b)))
}

.state_tar_header <- function(name, size) {
  if (grepl("(^/|(^|/)\\.\\.(/|$))", name)) stop("Unsafe tar entry name: ", name, call. = FALSE)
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
#' a timestamp: the same content gives the same bytes and sha256.
#' @param beliefs_root Root the paths are relative to.
#' @param rel_files Relative file paths (become the entry names).
#' @param dest Output path.
#' @return List: sha256, bytes.
#' @noRd
state_write_tarball <- function(beliefs_root, rel_files, dest) {
  rel_files <- sort(rel_files, method = "radix")
  parts <- vector("list", 2L * length(rel_files) + 1L)
  for (i in seq_along(rel_files)) {
    p <- file.path(beliefs_root, rel_files[[i]])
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

#' Read a state tarball into a list of entries (name, data)
#' @noRd
state_read_tarball <- function(path) {
  x <- .state_gunzip(path)
  entries <- list()
  pos <- 1L
  n <- length(x)
  str_at <- function(from, len) {
    b <- x[from:(from + len - 1L)]
    b <- b[seq_len(match(as.raw(0), b, nomatch = len + 1L) - 1L)]
    rawToChar(b)
  }
  while (pos + 511L <= n) {
    h <- x[pos:(pos + 511L)]
    if (all(h == as.raw(0))) break
    stored <- strtoi(trimws(str_at(pos + 148L, 8L)), 8L)
    h2 <- h
    h2[149:156] <- charToRaw("        ")
    if (is.na(stored) || stored != sum(as.integer(h2))) {
      stop("Corrupt tar header in ", basename(path), call. = FALSE)
    }
    name <- str_at(pos, 100L)
    prefix <- str_at(pos + 345L, 155L)
    if (nzchar(prefix)) name <- paste0(prefix, "/", name)
    size <- strtoi(trimws(str_at(pos + 124L, 12L)), 8L)
    type <- rawToChar(x[pos + 156L])
    if (!type %in% c("0", "")) {
      stop("Unexpected tar entry type '", type, "' for ", name, call. = FALSE)
    }
    data <- if (size > 0L) x[(pos + 512L):(pos + 511L + size)] else raw(0)
    entries[[length(entries) + 1L]] <- list(name = name, data = data)
    pos <- pos + 512L + 512L * ceiling(size / 512)
  }
  entries
}

#' Extract a state tarball into the beliefs root
#'
#' Every entry must sit directly inside `rel_dir` (no `..`, no absolute
#' paths); the partition directory is removed first so stale files cannot
#' survive.
#' @return Relative paths written.
#' @noRd
state_extract_tarball <- function(path, beliefs_root, rel_dir) {
  entries <- state_read_tarball(path)
  names <- vapply(entries, `[[`, character(1), "name")
  ok <- startsWith(names, paste0(rel_dir, "/")) &
    !grepl("(^/|(^|/)\\.\\.(/|$))", names)
  if (!length(entries) || !all(ok)) {
    stop("Tarball ", basename(path), " holds entries outside ", rel_dir, ": ",
      paste(head(names[!ok], 3), collapse = ", "),
      call. = FALSE
    )
  }
  target <- file.path(beliefs_root, rel_dir)
  unlink(target, recursive = TRUE, force = TRUE)
  for (e in entries) {
    p <- file.path(beliefs_root, e$name)
    dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
    writeBin(e$data, p)
  }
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
#' @param git_ref Optional git ref: read the index files as committed there
#'   (`git show <ref>:<path>`) instead of from the working tree, so a queued
#'   run sees index files pushed after its checkout.
#' @return Tibble with the index columns (bytes numeric, others character).
#' @noRd
state_read_index <- function(index_dir, git_ref = NULL) {
  if (!is.null(git_ref)) {
    anchor <- index_dir
    while (!dir.exists(anchor) && dirname(anchor) != anchor) anchor <- dirname(anchor)
    git <- function(dir, ...) {
      suppressWarnings(system2("git", c("-C", shQuote(dir), ...), stdout = TRUE, stderr = TRUE))
    }
    top <- git(anchor, "rev-parse", "--show-toplevel")
    if (!is.null(attr(top, "status"))) stop("Not inside a git checkout: ", index_dir, call. = FALSE)
    top <- normalizePath(top[[1]])
    rest <- substring(index_dir, nchar(anchor) + 2L)
    full <- if (nzchar(rest)) file.path(normalizePath(anchor), rest) else normalizePath(anchor)
    rel_dir <- substring(full, nchar(top) + 2L)
    rel <- git(top, "ls-tree", "--name-only", git_ref, paste0(rel_dir, "/"))
    if (!is.null(attr(rel, "status"))) {
      stop("git ls-tree failed for ", git_ref, ": ", paste(rel, collapse = " "), call. = FALSE)
    }
    rel <- rel[grepl("\\.csv$", rel)]
    texts <- lapply(rel, function(p) {
      t <- git(top, "show", paste0(git_ref, ":", p))
      if (!is.null(attr(t, "status"))) stop("git show failed for ", p, call. = FALSE)
      paste(t, collapse = "\n")
    })
    srcs <- rel
  } else {
    files <- if (dir.exists(index_dir)) {
      sort(list.files(index_dir, pattern = "\\.csv$", full.names = TRUE), method = "radix")
    } else {
      character()
    }
    texts <- lapply(files, function(f) paste(readLines(f, warn = FALSE), collapse = "\n"))
    srcs <- files
  }
  if (!length(texts)) {
    return(.state_empty_index())
  }
  dplyr::bind_rows(Map(.state_parse_index_text, texts, srcs))
}

#' Write one release's index file
#' @noRd
state_write_index <- function(rows, path) {
  rows <- rows[.state_index_cols]
  rows$bytes <- format(rows$bytes, scientific = FALSE, trim = TRUE)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp")
  utils::write.csv(rows, tmp, row.names = FALSE, fileEncoding = "UTF-8")
  file.rename(tmp, path)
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

#' Choose which resolved partitions to restore
#'
#' @param resolved Output of state_resolve_index().
#' @param scope `"newest"` (per store and cell, the newest fit_date),
#'   `"window:N"` (fit_date within N days of `today`, plus the newest per cell
#'   and the earliest of each calendar year per cell, the season anchor of
#'   prune_extracts()), or `"all"`.
#' @noRd
state_select_scope <- function(resolved, scope, today = Sys.Date()) {
  if (!nrow(resolved) || identical(scope, "all")) {
    return(resolved)
  }
  cell <- paste(resolved$store, resolved$sport, resolved$country, resolved$sex, sep = "\r")
  d <- as.Date(resolved$fit_date)
  newest <- stats::ave(as.numeric(d), cell, FUN = max) == as.numeric(d)
  if (identical(scope, "newest")) {
    return(resolved[newest, ])
  }
  if (!grepl("^window:[0-9]+$", scope)) {
    stop("Unknown scope '", scope, "': use newest, window:N or all", call. = FALSE)
  }
  n <- as.integer(sub("^window:", "", scope))
  season <- .extract_partition_season(d)
  anchor <- stats::ave(as.numeric(d), cell, season, FUN = min) == as.numeric(d)
  resolved[newest | anchor | d >= as.Date(today) - n, ]
}

# ---- Manifest ----------------------------------------------------------------

.state_manifest_path <- function(beliefs_root) file.path(beliefs_root, ".state-manifest.csv")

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
  file.rename(paste0(p, ".tmp"), p)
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

# ---- Leak gate -----------------------------------------------------------------

.state_words <- function(text) {
  low <- tolower(iconv(text, "latin1", "ASCII", sub = " "))
  unique(c(unlist(strsplit(low, "[^a-z0-9_-]+")), unlist(strsplit(low, "[^a-z0-9]+"))))
}

.state_file_strings <- function(path) {
  if (grepl("\\.parquet$", path)) {
    tbl <- arrow::read_parquet(path)
    vals <- lapply(tbl, function(col) {
      if (is.factor(col)) col <- levels(col)
      if (is.character(col)) unique(col[!is.na(col)]) else character()
    })
    c(names(tbl), unlist(vals, use.names = FALSE))
  } else {
    b <- readBin(path, "raw", n = file.size(path))
    b[b == as.raw(0)] <- as.raw(32)
    rawToChar(b)
  }
}

#' Scan files for forbidden words (by hash) and home-directory paths
#'
#' Parquet: column names and every string value (via arrow). Other files:
#' their raw text.
#' @param paths Files to scan.
#' @param forbidden Named character vector of SHA-256 hashes keyed by word
#'   length.
#' @return Character vector of "path: reason" hits (empty when clean).
#' @noRd
state_leak_scan <- function(paths, forbidden = .state_forbidden_hashes,
                            patterns = .state_leak_patterns) {
  hits <- character()
  lens <- as.integer(names(forbidden))
  for (p in paths) {
    s <- tryCatch(.state_file_strings(p), error = function(e) {
      hits <<- c(hits, paste0(p, ": unreadable (", conditionMessage(e), ")"))
      NULL
    })
    if (is.null(s)) next
    for (pat in patterns) {
      if (any(grepl(pat, s, fixed = TRUE))) hits <- c(hits, paste0(p, ": contains '", pat, "'"))
    }
    w <- .state_words(s)
    w <- w[nchar(w) %in% lens]
    if (length(w)) {
      h <- vapply(w, digest::digest, character(1), algo = "sha256", serialize = FALSE)
      if (any(h %in% forbidden)) hits <- c(hits, paste0(p, ": names a forbidden word"))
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

.state_run <- function(args, what) {
  out <- suppressWarnings(system2("gh", shQuote(args), stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status") %||% 0L
  if (status != 0L) {
    stop("gh ", what, " failed (exit ", status, "): ", paste(out, collapse = "\n"), call. = FALSE)
  }
  out
}

#' Thin wrappers around the gh CLI for state releases
#'
#' A list of functions, so tests can pass a fake. All take the repo as
#' `owner/name`; GH_TOKEN must be set.
#' @noRd
state_gh <- function() {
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
      for (f in files) .state_run(c("release", "upload", tag, f, "--repo", repo), "release upload")
    },
    list_assets = function(tag, repo) {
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
    },
    download_asset = function(tag, asset, dir, repo) {
      .state_run(c(
        "release", "download", tag, "--repo", repo, "--pattern", asset,
        "--dir", dir, "--clobber"
      ), "release download")
      file.path(dir, asset)
    },
    publish = function(tag, repo) {
      .state_run(c("release", "edit", tag, "--repo", repo, "--draft=false"), "release edit")
    },
    delete = function(tag, repo) {
      .state_run(c("release", "delete", tag, "--repo", repo, "--yes", "--cleanup-tag"), "release delete")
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

.state_present <- function(row, manifest, beliefs_root) {
  rel_dir <- state_partition_dir(row$store, row$sport, row$country, row$sex, row$fit_date)
  i <- match(rel_dir, manifest$rel_dir)
  if (is.na(i) || !identical(manifest$sha256[[i]], row$sha256)) {
    return(FALSE)
  }
  files <- state_partition_files(beliefs_root, rel_dir)
  length(files) > 0L && identical(state_content_hash(beliefs_root, files), manifest$content_hash[[i]])
}

#' Restore model state from releases into data/beliefs
#'
#' Fails closed: a download, size or hash failure stops with an error. A
#' partition already present with the same asset sha256 and the same content
#' is skipped, so an actions/cache restore makes this incremental.
#'
#' @param stores Stores to restore.
#' @param scope See state_select_scope().
#' @param assert NULL, or one of "fit", "publish", "health": check the minimum
#'   state that consumer needs (state_assert()).
#' @param beliefs_root,index_dir Paths.
#' @param git_ref Optional ref to read the index from (state_read_index()).
#' @param repo,base_url Where assets are downloaded from.
#' @param download Function(url, dest) that downloads or errors.
#' @param today Date for the window scope.
#' @return Invisibly, tibble of the selected rows with a `restored` flag.
#' @noRd
state_restore <- function(stores = .state_stores, scope = "newest", assert = NULL,
                          beliefs_root = here::here("data", "beliefs"),
                          index_dir = here::here("data", "state", "index"),
                          git_ref = NULL, repo = state_repo(), base_url = NULL,
                          download = state_download, today = Sys.Date()) {
  stopifnot(all(stores %in% .state_stores))
  resolved <- state_resolve_index(state_read_index(index_dir, git_ref = git_ref))
  if (!nrow(resolved)) {
    cli::cli_warn("The state index is empty: nothing to restore.")
  }
  sel <- state_select_scope(resolved[resolved$store %in% stores, ], scope, today = today)
  manifest <- state_read_manifest(beliefs_root)
  sel$restored <- FALSE
  tmpdir <- tempfile("state-dl-")
  dir.create(tmpdir)
  on.exit(unlink(tmpdir, recursive = TRUE), add = TRUE)
  for (i in seq_len(nrow(sel))) {
    row <- sel[i, ]
    if (.state_present(row, manifest, beliefs_root)) next
    rel_dir <- state_partition_dir(row$store, row$sport, row$country, row$sex, row$fit_date)
    url <- state_asset_url(row$tag, row$asset, repo = repo, base_url = base_url)
    dest <- file.path(tmpdir, row$asset)
    tryCatch(download(url, dest), error = function(e) {
      stop("State restore failed: could not download ", url, ": ", conditionMessage(e), call. = FALSE)
    })
    size <- file.size(dest)
    if (is.na(size) || size != row$bytes) {
      stop("State restore failed: ", row$asset, " (", row$tag, ") is ", size,
        " bytes, the index says ", row$bytes,
        call. = FALSE
      )
    }
    sha <- .state_sha256_file(dest)
    if (!identical(sha, row$sha256)) {
      stop("State restore failed: sha256 mismatch for ", row$asset, " (", row$tag,
        "): got ", sha, ", the index says ", row$sha256,
        call. = FALSE
      )
    }
    files <- state_extract_tarball(dest, beliefs_root, rel_dir)
    unlink(dest)
    manifest <- .state_manifest_upsert(manifest, tibble::tibble(
      rel_dir = rel_dir, asset = row$asset, tag = row$tag, sha256 = row$sha256,
      content_hash = state_content_hash(beliefs_root, files)
    ))
    state_write_manifest(manifest, beliefs_root)
    sel$restored[i] <- TRUE
  }
  cli::cli_alert_success(
    "State restore: {sum(sel$restored)} partition{?s} downloaded, {sum(!sel$restored)} already present."
  )
  if (!is.null(assert)) state_assert(resolved, beliefs_root, assert)
  invisible(sel)
}

#' Assert the minimum restored state a consumer needs
#'
#' fit / health: for every cell with a `latest` row, its latest partition, its
#' newest diagnostics partition, its newest extracts partition (with
#' predicted_matches.parquet), and the archive's newest partition when that
#' is the cell's overall newest fit date. publish: for every cell with
#' extracts, its newest extracts partition. Missing is an error.
#' @noRd
state_assert <- function(resolved, beliefs_root, mode = c("fit", "publish", "health")) {
  mode <- match.arg(mode)
  manifest <- state_read_manifest(beliefs_root)
  problems <- character()
  need <- function(rows, why) {
    for (i in seq_len(nrow(rows))) {
      if (!.state_present(rows[i, ], manifest, beliefs_root)) {
        problems <<- c(problems, paste0(rows$asset[[i]], " (", why, ")"))
      }
    }
  }
  newest_of <- function(store, cell) {
    r <- resolved[resolved$store == store &
      paste(resolved$sport, resolved$country, resolved$sex) == cell, ]
    if (!nrow(r)) return(r)
    r[r$fit_date == max(r$fit_date), ][1L, ]
  }
  if (mode %in% c("fit", "health")) {
    lat <- resolved[resolved$store == "latest", ]
    for (j in seq_len(nrow(lat))) {
      cell <- paste(lat$sport[[j]], lat$country[[j]], lat$sex[[j]])
      need(lat[j, ], "latest")
      ex <- newest_of("extracts", cell)
      ar <- newest_of("archive", cell)
      dg <- newest_of("diagnostics", cell)
      if (!nrow(ex) && !nrow(ar)) {
        problems <- c(problems, paste0(cell, ": no extracts or archive partition in the index"))
        next
      }
      if (!nrow(dg)) {
        problems <- c(problems, paste0(cell, ": no diagnostics partition in the index"))
      } else {
        need(dg, "newest diagnostics")
      }
      overall <- max(c(ex$fit_date, ar$fit_date))
      if (nrow(ex)) {
        need(ex, "newest extracts")
        pm <- file.path(
          beliefs_root, state_partition_dir("extracts", ex$sport, ex$country, ex$sex, ex$fit_date),
          "predicted_matches.parquet"
        )
        if (!file.exists(pm)) problems <- c(problems, paste0(ex$asset, " (no predicted_matches.parquet)"))
      }
      if (nrow(ar) && ar$fit_date == overall) need(ar, "newest archive")
      if (nrow(dg) && dg$fit_date < overall) {
        cli::cli_warn("{cell}: newest diagnostics ({dg$fit_date}) is older than the newest fit ({overall}).")
      }
    }
  } else {
    ex <- resolved[resolved$store == "extracts", ]
    for (cell in unique(paste(ex$sport, ex$country, ex$sex))) {
      need(newest_of("extracts", cell), "newest extracts")
    }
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

.state_release_notes <- function(rows) {
  cells <- unique(rows[c("store", "sport", "country", "sex", "fit_date")])
  c(
    "Model state partitions (data/beliefs/) written by this run.", "",
    sprintf(
      "- %s: %s %s %s, fit_date %s", cells$store, cells$sport, cells$country,
      cells$sex, cells$fit_date
    )
  )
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
  hits <- state_leak_scan(file.path(beliefs_root, files), forbidden = forbidden)
  if (length(hits)) {
    stop("Leak gate: refusing to upload model state:\n  ", paste(hits, collapse = "\n  "), call. = FALSE)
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
    created_at = created_at,
    path = file.path(out_dir, parts$asset),
    rel_dir = parts$rel_dir, content_hash = parts$content_hash
  )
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
    sha <- if (!is.na(a$digest) && startsWith(a$digest, "sha256:")) {
      sub("^sha256:", "", a$digest)
    } else {
      .state_sha256_file(gh$download_asset(tag, rows$asset[[i]], dl, repo))
    }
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
#' Order: build tarballs (after the leak gate), create a draft release, upload,
#' verify every asset's size and sha256, publish, write
#' `<index_dir>/<tag>.csv`, update the local manifest. A failure before publish
#' deletes the draft (best effort) and errors; no index file is written.
#'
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
                         forbidden = .state_forbidden_hashes) {
  parts <- state_changed_partitions(beliefs_root, today = today)
  if (!nrow(parts)) {
    cli::cli_alert_info("No model state changed; no release.")
    return(invisible(.state_empty_index()))
  }
  out_dir <- if (is.null(dry_run_dir)) tempfile("state-up-") else file.path(dry_run_dir, tag)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  rows <- state_build_assets(parts, beliefs_root, out_dir, tag, created_at, forbidden = forbidden)
  index_rows <- rows[.state_index_cols]

  if (!is.null(dry_run_dir)) {
    state_write_index(index_rows, file.path(dry_run_dir, "index", paste0(tag, ".csv")))
    cli::cli_alert_success("Dry run: {nrow(rows)} asset{?s} written to {out_dir}.")
    return(invisible(index_rows))
  }
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  target <- target %||% trimws(system2("git", c("rev-parse", "HEAD"), stdout = TRUE))
  notes <- tempfile(fileext = ".md")
  writeLines(.state_release_notes(rows), notes)
  title <- paste0("Model state: run ", sub("^state-", "", tag))

  created <- FALSE
  tryCatch(
    {
      gh$create_draft(tag, target, title, notes, repo)
      created <- TRUE
      gh$upload(tag, rows$path, repo)
      .state_verify_assets(rows, gh$list_assets(tag, repo), gh, tag, repo)
      gh$publish(tag, repo)
    },
    error = function(e) {
      try(gh$delete(tag, repo), silent = TRUE)
      stop("State upload to ", tag, " failed before publish (draft deleted",
        if (!created) " if it was created", "): ", conditionMessage(e),
        call. = FALSE
      )
    }
  )

  state_write_index(index_rows, file.path(index_dir, paste0(tag, ".csv")))
  manifest <- .state_manifest_upsert(state_read_manifest(beliefs_root), rows)
  state_write_manifest(manifest, beliefs_root)
  cli::cli_alert_success("Published {tag} with {nrow(rows)} asset{?s}.")
  invisible(index_rows)
}
