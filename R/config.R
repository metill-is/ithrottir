#' Load and validate leagues.yml
#'
#' @param path Path to leagues.yml.
#' @param schema_path Path to leagues.schema.json. Defaults to here().
#' @param validate If TRUE (default), validate the loaded YAML against the schema.
#' @return Named list keyed by league_key (e.g. "basketball_iceland").
#' @export
load_leagues <- function(path = here::here("config", "leagues.yml"),
                         schema_path = here::here("config", "leagues.schema.json"),
                         validate = TRUE) {
  raw <- readr::read_file(path)
  leagues <- yaml::yaml.load(raw)

  if (is.null(leagues)) {
    stop(
      "leagues.yml parsed to NULL (empty or malformed file): ", path,
      call. = FALSE
    )
  }

  if (isTRUE(validate)) {
    if (!file.exists(schema_path)) {
      stop("leagues.schema.json not found: ", schema_path, call. = FALSE)
    }
    validate_leagues(leagues, schema_path)
    check_team_aliases(leagues)
  }

  leagues
}

# Coerce known-array fields to lists so that jsonlite::toJSON(auto_unbox = TRUE)
# does not flatten single-element arrays into scalars (which would trip the
# schema's "must be array" checks on e.g. `sexes: [male]`).
coerce_array_fields <- function(leagues) {
  for (key in names(leagues)) {
    l <- leagues[[key]]
    if (!is.null(l$sexes) && !is.list(l$sexes)) {
      l$sexes <- as.list(l$sexes)
    }
    # A length-1 character vector is unboxed to a JSON scalar by
    # toJSON(auto_unbox = TRUE), so a single-element YAML sequence fails the
    # schema's "must be array". training_filter$divisions is a free-length
    # list that can legitimately hold exactly one code, so force it to a
    # JSON array.
    if (!is.null(l$training_filter$divisions) &&
      !is.list(l$training_filter$divisions)) {
      l$training_filter$divisions <- as.list(l$training_filter$divisions)
    }
    leagues[[key]] <- l
  }
  leagues
}

validate_leagues <- function(leagues, schema_path) {
  leagues <- coerce_array_fields(leagues)
  json_text <- jsonlite::toJSON(leagues, auto_unbox = TRUE, null = "null", na = "null")
  schema_text <- readr::read_file(schema_path)

  result <- jsonvalidate::json_validate(json_text, schema_text, verbose = TRUE, engine = "ajv")
  if (!isTRUE(result)) {
    errors <- attr(result, "errors")
    err_lines <- if (!is.null(errors) && nrow(errors) > 0) {
      paste(sprintf("  %s: %s", errors$instancePath, errors$message), collapse = "\n")
    } else {
      "  (no detailed errors returned by validator)"
    }
    stop(paste0("leagues.yml failed schema validation:\n", err_lines), call. = FALSE)
  }
  invisible(TRUE)
}

#' Tag a character vector as UTF-8 without transcoding its bytes.
#'
#' Strings that reach us from `yaml.load()` / R list names carry Encoding
#' "unknown" while strings read back from Parquet carry "UTF-8". Under a C
#' locale (the CI + `Rscript` default) the two compare unequal even when the
#' bytes are identical, so every Icelandic name silently fails to match.
#'
#' Uses `Encoding(x) <- "UTF-8"` (retags only) rather than `enc2utf8()`, which
#' byte-escapes already-correct UTF-8 bytes when the input is tagged "unknown"
#' -- turning "Grindavik"'s `c3 ad` into the literal "Grindav<c3><ad>k".
#'
#' @param x A character vector.
#' @return `x`, retagged.
#' @noRd
tag_utf8 <- function(x) {
  Encoding(x) <- "UTF-8"
  x
}

#' Assert every league's per-sex team_aliases map settles in one pass.
#'
#' [.apply_team_aliases()] looks each name up once. A self-map (`A: A`) marks
#' rows stale that never move. A value that is itself a key makes ingest store
#' a name the store must not hold: a chain (`A: B`, `B: C`) then needs one
#' [renormalise_team_aliases()] run per link, and a cycle (`A: B`, `B: A`)
#' never settles. Checked per sex: the maps are independent, so a name may be
#' stored for one sex and an alias key for the other.
#' @noRd
check_team_aliases <- function(leagues) {
  for (key in names(leagues)) {
    by_sex <- leagues[[key]]$data_source$team_aliases
    for (sx in names(by_sex)) {
      map <- unlist(by_sex[[sx]])
      if (length(map) == 0L) next
      label <- paste0(key, " (", sx, ")")
      self <- names(map)[names(map) == map]
      if (length(self) > 0L) {
        cli::cli_abort(
          c(
            "{label} team_aliases has an alias that maps to itself:",
            "x" = "{.val {self}}"
          ),
          call = NULL
        )
      }
      linked <- map %in% names(map)
      if (any(linked)) {
        links <- paste0(names(map)[linked], " -> ", map[linked])
        cli::cli_abort(
          c(
            "{label} team_aliases maps to a name that is also an alias key:",
            "x" = "{links}",
            "i" = "Point every source spelling straight at the stored name."
          ),
          call = NULL
        )
      }
    }
  }
  invisible(TRUE)
}

#' Filter a loaded leagues list by selector.
#'
#' @param leagues Named list from `load_leagues()`.
#' @param sport,country,league Optional filters.
#' @param active_only If TRUE, keep only leagues with `active = TRUE`.
#' @return Filtered named list.
#' @export
filter_leagues <- function(leagues, sport = NULL, country = NULL,
                           league = NULL, active_only = FALSE) {
  keep <- rep(TRUE, length(leagues))
  names(keep) <- names(leagues)

  if (!is.null(sport)) {
    keep <- keep & vapply(leagues, function(l) identical(l$sport, sport), logical(1))
  }
  if (!is.null(country)) {
    keep <- keep & vapply(leagues, function(l) identical(l$country, country), logical(1))
  }
  if (!is.null(league)) {
    keep <- keep & (names(leagues) == league)
  }
  if (isTRUE(active_only)) {
    keep <- keep & vapply(leagues, function(l) isTRUE(l$active), logical(1))
  }

  leagues[keep]
}
