# Model state (data/beliefs/) lives in GitHub releases (R/state-store.R).
# Every workflow that reads it restores it first, failing closed; only
# fit.yml uploads it, and git holds only the per-release index files and
# round_predictions_history/.

.wf_dir <- here::here(".github", "workflows")

.wf_steps <- function(file) {
  yml <- yaml::read_yaml(file.path(.wf_dir, file))
  yml$jobs[[1]]$steps
}

.wf_step_at <- function(steps, pattern) {
  hit <- which(vapply(steps, function(s) {
    any(grepl(pattern, c(s$name %||% "", s$run %||% "", s$uses %||% "")))
  }, logical(1)))
  if (length(hit)) hit[[1]] else NA_integer_
}

.wf_restore_args <- function(steps) {
  i <- .wf_step_at(steps, "scripts/state_restore.R")
  run <- steps[[i]]$run
  line <- grep("state_restore.R", strsplit(run, "\n")[[1]], value = TRUE)
  list(at = i, line = line)
}

test_that("fit.yml restores before the fit, uploads after it, then commits only the index", {
  skip_if_not(dir.exists(.wf_dir), "workflow dir not present")
  yml <- yaml::read_yaml(file.path(.wf_dir, "fit.yml"))
  expect_identical(yml$permissions, list(contents = "write"))
  expect_identical(yml$concurrency$group, "fit")
  steps <- yml$jobs$fit$steps
  r <- .wf_restore_args(steps)
  fit <- .wf_step_at(steps, "scripts/03_fit.R")
  up <- .wf_step_at(steps, "scripts/state_upload.R")
  commit <- .wf_step_at(steps, "git commit")
  expect_true(r$at < fit && fit < up && up < commit)
  expect_match(r$line, "--stores latest,extracts,archive,diagnostics", fixed = TRUE)
  expect_match(r$line, "--scope newest", fixed = TRUE)
  expect_match(r$line, "--assert fit", fixed = TRUE)
  # The index as it is on main now, not as this run checked it out.
  expect_match(r$line, "--index-ref FETCH_HEAD", fixed = TRUE)
  expect_match(steps[[r$at]]$run, "git fetch --no-tags --depth=1 origin main", fixed = TRUE)
  expect_identical(steps[[r$at]]$id, "restore")
  expect_identical(steps[[up]]$env$GH_TOKEN, "${{ github.token }}")
  adds <- trimws(grep("git add", strsplit(steps[[commit]]$run, "\n")[[1]], value = TRUE))
  expect_identical(adds, "if [ -d data/state/index ]; then git add data/state/index/; fi")
})

test_that("publish and republish restore a cached 400-day window before publishing", {
  skip_if_not(dir.exists(.wf_dir), "workflow dir not present")
  for (wf in c("publish.yml", "republish.yml")) {
    steps <- .wf_steps(wf)
    r <- .wf_restore_args(steps)
    pub <- .wf_step_at(steps, "scripts/05_publish.R")
    cache <- .wf_step_at(steps, "^actions/cache@")
    expect_true(cache < r$at && r$at < pub, info = wf)
    expect_match(r$line, "--stores extracts,archive --scope window:400 --assert publish", fixed = TRUE)
    w <- steps[[cache]]$with
    expect_identical(w$key, "state-publish-${{ hashFiles('data/state/index/**') }}", info = wf)
    expect_identical(trimws(w$`restore-keys`), "state-publish-", info = wf)
    paths <- trimws(strsplit(trimws(w$path), "\n")[[1]])
    # Never the tracked accumulator: a cached copy would overwrite main's.
    expect_setequal(paths, c(
      "data/beliefs/extracts", "data/beliefs/archive",
      "data/beliefs/.state-manifest.csv"
    ))
  }
})

test_that("the health check and the engine reference restore what they read", {
  skip_if_not(dir.exists(.wf_dir), "workflow dir not present")
  steps <- .wf_steps("healthcheck.yml")
  r <- .wf_restore_args(steps)
  expect_lt(r$at, .wf_step_at(steps, "scripts/07_healthcheck.R"))
  expect_match(r$line, "--stores latest,extracts,archive,diagnostics --scope newest --assert health", fixed = TRUE)
  steps <- .wf_steps("engine-reference.yml")
  r <- .wf_restore_args(steps)
  expect_lt(r$at, .wf_step_at(steps, "scripts/engine_reference.R"))
  expect_match(r$line, "--stores diagnostics --scope all", fixed = TRUE)
})

test_that("no workflow stages model state in git, and no other workflow uploads it", {
  skip_if_not(dir.exists(.wf_dir), "workflow dir not present")
  for (f in list.files(.wf_dir, pattern = "\\.ya?ml$", full.names = TRUE)) {
    lines <- readLines(f, warn = FALSE)
    code <- lines[!grepl("^\\s*#", lines)]
    adds <- grep("git add[^\n]*data/beliefs", code, value = TRUE)
    expect_true(all(grepl("data/beliefs/round_predictions_history/", adds, fixed = TRUE)),
      info = paste(basename(f), adds, collapse = " | ")
    )
    if (basename(f) != "fit.yml") {
      expect_false(any(grepl("state_upload.R", code, fixed = TRUE)), info = basename(f))
    }
  }
})

test_that(".gitignore keeps data/beliefs out of git except round_predictions_history", {
  gi <- readLines(here::here(".gitignore"), warn = FALSE)
  expect_true("data/beliefs/*" %in% gi)
  expect_true("!data/beliefs/round_predictions_history/" %in% gi)
})
