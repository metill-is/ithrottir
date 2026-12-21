# The monthly scorecard's workflow (.github/workflows/hbbb-scorecard.yml). It
# compares models and must not be able to change anything: read-only, nothing
# committed, no other workflow started, no forecast made or published.

scorecard_workflow <- here::here(".github", "workflows", "hbbb-scorecard.yml")

read_scorecard_workflow <- function() {
  yml <- yaml::read_yaml(scorecard_workflow)
  # YAML 1.1 reads the key `on` as the boolean TRUE.
  yml$triggers <- yml[["on"]] %||% yml[["TRUE"]]
  yml
}

runs_of <- function(job) vapply(job$steps, function(s) s$run %||% "", character(1))

test_that("the scorecard runs monthly, by hand, and in a short version on its own pull requests", {
  skip_if_not(file.exists(scorecard_workflow), "workflow not present")
  yml <- read_scorecard_workflow()
  expect_setequal(names(yml$triggers), c("schedule", "workflow_dispatch", "pull_request"))
  expect_match(yml$triggers$schedule[[1]]$cron, "^[0-9]+ [0-9]+ [0-9]+ \\* \\*$")
  run <- grep("--cell", runs_of(yml$jobs$cell), value = TRUE)
  expect_length(run, 1L)
  step <- yml$jobs$cell$steps[[which(grepl("--cell", runs_of(yml$jobs$cell)))]]
  expect_identical(step$env$SMOKE, "${{ github.event_name == 'pull_request' && '--max-dates 1' || '' }}")
})

test_that("the scorecard cannot write to the repository or start another workflow", {
  skip_if_not(file.exists(scorecard_workflow), "workflow not present")
  yml <- read_scorecard_workflow()
  expect_identical(yml$permissions, list(contents = "read"))
  for (job in yml$jobs) expect_null(job$permissions)
  code <- grep("^\\s*#", readLines(scorecard_workflow, warn = FALSE), value = TRUE, invert = TRUE)
  for (forbidden in c(
    "git commit", "git push", "git add", "push-with-retry", "gh workflow run", "state_upload",
    "03_fit.R", "05_publish.R"
  )) {
    expect_false(any(grepl(forbidden, code, fixed = TRUE)), info = forbidden)
  }
  # The only secret is the job's own token.
  secrets <- unlist(regmatches(code, gregexpr("secrets[.][A-Za-z_]+", code)))
  expect_identical(unique(secrets), "secrets.GITHUB_TOKEN")
})

test_that("the workflow computes every cell the script combines, and stops before the runner's ceiling", {
  skip_if_not(file.exists(scorecard_workflow), "workflow not present")
  job <- read_scorecard_workflow()$jobs$cell
  src <- readLines(here::here("scripts", "hbbb_v2_scorecard.R"), warn = FALSE)
  line <- grep("^cells <- c\\(", src, value = TRUE)
  cells <- gsub('"', "", regmatches(line, gregexpr('"[a-z-]+"', line))[[1]])
  expect_setequal(unlist(job$strategy$matrix$cell), cells)
  expect_false(isTRUE(job$strategy$`fail-fast`))
  run <- grep("--cell", runs_of(job), value = TRUE)
  minutes <- as.integer(sub("^.*--max-minutes ([0-9]+).*$", "\\1", gsub("\n", " ", run)))
  expect_lt(minutes + 30L, job[["timeout-minutes"]])
  expect_lt(job[["timeout-minutes"]], 360L)
  # The kept fits are saved also when the cell ran out of time.
  save <- Filter(function(s) grepl("^actions/cache/save@", s$uses %||% ""), job$steps)
  expect_length(save, 1L)
  expect_identical(save[[1]]$`if`, "always()")
})

test_that("the scorecard installs R-INLA at the version production's engine tests use", {
  skip_if_not(file.exists(scorecard_workflow), "workflow not present")
  job <- read_scorecard_workflow()$jobs$cell
  engine <- yaml::read_yaml(here::here(".github", "workflows", "inla-engine.yml"))$jobs$engine
  expect_identical(job$env$INLA_VERSION, engine$env$INLA_VERSION)
  expect_identical(job$env$INLA_REPO, engine$env$INLA_REPO)
  expect_true(any(grepl("state_restore.R --stores archive,diagnostics --scope all", runs_of(job), fixed = TRUE)))
})
