minimal_league <- function(overrides = list()) {
  base <- list(
    sport = "basketball",
    country = "iceland",
    sexes = list("male", "female"),
    active = TRUE,
    data_source = list(results = "kki_basketball", schedule = "kki_basketball"),
    stan_model = "basketball_iceland/2d_student_t_scalarsigma.stan"
  )
  utils::modifyList(base, overrides)
}

schema_path <- function() {
  file.path(rprojroot::find_package_root_file(), "config", "leagues.schema.json")
}

test_that("load_leagues() reads a valid leagues.yml", {
  tmp <- withr::local_tempfile(fileext = ".yml")
  yaml::write_yaml(list(basketball_iceland = minimal_league()), tmp)

  leagues <- load_leagues(tmp, validate = FALSE) # skip validation: the in-memory schema path resolves via here()

  expect_equal(names(leagues), "basketball_iceland")
  expect_equal(leagues$basketball_iceland$sport, "basketball")
  expect_equal(leagues$basketball_iceland$sexes, c("male", "female"))
})

test_that("load_leagues() rejects a schema-invalid yml when validation on", {
  tmp <- withr::local_tempfile(fileext = ".yml")
  yaml::write_yaml(list(
    basketball_iceland = minimal_league(list(sport = "curling")) # invalid enum
  ), tmp)

  expect_error(load_leagues(tmp, schema_path = schema_path()), regexp = "curling|sport")
})

test_that("filter_leagues() narrows by selector", {
  leagues <- list(
    football_iceland   = list(sport = "football", country = "iceland", active = TRUE),
    basketball_iceland = list(sport = "basketball", country = "iceland", active = TRUE),
    football_england   = list(sport = "football", country = "england", active = FALSE)
  )

  expect_setequal(
    names(filter_leagues(leagues, sport = "football")),
    c("football_iceland", "football_england")
  )
  expect_setequal(
    names(filter_leagues(leagues, active_only = TRUE)),
    c("football_iceland", "basketball_iceland")
  )
  expect_equal(
    names(filter_leagues(leagues, league = "basketball_iceland")),
    "basketball_iceland"
  )
})

# ---------------------------------------------------------------------------
# Regression tests for code-review fixes
# ---------------------------------------------------------------------------

test_that("load_leagues() accepts single-sex leagues (C1 regression)", {
  # Single-element sexes must stay as arrays after YAML -> JSON conversion;
  # auto_unbox = TRUE would otherwise flatten them to scalars and trip schema validation.
  tmp <- withr::local_tempfile(fileext = ".yml")
  yaml::write_yaml(list(
    football_england = minimal_league(list(
      sport = "football",
      country = "england",
      sexes = list("male"),
      stan_model = "football_england/model.stan",
      scoring = list(has_ties = TRUE, tie_threshold = 0)
    ))
  ), tmp)

  expect_no_error(load_leagues(tmp, schema_path = schema_path()))
})

test_that("load_leagues() accepts multi-word country league keys (I1 regression)", {
  # handball_czech_republic is a real legacy league; the old regex ^[a-z]+_[a-z]+$ rejected it.
  tmp <- withr::local_tempfile(fileext = ".yml")
  yaml::write_yaml(list(
    handball_czech_republic = minimal_league(list(
      sport = "handball",
      country = "czech-republic",
      sexes = list("male"),
      active = FALSE,
      stan_model = "handball/czech-republic/model.stan"
    ))
  ), tmp)

  expect_no_error(load_leagues(tmp, schema_path = schema_path()))
})

test_that("load_leagues() fails loud when schema file is missing (I2)", {
  tmp <- withr::local_tempfile(fileext = ".yml")
  yaml::write_yaml(list(basketball_iceland = minimal_league()), tmp)

  expect_error(
    load_leagues(tmp, schema_path = "/nonexistent/leagues.schema.json"),
    regexp = "not found"
  )
})

test_that("load_leagues() fails loud when YAML is empty (I3)", {
  empty_tmp <- withr::local_tempfile(fileext = ".yml")
  writeLines("", empty_tmp)

  expect_error(
    load_leagues(empty_tmp, validate = FALSE),
    regexp = "empty|NULL"
  )
})

test_that("load_leagues() rejects a config missing a required field (I4)", {
  tmp <- withr::local_tempfile(fileext = ".yml")
  bad <- minimal_league()
  bad$stan_model <- NULL # drop a required field
  yaml::write_yaml(list(basketball_iceland = bad), tmp)

  expect_error(
    load_leagues(tmp, schema_path = schema_path()),
    regexp = "stan_model|required"
  )
})

test_that("load_leagues() rejects unknown top-level keys (I4)", {
  # The league-key pattern is [a-z_]+ — uppercase letters must trip additionalProperties: false.
  tmp <- withr::local_tempfile(fileext = ".yml")
  yaml::write_yaml(list(Basketball_Iceland = minimal_league()), tmp)

  expect_error(
    load_leagues(tmp, schema_path = schema_path()),
    regexp = "additional|properties|Basketball"
  )
})

test_that("filter_leagues() with no args returns input unchanged (I4)", {
  leagues <- list(
    football_iceland   = list(sport = "football", country = "iceland", active = TRUE),
    basketball_iceland = list(sport = "basketball", country = "iceland", active = FALSE)
  )
  expect_identical(filter_leagues(leagues), leagues)
})

test_that("filter_leagues() applies sport and active_only together (I4)", {
  leagues <- list(
    football_iceland   = list(sport = "football", country = "iceland", active = TRUE),
    football_england   = list(sport = "football", country = "england", active = FALSE),
    basketball_iceland = list(sport = "basketball", country = "iceland", active = TRUE)
  )
  result <- filter_leagues(leagues, sport = "football", active_only = TRUE)
  expect_equal(names(result), "football_iceland")
})

test_that("load_leagues() loads the real config", {
  expect_type(load_leagues(), "list")
})

# --- data_source.team_aliases (2026-09-17) -----------------------------------
# Per sex: a club rename or a reserve-side spelling is
# a fact about one sex's competition, and a flat map rewrote both.

test_that("leagues schema takes team_aliases per sex and rejects a flat map", {
  per_sex <- list(basketball_iceland = minimal_league(list(
    data_source = list(team_aliases = list(male = list(`Long A` = "A")))
  )))
  expect_true(validate_leagues(per_sex, schema_path()))

  flat <- list(basketball_iceland = minimal_league(list(
    data_source = list(team_aliases = list(`Long A` = "A"))
  )))
  expect_error(validate_leagues(flat, schema_path()), "schema validation")
})

test_that("check_team_aliases passes per-sex maps and leagues without one", {
  leagues <- list(
    a = list(data_source = list(team_aliases = list(
      male = list(`Long A` = "A", `Long B` = "B"),
      female = list(`Long A` = "A kv")
    ))),
    b = list(sport = "handball")
  )
  expect_invisible(check_team_aliases(leagues))
})

test_that("check_team_aliases rejects a self-map", {
  leagues <- list(a = list(data_source = list(team_aliases = list(
    male = list(A = "A")
  ))))
  expect_error(check_team_aliases(leagues), "maps to itself")
})

test_that("check_team_aliases rejects a chain and a cycle", {
  # One lookup pass stores A rows as B, itself an alias key: ingest writes a
  # name the store must not hold, and re-normalising never settles.
  chain <- list(a = list(data_source = list(team_aliases = list(
    female = list(A = "B", B = "C")
  ))))
  expect_error(check_team_aliases(chain), "A -> B")
  swap <- list(a = list(data_source = list(team_aliases = list(
    male = list(A = "B", B = "A")
  ))))
  expect_error(check_team_aliases(swap), "also an alias")
})

test_that("a stored name may be an alias key for the other sex only", {
  leagues <- list(a = list(data_source = list(team_aliases = list(
    male = list(X = "Y"),
    female = list(Y = "Z")
  ))))
  expect_invisible(check_team_aliases(leagues))
})

test_that("load_leagues() accepts engine: stan or inla and nothing else", {
  with_engine <- function(value) {
    tmp <- withr::local_tempfile(fileext = ".yml", .local_envir = parent.frame())
    yaml::write_yaml(list(
      football_england = minimal_league(list(
        sport = "football",
        country = "england",
        sexes = list("male"),
        stan_model = "football_england/model.stan",
        engine = value
      ))
    ), tmp)
    tmp
  }
  expect_identical(load_leagues(with_engine("inla"), schema_path = schema_path())$football_england$engine, "inla")
  expect_no_error(load_leagues(with_engine("stan"), schema_path = schema_path()))
  expect_error(load_leagues(with_engine("laplace"), schema_path = schema_path()), "engine|enum|allowed")
})

test_that("load_leagues() accepts engine: inla for every sport it models", {
  # The INLA engine fits football model v2 and, since the handball /
  # basketball switch path, v2 (margin, total) for the two 2DT sports.
  # Whether a league uses it is the league's `engine:` line, which no league
  # sets (test-model-v2.R pins that).
  league_yml <- function(sport, engine) {
    tmp <- withr::local_tempfile(fileext = ".yml", .local_envir = parent.frame())
    league <- list(minimal_league(list(
      sport = sport, country = "iceland", sexes = list("male"),
      stan_model = paste0(sport, "_iceland/model.stan"), engine = engine
    )))
    names(league) <- paste0(sport, "_iceland")
    yaml::write_yaml(league, tmp)
    tmp
  }
  for (sport in c("football", "handball", "basketball")) {
    loaded <- load_leagues(league_yml(sport, "inla"), schema_path = schema_path())
    expect_identical(loaded[[paste0(sport, "_iceland")]]$engine, "inla", info = sport)
    expect_no_error(load_leagues(league_yml(sport, "stan"), schema_path = schema_path()))
  }
  expect_error(
    load_leagues(league_yml("handball", "laplace"), schema_path = schema_path()),
    "engine|enum|allowed"
  )
})
