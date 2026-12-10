# ithrottir

Bayesian forecasts for Icelandic football, handball and basketball, and for
international tournaments, as published on [metill.is](https://metill.is).

The repo holds the whole pipeline: it scrapes public results and fixtures from
the Icelandic federations (KSÍ, HSÍ, KKÍ), fits team-strength models, and
writes the forecast files the website reads.

## How it works

1. **Scrape** (`scripts/00_active_competitions.R`, `scripts/01_ingest_results.R`):
   results and schedules go to `data/facts/` as hive-partitioned Parquet.
2. **Fit** (`scripts/03_fit.R`): one model per league and sex. Football uses a
   bivariate Poisson model; handball and basketball a bivariate Student-t model
   of the two scores. Production fits use Stan (`Stan/`). A second engine
   (model v2, fitted with INLA) is built and checked weekly against Stan
   reference fits (`research/`), but no league uses it yet.
3. **Publish** (`scripts/05_publish.R`): match probabilities, final-table
   simulations and team strengths go to `data/publish/` as JSON, validated
   against the schemas in `config/publish-schemas/`.

Model state (the posteriors and extracts under `data/beliefs/`) is not in git.
Each fit run uploads the partitions it wrote to a new GitHub release, one
`.tar.gz` per partition, and commits a small index file under
`data/state/index/` listing them with their sha256. Workflows restore what they
need with `scripts/state_restore.R`, which verifies every download and fails if
anything is missing (`R/state-store.R`).

`config/leagues.yml` lists every league and its settings. The GitHub Actions
workflows in `.github/workflows/` run the steps on a schedule.

## Layout

| Path | What |
| --- | --- |
| `R/` | the `sports` R package: scraping, storage, models, publishing |
| `Stan/`, `research/` | Stan programs (production and reference) |
| `scripts/` | command-line entry points, including `nt/`, `wc/` and `ih/` for national-team tournaments |
| `config/` | league settings, publish schemas, tournament structures |
| `data/facts/` | results and schedules |
| `data/publish/` | the published forecasts |
| `data/state/index/` | index of the model-state releases |
| `data/archive/` | every forecast as it was published, for later scoring |
| `tests/` | testthat suite |

## Running it

```bash
Rscript -e 'devtools::install_deps(dependencies = TRUE)'
Rscript -e 'devtools::test()'
```

INLA comes from its own repository (`https://inla.r-inla-download.org/R/stable`)
and CmdStan is needed for the reference fits.

## Licence

Code: MIT (see `LICENSE`). Forecasts and other model outputs in `data/publish/`
and `data/archive/`: CC BY 4.0 (see `DATA-LICENSE.md`). Results and fixtures in
`data/facts/` are facts collected from the federations' public websites; no
licence is claimed for them.
