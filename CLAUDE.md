# ithrottir

Public repo: Bayesian sports forecasts for metill.is. R package `sports`.

- Everything here is public. Never add personal paths, credentials, private
  repo names or anything about betting or bookmaker odds. The one private repo
  named here is metill-platform, the site that reads `data/publish/`.
- `config/leagues.yml` is the source of truth for leagues.
- `data/publish/` is a contract with metill-platform: change it only with the
  matching schema in `config/publish-schemas/` (`tools/gen-publish-schemas.R`).
- Tests: `Rscript -e 'devtools::test()'`. Regenerate NAMESPACE and `man/` with
  `devtools::document()`; never edit them by hand.
- Scrapers must stay polite: keep the existing delays and request limits.
