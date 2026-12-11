# aelectoral2 0.2.0

First production baseline for Morant Consultores.

## New features

- **`nombres_mun`**: official municipality names with accents (INEGI catalog) for the INE
  municipality key used by the electoral bases and `shp/mun_24`, built by `data-raw/nombres_mun.R`.
- **Rentabilidad model** (`R/rentabilidad.R`): electoral profitability scoring and
  classification with `ejecutar_modelo_rentabilidad()`, `clasificar_rentabilidad()`,
  `params_rentabilidad_default()`, and parameter optimization helpers
  (`optimizar_params()`, `objetivo_rentabilidad()`, `vec_a_params()`,
  `params_a_vec()`, `extraer_anios_eleccion()`).
- **Remote data strategy**: hybrid local-first / cache / remote (Google Drive)
  loading via `fetch_remote_data()` and a persistent cache, keeping the installed
  package lightweight. The Drive root is pinned by id
  (`options(aelectoral2.drive_root_id)`, default: the `aelectoral_data` folder in the
  Shared Drive) instead of being looked up by name.

## Infrastructure & quality

- Real `DESCRIPTION` metadata: descriptive title/description, modern `Authors@R`
  block, and version bump to 0.2.0.
- Offline-safe test suite: unit tests for the pure functions (rentabilidad, party
  helpers, color helpers); Google-Drive integration tests now skip cleanly when
  unauthenticated or offline (`tests/testthat/helper-remote.R`).
- Continuous integration via GitHub Actions (`R-CMD-check`).
- Added `README.md`, `NEWS.md` and `CLAUDE.md`.
- Regenerated documentation and `NAMESPACE`.

# aelectoral2 0.1.0

- Initial internal version: `Electoral`, `ElectoralSHP`, `Tablero` and `Graficas`
  R6 classes for Mexican electoral analysis.
