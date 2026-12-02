# AGENTS.md

## Repository layout

- Root: Electron launcher for MIRO Desktop (`main.js`, `components/`, `renderer/`, `preload/`, build config in `package.json` and `build/`).
- `src/`: R/Shiny MIRO app. `app.R` holds the version metadata and loads `main.R`; UI in `UI/` and `modules/`, schemas in `conf/`.
  - JS/CSS sources live in `src/srcjs/` and `src/less/`. After editing them, run `npm run build-full --prefix src` and commit the regenerated `src/www/` files too.
- `server/`: MIRO Server (`auth`, `admin`, `proxy`, `ui` images, Helm chart in `kubernetes/`, `miro_server.py`).
- `r-src/`, `server/shinyproxy`, `server/containerproxy`: mostly GAMS-dev forks included as git submodules. Change those in their upstream repositories.
- `doc/`: Sphinx documentation (`doc/source`).
- `ci/<stage>/`: GitLab CI jobs and scripts, included from `.gitlab-ci.yml`.

## Branches and pipelines

- Feature branches are merged into `develop`. Releases go `develop` → `rc` → `master`. Releases (installers, Docker Hub, Helm chart, production docs) are only published from `master`; `develop` and feature branches publish dev builds and `unstable`/`feature` images to the GitLab registry.
- MR pipelines into `develop` (or any branch other than `master`) are small and start automatically: `lint`, `docs_staging`, `test_linux`, `test_gamspy_models` and `test_server_api` (tests are manual for `Draft:` MRs).
- MR pipelines into `master` run the full pipeline (builds, tests, security scans) after `preflight` is started manually.
- Branch pipelines run automatically on `master` and `develop`. Pushes to other branches wait for the manual `preflight` job; pipelines started via "Run pipeline" start right away.
- The `force-release` pipeline input lets a release through despite failing tests and vulnerability findings.

## Version bumps

- Only edit `MIROVersion` and `MIRORDate` (and `APIVersion` if needed) at the top of `src/app.R`. The `version-fixer` pre-commit hook (`scripts/fixVersion.R`) copies them to `package.json`, `components/globals.js`, `server/admin/global.R`, the server Dockerfiles and `Chart.yaml`.
- Between releases, `MIROVersion` is a development version such as `2.14.9999`. `preflight` on `master` rejects patch numbers ≥ 999 and the version that is currently released.

## Release notes (`doc/source/release.rst`)

- A release that has not shipped yet gets the date placeholder `(xxxx-xx-xx)` directly below its heading. Do not use `(TBD)` or any other text.
- Patch releases are nested below their minor release with a `~` underline, newest first:

  ```rst
  GAMS MIRO 2.14
  --------------

  (2026-11-19)

  GAMS MIRO 2.14.1
  ~~~~~~~~~~~~~~~~

  (xxxx-xx-xx)

  - Release note.
  ```

- Do not fill in the date by hand. On `master`, the `docs_release` job (`scripts/update_docs_release.py`) replaces the placeholder of the latest entry with `MIRORDate` from `src/app.R` and commits the result. It fails if that entry has no `(xxxx-xx-xx)` placeholder or its heading does not match `MIROVersion`.
- Tests: `python3 -m unittest scripts/tests/test_update_docs_release.py`

## What's new dialog (`src/whats-new/`)

- Each minor release has a `<major>.<minor>.json` file shown in the app's "What's new" dialog. Keep it consistent with the release notes.
- In MRs into `master`, `lint` (`scripts/fix_whats_new.sh`) fails if the file for the current version is missing or if a file for a newer version exists.

## Security scans

- The `security` stage scans npm, R and Python dependencies and the server container images; `create_vulnerability_report` combines them into the report published with the docs.
- Reviewed findings that do not apply go in `ci/security/vuln_whitelists/*.json`.
- Unlisted findings fail the report job. In MR pipelines this is allowed to fail; on branch pipelines it fails, and on `master` it blocks publishing unless `force-release` is set.

## Linting and style

- Hooks run with [prek](https://prek.j178.dev) (`prek install`); CI runs `prek run --all-files` in `lint`. If hooks are not installed, run `prek run --files <changed files>` before committing.
- R: tidyverse style via `styler`. HTML: Prettier. JS: ESLint with the Airbnb config; the root config (`npm run lint`) covers the launcher, `src/` has its own config (`src/.eslintrc.json`) used by the webpack build.
- Hooks also rewrite `src/conf/language_schema.json` and `src/conf/config_schema.json`, check for secrets (betterleaks) and fix trailing whitespace and final newlines. Commit the files they change.

## Tests

- R/Shiny app: testthat tests in `src/tests/testthat`, run with `npm test gams_sys_dir=<GAMS dir>` (runs `src/tests/testthat.R`). Update the snapshots in `_snaps/` only for intended UI changes.
- End-to-end tests: Playwright in `e2etests/`.
- MIRO Server tests (`ci/test/`) need Docker and registry access; they run in CI.

## Commits

- Start commit messages with the component in brackets, e.g. `[MIRO]`, `[UI]`, `[Launcher]`, `[Server]`, `[CI]`, `[Doc]`, `[Tests]`, `[GAMSPy]`, `[AI]`, `[Meta]` (version bumps). `[CI skip]` is used by CI itself.
- Do not commit test reports or local artifacts (`dist/`, `playwright-report/`, `test-results/`, zip files).
