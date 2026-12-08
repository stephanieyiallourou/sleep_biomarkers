# Data-free checks

## Mandatory agent boundary

**Agents MUST NOT read any data files or run any code or command that could reveal study data.** Follow `AGENTS.md`. The commands below are intended to be data-free, not blanket permission to execute tests: first inspect each test's source and any invoked helpers, and confirm the exact command cannot access study inputs, `.env`, the real store `_targets/`, exports, or sensitive logs. If uncertain, stop and ask. Never substitute a real run or real-store inspection for these checks.

Run from the repository root only after that source review:

```sh
just test                       # Rscript: testthat::test_dir("tests/testthat")
node tests/test-report.js
node tests/test-report-ui.js
```

(`just test` and the Node tests need the Nix environment: `nix develop -c …`. Node is a verification-only tool; use an ephemeral Nix Node package if it is unavailable.)

These checks use invented tables, synthetic inputs generated from `synthetic/dictionary.csv`, source definitions and temporary stores. They do not load `.env`, read study inputs, inspect the real `_targets/` store, or fit study models.

## What each test file checks (`tests/testthat/`)

`helper-project.R` loads `R/` and `synthetic/project.R` the way the pipeline does (`R/` holds functions only, so this defines no targets) and provides `expect_all()`, which asserts that every listed condition is TRUE. `helper-report-job-fixture.R` builds invented plot-ready tables.

- `test-config.R`: CSV-to-specification parsing for model outcomes and variable exclusions, including blank/single/multiple covariates, whitespace and malformed-entry errors.
- `test-pipeline-definition.R`: checks that `R/` and `pipeline/` numbering follows the dependency order (no function or target uses a later-numbered file), and constructs both entry scripts' target definitions and dependency graph (warnings are failures, apart from the expected missing `.env` in `run-real.R`). Checks that the synthetic and real runs differ only in reading real paths, and that each cohort's models depend on that cohort's data only.
- `test-target-storage-format.R`: runs a tiny synthetic integer pipeline in a temporary store to reproduce an inspection-harness bug: inspecting a QS store with a default-RDS script emits `unknown input format`. Preserving the entry script's `format = "qs"` removes the warning.
- `test-paired-analysis.R`: invented measurement/covariate fixtures test paired selection, identical reference samples, percentile contrasts, and whole-CSF exclusions before transformation. Does not read configuration files.
- `test-plot-limits.R`: independent 4%-padded Y limits with invented plot tables: visible points, X-window clipping, isolated/overlay bands, inference selection, unrelated cohort/outcome isolation, constant ranges, input immutability and batched components.
- `test-report-shell.R`: copies the static report sources to a fresh temporary directory, renders the data-free Quarto shell, and checks embedding.
- `test-report-publication.R`: runs the actual `tar_quarto` → `publish_report` handoff using copied static sources, an invented payload and a fresh temporary target store. Confirms HTML includes are not mistaken for the rendered shell.
- `test-report.R`: fits invented synthetic models and checks conventional/HC3 effects, matched comparisons including MRI, view-specific Y axes, scatter layers, input immutability, job data isolation, byte-identical single-view/batched PNGs, PNG/PDF and WebP exports, full-precision fragment round-tripping, WebP-only exploration payloads and demographics. Builds a synthetic payload and renders a copied shell in a fresh temporary directory. Never renders a real report or reads exports.
- `test-synthetic-structure.R`: generated inputs match `synthetic/dictionary.csv`, the seed reproduces them, and input drift (a missing column, a retyped column, a new level) is reported by name, type and level label only, never values.
- `test-moderation.R`: the nocturnal hypertension rule, moderator spec crossing and the ABPM population, then **effect recovery**: inputs generated with a planted N3% × nocturnal hypertension effect on plasma pTau-217 go through the real preparation, moderation fit, contrasts and curves, which must recover it. Setting the planted effect to 0 makes the test fail.

`test-report.js` tests selection filtering and full-precision CSV escaping using in-memory invented rows; it reads only the static JavaScript module. `test-report-ui.js` runs the real UI event handlers in a minimal DOM harness using invented records: global toggling updates both tabs/downloads without resetting selectors, and exploration has no PDF links. This is a functional DOM test, not a visual browser test.

A full `just run` (synthetic) is the end-to-end check (see `synthetic/README.md`). A successful definition check is not evidence that study data or cached model objects are valid: it validates construction, not analysis execution.

## Reporting schedule benchmark (synthetic only)

After inspecting `tests/benchmark-report-jobs.R`, `tests/testthat/helper-report-job-fixture.R` and the source files it copies (`R/05-plots.R`, `R/06-report.R`):

```sh
nix develop -c Rscript --vanilla tests/benchmark-report-jobs.R
```

This creates invented plot-ready tables (no model fitting or configuration reads), then compares per-view and batched two-worker schedules in fresh **temporary** target stores. It reads only those temporary stores/artifacts. Runner subprocesses use `Rscript --vanilla`. The benchmark compares PNG hashes, file coverage and the actual dynamic file-vector-to-fragment handoff. It reports elapsed time, CPU time measured inside the coordinator, summed rendering-worker CPU time, longest rendering job, and serialized-input size estimates (not measured network traffic). All benchmark files are removed afterward. It can take a few minutes; timing is informational, not a flaky speed threshold or a promise about study runs.
