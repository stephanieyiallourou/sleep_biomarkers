# Data-free checks

## Mandatory agent boundary

**Agents MUST NOT read any data files or run any code or command that could reveal study data.** Follow `AGENTS.md`. The commands below are intended to be data-free, not blanket permission to execute tests: first inspect each test's source and any invoked helpers, and confirm the exact command cannot access study inputs, `.env`, the project `_targets/` cache, exports, or sensitive logs. If uncertain, stop and ask. Never substitute a full pipeline run or cached-target inspection for these checks.

Run from the repository root only after that source review:

```sh
nix develop -c bash -c 'set -e; for test in tests/test-model-outcomes.R tests/test-variable-exclusions.R tests/test-paired-analysis.R tests/test-pipeline-definition.R tests/test-target-storage-format.R tests/test-report-shell.R tests/test-report-publication.R tests/test-report.R; do Rscript --vanilla "$test"; done'
node tests/test-report.js
node tests/test-report-ui.js
```

These checks use synthetic CSVs, source definitions, and temporary stores. They do not load `.env`, read study inputs, inspect the project `_targets/` cache, or fit study models.

- `test-model-outcomes.R`: CSV-to-model-specification parsing.
- `test-variable-exclusions.R`: CSV-to-exclusion-specification parsing.
- `test-pipeline-definition.R`: constructs the active target definitions and dependency graph, treating warnings as failures. Preserves the entrypoint's storage format, uses an empty temporary store, and disables outdated-status inspection.
- `test-target-storage-format.R`: runs a tiny synthetic integer pipeline in a temporary store to reproduce an inspection-harness bug. Adding dynamic branching while inspecting a QS cache with a default-RDS entrypoint can emit `unknown input format`. Preserving the actual entrypoint's `format = "qs"` removes the warning.

- `test-paired-analysis.R`: invented measurement/covariate fixtures test paired
  selection, identical reference samples, percentile contrasts, and whole-CSF
  exclusions before transformation. Does not read configuration files.
- `test-report-shell.R`: copies only the four static report sources to a fresh
  temporary directory, renders the data-free Quarto shell, and checks embedding.
- `test-report-publication.R`: runs the actual `tar_quarto` → `publish_report`
  handoff using copied static sources, an invented payload and a fresh temporary
  target store. Confirms HTML includes are not mistaken for the rendered shell.
  Parses only the publication helper, not the project's target definitions.
- `test-report.R`: fits invented synthetic models, checks conventional/HC3 effects,
  matched comparisons including MRI, view-specific Y axes, cowplot PNG/PDF exports and
  demographics. Builds a synthetic payload and renders a copied shell in a fresh
  temporary directory. Never renders the actual study report or reads exports.
- `test-report.js`: tests selection filtering and full-precision CSV escaping using
  in-memory invented rows. It reads only the static JavaScript module. Node is a
  verification-only tool; use an ephemeral Nix Node package if it is unavailable.

Do not replace these explicit test commands with a study pipeline run. Report
checks construct **synthetic** outputs only and remove their temporary directories.

The report integration check also verifies exact model-sample scatter layers,
unchanged X axes and independently fitted Y axes with/without points, both image variants, PNG-only exploration
exports/payloads, and distinct report paths. `test-report-ui.js` runs the real UI
event handlers in a minimal DOM harness using invented records: global toggling
updates both tabs/downloads without resetting selectors, and exploration has no
PDF links. This is a functional DOM test, not a visual browser test.

## Synthetic inputs and moderation

```sh
nix develop -c Rscript --vanilla tests/test-synthetic-structure.R
nix develop -c Rscript --vanilla tests/test-moderation.R
```

- `test-synthetic-structure.R`: generated inputs match `synthetic/dictionary.csv`,
  the seed reproduces them, and the structure check reports each kind of
  mismatch without printing values.
- `test-moderation.R`: the nocturnal hypertension rule, moderator spec crossing
  and the ABPM population, then **effect recovery**: inputs generated with a
  planted N3% × nocturnal hypertension effect on plasma pTau-217 go through the
  real preparation, moderation fit, contrasts and curves, which must recover
  it. Removing the planted effect makes the test fail.

Both generate into temporary directories and read only `synthetic/` files and
the three non-ID configuration CSVs. A full `just synthetic` run is the
end-to-end check (see `synthetic/README.md`).

## Reporting schedule benchmark (synthetic only)

After inspecting `tests/benchmark-report-jobs.R`,
`tests/helpers/report-job-fixture.R` and their explicitly named source helpers:

```sh
nix develop -c Rscript --vanilla tests/benchmark-report-jobs.R
```

This creates invented plot-ready tables (no model fitting or configuration
reads), then compares per-view and batched two-worker schedules in fresh
**temporary** target stores. It tracks synthetic output paths and reads only
those temporary stores/artifacts. Runner subprocesses use `Rscript --vanilla`.
The benchmark compares PNG hashes, file coverage and the actual dynamic
file-vector-to-fragment handoff. It reports elapsed time, CPU time measured
inside the coordinator, summed rendering-worker CPU time, longest rendering
job, and serialized-input size estimates (not measured network traffic).
All benchmark files are removed afterward. It can take a few minutes; timing
is informational, not a flaky speed threshold or a promise about study runs.

`test-report.R` additionally checks input immutability, job data isolation,
byte-identical single-view/batched PNGs, full-precision fragment round-tripping,
publication PDF presence and exploration PDF absence. No production cache or
report is needed for any of these checks.

`nix develop -c Rscript --vanilla tests/test-plot-limits.R` checks independent
4%-padded Y limits with invented plot tables only: visible points, X-window
clipping, isolated/overlay bands, inference selection, unrelated cohort/outcome
isolation, constant ranges, input immutability and batched components. It reads
only the three explicitly named source/fixture files and writes no artifacts.

A successful definition check is not evidence that study data or cached model objects are valid. It validates construction, not analysis execution.
