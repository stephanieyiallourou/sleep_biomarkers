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
  matched comparisons including MRI, shared axes, cowplot PNG/PDF exports and
  demographics. Builds a synthetic payload and renders a copied shell in a fresh
  temporary directory. Never renders the actual study report or reads exports.
- `test-report.js`: tests selection filtering and full-precision CSV escaping using
  in-memory invented rows. It reads only the static JavaScript module. Node is a
  verification-only tool; use an ephemeral Nix Node package if it is unavailable.

Do not replace these explicit test commands with a study pipeline run. Report
checks construct **synthetic** outputs only and remove their temporary directories.

The report integration check also verifies exact model-sample scatter layers,
unchanged axes with/without points, both image variants, PNG-only exploration
exports/payloads, and distinct report paths. `test-report-ui.js` runs the real UI
event handlers in a minimal DOM harness using invented records: global toggling
updates both tabs/downloads without resetting selectors, and exploration has no
PDF links. This is a functional DOM test, not a visual browser test.

A successful definition check is not evidence that study data or cached model objects are valid. It validates construction, not analysis execution.
