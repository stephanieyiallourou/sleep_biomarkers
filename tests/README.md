# Data-free checks

Run from the repository root:

```sh
for test in tests/test-*.R; do Rscript --vanilla "$test"; done
```

These checks use synthetic CSVs, source definitions, and temporary stores. They do not load `.env`, read study inputs, inspect the project `_targets/` cache, or fit study models.

- `test-model-outcomes.R`: CSV-to-model-specification parsing.
- `test-variable-exclusions.R`: CSV-to-exclusion-specification parsing.
- `test-pipeline-definition.R`: constructs the active target definitions and dependency graph, treating warnings as failures. Preserves the entrypoint's storage format, uses an empty temporary store, and disables outdated-status inspection.
- `test-target-storage-format.R`: runs a tiny synthetic integer pipeline in a temporary store to reproduce an inspection-harness bug. Adding dynamic branching while inspecting a QS cache with a default-RDS entrypoint can emit `unknown input format`. Preserving the actual entrypoint's `format = "qs"` removes the warning.

A successful definition check is not evidence that study data or cached model objects are valid. It validates construction, not analysis execution.
