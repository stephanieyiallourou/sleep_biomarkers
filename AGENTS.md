# Agent instructions

## Data confidentiality — mandatory

**Agents MUST NOT read any data files or run any code or command that could reveal study data. Source inspection is the default.**

- Do not open, preview, search, copy, upload, or otherwise inspect data files. This includes raw and processed inputs, configuration CSV contents, participant identifiers, derived tables, exported results, plots, reports, and legacy analysis outputs. A file being tracked by Git does not make its contents safe to inspect.
- Do not inspect the `_targets/` cache, serialized objects, study-related logs, or artifacts from previous runs. These may contain participant data or study results. Do not read `.env`; use `.env.sample` to understand variable names without exposing local settings.
- Do not run the analysis, load cached targets, render reports, or execute code that reads or prints study inputs or results. This includes `tar_make()`, `tar_read()`, `tar_load()`, loading serialized objects, and sourcing `run-real.R` or arbitrary R scripts. Do not invoke remote synchronization recipes.
- Do not use repository-wide content searches or tools that recursively read arbitrary files. Restrict inspection to explicitly selected source and documentation files. Source files containing embedded study values or outputs must be treated as data, not as safe source.
- Data-free checks are permitted only after inspecting their source and confirming that the exact command cannot access study inputs, caches, outputs, or sensitive logs. A test name or “synthetic” label alone is not sufficient. When uncertain, do not run it.
- Never include study data in tool calls, agent/reviewer prompts, messages, screenshots, logs, or external services. Delegated agents must follow these same restrictions; scope reviews to safe source/documentation changes.
- A request to edit, debug, test, or “run the pipeline” is not permission to inspect or reveal data. Any exception requires explicit user authorization for the specific files, operation, and permitted disclosure **before** access. If the scope is unclear, ask first. Otherwise stop at source-only inspection.

**Synthetic runs.** Files under `synthetic/`, the synthetic store `_targets_synthetic/`, `outputs/synthetic/` and reports rendered from the synthetic run contain invented data only. Agents may generate, run (`just run`, a bare `tar_make()`), read targets from, and inspect all of them, including plots and reports. The configuration files `config/model_outcomes.csv`, `config/outcome_settings.csv` and `config/predictor_labels.csv` contain no participant data and may be read. `config/variable_exclusions.csv`, `.env`, `_targets/`, `outputs/real/` and real inputs and outputs stay under the rules above. `just run-real` and `TAR_PROJECT=real` belong to the user. See `synthetic/README.md`.

See `README.md` for repository navigation and operational boundaries, `tests/README.md` for data-free verification, and `config/README.md` for configuration semantics.

## Standards

Use the `r-analysis` skill for how R code and the pipeline are written: `data.table`, dynamic branching over spec tables with keys on every output, the stage layout of `pipeline/` and `R/`, no defensive code downstream of preparation, plots and Quarto reports. This project's own rules:

- **One static layer, by cohort.** `pipeline/03-models.R` uses `tar_map()` once, over the three cohorts, because each cohort's models depend on a different dataset; inside it, models branch dynamically over spec rows. Do not statically branch over spec rows.
- **`R/` is numbered like `pipeline/`.** A function goes in the file for the earliest stage that uses it, so a function never calls one from a later-numbered file, and a target in `pipeline/0N-*.R` calls only functions from `R/0M-*.R` with M <= N. The number is not load order: `R/` holds functions only.
- **Preparation is the contract.** `shared_analysis_data` must match `prepared_schema` (`pipeline/02-prepare.R`); later stages assume it. A new prepared column is added to the schema in the same change.
- **Inputs are the dictionary.** A new raw input column is added to `synthetic/dictionary.csv` in the same change.
- **Changing labels or plot settings must not refit models.**
- **Load stage.** Exclusion rows naming columns outside the dictionary are dropped at load (`drop_unread_exclusions()`); the real file lists such columns.
- **Report explorer.** The JavaScript explorer under `report/` stays in this project until a second project needs it.

## Scientific behaviour

- Do not silently change analysis decisions during refactoring. Changes to covariates, exclusions, transformations, contrasts, correction families, and plotting limits require explicit user approval.

## Maintaining this file

- Proposed invariants require user confirmation before being recorded as confirmed standards.
- Do not assume that every detail of the current pipeline or legacy QMDs is an invariant.
