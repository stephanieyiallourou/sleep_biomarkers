# Agent instructions

## Data confidentiality — mandatory

**Agents MUST NOT read any data files or run any code or command that could reveal study data. Source inspection is the default.**

- Do not open, preview, search, copy, upload, or otherwise inspect data files. This includes raw and processed inputs, configuration CSV contents, participant identifiers, derived tables, exported results, plots, reports, and legacy analysis outputs. A file being tracked by Git does not make its contents safe to inspect.
- Do not inspect the `_targets/` cache, serialized objects, study-related logs, or artifacts from previous runs. These may contain participant data or study results. Do not read `.env`; use `.env.sample` to understand variable names without exposing local settings.
- Do not run the analysis, load cached targets, render reports, or execute code that reads or prints study inputs or results. This includes `tar_make()`, `tar_read()`, `tar_load()`, loading serialized objects, and sourcing `_targets.R` or arbitrary R scripts. Do not invoke remote synchronization recipes.
- Do not use repository-wide content searches or tools that recursively read arbitrary files. Restrict inspection to explicitly selected source and documentation files. Source files containing embedded study values or outputs must be treated as data, not as safe source.
- Data-free checks are permitted only after inspecting their source and confirming that the exact command cannot access study inputs, caches, outputs, or sensitive logs. A test name or “synthetic” label alone is not sufficient. When uncertain, do not run it.
- Never include study data in tool calls, agent/reviewer prompts, messages, screenshots, logs, or external services. Delegated agents must follow these same restrictions; scope reviews to safe source/documentation changes.
- A request to edit, debug, test, or “run the pipeline” is not permission to inspect or reveal data. Any exception requires explicit user authorization for the specific files, operation, and permitted disclosure **before** access. If the scope is unclear, ask first. Otherwise stop at source-only inspection.

**Synthetic runs (proposed, pending user confirmation).** Files under `synthetic/`, the synthetic store `_targets_synthetic/` and `synthetic/outputs/` contain invented data only. Agents may generate, run (`just synthetic` or `TAR_PROJECT=synthetic`), read targets from, and inspect all of them, including plots and reports. The configuration files `config/model_outcomes.csv`, `config/outcome_settings.csv` and `config/predictor_labels.csv` contain no participant data and may be read. `config/variable_exclusions.csv`, `.env`, `_targets/` and real inputs and outputs stay under the rules above. See `synthetic/README.md`.

See `README.md` for repository navigation and operational boundaries, `tests/README.md` for data-free verification, and `config/README.md` for configuration semantics.

## Confirmed standards

- Use `data.table` for tabular data throughout the pipeline and prefer idiomatic `data.table` operations. Model objects, plots, and other non-tabular objects should retain their appropriate types.
- Prioritise readability and a straightforward pipeline over defensive programming. This pipeline targets a known dataset: assume its agreed structure rather than adding verbose type checks, missing-field checks, fallback paths, or graceful recovery. Let unexpected problems error so they can be fixed. This does not prohibit scientifically specified missing-data handling or quality-control exclusions.
- Use dynamic `targets` branching only; do not generate static branches. Branch directly over rows of a `data.table` specification with the default `iteration = "vector"`; use `iteration = "list"` only when a target genuinely returns or needs to aggregate list objects, not to turn a table into row branches.
- Define analysis configuration, specifications, and variations in targets and branch over them. Avoid global configuration variables and hidden dependencies; pass required inputs explicitly to helper functions.

## Pipeline structure

- Keep `_targets.R` as orchestration only. Put target definitions and helpers in the appropriate `R/` modules.
- Separate preparation, modelling, inference, and exports. Changing labels or plot settings should not require refitting models.
- Avoid modifying upstream tables by reference. Use `copy()` before mutating a `data.table` supplied to a helper or inherited from another target.
- Track external input files and exported files with `format = "file"`. Keep file-writing side effects in explicit export targets.
- Prefer explicit, readable specifications over abstraction. Some repetition is acceptable when removing it would make the pipeline harder to understand.

## Scientific behaviour

- Do not silently change analysis decisions during refactoring. Changes to covariates, exclusions, transformations, contrasts, correction families, and plotting limits require explicit user approval.

## Maintaining this file

- Proposed invariants require user confirmation before being recorded as confirmed standards.
- Do not assume that every detail of the current pipeline or legacy QMDs is an invariant.
