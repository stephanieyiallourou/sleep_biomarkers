# Project invariants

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

## Agent conduct

- Do not access study data or execute the analysis without explicit user permission. Source inspection is the default.

## Maintaining this file

- Proposed invariants require user confirmation before being recorded as confirmed standards.
- Do not assume that every detail of the current pipeline or legacy QMDs is an invariant.
