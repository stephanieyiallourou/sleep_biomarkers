# Sleep biomarker pipeline

An R `targets` pipeline with a Nix-managed environment. `_targets.R` orchestrates preparation, modelling, inference, and exports defined under `R/`.

## Agent safety: read this first

**Agents MUST NOT read any data files or execute any code or command that could reveal study data.** Follow the mandatory confidentiality rules in [`AGENTS.md`](AGENTS.md), including for delegated tools and reviewers.

Work from source and documentation only. Do not inspect `.env`, configuration CSV contents, study inputs, `_targets/`, result tables, plots, reports, or study-related logs. Do not assume tracked files or legacy analyses are safe. Do not run the pipeline, read cached targets, render reports, or synchronize local/remote data.

Any exception requires explicit user authorization for the specific files, operation, and permitted disclosure beforehand. A general request to debug, test, or run something is not sufficient. Ask when uncertain.

## Repository map

- `AGENTS.md`: mandatory agent boundaries and coding/scientific standards.
- `_targets.R`: orchestration, environment variables, worker setup, and active target groups.
- `R/constant_targets.R`: analysis specifications and configuration targets.
- `R/data_targets.R`: input paths and data preparation.
- `R/analysis_targets.R`: modelling and inference.
- `R/output_targets.R`: conventional/HC3 predictions, view-specific Y axes, cowplot PNG/PDF views, result exports.
- `R/cohort_helpers.R`: per-biomarker sample matching and sensitivity reference fits.
- `R/demographics_targets.R`: aggregate cohort summaries.
- `R/report_targets.R` and `report/`: self-contained Quarto HTML and selector UI.
- `docs/report-plan.md`: approved analysis/report specification.
- `R/exploration_targets.R`: exploratory targets.
- `R/moderation_targets.R`, `R/moderation_helpers.R`, `report/moderation.*`: sleep × blood-pressure moderation paper (`docs/moderation-plan.md`), written under `<output_root>/moderation`.
- `synthetic/`: invented inputs and an isolated `TAR_PROJECT=synthetic` run (`synthetic/README.md`).
- `config/README.md`: configuration semantics and scientific consequences of edits.
- `tests/README.md`: data-free verification instructions and limitations.
- `flake.nix` / `flake.lock`: R environment and dependency pinning.
- `justfile`: remote synchronization recipes, **not** pipeline execution commands.

Do not enable disabled analyses or change scientific decisions without explicit approval.

## Environment setup

Run environment commands from the repository root. The project provides `nix develop`, pinned to `nixos-unstable`; `.envrc` also selects this flake for users who have configured direnv. The environment includes Quarto, its R interface, and cowplot. Entering the environment does not authorize execution of analysis code.

For a human operator or an explicitly authorized setup task, `.env.sample` documents the machine-specific input variables. Create a local, untracked `.env` and configure:

- `SLEEP_BIOMARKER_DIR`: input directory; `R/data_targets.R` currently expects `example1.csv` inside it.
- `SLEEP_BIOMARKER_BATCH_FILE`: biomarker batch CSV path.
- `OUTPUT_DIR`: optional export root; defaults to `outputs` when unset. Do not use an empty value to request the default.

Agents must not read the resulting `.env` or verify these paths by opening inputs. See `config/README.md` for output layout and configuration details.

## Pipeline execution: human operator or specifically authorized task only

The entrypoint is `_targets.R`; the standard full-run entrypoint is `targets::tar_make()` from the repository root. **This is not a data-free check and agents must not execute it without the specific authorization described above.** Selected-target runs also may read study data and fit models; they are subject to the same restriction.

The active groups are constants, data, analysis, output, demographics, report, and exploration. Interaction targets are commented out. Execution uses a local `crew` controller with available CPU cores minus one, single-threaded numerical/data-table operations inside workers, and QS target storage. Memory requirements are not documented; do not assume a full run is inexpensive or change concurrency without agreement.

`targets` can reuse its existing store when rerunning. Agents must not inspect, invalidate, delete, overwrite, or synchronize `_targets/` to diagnose a problem without specific authorization. Status, error, and log inspection must also be assessed for possible disclosure before use. The source-only definition check described in `tests/README.md` is not evidence that study inputs or cached models are valid.

## Safe verification

Prefer source inspection. Before executing any check, inspect its source and confirm that the exact invocation uses only synthetic fixtures and temporary stores, does not load `.env`, and cannot read or print study inputs, caches, exports, or sensitive logs. See `tests/README.md` for the intended data-free checks. Do not source `_targets.R` as a shortcut.

## Remote synchronization

The `justfile` recipes transfer study-related files:

- `sync-m3` downloads the remote `_targets/` store and uses `rsync --delete`, which can delete local cache files.
- `push-m3-data` uploads the local `data/` directory.

These are not safe verification commands. Agents must not invoke them without explicit authorization for the transfer and, where applicable, deletion. Remote access and scheduling procedures are not documented here; do not invent them.
