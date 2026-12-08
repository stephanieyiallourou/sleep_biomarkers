# Sleep biomarker pipeline

An R `targets` pipeline with a Nix-managed environment, built from the r-workbench project template. `run-synthetic.R` and `run-real.R` list the stages defined under `pipeline/`, with their functions under `R/`.

## Agent safety: read this first

**Agents MUST NOT read any data files or execute any code or command that could reveal study data.** Follow the mandatory confidentiality rules in [`AGENTS.md`](AGENTS.md), including for delegated tools and reviewers.

Work from source and documentation only. Do not inspect `.env`, configuration CSV contents, study inputs, `_targets/`, result tables, plots, reports, or study-related logs. Do not assume tracked files or legacy analyses are safe. Do not run the pipeline, read cached targets, render reports, or synchronize local/remote data.

Any exception requires explicit user authorization for the specific files, operation, and permitted disclosure beforehand. A general request to debug, test, or run something is not sufficient. Ask when uncertain.

## Repository map

- `AGENTS.md`: mandatory agent boundaries and project rules.
- `run-synthetic.R`, `run-real.R`: entry scripts (options, then the stages). `_targets.yaml` makes the synthetic run the default and `TAR_PROJECT=real` the real one.
- `pipeline/`: target lists, one file per stage, read in order: `00-inputs` (synthetic or real file targets), `01-load`, `02-prepare` (the prepared-data schema and the moderation populations), `03-models` (one static layer by cohort, dynamic branching over spec rows inside), `04-results` (tables, curves, demographics, exports), `05-plots`, `06-report`.
- `R/`: functions only, numbered like the pipeline stage that first uses them: `01-load.R`, `02-prepare.R`, `03-models.R`, `04-results.R`, `05-plots.R`, `06-report.R` (stage 0 has no functions here). A function never calls one from a later-numbered file.
- `report/`: self-contained Quarto HTML shells and the selector explorer (JavaScript).
- `synthetic/`: the input dictionary and the project's synthetic generation (`synthetic/README.md`).
- `config/README.md`: configuration semantics and scientific consequences of edits.
- `docs/report-plan.md`, `docs/moderation-plan.md`: approved analysis and report specifications.
- `tests/README.md`: data-free verification instructions and limitations.
- `flake.nix` / `flake.lock`: the environment, from the r-workbench `mkProject` function.
- `justfile`: `just run` (synthetic), `just run-real` (human operator), `just test`, and remote synchronization recipes that are **not** verification commands.

Do not enable disabled analyses or change scientific decisions without explicit approval.

## Environment setup

Run environment commands from the repository root. `nix develop` provides R, Quarto and the packages the project lists in `flake.nix`; `.envrc` selects it for users who have configured direnv. Entering the environment does not authorize execution of study analysis.

For a human operator, `.env.sample` documents the machine-specific input variables. Create a local, untracked `.env` and configure:

- `SLEEP_BIOMARKER_DIR`: input directory; `pipeline/00-inputs.R` expects `example1.csv` inside it.
- `SLEEP_BIOMARKER_BATCH_FILE`: biomarker batch CSV path.
- `OUTPUT_DIR`: optional export root; defaults to `outputs/real`. Do not use an empty value to request the default.

Agents must not read the resulting `.env` or verify these paths by opening inputs. See `config/README.md` for output layout and configuration details.

## Running

| Command | Does |
|---|---|
| `just run` | Generates invented inputs from `synthetic/dictionary.csv` and builds every output from them (about 10 minutes). Needs no data. Safe for agents and collaborators. |
| `just run-real` | Builds from the real inputs named in `.env`. **Human operator, or a specifically authorized task, only.** |
| `just test` | Runs `tests/testthat/` (data-free). |

Each run has its own store (`_targets_synthetic/`, `_targets/`) and outputs (`outputs/synthetic/`, `outputs/real/`), so switching between them rebuilds nothing. Real runs check each input against `synthetic/dictionary.csv` and stop with column names, types and level labels, never values. Execution uses a local `crew` controller with available CPU cores minus one, single-threaded numerical operations inside workers, and QS target storage. Do not change concurrency without agreement.

`targets` reuses its store when rerunning. Agents must not inspect, invalidate, delete, overwrite or synchronize `_targets/` without specific authorization.

## Safe verification

Prefer source inspection. Before executing any check, inspect its source and confirm that the exact invocation uses only synthetic fixtures and temporary stores, does not load `.env`, and cannot read or print study inputs, caches, exports, or sensitive logs. See `tests/README.md` for the intended data-free checks. Do not source `run-real.R` as a shortcut.

## Remote synchronization

The `justfile` recipes transfer study-related files:

- `sync-m3` downloads the remote `_targets/` store and uses `rsync --delete`, which can delete local cache files.
- `push-m3-data` uploads the local `data/` directory.

These are not safe verification commands. Agents must not invoke them without explicit authorization for the transfer and, where applicable, deletion. Remote access and scheduling procedures are not documented here; do not invent them.
