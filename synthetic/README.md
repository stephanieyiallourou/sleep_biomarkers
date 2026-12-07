# Synthetic pipeline runs

Invented inputs that let agents run, debug and inspect the full pipeline
without study data. Everything here describes structure or plausible ranges;
nothing is derived from participant values.

## Files

- `dictionary.csv`: one row per input column the pipeline reads. Columns:
  `file` (`main` or `batch`), `column`, `type` (`id`, `numeric`,
  `categorical`, `string`), `levels` and `probs` (semicolon lists),
  `distribution` (`normal` or `lognormal`), `min`, `typical`, `max`, `block`,
  `missing_pct` (per-variable, in addition to block missingness), `source`
  (`code`, `user` or `literature`) and `notes` (constraints the code imposes).
- `blocks.csv`: whole-block missingness, e.g. all CSF columns missing together.
- `project.R`: this project's generation, built on the workbench package's
  `make_synthetic_table()`: the batch file, invented exclusions and the planted
  effects (`synthetic_effects()`, empty by default: structure only).

Generated inputs (`synthetic/data/`) are gitignored; the three non-ID
configuration files are read from `config/` and the invented exclusions are
written alongside the other generated inputs.

## Running

```sh
just run   # stage 0 generates the inputs, then every output is built
```

A bare `tar_make()` runs the synthetic project (`_targets.yaml`), with its own
store `_targets_synthetic/` and outputs under `outputs/synthetic/`. The
dictionary is a pipeline input, so editing it regenerates the inputs and reruns
what depends on them. A full run takes several minutes; start it as a tracked
background job. Read targets with `tar_read(name)`.

`tests/testthat/test-synthetic-structure.R` checks that generated files match
the dictionary, that the seed reproduces them and that drift is reported by name
only.

## Keeping the dictionary accurate

When the pipeline reads a new input column, add a dictionary row in the same
change. The real run checks every input against the dictionary on each run
(`read_checked()` in stage 1): it stops with missing columns, type mismatches
and undeclared level labels, naming columns and labels only, and ignores real
columns the dictionary does not list. The human operator can send that message
to an agent.

## Planted effects

Return functions from `synthetic_effects()` in `project.R`. Each takes and
returns the generated `data.table` before missingness. Write effects on the
modelled scale (e.g. multiply raw pTau-217 by `exp(beta * x)` because it is
logged in preparation). `synthetic_effects` is a function so targets tracks it:
changing effects changes the inputs and invalidates the synthetic store only.
