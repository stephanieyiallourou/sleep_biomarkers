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
- `effects.R`: optional planted effects applied before missingness. Empty by
  default (structure only).
- `core.R`: generic dictionary-driven generator (plain R/`data.table`), from
  the agent-workshop `synthetic-data` skill. Edit `project.R` instead.
- `project.R`: this project's hooks: batch file, invented exclusions, config
  copies, `real_input_paths()` and `generate_synthetic_inputs()`.
- `generate.R`: entry point. Writes `synthetic/data/` (gitignored):
  `example1.csv`, `biomarker_batches.csv` and `config/` (three copied non-ID
  configuration files plus invented exclusions).
- `check-structure.R` (generic): compares a file with the dictionary and prints only
  column names, types and level labels that differ.

## Running

```sh
just synthetic   # regenerate inputs, then TAR_PROJECT=synthetic tar_make()
```

`TAR_PROJECT=synthetic` selects the `_targets.yaml` project with its own store,
`_targets_synthetic/`. `_targets.R` then skips `.env` and uses
`synthetic/data`, `synthetic/data/config` and `synthetic/outputs`. Generated
data, the synthetic store and outputs are gitignored. A full run takes several
minutes; start it as a tracked background job. Targets in the synthetic store
can be read with `tar_read(name, store = "_targets_synthetic")`.

`tests/test-synthetic-structure.R` checks that generated files match the
dictionary and that the seed reproduces them.

## Keeping the dictionary accurate

When the pipeline reads a new input column, add a dictionary row in the same
change. A human operator can check both real files, with paths read from
`.env` as in `_targets.R`:

```sh
nix develop -c Rscript --vanilla synthetic/check-structure.R
```

Agents run it only with an explicit synthetic file, e.g.
`synthetic/check-structure.R main synthetic/data/example1.csv`, which never
reads `.env`.

It reports missing columns, type mismatches and undeclared level labels, and
counts undeclared columns. Review the output before sharing it with an agent.

## Planted effects

Add functions to `synthetic_effects` in `effects.R`. Each takes and returns the
generated `data.table` before missingness. Write effects on the modelled scale
(e.g. multiply raw pTau-217 by `exp(beta * x)` because it is logged in
preparation). Changing effects changes the inputs and invalidates the synthetic
store only.
