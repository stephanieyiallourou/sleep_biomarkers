# Analysis configuration

## Model outcomes

Edit `model_outcomes.csv` with one row per profile–outcome combination:

- `analysis_profile`: profile name, such as `primary` or `tst_sensitivity`.
- `outcome`: exact analysis column name; derived names such as `wmh_log` are allowed.
- `extra_covariates`: additional adjustment column names separated by semicolons, for example `eTIV;AHI`. Leave blank for no additional adjustments. Shared base covariates are still defined in R.

Keep the existing headers and save as comma-separated CSV. Spaces around entries are trimmed. Do not use R syntax or empty entries within a semicolon list. Row order is preserved. Profiles are derived from this table; the existing model-specification code expands each row over eligible predictors, excluding predictors already listed as extra covariates.

The file is tracked by `targets`; changing it may change model specifications and trigger refitting. Adding outcomes may also require updating their preparation and display specifications in R.

## Variable exclusions

Edit `variable_exclusions.csv` in a text editor or spreadsheet, and save it as a comma-separated CSV with the existing headers.

- `variable`: exact original dataset column name, before transformations.
- `excluded_subject_ids`: whole-number participant IDs separated by semicolons, for example `34;98;119;222`. Spaces around IDs are allowed. A blank cell means no exclusions for that variable.
- Use one row per variable. Do not include R syntax such as `c(...)`, or a trailing semicolon.

These rules set only the specified measurements to missing (`NA`) for the listed participants, in every analysis profile. They do not delete participant rows. Derived variables inherit the missing values.

The pipeline tracks this CSV as an input file. Changes are picked up on the next run. The reader converts the ID cells into numeric vectors and reports malformed IDs as errors.
