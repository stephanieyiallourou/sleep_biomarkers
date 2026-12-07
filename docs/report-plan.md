# Approved analysis and reporting plan

Implementation specification agreed in the interactive planning session. This
file contains design decisions only, not study inputs or results.

## Analysis

- Keep primary biomarker and MRI models on their model-specific complete cases.
  MRI profile membership is restricted to MRI outcomes.
- Add a distinct paired cohort **per biomarker** (pTau-217, GFAP, NfL, Aβ42/40).
  Within each predictor and adjustment profile, both fluid models require both
  outcomes and the union of their required covariates, using identical rows.
- Include primary, TST, AHI and WASO adjustments for paired models. Exclude a
  predictor when it is already an adjustment variable for the pair.
- All sensitivity comparisons, including existing biomarker and MRI analyses,
  use a primary-adjusted reference fitted on exactly the sensitivity sample.
  These references do not replace the main primary results.
- Retain existing knot, contrast and prediction-grid functions/defaults: sample
  matching controls consistency, with no new shared-grid machinery.
- Common complete-case models remain primary-adjusted only.
- Keep existing outcome transformations; do not add raw counterparts or a
  redundant scale selector. Both Aβ42/40 ratios are supplied inputs. Remove the
  redundant differently named plasma ratio derivation.
- Apply the explicitly authorized whole-CSF exclusion before transformations,
  including supplied ratios, retaining other measurements. Its ID is specified
  in the preparation target, independently of existing per-variable exclusions.
- Preserve HC3 FDR families: profile × cohort × predictor × outcome family,
  across biomarkers and all three contrasts, separating plasma/CSF/MRI. Matched
  references have no additional q-values. Differences between models are
  descriptive, with raw change and change divided by matched-reference outcome SD.

## Report

A self-contained offline HTML rendered downstream through Quarto/targets,
without model fitting in the document or browser, and without external assets.

- **Primary:** predictor and inference selectors, fluid and MRI panels/tables.
- **Secondary:** valid cohort, adjustment, predictor, outcome/group, inference,
  and (for sensitivities) isolated/overlay selectors. Paired biomarker views show
  both fluids together. Include grouped fluid and MRI views where applicable.
- Default to conventional inference, with HC3 selectable in both tabs. Curves'
  confidence bands follow inference; fitted means stay the same.
- Default contrast: 25th–75th percentile; allow either other contrast or all.
- Tables show outcome, N, contrast, difference/95% CI and p; q only for HC3.
  Sensitivity views always include matched-primary comparison tables.
- No methods section or exploration outputs.
- **Demographics:** overall analysis population, common complete-case cohort,
  and each measurement-available paired cohort (after exclusions, before
  predictor/covariate completeness). Cohort-only selector, not exact model sample.
  Age, sex, BMI; APOE ε4 and diabetes/depression/hypertension medication use;
  seven sleep predictors and AHI. Continuous: mean (SD), median [Q1, Q3].
  Categorical: n (%) using nonmissing denominator. Missing/available counts.
- PNG inline plus embedded PNG and PDF downloads for each selected plot view.
  Approved extension: global observed-points toggle, off by default, switches
  precomputed curve-only/scatter versions and their downloads in both tabs.
  Scatter uses each model's exact fitted sample and modelled outcome scale,
  without identifiers; matched overlays draw the shared observations once.
  Y limits are fitted independently for each displayed outcome/view: curve-only
  plots fit the displayed confidence bands; scatter plots also include all
  observations inside the displayed X window. Both use 4% padding.
  A short visible note distinguishes unadjusted points from adjusted curves.
- Approved extension: `report_mode` selects publication (300 dpi PNG + PDF) or
  exploration (150 dpi lossy WebP only; changed from 100 dpi PNG in the workbench migration). Exploration must not render or embed PDFs.
  The two modes reuse fits/predictions and write distinct asset/report paths.
  Only the selected mode is built; both scatter states are available in either.
  Selection-specific CSVs contain all contrasts at full precision. Separate
  comparison and demographics CSV downloads. No participant-level payload.

## Plotting

- Cowplot theme and panel composition. PNG replaces TIFF as default raster export.
- One x-range per predictor: overall analysis population's 3rd–97th percentiles.
  Each curve draws only within its own model's 3rd–97th percentile range.
- Each outcome/plot variant has its own y-range, fitted to visible confidence
  bands inside the displayed x-window plus 4% padding. Include matched-reference
  bands only in overlay views, and observations only when scatter is enabled
  (within the same x-window). Plasma and CSF remain separate.
- Sensitivity-only is the default view; overlay with matched primary is selectable.

## Approved reporting performance refactor

- Leave preparation, model fits, samples, inference, axes, file names and UI
  behaviour unchanged. Preserve the locally selected report mode.
- Partition full prediction/observation tables once into a `data.table` of compact
  jobs, one row per cohort × adjustment profile × predictor. Each job owns its
  view specifications, data and relevant labels/limits as list-columns.
- Dynamically branch directly over job rows. Reuse individual outcome plots
  within each job to produce all requested views and formats. Return every
  exported path for file tracking. A failed job retries its related views.
- Dynamically encode each completed job's image files into its own tracked
  JSON-lines fragment on a worker. Stream fragments and aggregate tables into
  the payload, then into the final self-contained HTML. No repeated full-sized
  base64 document strings in the publication helper.
- Validate old single-view versus batched exports on synthetic fixtures,
  including byte-identical PNGs, plot/view coverage, both modes, metadata and
  downloads. Benchmark actual temporary `targets`/`crew` schedules, recording
  job counts, input-size estimates, elapsed and coordinator/worker CPU times.
  Synthetic measurements are not claims about study runtime speedups.

## Environment and verification

- Whole environment pinned to nixos-unstable at user request; no local Quarto patch.
- Keep user-modified CSVs/notes uncommitted and untouched. Approved MRI membership
  and plasma ratio label corrections are applied in targets, supporting the
  existing local CSV configuration without reading exclusion contents.
- Inspect and execute only data-free synthetic checks. Never run the study
  pipeline, open its cache, read study data/results, or render a study report.
