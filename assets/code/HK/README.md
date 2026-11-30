# Saved results

Each numbered subfolder is produced by the notebook with the same number.

## Output catalog

| Folder | Figures and reusable output |
|---|---|
| `1_main/` | Main decomposition, group means, condensed introduction, sampling-weighted, and strong-GATE figures; version-specific APOs and ATEs in `version_outcomes_returns.pdf`/`.png` and `.tex`/`.csv`; access-group treatment-version table in `jc_versions_gender.tex` and `.csv`; full log-scale relative-propensity CDFs; `jc_overlap_gender.tex` and `.csv`; detailed gender/version diagnostics in `overlap_diagnostics_by_gender.csv` |
| `2_aggregate/` | Sankey diagram for the seven, 12, and 14 versions, component estimates, and paired differences with joint Wald tests in `version_definition_comparison.csv` and the accompanying figures |
| `3_ensemble/` | Ensemble decomposition, $\Delta_k$ comparison, and ensemble weights |
| `4_components/` | Treatment-version contributions in `dim_version_contributions.pdf` and `.png`; estimates, standard errors, pointwise and simultaneous interval endpoints, and p-values in `dim_version_contributions.csv` |
| `5_placebo/` | Main placebo timeline, waterfalls on local and main-outcome scales, `main_placebo_comparison.pdf`/`.svg`/`.png`, ATEs, GATEs, and female-minus-male GATE differences; appendix specifications A1--A3, component precision, and out-of-fold outcome R-squared relative to treatment-specific training-fold means in `placebo_outcome_r_squared.csv`/`.tex` |
| `6_sensitivity/` | $\Delta_2$ sensitivity curve with the main Placebo calibration; appendix curve with all four calibrations; `placebo_calibrations.csv` and `sensitivity_at_placebos.csv` |
| `7_centering/` | Centering point-estimate and log-color p-value heatmaps, one-reference slices, and CSVs for the grid, selected reference scenarios, and component ranges |
| `8_robustness_summary/` | Component estimates for eleven specifications in `final_delta_robustness_comparison.csv` and ten paired comparisons with joint tests in `main_minus_robustness_differences.csv`, each with a PDF and PNG figure |

The reusable `.RData` objects passed between notebooks are stored in `../images/`; they are computational handoffs, not reader-facing result tables. Notebook 2 writes both fitted treatment-version decompositions to `Image_aggregate.RData` for Notebook 8. Notebook 7 writes `Image_centering.RData`, which supplies the Female and Male reference results to Notebook 8. The prepared analysis data are stored as `../data/data_main.rds`, while the canonical control matrix is part of the Notebook 1 handoff `../images/Image_main.RData`.
