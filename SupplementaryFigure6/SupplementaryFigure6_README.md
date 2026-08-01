# Supplementary Figure 6 reviewer dataset

## Figure

Supplementary Figure 6: Robustness of systemic vulnerability burden.

## Files

- `SupplementaryFigure6_data.rds`: one figure-level RDS dataset containing all data needed to reproduce Supplementary Figure 6.
- `SupplementaryFigure6_code.R`: R code to reproduce Supplementary Figure 6 from `SupplementaryFigure6_data.rds`.
- `SupplementaryFigure6_score_density_curves.csv`: panel A density curve data.
- `SupplementaryFigure6_core_extended_2d_bins.csv`: panel B aggregate 2D-bin data.
- `SupplementaryFigure6_burden_comparison_table.csv`: panels C, D, and F cancer-level data.
- `SupplementaryFigure6_all_robustness_estimates_by_cancer.csv`: all cancer-level robustness estimates.
- `SupplementaryFigure6_robustness_long.csv`: panel E data.
- `SupplementaryFigure6_sampling_density_long.csv`: panel F data.
- `SupplementaryFigure6_marker_overall_coverage.csv`: marker-level coverage summary.
- `SupplementaryFigure6_restricted_marker_sets.csv`: common-marker and high-coverage marker sets.
- `SupplementaryFigure6_correlation_labels.csv`: panel correlation labels.
- `SupplementaryFigure6_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure6_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure6_verification.csv`: basic dataset verification summary.

## De-identification

This dataset contains aggregate panel-ready tables only.
No patient identifiers, raw laboratory values, raw marker z-scores, or patient-marker rows are included.
The patient-level object `patient_scores_s6` and patient-marker-level object `atlas_s6` are intentionally excluded.
Panel A is provided as density curve coordinates.
Panel B is provided as two-dimensional binned counts rather than individual patient points.
Panels C-F are cancer-level aggregate summaries.

## How to reproduce

Run:

```r
source('SupplementaryFigure6_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure6_reproduced.png`
