# Supplementary Figure 19 reviewer dataset

## Figure

Supplementary Figure 19: Longitudinal trajectory-outcome associations.

## Files

- `SupplementaryFigure19_data.rds`: figure-level dataset for reproducing Supplementary Figure 19.
- `SupplementaryFigure19_code.R`: reproduction code.
- `SupplementaryFigure19_trajectory_centers.csv`: panel A aggregate trajectory centers.
- `SupplementaryFigure19_trajectory_counts.csv`: trajectory archetype counts.
- `SupplementaryFigure19_panelB_histogram.csv`: panel B histogram bin counts.
- `SupplementaryFigure19_km_curve.csv`: panel C aggregate KM curve points.
- `SupplementaryFigure19_trajectory_survival_summary.csv`: panel C trajectory group survival summary.
- `SupplementaryFigure19_continuous_feature_cox.csv`: panel D Cox model results.
- `SupplementaryFigure19_worsening_summary.csv`: panel E worsening group summary.
- `SupplementaryFigure19_worsening_cox.csv`: panel E Cox model results.
- `SupplementaryFigure19_time_window_cox.csv`: panel F Cox model results.
- `SupplementaryFigure19_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure19_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure19_verification.csv`: basic verification summary.

## De-identification

No patient identifiers are included.
No patient-level longitudinal measurements are included.
No patient-level survival times or event indicators are included.
No patient-level trajectory assignments are included.
Panel A is reproduced from aggregate trajectory centers.
Panel B is reproduced from histogram bin counts.
Panel C is reproduced from aggregate KM curve points.
Panels D-F are reproduced from Cox model summaries and aggregate group counts.

## How to reproduce

Run:

```r
source('SupplementaryFigure19_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure19_reproduced.png`
