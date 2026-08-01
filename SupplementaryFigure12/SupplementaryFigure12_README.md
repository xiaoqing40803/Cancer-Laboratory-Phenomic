# Supplementary Figure 12 reviewer dataset

## Figure

Supplementary Figure 12: Biological-aging marker subset overlap.

This figure was developed internally as Fancy Figure G and later exported as Supplementary Figure 12.

## Files

- `SupplementaryFigure12_data.rds`: figure-level dataset for reproducing Supplementary Figure 12.
- `SupplementaryFigure12_code.R`: reproduction code.
- `SupplementaryFigure12_marker_set_membership.csv`: marker membership across biological-aging frameworks.
- `SupplementaryFigure12_membership_heatmap.csv`: panel B heatmap data.
- `SupplementaryFigure12_intersection_table.csv`: panel A intersection counts.
- `SupplementaryFigure12_intersection_membership.csv`: panel A intersection membership matrix.
- `SupplementaryFigure12_patient_aging_burden_plot.csv`: de-identified patient-level plotting table for panel C.
- `SupplementaryFigure12_cancer_aging_burden_summary.csv`: cancer-level aging-overlap burden summary.
- `SupplementaryFigure12_marker_burden_ranking.csv`: panel D marker ranking table.
- `SupplementaryFigure12_statistics.csv`: optional statistics.
- `SupplementaryFigure12_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure12_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure12_verification.csv`: basic verification summary.

## De-identification

No patient identifiers are included.
The exported patient plotting table uses a de-identified row index only.
No raw laboratory values, timestamps, patient-marker-level score table, or patient-level marker z-scores are included.
The internal objects `patient_marker_scores_g`, `patient_marker_scores_fg`, and `patient_aging_burden_g` are intentionally excluded.

## How to reproduce

Run:

```r
source('SupplementaryFigure12_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure12_reproduced.png`
