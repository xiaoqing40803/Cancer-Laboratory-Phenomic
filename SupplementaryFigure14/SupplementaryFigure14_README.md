# Supplementary Figure 14 reviewer dataset

## Figure

Supplementary Figure 14: Marker-level longitudinal trajectories beyond representative markers.

This figure was developed internally as Supplementary Figure 12 and later renumbered to Supplementary Figure 14.

## Files

- `SupplementaryFigure14_data.rds`: figure-level dataset for reproducing Supplementary Figure 14.
- `SupplementaryFigure14_code.R`: reproduction code.
- `SupplementaryFigure14_marker_time_trajectories.csv`: marker-level aggregate trajectories.
- `SupplementaryFigure14_marker_early_late_changes.csv`: marker-level early-late changes.
- `SupplementaryFigure14_marker_heatmap.csv`: panel B heatmap data.
- `SupplementaryFigure14_marker_order_heatmap.csv`: marker ordering table for panel B.
- `SupplementaryFigure14_top_increasing_markers.csv`: panel C data.
- `SupplementaryFigure14_top_decreasing_markers.csv`: panel D data.
- `SupplementaryFigure14_cancer_marker_time_trajectories.csv`: cancer-marker-time aggregate trajectories.
- `SupplementaryFigure14_cancer_marker_early_late_changes.csv`: cancer-marker early-late changes.
- `SupplementaryFigure14_cancer_marker_shift_panel.csv`: panel E plotting data.
- `SupplementaryFigure14_tumor_markers_excluded.csv`: tumor-associated marker exclusion summary.
- `SupplementaryFigure14_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure14_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure14_verification.csv`: basic verification summary.

## De-identification

No patient identifiers are included.
The package contains only marker-level and cancer-marker-level aggregate data.
The raw longitudinal table and patient-marker-time table are intentionally excluded.
No raw laboratory values, timestamps, patient-level marker scores, or patient-level trajectories are included.

## How to reproduce

Run:

```r
source('SupplementaryFigure14_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure14_reproduced.png`
