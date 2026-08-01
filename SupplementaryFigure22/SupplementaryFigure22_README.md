# Supplementary Figure 22 reviewer dataset

## Figure

Supplementary Figure 22: Temporal and split-sample internal validation.

## Files

- `SupplementaryFigure22_data.rds`: figure-level dataset for reproducing Supplementary Figure 22.
- `SupplementaryFigure22_code.R`: reproduction code.
- `SupplementaryFigure22_temporal_split_summary.csv`: panel A split summary.
- `SupplementaryFigure22_calendar_year_event_composition.csv`: panel B calendar-year composition.
- `SupplementaryFigure22_temporal_cox_fully_adjusted.csv`: panel C fully adjusted temporal Cox results.
- `SupplementaryFigure22_temporal_cindex_fully_adjusted.csv`: panel D fully adjusted temporal C-index results.
- `SupplementaryFigure22_sparse_panel_summary.csv`: panel E correlation summary.
- `SupplementaryFigure22_sparse_panel_binned.csv`: panel E binned sparse-panel relationship.
- `SupplementaryFigure22_repeated_split_hr_results.csv`: panel F repeated split HR results.
- `SupplementaryFigure22_repeated_split_hr_summary.csv`: panel F repeated split HR summary.
- `SupplementaryFigure22_temporal_cox_parsimonious.csv`: parsimonious sensitivity Cox results.
- `SupplementaryFigure22_temporal_cindex_parsimonious.csv`: parsimonious sensitivity C-index results.
- `SupplementaryFigure22_repeated_split_hr_summary_parsimonious.csv`: parsimonious repeated split summary.
- `SupplementaryFigure22_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure22_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure22_verification.csv`: verification summary.

## De-identification

No patient identifiers are included.
No patient-level survival times are included.
No patient-level full/sparse burden pairs are included.
No train/test patient ID assignments are included.
Panel E is reproduced from binned aggregate summaries rather than patient-level scatter points.
The internal `nm_base`, `nm_val`, `s22_sparse_scatter`, `train_ids`, `dat_train`, and `dat_test` objects are intentionally excluded.

## How to reproduce

Run:

```r
source('SupplementaryFigure22_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure22_reproduced.png`
