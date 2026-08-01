# Supplementary Figure 15 reviewer dataset

## Figure

Supplementary Figure 15: Outcome follow-up profile.

## Files

- `SupplementaryFigure15_data.rds`: figure-level dataset for reproducing Supplementary Figure 15.
- `SupplementaryFigure15_code.R`: reproduction code.
- `SupplementaryFigure15_followup_histogram_bins.csv`: panel A histogram bin counts.
- `SupplementaryFigure15_followup_summary.csv`: panel A follow-up summary.
- `SupplementaryFigure15_event_cancer_summary.csv`: panel B cancer-group event/censor summary.
- `SupplementaryFigure15_event_cancer_rect.csv`: panel B rectangle plotting table.
- `SupplementaryFigure15_event_cancer_segment_label.csv`: panel B segment-label plotting table.
- `SupplementaryFigure15_event_cancer_total_label.csv`: panel B total-label plotting table.
- `SupplementaryFigure15_covariate_missingness.csv`: panel C covariate missingness summary.
- `SupplementaryFigure15_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure15_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure15_verification.csv`: basic verification summary.

## De-identification

No patient identifiers are included.
No patient-level survival times or patient-level event indicators are included.
Panel A is reproduced from histogram bin counts rather than individual follow-up times.
Panel B is reproduced from cancer-group event/censor counts.
Panel C is reproduced from covariate-level missingness percentages.
The internal `survival_analysis_base_fig6`, `outcome_base_supp15`, and `survival_cohort_data_supp15` tables are intentionally excluded.

## How to reproduce

Run:

```r
source('SupplementaryFigure15_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure15_reproduced.png`
