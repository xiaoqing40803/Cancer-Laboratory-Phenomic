# Supplementary Figure 21 reviewer dataset

## Figure

Supplementary Figure 21: Age-independent vulnerability and biological host aging.

## Files

- `SupplementaryFigure21_data.rds`: figure-level dataset for reproducing Supplementary Figure 21.
- `SupplementaryFigure21_code.R`: reproduction code.
- `SupplementaryFigure21_age_correlation.csv`: panel A correlation labels.
- `SupplementaryFigure21_age_binned_relationships.csv`: panel A binned age relationship data.
- `SupplementaryFigure21_age_adjusted_by_cancer.csv`: panel B cancer-level age-adjusted vulnerability summary.
- `SupplementaryFigure21_km_tertile_curve.csv`: panel C KM curve points.
- `SupplementaryFigure21_km_tertile_summary.csv`: panel C group summary.
- `SupplementaryFigure21_age_adjusted_cox.csv`: panel D Cox model results.
- `SupplementaryFigure21_km_2x2_curve.csv`: panel E KM curve points.
- `SupplementaryFigure21_km_2x2_summary.csv`: panel E group summary.
- `SupplementaryFigure21_aging_overlap_cox.csv`: panel F Cox model results.
- `SupplementaryFigure21_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure21_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure21_verification.csv`: verification summary.

## De-identification

No patient identifiers are included.
No patient-level ages are included.
No patient-level survival times or event indicators are included.
No patient-level vulnerability scores or residual scores are included.
Panel A is reproduced from binned age summaries.
Panels C and E are reproduced from aggregate KM curve points.
The internal `nm_base`, `s21_age_long`, `km_age_resid`, and `s21_2x2` objects are intentionally excluded.

## How to reproduce

Run:

```r
source('SupplementaryFigure21_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure21_reproduced.png`
