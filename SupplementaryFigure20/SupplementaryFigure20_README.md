# Supplementary Figure 20 reviewer dataset

## Figure

Supplementary Figure 20: Host-system vulnerability versus conventional laboratory risk indices.

## Files

- `SupplementaryFigure20_data.rds`: figure-level dataset for reproducing Supplementary Figure 20.
- `SupplementaryFigure20_code.R`: reproduction code.
- `SupplementaryFigure20_correlation_matrix_long.csv`: panel A correlation matrix.
- `SupplementaryFigure20_binned_relationships.csv`: panel B binned relationship data.
- `SupplementaryFigure20_scatter_rho.csv`: panel B correlation labels.
- `SupplementaryFigure20_adjusted_cox.csv`: panel C Cox results.
- `SupplementaryFigure20_cindex.csv`: panel D C-index results.
- `SupplementaryFigure20_residual_cox.csv`: panel E residual Cox results.
- `SupplementaryFigure20_sanity_summary.csv`: aggregate sanity summary.
- `SupplementaryFigure20_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure20_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure20_verification.csv`: verification summary.

## De-identification

No patient identifiers are included.
No patient-level laboratory values are included.
No patient-level survival times or event indicators are included.
No patient-level vulnerability scores or residual scores are included.
Panel B is reproduced from binned aggregate summaries rather than patient-level scatter points.
The internal `nm_base` and `s20_scatter` objects are intentionally excluded.

## How to reproduce

Run:

```r
source('SupplementaryFigure20_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure20_reproduced.png`
