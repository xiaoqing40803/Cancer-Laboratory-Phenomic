# Supplementary Figure 16 reviewer dataset

## Figure

Supplementary Figure 16: Incremental predictive value of host-system phenomics.

This figure was developed internally as Supplementary Figure S18 and later renumbered to Supplementary Figure 16.

## Files

- `SupplementaryFigure16_data.rds`: figure-level dataset for reproducing Supplementary Figure 16.
- `SupplementaryFigure16_code.R`: reproduction code.
- `SupplementaryFigure16_apparent_cindex.csv`: panel A apparent C-index.
- `SupplementaryFigure16_bootstrap_optimism_corrected_cindex.csv`: panel B optimism-corrected C-index.
- `SupplementaryFigure16_time_dependent_auc.csv`: panel C time-dependent AUC.
- `SupplementaryFigure16_calibration_24month.csv`: panel D calibration summary.
- `SupplementaryFigure16_decision_curve_24month.csv`: panel E decision curve summary.
- `SupplementaryFigure16_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure16_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure16_verification.csv`: basic verification summary.

## De-identification

No patient identifiers are included.
No patient-level survival times or patient-level event indicators are included.
No patient-level covariates, phenomic scores, or predicted risks are included.
Panel D is reproduced from grouped calibration summaries.
Panel E is reproduced from threshold-level net-benefit summaries.
The internal `survival_analysis_base_fig6` and `analysis_base_supp16` tables are intentionally excluded.

## How to reproduce

Run:

```r
source('SupplementaryFigure16_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure16_reproduced.png`
