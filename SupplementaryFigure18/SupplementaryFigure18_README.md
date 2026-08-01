# Supplementary Figure 18 reviewer dataset

## Figure

Supplementary Figure 18: Cancer-specific outcome associations.

This figure was developed internally as Supplementary Figure S16 and later renumbered to Supplementary Figure 18.

## Files

- `SupplementaryFigure18_data.rds`: figure-level dataset for reproducing Supplementary Figure 18.
- `SupplementaryFigure18_code.R`: reproduction code.
- `SupplementaryFigure18_cancer_group_summary.csv`: cancer-group sample and event counts.
- `SupplementaryFigure18_score_cancer_cox.csv`: panels A/B cancer-specific Cox results.
- `SupplementaryFigure18_cancer_domain_cox.csv`: panels C/D cancer-domain Cox results.
- `SupplementaryFigure18_heatmap_data.csv`: panel C plotting data.
- `SupplementaryFigure18_selected_cancer_domain_forest.csv`: panel D plotting data.
- `SupplementaryFigure18_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure18_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure18_verification.csv`: basic verification summary.

## De-identification

No patient identifiers are included.
No patient-level survival times or patient-level event indicators are included.
No patient-level covariates or vulnerability scores are included.
The package contains only cancer-group-level summaries and Cox model result tables.
The internal `survival_analysis_base_fig6` and `outcome_base_supp18` tables are intentionally excluded.

## How to reproduce

Run:

```r
source('SupplementaryFigure18_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure18_reproduced.png`
