# Supplementary Figure 17 reviewer dataset

## Figure

Supplementary Figure 17: Sensitivity analyses for prognostic models.

## Files

- `SupplementaryFigure17_data.rds`: figure-level dataset for reproducing Supplementary Figure 17.
- `SupplementaryFigure17_code.R`: reproduction code.
- `SupplementaryFigure17_cancer_group_summary.csv`: cancer-group sample and event counts.
- `SupplementaryFigure17_excluded_small_cancer_groups.csv`: cancer groups excluded in panel E.
- `SupplementaryFigure17_cox_sensitivity_results.csv`: Cox sensitivity model results.
- `SupplementaryFigure17_model_N_event_summary.csv`: model-level N/event summary.
- `SupplementaryFigure17_sensitivity_overview.csv`: optional overview plotting data.
- `SupplementaryFigure17_model_specs.csv`: model specification table.
- `SupplementaryFigure17_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure17_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure17_verification.csv`: basic verification summary.

## De-identification

No patient identifiers are included.
No patient-level survival times or patient-level event indicators are included.
No patient-level covariates, treatment variables, or vulnerability scores are included.
The package contains only cancer-level summaries and Cox model result tables.
The internal `survival_analysis_base_fig6` and `outcome_base_supp17` tables are intentionally excluded.

## How to reproduce

Run:

```r
source('SupplementaryFigure17_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure17_reproduced.png`
