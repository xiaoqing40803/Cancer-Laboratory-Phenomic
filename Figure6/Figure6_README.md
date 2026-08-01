# Figure 6 reviewer dataset

## Figure

Figure 6: Prognostic relevance of systemic vulnerability and pre-landmark longitudinal host-system trajectories.

## Files

- `Figure6_data.rds`: one figure-level RDS dataset containing all data needed to reproduce Figure 6.
- `Figure6_code.R`: R code to reproduce Figure 6 from `Figure6_data.rds`.
- `Figure6_km_curve_baseline.csv`: panel A data.
- `Figure6_baseline_cox_results.csv`: panel B data.
- `Figure6_cindex_summary.csv`: panel C data.
- `Figure6_prelandmark_cox_results.csv`: panel D data.
- `Figure6_adjusted_survival_curves.csv`: panel E data.
- `Figure6_cancer_stratified_cox.csv`: panel F data.
- `Figure6_variable_dictionary.csv`: variable-level dictionary.
- `Figure6_privacy_audit.csv`: column-level privacy audit.
- `Figure6_verification.csv`: basic dataset verification summary.

## De-identification

This dataset contains panel-ready curve coordinates and aggregate model outputs only.
No raw survival spreadsheet, patient identifiers, death dates, censoring dates, baseline dates, raw follow-up times, or patient-level outcome rows are included.

## How to reproduce

Run:

```r
source('Figure6_code.R')
```

The reproduced figure will be saved as:

`Figure6_reproduced.png`
