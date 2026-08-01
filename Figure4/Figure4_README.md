# Figure 4 reviewer dataset

## Figure

Figure 4: Host-system marker-level phenomic atlas and sparse laboratory vulnerability panel across cancer types.

## Files

- `Figure4_data.rds`: one figure-level RDS dataset containing all data needed to reproduce Figure 4.
- `Figure4_code.R`: R code to reproduce Figure 4 from `Figure4_data.rds`.
- `Figure4_marker_summary.csv`: panel A data.
- `Figure4_bubble_data.csv`: panel B data.
- `Figure4_cancer_burden.csv`: panel C data.
- `Figure4_sparse_marker_panel.csv`: panel D data.
- `Figure4_sparse_vs_full_burden_deidentified.csv`: panel E data.
- `Figure4_cancer_rank_long.csv`: panel F data.
- `Figure4_variable_dictionary.csv`: variable-level dictionary.
- `Figure4_privacy_audit.csv`: column-level privacy audit.
- `Figure4_verification.csv`: basic dataset verification summary.

## De-identification

Raw laboratory records are not included.
Raw patient identifiers were removed. For panel E, patient-level burden comparison uses irreversible SHA-256 hashed `Patient_ID` values.
Raw laboratory values, raw timestamps, diagnosis text, order text, hospital identifiers, and original patient identifiers are not included.

## How to reproduce

Run:

```r
source('Figure4_code.R')
```

The reproduced figure will be saved as:

`Figure4_reproduced.png`
