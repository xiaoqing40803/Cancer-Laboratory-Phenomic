# Figure 1 reviewer dataset

## Figure

Figure 1: Cohort composition and laboratory data landscape across cancer groups.

## Files

- `Figure1_data.rds`: one figure-level RDS dataset containing all data needed to reproduce Figure 1.
- `Figure1_code.R`: R code to reproduce Figure 1 from `Figure1_data.rds`.
- `Figure1_patient_data_deidentified.csv`: readable CSV version of the patient-level data used for panels A and B.
- `Figure1_sample_count_by_group.csv`: readable CSV version of the aggregate sample-count data used for panel C.
- `Figure1_variable_dictionary.csv`: variable-level dictionary.
- `Figure1_privacy_audit.csv`: column-level privacy audit.
- `Figure1_verification.csv`: basic dataset verification summary.

## Dataset contents

`Figure1_data.rds` is a named list with:

- `patient_data`: de-identified patient-level data for Figure 1A and Figure 1B.
- `sample_count_by_group`: aggregate cancer-group-by-sample-type counts for Figure 1C.
- `group_order_primary`: cancer group order used in the figure.
- `verification`: basic dataset checks.
- `privacy_audit`: privacy audit results.
- `metadata`: panel descriptions and de-identification notes.

## De-identification

Raw patient identifiers were replaced with irreversible SHA-256 hashed `Patient_ID` values.
Patient names, raw national ID-like identifiers, hospital identifiers, raw diagnosis text, raw laboratory result text, order text, and timestamps are not included.
Panel C uses aggregate counts only and contains no patient-level identifiers.

## How to reproduce

Run:

```r
source('Figure1_code.R')
```

The reproduced figure will be saved as:

`Figure1_reproduced.png`
