# Figure 3 reviewer dataset

## Figure

Figure 3: Robustness of host-system phenomic patterns to sampling density and treatment exposure.

## Files

- `Figure3_data.rds`: one figure-level RDS dataset containing all data needed to reproduce Figure 3.
- `Figure3_code.R`: R code to reproduce Figure 3 from `Figure3_data.rds`.
- `Figure3_density.csv`: panel A data.
- `Figure3_domain_coverage.csv`: panel B data.
- `Figure3_sampling_sensitivity.csv`: panel C data.
- `Figure3_treatment_domain.csv`: panel D data.
- `Figure3_treatment_adjusted_effects.csv`: panel E data.
- `Figure3_variable_dictionary.csv`: variable-level dictionary.
- `Figure3_privacy_audit.csv`: column-level privacy audit.
- `Figure3_verification.csv`: basic dataset verification summary.

## De-identification

This dataset contains panel-ready aggregate or model-derived data only.
No raw patient identifiers, hashed patient identifiers, raw laboratory values, timestamps, raw diagnosis text, hospital identifiers, or treatment order text are included.

## How to reproduce

Run:

```r
source('Figure3_code.R')
```

The reproduced figure will be saved as:

`Figure3_reproduced.png`
