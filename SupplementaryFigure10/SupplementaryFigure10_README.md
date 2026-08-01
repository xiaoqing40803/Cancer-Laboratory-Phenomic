# Supplementary Figure 10 reviewer dataset

## Figure

Supplementary Figure 10: Treatment-adjusted preservation of cancer-domain architecture.

## Files

- `SupplementaryFigure10_data.rds`: one figure-level RDS dataset containing all data needed to reproduce Supplementary Figure 10.
- `SupplementaryFigure10_code.R`: R code to reproduce Supplementary Figure 10 from `SupplementaryFigure10_data.rds`.
- `SupplementaryFigure10_effect_preservation_table.csv`: panel A cancer-module pair-level model estimates.
- `SupplementaryFigure10_domain_preservation_summary.csv`: panel B module-level preservation summary.
- `SupplementaryFigure10_cancer_preservation_summary.csv`: panel C cancer-level preservation summary.
- `SupplementaryFigure10_largest_treatment_adjustment_shifts.csv`: panel D top shifted pairs.
- `SupplementaryFigure10_largest_treatment_adjustment_shifts_long.csv`: panel D paired-point plotting data.
- `SupplementaryFigure10_label_points.csv`: labels used in panel A.
- `SupplementaryFigure10_analysis_pairs.csv`: aggregate cancer-module pair counts used for model inclusion.
- `SupplementaryFigure10_global_summary.csv`: global preservation metrics.
- `SupplementaryFigure10_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure10_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure10_verification.csv`: basic dataset verification summary.

## De-identification

This dataset contains cancer-module pair-level model estimates and aggregate summaries only.
No patient identifiers, patient-level module scores, treatment variables, demographics, or raw laboratory values are included.
The patient-level objects `s10_patient_domain_input`, `patient_domain_s10`, and `treatment_patient_s10` are intentionally excluded.

## How to reproduce

Run:

```r
source('SupplementaryFigure10_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure10_reproduced.png`
