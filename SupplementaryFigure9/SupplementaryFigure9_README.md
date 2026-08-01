# Supplementary Figure 9 reviewer dataset

## Figure

Supplementary Figure 9: Within-patient host-system heterogeneity index.

## Files

- `SupplementaryFigure9_data.rds`: figure-level dataset for reproducing Supplementary Figure 9.
- `SupplementaryFigure9_code.R`: reproduction code.
- `SupplementaryFigure9_patient_heterogeneity_plot.csv`: de-identified patient-level plotting table with no patient identifiers.
- `SupplementaryFigure9_cancer_group_heterogeneity_summary.csv`: cancer-level heterogeneity summary.
- `SupplementaryFigure9_high_heterogeneity_examples_anonymized.csv`: anonymized representative examples.
- `SupplementaryFigure9_high_heterogeneity_domain_profiles_anonymized.csv`: anonymized domain profiles for panel D.
- `SupplementaryFigure9_scatter_label_data.csv`: aggregate labels for panel B.
- `SupplementaryFigure9_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure9_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure9_verification.csv`: basic verification summary.

## De-identification

No patient identifiers are included.
The full patient-domain score table and the full patient-level heterogeneity table with true IDs are not included.
Representative high-heterogeneity examples are anonymized as `Example 1`, `Example 2`, etc.
Panel D includes only selected anonymized example profiles required for plotting.

## How to reproduce

Run:

```r
source('SupplementaryFigure9_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure9_reproduced.png`
