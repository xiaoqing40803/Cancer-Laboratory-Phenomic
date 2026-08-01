# Supplementary Figure 8 reviewer dataset

## Figure

Supplementary Figure 8: Patient-level host-system phenomic map.

## Files

- `SupplementaryFigure8_data.rds`: figure-level dataset for reproducing Supplementary Figure 8.
- `SupplementaryFigure8_code.R`: reproduction code.
- `SupplementaryFigure8_patient_embedding_plot.csv`: de-identified patient-level plotting coordinates with no patient identifiers.
- `SupplementaryFigure8_pca_domain_loadings.csv`: PCA domain loadings.
- `SupplementaryFigure8_pca_domain_loadings_plot.csv`: PCA loading arrow coordinates.
- `SupplementaryFigure8_treatment_availability.csv`: aggregate treatment availability summary.
- `SupplementaryFigure8_cancer_group_counts.csv`: aggregate cancer group counts.
- `SupplementaryFigure8_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure8_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure8_verification.csv`: basic verification summary.

## De-identification

The exported patient plotting table removes patient identifiers.
No raw laboratory values, laboratory timestamps, marker-level measurements, marker z-scores, or patient-domain score matrix are included.
The objects `patient_domain_scores_fe`, `patient_domain_wide_fe`, `patient_domain_imputed_fe`, `domain_matrix_fe`, `domain_matrix_scaled_fe`, and `patient_host_marker_atlas_fe` are intentionally excluded.

## How to reproduce

Run:

```r
source('SupplementaryFigure8_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure8_reproduced.png`
