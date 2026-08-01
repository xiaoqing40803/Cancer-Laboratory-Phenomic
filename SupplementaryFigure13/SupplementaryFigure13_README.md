# Supplementary Figure 13 reviewer dataset

## Figure

Supplementary Figure 13: Supporting analyses for trajectory archetypes of longitudinal host-system evolution.

This figure was developed internally as Supplementary Figure 11 and later exported as Supplementary Figure 13.

## Files

- `SupplementaryFigure13_data.rds`: figure-level dataset for reproducing Supplementary Figure 13.
- `SupplementaryFigure13_code.R`: reproduction code.
- `SupplementaryFigure13_cancer_domain_time_trajectories.csv`: aggregate cancer-domain trajectories.
- `SupplementaryFigure13_trajectory_archetype_assignments.csv`: trajectory-level archetype assignments.
- `SupplementaryFigure13_trajectory_long_clustered_rawscale.csv`: aggregate raw-scale trajectory table.
- `SupplementaryFigure13_trajectory_long_clustered_scaled.csv`: aggregate shape-normalized trajectory table.
- `SupplementaryFigure13_archetype_summary_rawscale.csv`: archetype-level raw-scale summary.
- `SupplementaryFigure13_archetype_summary_scaled.csv`: archetype-level scaled summary.
- `SupplementaryFigure13_domain_composition.csv`: domain composition by archetype.
- `SupplementaryFigure13_domain_preference_log2OE.csv`: domain observed/expected enrichment.
- `SupplementaryFigure13_cancer_composition.csv`: cancer-group composition by archetype.
- `SupplementaryFigure13_clustering_sensitivity.csv`: clustering sensitivity summary.
- `SupplementaryFigure13_trajectory_heatmap.csv`: panel E heatmap plotting data.
- `SupplementaryFigure13_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure13_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure13_verification.csv`: basic verification summary.

## De-identification

No patient identifiers are included.
No patient-level longitudinal table is included.
No patient-domain-time score table is included.
No raw laboratory values, timestamps, marker z-scores, or raw score fields are included.
The exported data are aggregate cancer-domain trajectories and trajectory-level clustering summaries only.

## How to reproduce

Run:

```r
source('SupplementaryFigure13_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure13_reproduced.png`
