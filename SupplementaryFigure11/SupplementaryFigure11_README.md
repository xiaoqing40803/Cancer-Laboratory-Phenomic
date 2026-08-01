# Supplementary Figure 11 reviewer dataset

## Figure

Supplementary Figure 11: Host-system marker and domain co-vulnerability structure.

This figure was developed internally as Supplementary Figure 15 and later renumbered to Supplementary Figure 11.

## Files

- `SupplementaryFigure11_data.rds`: figure-level dataset for reproducing Supplementary Figure 11.
- `SupplementaryFigure11_code.R`: reproduction code.
- `SupplementaryFigure11_marker_pair_correlations.csv`: panel A marker-pair aggregate correlations.
- `SupplementaryFigure11_domain_pair_associations.csv`: domain-pair aggregate associations.
- `SupplementaryFigure11_domain_heatmap_data.csv`: panel B heatmap data.
- `SupplementaryFigure11_domain_network_nodes.csv`: panel C network nodes.
- `SupplementaryFigure11_domain_network_edges.csv`: panel C network edges.
- `SupplementaryFigure11_top_domain_pairs.csv`: panel D top domain-pair associations.
- `SupplementaryFigure11_marker_summary.csv`: aggregate marker coverage summary.
- `SupplementaryFigure11_domain_node_summary.csv`: aggregate domain node summary.
- `SupplementaryFigure11_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure11_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure11_verification.csv`: basic verification summary.

## De-identification

This reviewer dataset contains aggregate marker-pair and domain-pair correlations, domain summaries, and network plotting tables only.
No patient identifiers, raw laboratory values, laboratory timestamps, patient-level marker z-scores, patient-domain scores, or patient-marker atlas rows are included.
The internal objects `patient_host_marker_atlas_s11`, `patient_host_marker_atlas_s15`, `patient_marker_wide_s15`, `patient_domain_scores_s15`, and `patient_domain_wide_s15` are intentionally excluded.

## How to reproduce

Run:

```r
source('SupplementaryFigure11_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure11_reproduced.png`
