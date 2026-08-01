# Supplementary Figure 7 reviewer dataset

## Figure

Supplementary Figure 7: Cancer-domain co-vulnerability architecture and perturbation breadth supporting Figure 2E.

## Files

- `SupplementaryFigure7_data.rds`: one figure-level RDS dataset containing all data needed to reproduce Supplementary Figure 7.
- `SupplementaryFigure7_code.R`: R code to reproduce Supplementary Figure 7 from `SupplementaryFigure7_data.rds`.
- `SupplementaryFigure7_all_cancer_domain_edges.csv`: all aggregate cancer-domain edges.
- `SupplementaryFigure7_strong_edges.csv`: thresholded strong cancer-domain edges.
- `SupplementaryFigure7_cancer_perturbation_breadth.csv`: panel B data.
- `SupplementaryFigure7_domain_centrality.csv`: panel D data.
- `SupplementaryFigure7_edge_distribution.csv`: panel C data.
- `SupplementaryFigure7_bipartite_node_positions.csv`: panel A node coordinates.
- `SupplementaryFigure7_bipartite_edge_positions.csv`: panel A edge coordinates.
- `SupplementaryFigure7_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure7_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure7_verification.csv`: basic dataset verification summary.

## De-identification

This dataset contains aggregate cancer-domain and network-layout tables only.
No patient identifiers, raw laboratory values, patient-level vulnerability scores, or patient-marker rows are included.
The upstream Figure 2E source object is not included.

## How to reproduce

Run:

```r
source('SupplementaryFigure7_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure7_reproduced.png`
