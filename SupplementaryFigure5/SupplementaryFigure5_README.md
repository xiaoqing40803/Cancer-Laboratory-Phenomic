# Supplementary Figure 5 reviewer dataset

## Figure

Supplementary Figure 5: Marker-domain dictionary and host-system domain architecture.

## Files

- `SupplementaryFigure5_data.rds`: one figure-level RDS dataset containing all data needed to reproduce Supplementary Figure 5.
- `SupplementaryFigure5_code.R`: R code to reproduce Supplementary Figure 5 from `SupplementaryFigure5_data.rds`.
- `SupplementaryFigure5_marker_dictionary.csv`: marker-level dictionary and aggregate coverage data.
- `SupplementaryFigure5_domain_summary.csv`: domain-level marker, record, and patient coverage summaries.
- `SupplementaryFigure5_tile_data.csv`: panel A tile-map data.
- `SupplementaryFigure5_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure5_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure5_verification.csv`: basic dataset verification summary.

## De-identification

This dataset contains marker-level and domain-level aggregate summaries only.
No patient identifiers, raw laboratory values, laboratory timestamps, or patient-level marker profiles are included.
The record-level object `record_source_s5` and patient-marker-level object `patient_marker_source_s5` are intentionally excluded.

## How to reproduce

Run:

```r
source('SupplementaryFigure5_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure5_reproduced.png`
