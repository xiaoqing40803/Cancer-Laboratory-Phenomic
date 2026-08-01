# Supplementary Figure 3 reviewer dataset

## Figure

Supplementary Figure 3: Blood-derived host-system marker composition.

## Files

- `SupplementaryFigure3_data.rds`: one figure-level RDS dataset containing all data needed to reproduce Supplementary Figure 3.
- `SupplementaryFigure3_code.R`: R code to reproduce Supplementary Figure 3 from `SupplementaryFigure3_data.rds`.
- `SupplementaryFigure3_record_composition_by_sample_type.csv`: panel A data.
- `SupplementaryFigure3_marker_sample_composition.csv`: panel B data.
- `SupplementaryFigure3_domain_sample_composition.csv`: panel C data.
- `SupplementaryFigure3_records_per_marker.csv`: panel D data.
- `SupplementaryFigure3_marker_domain_strip.csv`: marker-domain annotation data for panel B.
- `SupplementaryFigure3_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure3_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure3_verification.csv`: basic dataset verification summary.

## De-identification

This dataset contains aggregate panel-ready tables only.
No patient identifiers, raw laboratory values, raw laboratory timestamps, raw sample descriptions, or patient-level laboratory records are included.
The record-level objects `record_raw_s3` and `record_s3` are intentionally excluded.

## How to reproduce

Run:

```r
source('SupplementaryFigure3_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure3_reproduced.png`
