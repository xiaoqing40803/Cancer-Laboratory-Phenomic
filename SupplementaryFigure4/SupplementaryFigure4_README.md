# Supplementary Figure 4 reviewer dataset

## Figure

Supplementary Figure 4: Marker missingness and coverage landscape.

## Files

- `SupplementaryFigure4_data.rds`: one figure-level RDS dataset containing all data needed to reproduce Supplementary Figure 4.
- `SupplementaryFigure4_code.R`: R code to reproduce Supplementary Figure 4 from `SupplementaryFigure4_data.rds`.
- `SupplementaryFigure4_marker_coverage_by_cancer.csv`: panel A data.
- `SupplementaryFigure4_domain_coverage_by_cancer.csv`: panel B data.
- `SupplementaryFigure4_marker_domain_strip.csv`: marker-domain annotation strip for panel A.
- `SupplementaryFigure4_marker_availability_histogram.csv`: panel C histogram-bin data.
- `SupplementaryFigure4_domain_availability_histogram.csv`: panel D histogram-bin data.
- `SupplementaryFigure4_cancer_group_summary.csv`: aggregate cancer group summary.
- `SupplementaryFigure4_marker_global_summary.csv`: aggregate marker summary.
- `SupplementaryFigure4_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure4_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure4_verification.csv`: basic dataset verification summary.

## De-identification

This dataset contains aggregate panel-ready tables only.
No patient identifiers, raw laboratory values, laboratory timestamps, or patient-level laboratory records are included.
The patient-level object `patient_availability_s4` is intentionally excluded.
Panels C and D are supplied as histogram bin counts rather than patient-level rows.

## How to reproduce

Run:

```r
source('SupplementaryFigure4_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure4_reproduced.png`
