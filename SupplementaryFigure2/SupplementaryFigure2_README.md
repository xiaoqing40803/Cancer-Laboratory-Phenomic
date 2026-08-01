# Supplementary Figure 2 reviewer dataset

## Figure

Supplementary Figure 2: Full multi-biospecimen laboratory landscape and non-blood compartmental enrichment.

## Files

- `SupplementaryFigure2_data.rds`: one figure-level RDS dataset containing all data needed to reproduce Supplementary Figure 2.
- `SupplementaryFigure2_code.R`: R code to reproduce Supplementary Figure 2 from `SupplementaryFigure2_data.rds`.
- `SupplementaryFigure2_sample_record_counts_by_cancer.csv`: panel A data.
- `SupplementaryFigure2_sample_patient_counts_by_cancer.csv`: panel B data.
- `SupplementaryFigure2_overall_sample_composition.csv`: panel C data.
- `SupplementaryFigure2_blood_vs_nonblood_records_by_cancer.csv`: panel D data.
- `SupplementaryFigure2_nonblood_enrichment_by_cancer.csv`: panel E data.
- `SupplementaryFigure2_nonblood_patient_proportion_by_cancer.csv`: panel F data.
- `SupplementaryFigure2_nonblood_compartmental_profiles.csv`: panel G data.
- `SupplementaryFigure2_expected_enrichment_examples.csv`: panel H data.
- `SupplementaryFigure2_variable_dictionary.csv`: variable-level dictionary.
- `SupplementaryFigure2_privacy_audit.csv`: column-level privacy audit.
- `SupplementaryFigure2_verification.csv`: basic dataset verification summary.

## De-identification

This dataset contains aggregate panel-ready tables only.
No patient identifiers, raw laboratory records, raw sample descriptions, laboratory timestamps, patient-level laboratory marker profiles, or raw laboratory values are included.
The patient-level harmonized table `labs_s2` is intentionally excluded.

## How to reproduce

Run:

```r
source('SupplementaryFigure2_code.R')
```

The reproduced figure will be saved as:

`SupplementaryFigure2_reproduced.png`
