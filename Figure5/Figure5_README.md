# Figure 5 reviewer dataset

## Figure

Figure 5: Longitudinal host-system evolution with trajectory archetypes.

## Files

- `Figure5_data.rds`: one figure-level RDS dataset containing all data needed to reproduce Figure 5.
- `Figure5_code.R`: R code to reproduce Figure 5 from `Figure5_data.rds`.
- `Figure5_timeline.csv`: panel A data.
- `Figure5_pan_domain_trajectory.csv`: panel B data.
- `Figure5_domain_delta.csv`: panel C data.
- `Figure5_burden_trajectory.csv`: panel D data.
- `Figure5_marker_trajectory.csv`: panel E data.
- `Figure5_archetype_centers.csv`: panel F data.
- `Figure5_archetype_assignment_matrix.csv`: panel G data.
- `Figure5_archetype_summary.csv`: archetype summary table.
- `Figure5_variable_dictionary.csv`: variable-level dictionary.
- `Figure5_privacy_audit.csv`: column-level privacy audit.
- `Figure5_verification.csv`: basic dataset verification summary.

## De-identification

This dataset contains panel-ready aggregate or model-derived data only.
No raw patient identifiers, hashed patient identifiers, raw laboratory values, original timestamps, diagnosis text, hospital identifiers, or order records are included.
Patient-level longitudinal marker/domain atlases are not included.

## How to reproduce

Run:

```r
source('Figure5_code.R')
```

The reproduced figure will be saved as:

`Figure5_reproduced.png`
