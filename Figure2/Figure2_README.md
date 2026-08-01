# Figure 2 reproducibility package

## Overview

This folder contains the deidentified and aggregate data required to reproduce Figure 2: multidimensional systemic vulnerability and host-system network architecture across cancer groups.

Figure 2 contains six panels:

- **A** Core systemic vulnerability across cancer groups.
- **B** Extended systemic vulnerability across cancer groups.
- **C** Module-level vulnerability landscape.
- **D** Core-extended vulnerability concordance.
- **E** Cancer-domain bipartite network using the fixed legacy v2 9-domain strong-effect network.
- **F** Host-system domain hub strength.

## Files

- `Figure2_code.R`: Standalone R script to reproduce Figure 2 from `Figure2_data.rds`.
- `Figure2_data.rds`: RDS object containing all data objects required for Figure 2 reproduction.
- `Figure2_patient_scores_deidentified.csv`: Deidentified patient-level derived scores.
- `Figure2_group_summary.csv`: Cancer-group summary statistics for core and extended scores.
- `Figure2_module_summary.csv`: Cancer-by-module summary used for Panel C.
- `Figure2_network_edges.csv`: 9-domain strong-effect cancer-domain network edge table with plotting coordinates.
- `Figure2_network_nodes.csv`: 9-domain network node table with plotting coordinates.
- `Figure2_domain_centrality.csv`: Domain hub strength and degree table for Panel F.
- `Figure2_variable_dictionary.csv`: Variable descriptions.
- `Figure2_verification.csv`: Basic reproducibility verification metrics.
- `Figure2_privacy_audit.csv`: Deidentification and privacy audit checklist.

## Network specification

Panels E-F use the fixed legacy v2 9-domain cancer-domain network. The previous 6-module fallback network is not used in this package.

Expected domain degrees are:

| Domain | Degree |
|---|---:|
| Hematopoietic | 7 |
| Cholestasis | 6 |
| Bilirubin | 6 |
| Liver injury | 7 |
| Nutrition | 4 |
| Inflammation | 3 |
| LDH/injury | 3 |
| Renal/metabolic | 2 |
| Coagulation | 2 |

## Reproduction instructions

Open R in this folder and run:

```r
source("Figure2_code.R")
```

The script will generate:

- `Figure2_reproduced.png`
- `Figure2_reproduced.pdf`

## Required R packages

- dplyr
- tidyr
- ggplot2
- stringr
- scales
- viridis
- cowplot
- grid

## Privacy note

The package contains derived scores and aggregate network summaries only. Original patient identifiers, dates, timestamps, and raw laboratory measurements are not included.

