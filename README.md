# Cancer-Laboratory-Phenomic
A longitudinal laboratory phenomic atlas of host-system vulnerability across cancers

# Reproducibility package for "A longitudinal laboratory phenomic atlas of host-system vulnerability across cancers"

This repository contains the de-identified data and R code required to reproduce the main analyses and figures in the manuscript.

## Repository contents

- `data/`: de-identified and harmonized marker-level datasets, derived phenotype scores, clinical metadata without direct identifiers, figure-specific source data and data dictionaries.
- `code/`: full R scripts used for preprocessing, harmonization, statistical analyses, network construction and figure generation.
- `NatureMedicine_figure_reproducibility_package/`: figure-specific data and code packages for reproducing main and supplementary figures.
- `session_info.txt` or `renv.lock`: software environment information.

## Software

Analyses were performed in R v4.3.3. Required R packages are listed in `session_info.txt` and/or `renv.lock`.

## Reproducing figures

Each figure folder contains:
- `FigureX_data.rds`
- `FigureX_code.R`
- source data tables
- variable dictionary
- verification file
- README file

To reproduce a figure, open R in the corresponding figure directory and run:

```r
source("FigureX_code.R")
