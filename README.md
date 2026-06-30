# Registered URTI incidence in Poland: a Bayesian model averaging analysis

This repository contains the R code required to reproduce the analyses for the manuscript:

**Registered upper respiratory tract infection incidence in Poland is shaped by an urban-capacity gradient: a multi-domain Bayesian model averaging analysis, 2015–2019**

## Overview

The study applies Bayesian model averaging (BMA) to identify regional determinants of registered upper respiratory tract infection (URTI) incidence across 16 Polish voivodeships over five pre-pandemic years (2015–2019). Twenty candidate variables spanning five domains (socioeconomics, demography, healthcare resources, air pollution, climate, and land use) are evaluated against seven ICD-10 URTI subgroups using a weighted Gaussian approximation to Poisson BMA, with sequential Bayesian false discovery rate (FDR) selection and a BMS-based sensitivity analysis under a deliberately distinct prior specification.

The analysis is conducted in two stages:

1. Bayesian model averaging across all ICD-10 subgroups, including the BMS sensitivity check and stability diagnostics (sign stability, joint inclusion, pairwise screening).
2. Generation of all manuscript figures and tables from the modelling outputs.

## Repository structure

```
R/
  00_variable_dictionary.R         # Variable names, labels, units, and domains
  01_estimate_models.R             # Fits BMA models (BAS + BMS) and stability diagnostics
  02_generate_figures_tables.R     # Generates manuscript figures and tables

data/
  README_data.md                   # Data source and access notes
  urti_poland_2015_2019.csv        # NOT included — see data/README_data.md
  voivodeships_shapefile/          # NOT included — see data/README_data.md

output/
  Generated model outputs, figures, and tables
```

The repository intentionally excludes development archives and one-off hotfix scripts. The two numbered scripts in `R/` represent the final reproducible workflow used for the manuscript.

## Data

The outcome data (registered URTI diagnosis counts from the National Health Fund primary care registry) contain potentially re-identifiable patient information and are **not publicly available**. An anonymised version may be requested from the Agency for Health Technology Assessment and Tariff System in Poland (AOTMiT).

The 20 candidate predictor variables are derived from publicly available sources (Statistics Poland, the Chief Inspectorate of Environmental Protection, and the Institute of Meteorology and Water Management). See `data/README_data.md` for full source details and the exact file structure expected by the scripts.

No individual-level data are included or required; all analyses operate on voivodeship-year aggregates (n = 80).

## Software

Analyses were conducted in R 4.3.

Main R packages used by the analysis:

- sf
- dplyr
- tidyr
- BAS
- BMS
- broom
- lmtest
- tibble
- ggplot2
- patchwork
- scales
- stringr
- flextable
- officer
- ggrepel

## Reproducibility

Run the scripts from the repository root, in order:

```r
source("R/01_estimate_models.R")
source("R/02_generate_figures_tables.R")
```

`01_estimate_models.R` fits the primary BAS model and the BMS sensitivity model for each of the seven ICD-10 subgroups, computes sequential Bayesian FDR thresholds, and runs the stability diagnostics. This step is computationally intensive (BAS explores up to 1,000,000 models per subgroup; BMS runs 200,000 MCMC iterations per subgroup with a 50,000-iteration burn-in).

`02_generate_figures_tables.R` reads `output/BMA/bma_results.rds` and generates all manuscript figures and tables.

## Expected outputs

The first script writes:

```
output/BMA/bma_results.rds
```

The second script writes figures and tables to:

```
output/descriptives/    # Figure 1, Figure S1, Figure S2, Table S1, Table S2
output/BMA/              # Table 1, Table 2, Table S3, Table S4, Figures S3-S11
```

These include manuscript Figure 1, Tables 1–2, and all supplementary figures (S1–S11) and tables (S1–S4) used in the paper.

## Citation

If using this code, please cite the associated manuscript. If using the publicly available predictor data, please also cite Statistics Poland (GUS), the Chief Inspectorate of Environmental Protection (GIOŚ), and the Institute of Meteorology and Water Management (IMGW) as the original data sources, as appropriate.

## Licence

Code in this repository is released under the MIT Licence. The outcome data are not included due to patient confidentiality; the publicly available predictor data are derived from Statistics Poland, GIOŚ, and IMGW, and users should cite these as the original sources.
