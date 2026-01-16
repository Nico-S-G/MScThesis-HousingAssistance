# Housing Assistance Programs
## Master Thesis - LMU Munich Faculty of Economics

**Author:** Jose Nicolas Sevilla Garcia
**Supervisor:** Professor Francis Wong
**Date:** January 2026

---------------------------------------------------------------------

This is the README file for the code of my Master thesis comparing housing assistance program in the United States using American Housing Survey data (2015)

## Overview

**Main Research question:**
1. Cost-Efficiency: Average Treatment Effect and Marginal Treatment Effect of Public Housing and Housing vouchers on Affordability
2. Allocative Distortion of each program

**Methods:** Weighted OLS, Propensity Score, Generalized Propensity Score, Hedonic Regressions

**Key Findings:**
1. Public Housing is more efficient at the extensive margin
2. Housing vouchers are more efficient at the intensive margin
3. Housing vouchers are less distortive but also allow under-provision

---------------------------------------------------------------------

## Respository Final Structure

```
├── Code/
│   ├── 0.BIP_Deflator.R
│   ├── 1.1.Import_VariableNames.py
│   ├── 1.2.LoadAHS.R
│   ├── 1.3.Prop_Tx.R
│   ├── 1.4.MedianInc_CollapseCategories.R
│   ├── 2. Overview_Plots.R
│   ├── 3.1.HUD_costs.R
│   ├── 3.2.Averages.R
│   ├── 3.3.Covariate_tbl.R
│   ├── 3.4.Weights_Covariates.R
│   ├── 3.5.Year_Binary.R
│   ├── 4.1.SubsidyAmount_Hedonic.R
│   ├── 4.2.Marginal_ContTreatm.R
│   └── 5.Allocative.R
├── Data/
│   ├── AHS/
│   ├── AHS_DictionaryCodebook.pdf
│   ├── Geogr_Indic.xlsx
│   ├── HUD_CongressionalJustifications/
│   └── MedianPropertyTaxes.xlsl
├── Output/
│   ├── Appendix/
│   │  ├── Figures/
│   │  └── Tables/
│   ├── Datasets/
│   ├── Images/
│   └── Tables/
└── README.md
```

---------------------------------------------------------------------

## Software Requirements:

**R Version:** 4.5.1 or higher

**Required Packages**: mentioned at the beginning of each script

---------------------------------------------------------------------

## Replication Instructions
The code requires the National Public Use Files of the American Household Survey ("Flat File") for the years 2015 - 2019 in the SAS format. These data is not included in this repository to avoid limit concerns, but it is publicly available in the official website of the United States Census Bureau. The highlighted Codebook as well as the geographic data is included here.

To pipeline requires an output directory that has the same structure s shown above.

---------------------------------------------------------------------

## Contents

### 0. Prelminary: (BIP_Deflator)
source("Code/0.BIP_Deflator.R")

### 1. Data Preparation:
source("Code/1.1.Import_VariableNames.py")
source("Code/1.2.LoadAHS.R")
source("Code/1.3.Prop_Tax.R")
source("Code/1.4.MedianInc_CollapseCategories.R")

### 2. Overview Plots
source("Code/2.Overview_Plots.R")

### 3. Average Treatment Effects: Binary treatment with Propensity Score
source("Code/3.1.HUD_costs.R")
source("Code/3.2.Averages.R")
source("Code/3.3.Covariate_tbl")
source("Code/3.4.Weights_Covariates.R")
source("Code/3.5.Year_Binary.R")

### 4. Marginal Treatment Effects: Generalized Propensity Score
source("Code/4.1.SubsidyAmount_Hedonic.R")
source("Code/4.2.Marginal_ContTreatm.R")

### 5. Allocative Analysis
source("5.Allocative")

---------------------------------------------------------------------

## Citation
Housing Assistance as Poverty Alleviation Policies, Jose Nicolas Sevilla Garcia, Master Thesis, LMU Munich, 2026

---------------------------------------------------------------------

## Contact

**Email:** nico.sevilla94@gmail.com
**GitHub:**

---------------------------------------------------------------------

## Acknowledgments

I thank my supervisor Prof. Francis Wong, the AHS team at U.S. Census Bureau, and the team at Anthropic for the AI assistant Claude.

---------------------------------------------------------------------

## License

Code: MIT License
Data: Public Domain (U.S. Government work)