###############################################################################
# Data Preparation 1
#   1. Load the data
#   2. Coerce correct variable types
#   3. Convert monetary variables to real values
###############################################################################

library(tidyverse)
library(dplyr)
library(stringr)
library(haven)
library(jsonlite)
library(readxl)

###############################################################################
# 1. Load the data
###############################################################################
# Import names of variables
# "ahs_vars.json" is the output of the Python script "1.1.Import_VariableNames.py"
# that extracts the highlighted variables from the data dictionary

vars <- fromJSON("../Output/Datasets/1.1.ahs_vars.json")

# Import the Data: American Housing Survey of 2015 - 2023

# Define helper function
read_ahs_sas <- function(path, yr, vars_keep = vars) {
  cat("=== Reading year:", yr, "===", "\n")
  read_sas(path) %>%
    # keep only needed columns
    select(
      any_of(vars_keep),
      matches("^REPWEIGHT\\d+$")
    ) %>%
    zap_labels() %>%                      # drop SAS labels → plain types
    mutate(
      CONTROL = as.character(CONTROL),    # keep ID safe
      YEAR = yr
    )
}

dta <- bind_rows(
  read_ahs_sas("../Data/AHS/ahs2015n.sas7bdat", 2015),
  read_ahs_sas("../Data/AHS/ahs2017n.sas7bdat", 2017),
  read_ahs_sas("../Data/AHS/ahs2019n.sas7bdat", 2019),
  read_ahs_sas("../Data/AHS/ahs2021n.sas7bdat", 2021),
  read_ahs_sas("../Data/AHS/ahs2023n.sas7bdat", 2023)
)

###############################################################################
# 2. Coerce correct variable types
###############################################################################
vars_numeric <- c("WEIGHT", "BEDROOMS", "DINING", "FINROOMS","BATHROOMS", 
                  "KITCHENS", "LAUNDY", "STORIES", "NUMPEOPLE", "NUMADULTS", 
                  "NUMELDERS", "NUMOLDKIDS", "NUMYNGKIDS", "HHAGE", "HINCP", 
                  "RENT", "TOTHCAMT", "UTILAMT", "PERPOVLVL", "MARKETVAL", 
                  "MAINTAMT", "REMODAMT"
                )

numeric_regex <- c(
      "^REPWEIGHT\\d+$"               # replicate weights
    )

vars_factor <- c("CONTROL", "DIVISION", "OMB13CBSA", "TENURE", "ENTRYSYS", 
                 "GARAGE", "PORCH", "BLD", "YRBUILT", "GUTREHB", "ACPRIMARY",
                 "FIREPLACE", "HEATTYPE", "ADEQUACY", "UPKEEP", "HSHLDTYPE", 
                 "MULTIGEN", "PARTNER", "DISHH", "HHCITSHP", "HHGRAD", "HHRACE",
                 "HHSEX", "HHSPAN", "FS", "HUDSUB", "RENTSUB", "NEARABAND", 
                 "NEARTRASH", "NHQPCRIME", "NHQPUBTRN", "NHQSCHOOL", "NHQSCRIME", 
                 "RATINGHS", "RATINGNH", "HRATE", "NRATE"
                )

dta <- dta %>% mutate(
    # numeric variables
    across(all_of(vars_numeric), ~ suppressWarnings(as.numeric(as.character(.x)))),
    across(matches(numeric_regex), ~ suppressWarnings(as.numeric(as.character(.x)))),
    # factor variables
    across(all_of(vars_factor), as.factor)
  )

###############################################################################
# 3. Convert monetary variables to real values
###############################################################################
# Import the CPI data to convert monetary values to real values
p_index <- readRDS("../Output/Datasets/0.1.BIP_Deflator.rds")

# Merge deflator by year
dta <- dta %>%
  left_join(p_index %>% select(YEAR, BIP_deflator), by = "YEAR")

# Define monetary variables to convert
monetary_vars <- c("HINCP", "RENT", "TOTHCAMT", "UTILAMT", 
                   "MARKETVAL", "MAINTAMT", "REMODAMT")

# Convert to real 2023 dollars (keeping original as _nom)
dta <- dta %>%
  mutate(
    # Create nominal versions with _nom suffix
    across(
      all_of(monetary_vars),
      ~ .x,
      .names = "{.col}_nom"
    ),
    # Convert originals to real 2023 dollars
    across(
      all_of(monetary_vars),
      ~ .x / BIP_deflator,
      .names = "{.col}"
    )
  )

saveRDS(dta, "../Output/Datasets/1.2.dta_raw1.rds")
