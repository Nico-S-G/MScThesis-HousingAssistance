###############################################################################
# Data Preparation 2
#    1. Calculate Median Property Taxes per 'statistical office' region
###############################################################################

library(tidyverse)
library(haven)
library(readxl)
library(matrixStats)
library(gt)
library(patchwork)
library(ggplot2)
library(gridExtra)

###############################################################################
# 1. Calculate Median Property Taxes per 'statistical office' region
###############################################################################
# Import Raw1 data
dta <- readRDS("../Output/Datasets/1.2.dta_raw1.rds")

# Import datasets
 # Tax data: median taxes paid per FIPS
dta_taxs <- read_excel("../Data/MedianPropertyTaxes.xlsx", skip = 1)

 # Geographical data: assign each FIPS to the OMB13CBSA
dta_geog <- read_excel("../Data/Geogr_Indic.xlsx", skip = 2)

###############################################################################
# Merge the datasets to get median taxes paid per OMB13CBSA

# Filter dta_gego and keep only the OMB13CBS that appear in the AHS
omb_vals <- unique(dta$OMB13CBSA)
dta_geog <- dta_geog %>%  filter(CBSA_Code %in% omb_vals) %>%
  mutate(FIPS = str_pad(FIPS_StateCode,  2, pad = "0") %>%
           paste0(str_pad(FIPS_CountyCode, 3, pad = "0"))
  )

# Flter dta_taxs and keep only the FIPS that apper in the dta_geog
fips_vals <- unique(dta_geog$FIPS)
dta_taxs <- dta_taxs %>%  mutate(FIPS = substr(geo_id, 10, 14)) %>%
  filter(FIPS %in% fips_vals)

# Merge data with respect to FIPS to get median taxes per OMB13CBSA
dta_final <- dta_geog %>%
  left_join(dta_taxs, by = "FIPS")

###############################################################################
# Calculate median property taxes paid
# these are the values used to estimate fregone tax revenues
cbsa_taxs <- dta_final %>%
  group_by(CBSA_Code) %>%
  summarise(
    med_taxs_paid = median(real_estate_taxes_med),
    .groups = "drop"
  ) %>%
  rename("OMB13CBSA" = "CBSA_Code")

###############################################################################
# Append Property Taxes to the original dataset
dta <- dta %>%
  left_join(cbsa_taxs,
            by = "OMB13CBSA") %>%
  mutate(
    med_taxs_paid = ifelse(
      OMB13CBSA %in% c("99998", "99999"),
      mean(med_taxs_paid, na.rm = TRUE),
      med_taxs_paid
    )
  )

saveRDS(dta, "../Output/Datasets/1.3.dta_raw2.rds")
