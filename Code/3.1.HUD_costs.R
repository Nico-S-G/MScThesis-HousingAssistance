################################################################################
# Average Treatment Effects 1: Costs per Household (HUD)
#   1. Manually input the (nominal) costs and units
#   2. Compute real per capita (i.e. per household) costs
#   3. Estimate Average foregone property taxes (for Public Housing) and merge
#   4. Save HUD table for analysis and as image for the main text
################################################################################

library(tidyr)
library(dplyr)

# Import Price Data for BIP-Deflator
p_index <- readRDS("../Output/Datasets/0.1.BIP_Deflator.rds")

# Import AHS Data to for property taxes
dta_ahs <- readRDS("../Output/Datasets/1.4.finalDesign_full.rds")

################################################################################
# 1. Manually input the (nominal) costs and units
################################################################################
# Source: HUD Congressional Justifications (manually)
# Using Outlays figures (actual expenditures)
HUD_costs <- tibble(
  YEAR              = c(2015,         2017,         2019,         2021,        2023),
  ph_units          = c(1100000,      1000000,      915000,       935000,      856000),
  ph_costs_nom      = c(4349000000,   4319625000,   4458229000,   3573000000,  7087000000),
  hv_units          = c(2400000,      2200000,      2300000,      2300000,     2300000),
  hv_costs_nom      = c(20060000000,  20584148000,  22208044000,  25391173000, 29558000000)
)

################################################################################
# 2. Compute real per capita (i.e. per household) costs
################################################################################
HUD_costs <- HUD_costs %>% 
  mutate(
    # Real costs = nominal costs * BIP_deflator
    ph_costs_real = ph_costs_nom * p_index$BIP_deflator,
    hv_costs_real = hv_costs_nom * p_index$BIP_deflator,
    
    # Per capita costs = costs / # households
    ph_pc_real  = ph_costs_real/ph_units,
    hv_pc_real  = hv_costs_real/hv_units
  )

# Turn per capita costs into monthly per capita costs
HUD_costs <- HUD_costs %>% 
  mutate(
    ph_pc_real_month = ph_pc_real / 12,
    hv_pc_real_month = hv_pc_real / 12
  ) %>%
  select(
    YEAR,
    ph_units, ph_costs_real, ph_pc_real_month,
    hv_units, hv_costs_real, hv_pc_real_month
  )

################################################################################
# 3. Estimate Average foregone property taxes (for Public Housing) and merge
################################################################################
# subset to Public Housing
dta_pubHous <- subset(dta_ahs, pubHous == 1 & !is.na(med_taxs_paid))

# calculate weighted property taxes by year
avg_foregone_taxes <- svyby(
    ~med_taxs_paid,
    ~YEAR,
    design = dta_pubHous,
    FUN = svymean,
    na.rm = TRUE,
    keep.var = FALSE
  ) %>%
  mutate(
    month_foregone_Ptax = statistic/12,           # monthly property taxes paid
    conserv_foregonePtax = month_foregone_Ptax * 0.5,
    mid_foregonePtax = month_foregone_Ptax * 0.7
  ) %>%
  select(YEAR, conserv_foregonePtax, mid_foregonePtax)

HUD_costs <- HUD_costs %>%
  mutate(
    adj_ph_conserv = 
      ph_pc_real_month + avg_foregone_taxes$conserv_foregonePtax,
    adj_ph_mid = ph_pc_real_month + avg_foregone_taxes$mid_foregonePtax
  ) %>%
  select(YEAR,
         ph_units, ph_costs_real, ph_pc_real_month, adj_ph_conserv, adj_ph_mid,
         hv_units, hv_costs_real, hv_pc_real_month)

################################################################################
# 4. Save HUD table for analysis and as tables for the main text
################################################################################
# Save dataset
HUD_summary <- HUD_costs %>% select(
  YEAR,
  ph_pc_real_month, adj_ph_conserv, adj_ph_mid,
  hv_pc_real_month
)
saveRDS(HUD_summary, file = "../Output/Datasets/3.1.HUD_costs.rds")

# Save tables
 # Housing Vouchers
vouch_tbl <- HUD_costs %>%
  select(
    YEAR,
    hv_units, hv_costs_real, hv_pc_real_month
  ) %>%
  mutate(
    hv_units = hv_units/1e6,
    hv_costs_real = hv_costs_real/1e9,
    hv_pc_real_month = round(hv_pc_real_month,0)
  ) %>%
  gt %>%
  cols_label(
    YEAR = "Year",
    hv_units         = "Households (M)",
    hv_costs_real    = "Total Costs (B$)",
    hv_pc_real_month = "Cost per HH ($)"
  )

gtsave(
  vouch_tbl,
  filename = "../Output/Tables/3.1.vouch_costs.png",
  expand = NULL
)

 # Public Housing
pubHous_tbl <- HUD_costs %>%
  select(
    YEAR,
    ph_units, ph_costs_real, ph_pc_real_month, adj_ph_conserv, adj_ph_mid
  ) %>%
  mutate(
    ph_units = ph_units/1e6,
    ph_costs_real = ph_costs_real/1e9,
    ph_pc_real_month = round(ph_pc_real_month,0),
    adj_ph_conserv = round(adj_ph_conserv,0),
    adj_ph_mid = round(adj_ph_mid,0)
  ) %>%
  gt %>%
  cols_label(
    YEAR = "Year",
    ph_units         = "Households (M)",
    ph_costs_real    = "Total Costs (B$)",
    ph_pc_real_month = "Cost per HH ($)",
    adj_ph_conserv = "conserv. Cost per HH ($)",
    adj_ph_mid = "mid Cost per HH ($)"
  )

gtsave(
  pubHous_tbl,
  filename = "../Output/Tables/3.1.pubHous_costs.png",
  expand = NULL
)
