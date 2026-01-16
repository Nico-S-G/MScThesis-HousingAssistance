################################################################################
# Average Treatment Effects 2: Cost-Benefits-Ratio (unconditional averages)
#    1. Define subsets with different thresholds as % of Median Income
#    2. Function: conditional averages with a trimming rule (per year)
#    3. Function: combine tables with and without trimming & run for all
#    4. Function: Prettify the combined table & run for 2019
#    5. Function: table of benefits
#    6. Function: table of costs-benefits ratio (Residual Income only)
#    7. Plot affordability ratios for VLI households per program
################################################################################

library(tidyverse)
library(haven)
library(ggplot2)
library(matrixStats)
library(tibble)
library(rlang)
library(gt)
library(webshot2)

# Import the AHS data
dta_all <- readRDS("../Output/Datasets/1.4.finalDesign_full.rds")

dta_VILrenters <- readRDS("../Output/Datasets/1.4.finalDesign_VLIrenters.rds")

# Import the data for HUD costs
HUD_costs <- readRDS("../Output/Datasets/3.1.HUD_costs.rds")

################################################################################
# 1. Define subsets with different thresholds as % of Median Income
################################################################################
# filter for renters and %-Median Income Thresholds
dta_renters <- subset(
  dta_all,
    TENURE == 2 &
    is.finite(Affordability_Ratio) &
    is.finite(ResidInc)
  )

dta_80CO <- subset(
  dta_renters,
  HINCP < 0.8 * MedianInc)            # Low-Income Households

dta_50CO <- subset(
  dta_renters,
  HINCP < 0.5 * MedianInc)            # Very Low-Income Households

dtas <- list(all   = dta_renters, 
             CO_80 = dta_80CO, 
             CO_50 = dta_50CO
            )

################################################################################
# 2. Function: conditional averages with a trimming rule (per year)
################################################################################
tbl_afford <- function(target_var,            # string (variable name)
                       Year,                  # number (2015 - 2023)
                       trimming = FALSE,      # Boolean
                       condition = NULL      # string
                      ) {
  
  data_list <- dtas
  
  out <- tibble(
    status = c("Unassisted", "Public Housing", "Voucher",
               "Effect_PH", "Effect_Vch")
  )
  
  for (name in names(data_list)) {
    
    cat("Using data:", name, "\n")
    
    df <- data_list[[name]]
    df_yr <- subset(df, YEAR == Year)
    
    if (trimming) {
      df_yr <- subset(
        df_yr, 
        eval(
          parse(text = condition), 
          envir = df_yr$variables))
    }

    results_raw <- svyby(
      as.formula(paste0("~", target_var)),
      ~program,
      design = df_yr,
      FUN = svymean,
      na.rm = TRUE,
      keep.var = FALSE
    )
    
    results <- results_raw %>%
      rename(mean_target = 2)
    
    vals = c(
      results$mean_target[results$program == "Unassisted"],
      results$mean_target[results$program == "Public Housing"],
      results$mean_target[results$program == "Voucher"],
      results$mean_target[results$program == "Public Housing"] -
        results$mean_target[results$program == "Unassisted"],
      results$mean_target[results$program == "Voucher"] -
        results$mean_target[results$program == "Unassisted"]
    )
    out[[name]] <- vals
  }
  out
}

################################################################################
# 3. Function: combine tables with and without trimming & run all years
################################################################################
tbls_combined <- function(target_var,      # string (variable name)
                          condition){      # string
  
  years <- seq(2015,2023,2)
  tbls_list <- list()
  
  for (Year in years){
    cat("========", Year, "========", "\n")
    
    bsl <- tbl_afford(target_var, Year)
    bsl_trim <- tbl_afford(target_var = target_var,
                           Year = Year,
                           trimming = TRUE,
                           condition = condition)
    
    tbl <- bsl %>%
      select(status, all, CO_80, CO_50) %>%
      rename_with(~ paste0(., "_base"), -status) %>%
      left_join(
        bsl_trim %>%
          select(status, all, CO_80, CO_50) %>% 
          rename_with(~ paste0(., "_TR"), -status),
        by = "status"
      ) %>%
      mutate(
        status = recode(
          status,
          "Public_Housing" = "Public Housing",
          "Effect_PH"      = "Difference PH",
          "Effect_Vch"     = "Difference HV"
        )
      )
    tbls_list[[as.character(Year)]] <- tbl
  }
  tbls_list
}

# Run function on both affordability definitions and two trimming rules
ratio_IF300 <- tbls_combined("log(Affordability_Ratio)", "HINCP/12>300")
ratio_IF600 <- tbls_combined("log(Affordability_Ratio)", "HINCP/12>600")

resid_IF300 <- tbls_combined("ResidInc", "HINCP/12>300")
resid_IF600 <- tbls_combined("ResidInc", "HINCP/12>600")

################################################################################
# 4. Function: Prettify the combined table & run for 2019
################################################################################
final_tbl <- function(tbls_list,            # list (output of tbls_combined)
                      Year,                 # number (2015 - 2023)
                      condition_label){     # string
  
  combined = tbls_list[[as.character(Year)]]
  
  combined %>%
    gt(rowname_col = "status") %>%
    tab_spanner(
      label = "No Trimming",
      columns = ends_with("_base")
    ) %>%
    tab_spanner(
      label = condition_label,
      columns = ends_with("_TR")
    ) %>%
    cols_label(
      all_base = "All", CO_80_base = "80% Cutoff", CO_50_base = "50% Cutoff",
      all_TR   = "All", CO_80_TR   = "80% Cutoff", CO_50_TR   = "50% Cutoff"
    ) %>%
    fmt_number(columns = everything(), decimals = 3) %>%
    tab_options(table.font.size = 12)
}

# Run for 2019
 # log(Rent/Income)
TBL_if300_ratio_19 <- final_tbl(ratio_IF300,
                                2019,
                                "Monthl. Income > $300")
gtsave(TBL_if300_ratio_19,
       "../Output/Tables/3.2.benefits_ratio_300.png")

TBL_if600_ratio_19 <- final_tbl(ratio_IF600,
                                2019,
                                "Monthl. Income > $600")
gtsave(TBL_if600_ratio_19,
       "../Output/Appendix/Tables/3.2.benefits_ratio_600.png")

 # Residual Income
TBL_if300_resid_19 <- final_tbl(resid_IF300,
                                2019,
                                "Monthl. Income > $300")
gtsave(TBL_if300_resid_19,
       "../Output/Tables/3.2.benefits_resid_300.png")

TBL_if600_resid_19 <- final_tbl(resid_IF600,
                                2019,
                                "Monthl. Income > $600")
gtsave(TBL_if600_resid_19,
       "../Output/Appendix/Tables/3.2.benefits_resid_600.png")

################################################################################
# 5. Function: table of benefits
################################################################################
benefits_table <- function(tbls_list){ 
  
  years <- seq(2015,2023,2)
  
  out <- tibble()
  
  for (yr in years){
    # Extract benefits for this year (trimmed, 50% cutoff)
    benefits_combined <- tbls_list[[as.character(yr)]]  
    
    benefits <- benefits_combined %>%
      filter(status %in% c("Difference PH", "Difference HV"))
    
    benefit_ph <- benefits %>% 
      filter(status == "Difference PH") %>% 
      pull(!!sym("CO_50_TR"))
    
    benefit_hv <- benefits %>% 
      filter(status == "Difference HV") %>% 
      pull(!!sym("CO_50_TR"))
    
    # Build row for this year and append
    row <- tibble(
      Year = yr,
      `Public Housing` = benefit_ph,
      `Housing Vouchers` = benefit_hv
    )
    out <- bind_rows(out,row)
  }
  out
}

# Run functions
benefits_ratio_if300 <- benefits_table(ratio_IF300)

benefits_resid_if300 <- benefits_table(resid_IF300)

# Prettify the table
benefits_prettify <- function(tbl_years){
  ptty <- tbl_years %>%
    gt() %>%
    fmt_number(
      columns = -Year,
      decimals = 2
    ) %>%
    tab_options(
      table.font.size = 12
    )
  ptty
}

# Run function and save
ptty_ratio_benefits_if300 <- benefits_prettify(benefits_ratio_if300)
gtsave(ptty_ratio_benefits_if300, "../Output/Tables/3.2.benefits_ratio_all.png")


ptty_resid_benefits_if300 <- benefits_prettify(benefits_resid_if300)
gtsave(ptty_resid_benefits_if300, "../Output/Tables/3.2.benefits_resid_all.png")
################################################################################
# 6. Function: table of costs-benefits ratio (Residual Income only)
################################################################################
cba_table <- function(tbls_list){    # list of tables (output of tbls_combined) 
  
  years <- seq(2015,2023,2)
  
  out <- tibble()
  
  for (yr in years){
    cat("========", yr, "========", "\n")
  
    # Pull costs for the chosen year
    costs <- HUD_costs %>% 
      filter(YEAR == yr)
    
    ph_cost_unadj <- costs %>% pull(ph_pc_real_month)
    ph_cost_conserv <- costs %>% pull(adj_ph_conserv)
    ph_cost_mid <- costs %>% pull(adj_ph_mid)
    hv_cost <- costs %>% pull(hv_pc_real_month)
    
    # Extract benefits for this year (trimmed, 50% cutoff)
    benefits_combined <- tbls_list[[as.character(yr)]]  

    benefits <- benefits_combined %>%
      filter(status %in% c("Difference PH", "Difference HV"))
    
    benefit_ph <- benefits %>% 
      filter(status == "Difference PH") %>% 
      pull(!!sym("CO_50_TR"))
    
    benefit_hv <- benefits %>% 
      filter(status == "Difference HV") %>% 
      pull(!!sym("CO_50_TR"))
    
    # Build row for this year and append
    row <- tibble(
      Year = yr,
      `PH (Unadjusted)` = 100 * benefit_ph / ph_cost_unadj,
      `PH (Conservative)` = 100 * benefit_ph / ph_cost_conserv,
      `PH (Mid)` = 100 * benefit_ph / ph_cost_mid,
      `HV` = 100 * benefit_hv / hv_cost
    )
    
    out <- bind_rows(out,row)
  }
  out                               # Returns the raw table
}

 # Run functions
resid_cb_if300 <- cba_table(resid_IF300)

 # Prettify the table
cba_tbl_prettify <- function(tbl_years){
  ptty <- tbl_years %>%
    gt() %>%
    fmt_number(
      columns = -Year,
      decimals = 2
    ) %>%
    tab_options(
      table.font.size = 12
    )
  ptty
}

 # Run function and save
ptty_resid_cb_if300 <- cba_tbl_prettify(resid_cb_if300)
gtsave(ptty_resid_cb_if300, "../Output/Tables/3.2.cba_resid_if300.png")

################################################################################
# 7. Plot affordability ratios for VLI households per program
################################################################################
# Affordability Measure: Rent/Income Ratio
ratio_summary <- svyby(
    ~Affordability_Ratio,
    ~YEAR + program,
    design = dta_VILrenters,
    FUN = svyquantile,
    quantiles = 0.5
  ) %>%
  as_tibble()

# Plot
ratio_plt <- ratio_summary %>%
  mutate(program = factor(program, levels = c("Unassisted", "Voucher", "Public Housing"))) %>%
  ggplot(aes(x = factor(YEAR), y = Affordability_Ratio, fill = program)) +
  geom_col(position = "dodge", alpha = 0.8, width = 0.7) +
  geom_hline(yintercept = 0.30, linetype = "dashed", color = "red", linewidth = 0.5) +
  scale_fill_manual(values = c("Unassisted" = "gray50", 
                               "Voucher" = "darkseagreen", 
                               "Public Housing" = "coral")) +
  labs(
    x = "Year",
    y = "Median HousingCosts-to-Income Ratio",
    fill = NULL
  ) +
  theme_minimal(base_size = 16) +
  theme(
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
    plot.title = element_text(face = "bold")
  )

ggsave("../Output/Images/3.2.ratio_treatment.png", 
       plot = ratio_plt,
       width = 10, 
       height = 10,
       dpi = 300)

# Affordability Measure: Residual Income
resid_summary <- svyby(
    ~ResidInc,
    ~YEAR + program,
    design = dta_VILrenters,
    FUN = svyquantile,
    quantiles = 0.5
  ) %>%
  as_tibble()

# Plot
resid_treatment <- resid_summary %>%
  mutate(program = factor(program, levels = c("Unassisted", "Voucher", "Public Housing"))) %>%
  ggplot(aes(x = factor(YEAR), y = ResidInc, fill = program)) +
  geom_col(position = "dodge", alpha = 0.8, width = 0.7) +
  scale_fill_manual(values = c("Unassisted" = "gray50", 
                               "Voucher" = "darkseagreen", 
                               "Public Housing" = "coral")) +
  labs(
    x = "Year",
    y = "Median Residual Income",
    fill = NULL,
  ) +
  theme_minimal(base_size = 16) +
  theme(
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
    plot.title = element_text(face = "bold")
  )

ggsave("../Output/Images/3.2.resid_treatm.png", 
       plot = resid_treatment,
       width = 10, 
       height = 10,
       dpi = 300)
