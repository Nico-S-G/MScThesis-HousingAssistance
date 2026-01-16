################################################################################
# Average Treatment Effects 4: Propensity Score
#   1.  Define explanatory variables and program specific subsets
#   2.  Estimate the Propensity Score for each subset
#   3.  Table: Propensity Score model for main (2019)
#   4.  Graphs for Common-Support-Assumption
#   5.  Balance check
#   6.  Function: Regression with and without PS
#   7.  Extract program coefficients per year and prettify table
#   8.  Table and Plot of treatment (benefit) coefficients
#   9.  Compute cb-ratios with HUD costs and make tables (resid only)
#   10. Export CB tables
################################################################################

library(tidyverse)
library(broom)
library(survey)
library(modelsummary)
library(gt)
library(tableone)
library(dplyr)
library(tibble)
library(patchwork)
library(ggplot2)

# Import the data (dsgn_renters)
dsgn_renters <- readRDS("../Output/Datasets/1.4.finalDesign_VLIrenters.rds")

# Import the data for HUD costs
HUD_costs <- readRDS("../Output/Datasets/3.1.HUD_costs.rds")

################################################################################
# 1. Define explanatory variables and program specific subsets
################################################################################
# Variables
treat_vars <-  c("assisted")

indep_vars <- c("OMB13CBSA",  "HINCP", "HSHLDTYPE",  "MULTIGEN", 
                "NUMADULTS", "NUMELDERS",  "NUMOLDKIDS", "NUMYNGKIDS", 
                "PARTNER", "DISHH", "HHAGE", "HHCITSHP", "HHGRAD", 
                "HHRACE", "HHSEX", "HHSPAN"
               )

# Program-specific subsets
dsgn_vouch_origin <- subset(
  dsgn_renters,
  pubHous == 0                   # only Voucher and unassisted
)

dsgn_pubHous_origin <- subset(
  dsgn_renters,
  Vouch == 0                     # only Public Housing and unassisted
)

################################################################################
# 2. Estimate the Propensity Score for each subset
################################################################################
# Years to loop through
years <- seq(2015,2023,2)

# Helper function
ps_column <- function(dsgn, formula,
                      models = FALSE,
                      model_list_name = NULL){
  # Initialize PS column
  dsgn <- update(dsgn, ps = NA)
  
  # Initialize list to store models (if argument given)
  if (models == TRUE){
    models_year <- list()
  }
  
  # Loop through each year
  for (year in years) {
    cat("\n=== Estimating PS for year:", year, "===\n")
    
    # Subset to this year
    dsgn_year <- subset(dsgn, YEAR == year)
    
    # Estimate PS model
    formula_ps <- as.formula(formula)
    
    # Estimate PS model
    ps_model <- glm(
      formula_ps,
      data = dsgn_year$variables,
      family = binomial
    )
    
    # Extract fitted PS (predicted probabilities)
    ps_fitted <- predict(ps_model, type = "response")
    
    # Add to main dataset
    year_indices <- which(dsgn$variables$YEAR == year)
    dsgn$variables$ps[year_indices] <- ps_fitted
    
    # Store model in list (if argument given)
    if (models == TRUE){
      models_year[[as.character(year)]] <- ps_model
    }
    # Save model list to global environment if name provided
    if (!is.null(model_list_name)) {
      assign(model_list_name, models_year, envir = .GlobalEnv)
      cat("\n=== Saved all PS models to:", model_list_name, "===\n")
    }
  }
  dsgn 
}

# Run function on each subset
 # Main: include WEIGHT as covariate
formula_main <- paste(treat_vars, "~",
                      paste(c("WEIGHT", indep_vars), collapse = " + "))

dsgn_pubHous <- ps_column(dsgn_pubHous_origin, formula_main, 
                          models = TRUE, model_list_name = "ps_models_pubHous")
dsgn_vouch   <- ps_column(dsgn_vouch_origin, formula_main,
                          models = TRUE, model_list_name = "ps_models_vouch")

 # Appendix
formula_app <- paste(treat_vars, "~",
                     paste(indep_vars, collapse = " + "))
dsgn_pubHous_app <- ps_column(dsgn_pubHous_origin, formula_app, 
                          models = TRUE, 
                          model_list_name = "ps_models_pubHous_app")
dsgn_vouch_app   <- ps_column(dsgn_vouch_origin, formula_app,
                          models = TRUE,
                          model_list_name = "ps_models_vouch_app")

################################################################################
# 3. Table: Propensity Score model for main (2019)
################################################################################
models_2019 <- list(
  "Public Housing" = ps_models_pubHous[["2019"]],
  "Vouchers"       = ps_models_vouch[["2019"]]
)

rename_map <- c(
  "WEIGHT"     = "Survey Weight",
  "HINCP"      = "Income",
  "HHAGE"      = "Age",
  "NUMADULTS"  = "# Adults",
  "NUMELDERS"  = "# Elderly",
  "NUMOLDKIDS" = "# Old Children",
  "NUMYNGKIDS" = "# Young Children",
  "PARTNER1"   = "Partner",
  "DISHH1"     = "Disabled",
  "HHSEX1"     = "Male",
  "HHSPAN1"    = "Latin",
  "HSHLDTYPE2" = "Single Parent",
  "HSHLDTYPE3" = "Alone",
  "HSHLDTYPE4" = "Nonfamily",
  "MULTIGEN1"  = "Multigenerational",
  "HHCITSHP1"  = "Citizenship",
  "HHGRAD1"    = "High School",
  "HHGRAD2"    = "Some College",
  "HHGRAD3"    = "College+",
  "HHRACE2"    = "Black",
  "HHRACE3"    = "Other"
)

gof <- tribble(
  ~raw,     ~clean,           ~fmt,
  "nobs",   "N",              0,
  "logLik", "Log Likelihood", 2,
  "AIC",    "AIC",            1
)

# 1) Household head characteristics
ps_tbl_head <- modelsummary(
    models_2019,
    output = "gt",
    stars = c('*' = .1, '**' = .05, '***' = .01),
    statistic = "std.error",
    fmt = 3,
    coef_omit =   "Intercept|OMB13CBSA|
                  |NUMADULTS|NUMELDERS|NUMOLDKIDS|NUMYNGKIDS|
                  |PARTNER1|HSHLDTYPE2|HSHLDTYPE3|HSHLDTYPE4|
                  |MULTIGEN1",
    coef_rename = rename_map,
    gof_map = NA
  ) %>%
  tab_header(title = "Household Head Characteristics")

# 2) Household composition characteristics
ps_tbl_comp <- modelsummary(
    models_2019,
    output = "gt",
    stars = c('*' = .1, '**' = .05, '***' = .01),
    statistic = "std.error",
    fmt = 3,
    coef_omit =   "Intercept|OMB13CBSA|
                  |WEIGHT|HINCP|DISHH1|HHAGE|HHSEX1|
                  |HHCITSHP1|HHGRAD1|HHGRAD2|HHGRAD3|
                  |HHRACE2|HHRACE3|HHSPAN1",
    coef_rename = rename_map,
    gof_map = gof
  ) %>%
  tab_header(title = "Household Composition Characteristics")

# Save
gtsave(ps_tbl_head, "../Output/Tables/3.5.ps_head.png", 
       expand = NULL)
gtsave(ps_tbl_comp, "../Output/Tables/3.5.ps_comp.png", 
       expand = NULL)

################################################################################
# 4. Graphs for Common-Support-Assumption
################################################################################
plot_commonSupport <- function(design){
  plt_density <- design$variables %>% 
    ggplot(aes(x = ps, fill = factor(assisted))) + 
    geom_density(alpha = 0.4) +
    scale_fill_discrete(
      name = "", 
      breaks = c("0", "1"),        
      labels = c("0" = "Control", "1" = "Assisted")) +
    theme_minimal()
  
  plt_histogram <- design$variables %>% 
    ggplot(aes(x = ps, fill = factor(assisted))) + 
    geom_histogram(position = "identity", bins = 100, alpha = 0.4) + 
    coord_cartesian(ylim = c(0, 300)) +
    guides(fill = "none") +
    theme_minimal()
  
  commonSupp <- (plt_density + plt_histogram) +
    plot_layout(guides = "collect") &
    theme(
      legend.position = "bottom",
      legend.text = element_text(size = 12))
  
  commonSupp
}

 # Run Function
plt_commonSupp_pubHous <- plot_commonSupport(dsgn_pubHous)
ggsave(
    "../Output/Images/3.5.cs_pubhous.png", 
    plt_commonSupp_pubHous, 
    width = 8, height = 4, dpi = 300)
  
plt_commonSupp_vouch <- plot_commonSupport(dsgn_vouch)
ggsave(
  "../Output/Images/3.5.cs_vouch.png", 
  plt_commonSupp_vouch, 
  width = 8, height = 4, dpi = 300)

################################################################################
# 5. Balance check
################################################################################
balance_vars <- c(
  "HINCP", "HHAGE", "NUMADULTS", "NUMELDERS", 
  "NUMOLDKIDS", "NUMYNGKIDS", "PARTNER", "DISHH",
  "HHSEX", "HHSPAN", "HSHLDTYPE", "MULTIGEN",
  "HHCITSHP", "HHGRAD", "HHRACE"
)

cat_vars <- c(
  "PARTNER", "DISHH", "HHSEX", "HHSPAN", 
  "HSHLDTYPE", "MULTIGEN", "HHCITSHP", "HHGRAD", "HHRACE"
)

# Helper function
balance <- function(design, year){
  dsgn <- subset(design, YEAR == year)
  
  # Unadjusted balance
  balance_unadj <- svyCreateTableOne(
    vars = balance_vars,
    strata = "assisted",
    data = dsgn,
    factorVars = cat_vars,
    test = FALSE
  )
  
  smd_unadj <- ExtractSmd(balance_unadj) %>%
    as.data.frame() %>%
    rownames_to_column("Variable") %>%
    rename(SMD_unadj = `1 vs 2`)
  
  #====================================================
  # 1. Alternative: Balance residualizing with PS (FWL)
  #====================================================
  df <- dsgn$variables
  
  # Regress each explanatory variable on the PS
  # Get the residuals (part not explained by the PS)
  # continuous variables
  continuous_vars <- c("HINCP", "HHAGE", "NUMADULTS", "NUMELDERS", 
                       "NUMOLDKIDS", "NUMYNGKIDS")
  
  for (var in continuous_vars) {
    resid_name <- paste0(var, "_resid")
    model <- lm(as.formula(paste(var, "~ ps")), data = df)
    df[[resid_name]] <- residuals(model)
  }
  
  # categorical/binary variables
  binary_vars <- c("PARTNER", "DISHH", "HHSEX", "HHSPAN", "MULTIGEN", "HHCITSHP")
  
  for (var in binary_vars) {
    resid_name <- paste0(var, "_resid")
    # Convert to numeric (0/1) for residualization
    model <- lm(as.formula(paste("as.numeric(", var, ") ~ ps")), data = df)
    df[[resid_name]] <- residuals(model)
  }
  
  # multi-category variables
  multi_cat_vars <- c("HSHLDTYPE", "HHGRAD", "HHRACE")
  
  for (var in multi_cat_vars) {
    resid_name <- paste0(var, "_resid")
    model <- lm(as.formula(paste("as.numeric(", var, ") ~ ps")), data = df)
    df[[resid_name]] <- residuals(model)
  }
  
  # Update the survey design object with residualized variables
  dsgn$variables <- df
  
  # Create list of residualized variable names
  balance_vars_resid <- paste0(balance_vars, "_resid")
  
  # Calculate balance on residualized variables
  balance_resid <- svyCreateTableOne(
    vars = balance_vars_resid,
    strata = "assisted",
    data = dsgn,
    test = FALSE  # None are categorical anymore (all are residuals)
  )
  
  smd_resid <- ExtractSmd(balance_resid) %>%
    as.data.frame() %>%
    rownames_to_column("Variable") %>%
    rename(SMD_resid = `1 vs 2`) %>%
    mutate(Variable = str_remove(Variable, "_resid"))
  
  # =============================================
  # 2. Alternative: conditional SMD (Austin 2008)
  # =============================================
  
  smd_austin <- data.frame(
    Variable = balance_vars,
    SMD_Austin = NA_real_,
    stringsAsFactors = FALSE
  )
  
  df <- dsgn$variables  # Refresh df
  
  # continuous variables
  for (i in seq_along(continuous_vars)) {
    var <- continuous_vars[i]
    
    # Austin's regression: X ~ T + PS + T:PS
    formula_austin <- as.formula(paste(var, "~ assisted + ps + assisted:ps"))
    model <- lm(formula_austin, data = df)
    
    # Extract coefficients
    alpha_1 <- coef(model)["assisted"]
    alpha_3 <- coef(model)["assisted:ps"]
    sigma <- sigma(model)  # Residual standard error
    
    # Calculate conditional SMD for each observation
    # |alpha_1 + alpha_3 * PS_i| / sigma
    cond_smd <- abs(alpha_1 + alpha_3 * df$ps) / sigma
    
    # Average over all observations (integrate over PS distribution)
    smd_austin$SMD_Austin[smd_austin$Variable == var] <- mean(cond_smd, na.rm = TRUE)
  }
  
  # binary variables (treat as numeric)
  for (i in seq_along(binary_vars)) {
    var <- binary_vars[i]
    
    formula_austin <- as.formula(paste("as.numeric(", var, ") ~ assisted + ps + assisted:ps"))
    model <- lm(formula_austin, data = df)
    
    alpha_1 <- coef(model)["assisted"]
    alpha_3 <- coef(model)["assisted:ps"]
    sigma <- sigma(model)
    
    cond_smd <- abs(alpha_1 + alpha_3 * df$ps) / sigma
    smd_austin$SMD_Austin[smd_austin$Variable == var] <- mean(cond_smd, na.rm = TRUE)
  }
  
  # multi-category variables (treat as numeric)
  for (i in seq_along(multi_cat_vars)) {
    var <- multi_cat_vars[i]
    
    formula_austin <- as.formula(paste("as.numeric(", var, ") ~ assisted + ps + assisted:ps"))
    model <- lm(formula_austin, data = df)
    
    alpha_1 <- coef(model)["assisted"]
    alpha_3 <- coef(model)["assisted:ps"]
    sigma <- sigma(model)
    
    cond_smd <- abs(alpha_1 + alpha_3 * df$ps) / sigma
    smd_austin$SMD_Austin[smd_austin$Variable == var] <- mean(cond_smd, na.rm = TRUE)
  }
  
  # ======================================
  # Merge
  # ======================================
  
  smd_comparison <- data.frame(
    Variable = balance_vars,
    stringsAsFactors = FALSE
  )
  
  smd_comparison <- smd_comparison %>%
    left_join(smd_unadj,  by = "Variable") %>%
    left_join(smd_resid,  by = "Variable") %>%
    left_join(smd_austin, by = "Variable")
  
  # Add clean variable names
  smd_comparison <- smd_comparison %>%
    mutate(
      Variable = case_when(
        Variable == "HINCP" ~ "Income",
        Variable == "HHAGE" ~ "Age",
        Variable == "NUMADULTS" ~ "# Adults",
        Variable == "NUMELDERS" ~ "# Elderly",
        Variable == "NUMOLDKIDS" ~ "# Old Children",
        Variable == "NUMYNGKIDS" ~ "# Young Children",
        Variable == "PARTNER" ~ "Partner",
        Variable == "DISHH" ~ "Disabled ",
        Variable == "HHSEX" ~ "Male",
        Variable == "HHSPAN" ~ "Latin",
        Variable == "HSHLDTYPE" ~ "HH Type",
        Variable == "MULTIGEN" ~ "Multigen",
        Variable == "HHCITSHP" ~ "Citizen",
        Variable == "HHGRAD" ~ "Education",
        Variable == "HHRACE" ~ "Race",
        TRUE ~ Variable
      )
    )
  
  # =====================================
  # Prettify the table
  # =====================================
  
  smd_table_final <- smd_comparison %>%
    select(Variable, SMD_unadj, SMD_resid, SMD_Austin) %>%
    gt() %>%
    
    cols_label(
      Variable   = "Variable",
      SMD_unadj  = "Unadjusted",
      SMD_resid  = "PS-Residual",
      SMD_Austin = "Austin(2008)"
    ) %>%
    
    fmt_number(
      columns = c(SMD_unadj, SMD_resid),
      decimals = 3
    ) %>%
    
    # Yellow for moderate imbalance
    tab_style(
      style = cell_fill(color = "#FFF3CD"),
      locations = cells_body(
        columns = SMD_unadj,
        rows = SMD_unadj > 0.25 & SMD_unadj <= 0.40
      )
    ) %>%
    
    # Red for severe imbalance
    tab_style(
      style = cell_fill(color = "#F8D7DA"),
      locations = cells_body(
        columns = SMD_unadj,
        rows = SMD_unadj > 0.40
      )
    ) %>%
    
    # Green for good residual balance
    tab_style(
      style = cell_fill(color = "#D4EDDA"),
      locations = cells_body(
        columns = SMD_resid,
        rows = SMD_resid < 0.10
      )
    ) %>%
    
    # Green for good balance in Austin
    tab_style(
      style = cell_fill(color = "#D4EDDA"),
      locations = cells_body(
        columns = SMD_Austin,
        rows = SMD_Austin < 0.10
      )
    )
  
  # =======================================
  # Summary statistics
  # =======================================
  
  cat("\n=== BALANCE IMPROVEMENT SUMMARY: SMD residual ===\n\n")
  
  cat("Variables with SMD > 0.25:\n")
  cat("  Before:", sum(smd_comparison$SMD_unadj > 0.25, na.rm = TRUE), "\n")
  cat("  After:", sum(smd_comparison$SMD_resid > 0.25, na.rm = TRUE), "\n\n")
  
  cat("Variables with SMD < 0.10:\n")
  cat("  Before:", sum(smd_comparison$SMD_unadj < 0.10, na.rm = TRUE), "\n")
  cat("  After:", sum(smd_comparison$SMD_resid < 0.10, na.rm = TRUE), "\n\n")
  
  cat("Mean absolute SMD:\n")
  cat("  Before:", round(mean(abs(smd_comparison$SMD_unadj), na.rm = TRUE), 3), "\n")
  cat("  After:", round(mean(abs(smd_comparison$SMD_resid), na.rm = TRUE), 3), "\n\n")
  
  cat("Overall improvement:", 
      round((1 - mean(abs(smd_comparison$SMD_resid), na.rm = TRUE) / 
               mean(abs(smd_comparison$SMD_unadj), na.rm = TRUE)) * 100, 1), "%\n")
  
  cat("\n=== BALANCE IMPROVEMENT SUMMARY: SMD Austin ===\n\n")
  
  cat("Variables with SMD > 0.25:\n")
  cat("  Before:", sum(smd_comparison$SMD_Austin > 0.25, na.rm = TRUE), "\n")
  cat("  After:", sum(smd_comparison$SMD_resid > 0.25, na.rm = TRUE), "\n\n")
  
  cat("Variables with SMD < 0.10:\n")
  cat("  Before:", sum(smd_comparison$SMD_Austin < 0.10, na.rm = TRUE), "\n")
  cat("  After:", sum(smd_comparison$SMD_resid < 0.10, na.rm = TRUE), "\n\n")
  
  cat("Mean absolute SMD:\n")
  cat("  Before:", round(mean(abs(smd_comparison$SMD_Austin), na.rm = TRUE), 3), "\n")
  cat("  After:", round(mean(abs(smd_comparison$SMD_resid), na.rm = TRUE), 3), "\n\n")
  
  cat("Overall improvement:", 
      round((1 - mean(abs(smd_comparison$SMD_Austin), na.rm = TRUE) / 
               mean(abs(smd_comparison$SMD_unadj), na.rm = TRUE)) * 100, 1), "%\n")

  smd_table_final  
}

# Run function
blnc_pubHous <- balance(dsgn_pubHous, 2019)
gtsave(blnc_pubHous, "../Output/Tables/3.5.balance_pubHous.png",
       expand = NULL)
blnc_vouch <- balance(dsgn_vouch, 2019)
gtsave(blnc_pubHous, "../Output/Tables/3.5.balance_vouch.png",
       expand = NULL)

################################################################################
# 6. Function: Regression with and without PS
################################################################################
# Function: regressions per year (with and without PS)
yearly_OLS <- function(outcome_var, 
                        treatment = "assisted",
                        covariates = indep_vars,
                        include_ps = FALSE,
                        design) {
  
  # Get unique years
  years <- unique(design$variables$YEAR)
  
  # Store results
  results <- list()
  
  # Build formula
  if (include_ps) {
    formula_str <- paste(outcome_var, "~", treatment, "+ ps") 
    #                     paste(covariates, collapse = " + "))
    # option with ps + covariates (not standard doubly-robust-ps)
    
  } else {
    formula_str <- paste(outcome_var, "~", treatment, "+", 
                         paste(covariates, collapse = " + "))
  }
  formula_model <- as.formula(formula_str)
  
  # Loop through years
  for (year in years) {
    cat("\n=== Year:", year, "===\n")
    
    dsgn_year <- subset(design, YEAR == year)
    
    model <- svyglm(formula_model, design = dsgn_year)
    
    results[[as.character(year)]] <- model
  }
  
  return(results)
}

# Run models
 # Main (WEIGHT as covariate for the PS)
 # Rent-Income Ratio
vouch_ratio_noPS <- yearly_OLS("log(Affordability_Ratio)",
                               design = dsgn_vouch)
vouch_ratio_PS   <- yearly_OLS("log(Affordability_Ratio)", 
                               include_ps = TRUE,
                               design = dsgn_vouch)

pubHous_ratio_noPS <- yearly_OLS("log(Affordability_Ratio)",
                                 design = dsgn_pubHous)
pubHous_ratio_PS   <- yearly_OLS("log(Affordability_Ratio)", 
                                 include_ps = TRUE,
                                 design = dsgn_pubHous)

 # Residual Income
vouch_resid_noPS <- yearly_OLS("ResidInc",
                               design = dsgn_vouch)
vouch_resid_PS   <- yearly_OLS("ResidInc", 
                               include_ps = TRUE,
                               design = dsgn_vouch)

pubHous_resid_noPS <- yearly_OLS("ResidInc",
                                 design = dsgn_pubHous)
pubHous_resid_PS   <- yearly_OLS("ResidInc", 
                                 include_ps = TRUE,
                                 design = dsgn_pubHous)

 # Appendix (without WEIGHT as covariate for the PS)
 # Rent-Income Ratio
vouch_ratio_noPS_app <- yearly_OLS("log(Affordability_Ratio)",
                                   design = dsgn_vouch_app)
vouch_ratio_PS_app   <- yearly_OLS("log(Affordability_Ratio)", 
                               include_ps = TRUE,
                               design = dsgn_vouch_app)

pubHous_ratio_noPS_app <- yearly_OLS("log(Affordability_Ratio)",
                                     design = dsgn_pubHous_app)
pubHous_ratio_PS_app   <- yearly_OLS("log(Affordability_Ratio)", 
                                 include_ps = TRUE,
                                 design = dsgn_pubHous_app)

 # Residual Income
vouch_resid_noPS_app <- yearly_OLS("ResidInc",
                                   design = dsgn_vouch_app)
vouch_resid_PS_app   <- yearly_OLS("ResidInc", 
                               include_ps = TRUE,
                               design = dsgn_vouch_app)

pubHous_resid_noPS_app <- yearly_OLS("ResidInc",
                                     design = dsgn_pubHous_app)
pubHous_resid_PS_app   <- yearly_OLS("ResidInc", 
                                 include_ps = TRUE,
                                 design = dsgn_pubHous_app)

################################################################################
# 7. Extract program coefficients per year and prettify table
################################################################################
yrs <- c("2015", "2017", "2019", "2021", "2023")
  
tbl_summary <- function(models_noPS,
                        models_PS, 
                        years = yrs) {
  
  n_years <- length(years)
  
  table_data <- data.frame(
    Year = years,
    NoPS = rep("", n_years),
    WithPS = rep("", n_years),
    PS = rep("", n_years),
    stringsAsFactors = FALSE
  )
  
  for (i in 1:n_years) {
    
    model_noPS <- models_noPS[[i]]
    coef_noPS <- summary(model_noPS)$coefficients["assisted", ]
    
    stars_noPS <- ifelse(coef_noPS[4] < 0.01, "***",
                         ifelse(coef_noPS[4] < 0.05, "**",
                                ifelse(coef_noPS[4] < 0.1, "*", "")))
    
    table_data$NoPS[i] <- sprintf("%.2f%s<br>(%.2f)", 
                                  coef_noPS[1], stars_noPS, coef_noPS[2])
    
    model_PS <- models_PS[[i]]
    coef_summary_PS <- summary(model_PS)$coefficients
    coef_assisted <- coef_summary_PS["assisted", ]
    coef_ps <- coef_summary_PS["ps", ]
    
    stars_assisted <- ifelse(coef_assisted[4] < 0.01, "***",
                             ifelse(coef_assisted[4] < 0.05, "**",
                                    ifelse(coef_assisted[4] < 0.1, "*", "")))
    
    stars_ps <- ifelse(coef_ps[4] < 0.01, "***",
                       ifelse(coef_ps[4] < 0.05, "**",
                              ifelse(coef_ps[4] < 0.1, "*", "")))
    
    table_data$WithPS[i] <- sprintf("%.2f%s<br>(%.2f)", 
                                    coef_assisted[1], stars_assisted, coef_assisted[2])
    
    table_data$PS[i] <- sprintf("%.2f%s<br>(%.2f)", 
                                coef_ps[1], stars_ps, coef_ps[2])
  }

  colnames(table_data) <- c("Year", "Weighted (No PS)", "Weighted (With PS)", "PS Coefficient")
  
  gt_table <- gt(table_data) %>%
    cols_align(align = "center",
               columns = c("Weighted (No PS)", "Weighted (With PS)", "PS Coefficient")) %>%
    cols_align(align = "left", columns = "Year") %>%
    fmt_markdown(columns = c("Weighted (No PS)", "Weighted (With PS)", "PS Coefficient"))
  
  return(gt_table)
}

 # Run Function

 # Main
 # Rent-Income-Ratio
tbl_vouch_ratio <- tbl_summary(vouch_ratio_noPS, vouch_ratio_PS)
gtsave(tbl_vouch_ratio, "../Output/Tables/3.5.vouch_ratio.png",
       expand = NULL)

tbl_pubHous_ratio <- tbl_summary(pubHous_ratio_noPS, pubHous_ratio_PS)
gtsave(tbl_pubHous_ratio, "../Output/Tables/3.5.pubHous_ratio.png",
       expand = NULL)


 # Residual Income
tbl_vouch_resid <- tbl_summary(vouch_resid_noPS, vouch_resid_PS)
gtsave(tbl_vouch_resid, "../Output/Tables/3.5.vouch_resid.png",
       expand = NULL)


tbl_pubHous_resid <- tbl_summary(pubHous_resid_noPS, pubHous_resid_PS)
gtsave(tbl_pubHous_resid, "../Output/Tables/3.5.pubHous_resid.png",
       expand = NULL)

 # Appendix
 # Rent-Income-Ratio
tbl_vouch_ratio_app <- tbl_summary(vouch_ratio_noPS_app, vouch_ratio_PS_app)
gtsave(tbl_vouch_ratio_app, "../Output/Appendix/Tables/3.5.A.vouch_ratio.png",
       expand = NULL)

tbl_pubHous_ratio_app <- tbl_summary(pubHous_ratio_noPS_app, pubHous_ratio_PS_app)
gtsave(tbl_pubHous_ratio_app, "../Output/Appendix/Tables/5.2.A.pubHous_ratio.png",
       expand = NULL)


 # Residual Income
tbl_vouch_resid_app <- tbl_summary(vouch_resid_noPS_app, vouch_resid_PS_app)
gtsave(tbl_vouch_resid_app, "../Output/Appendix/Tables/5.2.A.vouch_resid.png",
       expand = NULL)


tbl_pubHous_resid_app <- tbl_summary(pubHous_resid_noPS_app, pubHous_resid_PS_app)
gtsave(tbl_pubHous_resid_app, "../Output/Appendix/Tables/5.2.A.pubHous_resid.png",
       expand = NULL)

################################################################################
# 8. Table and Plot of treatment (benefit) coefficients
################################################################################
 # Function: extract only the treatment coefficients
extract_treatment_coefs <- function(model_list,
                                    program,
                                    years = c("2015", "2017", "2019", "2021", "2023")
                                    ) {
  
  coef_data <- map_df(years, function(yr) {
    model <- model_list[[yr]]
    
    # Get only the "assisted" coefficient with CI
    tidy_model <- tidy(model, conf.int = TRUE) %>%
      filter(term == "assisted") %>%
      mutate(year = as.numeric(yr))
    
    return(tidy_model)
  })
  
  coef_data <- coef_data %>%
    mutate(program = program)
  
  coef_data
}

# Helper function to create table of coefficients for both programs
tbl_benefits <- function(pubHous_mdls, vouch_mdls){
  pubHous <- extract_treatment_coefs(pubHous_mdls, "PH") %>%
    select(year, estimate) %>%
    rename("Public Housing" = estimate)
  
  vouch <- extract_treatment_coefs(vouch_mdls, "HV") %>%
    select(year, estimate) %>%
    rename('Vouchers' = estimate)
  
  out <- left_join(pubHous, vouch, by = "year")
  
  ptty <- out %>%
    gt() %>%
    fmt_number(
      columns = -year,
      decimals = 2
    ) %>%
    tab_options(
      table.font.size = 12
    )
  ptty
}

tbl_bnfts_ratio <- tbl_benefits(pubHous_ratio_PS, vouch_ratio_PS)
gtsave(tbl_bnfts_ratio, "../Output/Tables/3.5.benefits_ratio.png")

tbl_bnfts_resid <- tbl_benefits(pubHous_resid_PS, vouch_resid_PS)
gtsave(tbl_bnfts_resid, "../Output/Tables/3.5.benefits_resid.png")

 # Helper function to plot the coefficients per affordability definition
plot_coeffs <- function(pubHous_mdls, vouch_mdls,
                        outcome_lbl, y_lbl){
  # Extract program-specific definitions
  dta <- bind_rows(
    extract_treatment_coefs(pubHous_mdls, "Public Housing"),
    extract_treatment_coefs(vouch_mdls, "Housing Vouchers")
  )
    
  dta %>%
  ggplot(aes(x = year, y = estimate, color = program)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3.5) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), 
                width = 0.4, linewidth = 0.9) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  scale_color_manual(values = c("Public Housing" = "#E41A1C", 
                                "Housing Vouchers" = "#377EB8")) +
  scale_x_continuous(breaks = c(2015, 2017, 2019, 2021, 2023)) +
  labs(
    title = outcome_lbl,
    x = "Year",
    y = y_lbl,
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        plot.title = element_text(face = "bold", size = 13),
        plot.caption = element_text(hjust = 0, size = 9, color = "gray50")
  )
}

  # Run functions and save results
ratioCoeffs_plt <- plot_coeffs(pubHous_ratio_PS, vouch_ratio_PS,
                               "Effect on log(Rent/Income)",
                               "Treatment Effect (log points)")
ggsave("../Output/Images/3.5.ratioCoeffs_plt.png", ratioCoeffs_plt, 
       width = 8, height = 5, dpi = 300)

residCoeffs_plt <- plot_coeffs(pubHous_resid_PS, vouch_resid_PS,
                               "Effect on Residual Income",
                               "Treatment Effect ($/month)")
ggsave("../Output/Images/3.5.residCoeffs_plt.png", residCoeffs_plt, 
       width = 8, height = 5, dpi = 300)

################################################################################
# 9. Compute cb-ratios with HUD costs and make tables
################################################################################
cb_ratios <- function(mdls_pubHous, mdls_vouch){
  ben_ph <- extract_treatment_coefs(mdls_pubHous, "PH")
  ben_hv <- extract_treatment_coefs(mdls_vouch, "HV")
  
  tbl <- HUD_costs %>%
    mutate('PH (Unadjusted)' = 100 * ben_ph$estimate / ph_pc_real_month,
           'PH (Conservative)' = 100 * ben_ph$estimate / adj_ph_conserv,
           'PH (Mid)' = 100 * ben_ph$estimate / adj_ph_conserv,
           'HV' = 100 * ben_hv$estimate / hv_pc_real_month
          ) %>%
    select(YEAR,
           'PH (Unadjusted)', 'PH (Conservative)', 'PH (Mid)',
           'HV')
  
  tbl
}

cba_tbl_prettify <- function(tbl_years){
  ptty <- tbl_years %>%
    gt() %>%
    fmt_number(
      columns = -YEAR,
      decimals = 2
    ) %>%
    tab_options(
      table.font.size = 12
    )
  ptty
}

 # Run functions
cb_resid <- cb_ratios(pubHous_resid_PS, vouch_resid_PS)
resid_tbl <- cba_tbl_prettify(cb_resid)
gtsave(resid_tbl, "../Output/Tables/3.5.cb_resid.png")

################################################################################
# 10. Export CB tables
################################################################################
saveRDS(cb_affRatio, "../Output/Datasets/3.5.PS_cbAffRatio.rds")
saveRDS(cb_resid, "../Output/Datasets/3.5.PS_cbResid.rds")
