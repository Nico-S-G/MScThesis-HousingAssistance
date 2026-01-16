################################################################################
# Average Treatment Effects 4: Regressions comparing covariates and weights
#   1. Make unweighted survey design object for unweighted regressions
#   2. Define explanatory variables
#   3. Function: (weighted) OLS
#   4. Function: table of models with selected coefficients
#   5. Run the function
#   6. Run the function for the appendix
################################################################################

library(dplyr)
library(tidyverse)
library(broom)
library(purrr)
library(survey)
library(modelsummary)
library(gt)
library(tibble)

# Import the data (dsgn_renters)
dsgn_sub <- readRDS("../Output/Datasets/1.4.finalDesign_VLIrenters.rds")

 #full data (appendix)
dsgn_full <- readRDS("../Output/Datasets/1.4.finalDesign_full.rds")

################################################################################
# 1. Make unweighted survey design object for unweighted regressions
################################################################################
# Make unweighted survey object for unweighted OLS
dsgn_unweighted <- svydesign(
  ids = ~1,
  weights = ~1,
  data = dsgn_sub$variables
)

################################################################################
# 2. Define explanatory variables
################################################################################
# Define set of controls

ctrls_HHHead <-   c("OMB13CBSA", "HINCP", "HHAGE","HHCITSHP",
                    "HHGRAD", "HHRACE", "HHSEX", "HHSPAN")

ctrls_HHComposition <- c("HSHLDTYPE", "MULTIGEN", "NUMADULTS", "NUMELDERS",
                         "NUMOLDKIDS", "NUMYNGKIDS", "PARTNER", "DISHH")

treat_vars <- c("pubHous", "Vouch")

################################################################################
# 3. Function: (weighted) OLS
################################################################################
weighted_OLS <- function(outcome_var,
                         controls,
                         design,
                         year) {
  # subset for year
  design <- subset(design, YEAR == year)
  
  # RHS of the regression: treatment + chosen controls
  rhs <- c(treat_vars, controls)
  form <- as.formula(
    paste(outcome_var, "~", paste(rhs, collapse = " + "))
  )
  
  # survey-weighted regression
  svyglm(form, design = design)
}

################################################################################
# 4. Function: table of models with selected coefficients
################################################################################
head_covs <- c("HINCP", "HHAGE", "HHSEX2", "HHSPAN2")
comp_covs <- c("NUMADULTS", "NUMELDERS", "NUMOLDKIDS", 
               "NUMYNGKIDS", "DISHH2")

tbl_coeffs <- function(target_var,
                       ctrl1 = NULL,
                       ctrl2 = ctrls_HHHead,
                       ctrl3 = ctrls_HHComposition,
                       design1 = dsgn_unweighted, 
                       design2 = dsgn_sub,
                       yr
                       ) {

  # Fit 6 models ----------------------------------------------------
  cat("==== unweighted Models ====\n")
  cat("No controls\n")
  m_u1 <- weighted_OLS(target_var, ctrl1,           design1, year = yr)
  cat("Head controls\n")
  m_u2 <- weighted_OLS(target_var, ctrl2,           design1, year = yr)
  cat("Head + Composition\n")
  m_u3 <- weighted_OLS(target_var, c(ctrl2, ctrl3), design1, year = yr)
  
  cat("==== weighted Models ====\n")
  cat("No controls\n")
  m_w1 <- weighted_OLS(target_var, ctrl1,           design2, year = yr)
  cat("Head controls\n")
  m_w2 <- weighted_OLS(target_var, ctrl2,           design2, year = yr)
  cat("Head + Composition\n")
  m_w3 <- weighted_OLS(target_var, c(ctrl2, ctrl3), design2, year = yr)
  
  models <- list(
    "No ctrls"     = m_u1,
    "Head"         = m_u2,
    "Head + Comp." = m_u3,
    "No ctrls"     = m_w1,
    "Head"         = m_w2,
    "Head + Comp." = m_w3
  )
  
  ## Coefficient map ------------------------------------------------
  coef_map <- c(
    # treatments
    "pubHous"   = "Public housing",
    "Vouch"     = "Voucher",
    
    # head covariates
    "HINCP"     = "Income",
    "HHAGE"     = "Age",
    "HHSEX2"    = "Female",
    "HHSPAN2"   = "Hispanic",
    
    # composition covariates
    "NUMADULTS"  = "# Adults",
    "NUMELDERS"  = "# Elders",
    "NUMOLDKIDS" = "# Old Kids",
    "NUMYNGKIDS" = "# Young Kids",
    "DISHH2"     = "Disabled"
  )
  
  treat_lbl <- c("Public housing", "Voucher")
  head_lbl  <- c("Income", "Age", "Female", "Hispanic")
  comp_lbl  <- c("# Adults", "# Elders", "# Old Kids", "# Young Kids", "Disabled member")

  ## 3) Get modelsummary as data.frame --------------------------------
  df <- msummary(
    models,
    coef_map = coef_map,
    stars    = TRUE,
    output   = "data.frame",
    gof_omit = "R2 Adj|AIC|BIC|Log.Lik|F$|Std.Errors"
  )

  model_cols <- setdiff(names(df), c("part", "term", "statistic"))
  
  # Build coef cells: estimate + SE in two lines ------------------------
  df_coefs <- df %>%
    filter(part == "estimates",
           statistic %in% c("estimate", "std.error")) %>%
    pivot_longer(
      cols = all_of(model_cols),
      names_to  = "model",
      values_to = "value"
    ) %>%
    select(term, model, statistic, value) %>%
    pivot_wider(
      names_from  = statistic,
      values_from = value
    ) %>%
    # use <br> so gt can render line break via fmt_markdown
    mutate(cell = paste0(estimate, "<br/>", std.error)) %>%
    select(term, model, cell) %>%
    pivot_wider(
      names_from  = model,
      values_from = cell
    )

  # Insert subtitles for covariate blocks -------------------------------
  header_rows <- tibble(
    term = c("Head covariates", "Composition covariates"),
    !!!setNames(as.list(rep("", length(model_cols))), model_cols)
  )
  # desired row order
  row_order <- c(
    treat_lbl,
    "Head covariates",
    head_lbl,
    "Composition covariates",
    comp_lbl
  )
   
  df_pretty <- bind_rows(df_coefs, header_rows) %>%
    mutate(term = factor(term, levels = row_order)) %>%
    arrange(term)

  # 6) GOF rows + blank row after estimates --------------------------------
  df_gof <- df %>%
    filter(part == "gof") %>%
    select(term, all_of(model_cols))
  
  blank_row <- tibble(
    term = "",
    !!!setNames(as.list(rep("", length(model_cols))), model_cols)
  )
  
  df_pretty <- bind_rows(
    df_pretty,
    blank_row,
    df_gof
  )

  # Build gt table
  df_pretty <- df_pretty %>%
    gt(rowname_col = "term") %>%
    # column group headers
    tab_spanner(label = md("**Unweighted OLS**"),
                columns = all_of(model_cols[1:3])) %>%
    tab_spanner(label = md("**Weighted OLS**"),
                columns = all_of(model_cols[4:6])) %>%
    # interpret <br> in cells as line breaks
    fmt_markdown(columns = all_of(model_cols)) %>%
    # bold section subtitles
    tab_style(
      style = cell_text(weight = "bold"),
      locations = cells_stub(
        rows = term %in% c("Head covariates", "Composition covariates")
      )
    ) %>%
    
    tab_options(table_body.hlines.style = "none") %>%
    tab_style(
      style = cell_borders(
        sides  = "top",
        color  = "grey60",
        weight = px(1)
      ),
      locations = cells_body(rows = term == "")
    )
  }

################################################################################
# 5. Run the function for the main tables
################################################################################
ratio_tbl <- tbl_coeffs("log(Affordability_Ratio)", yr = 2019)
gtsave(ratio_tbl, "../Output/Tables/3.4.ratio.png", expand = NULL)

resid_tbl <- tbl_coeffs("ResidInc", yr = 2019)
gtsave(resid_tbl, "../Output/Tables/3.4.resid.png", expand = NULL)

################################################################################
# 6. Run the function for the appendix
################################################################################
# Define survey objects for the appendix
# full data without trimming or income threshold
dsgn_renters_full <- subset(
  dsgn_full,
  TENURE == 2 &                       
    is.finite(Affordability_Ratio) &
    is.finite(ResidInc)
)

dsgn_full_unweighted <- svydesign(
  ids = ~1,
  weights = ~1,
  data = dsgn_renters_full$variables
)

# Run Function to get tables
ratio_tbl_app <- tbl_coeffs("log(Affordability_Ratio)",
                        design1 = dsgn_full_unweighted,
                        design2 = dsgn_renters_full,
                        yr = 2019)
gtsave(ratio_tbl_app, "../Output/Appendix/Tables/3.4.A.ratio.pdf")

residual_tbl_app <- tbl_coeffs("ResidInc",
                           design1 = dsgn_full_unweighted,
                           design2 = dsgn_renters_full,
                           yr = 2019)
gtsave(residual_tbl_app, "../Output/Appendix/Tables/3.4.A.resid.pdf")

