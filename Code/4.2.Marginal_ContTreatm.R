################################################################################
# Marginal Treatment Effects 2
#    1. Import the design object make subsets for each program
#    2. Estimate the Generalized Propensity Score
#    3. Function: estimate outcome models per year
#    4. Function: Calculate mu(t) for a given program
#    5. Function: Calculate the dose responses per programm
#    6. Plot dose response functions per outcome variable
#    7. Calculate and plot marginal treatment effects
################################################################################

library(tidyverse)
library(survey)
library(broom)
library(modelsummary)
library(gt)    
library(stats)

################################################################################
# 1. Import the design object make subsets for each program
################################################################################
# Import data (with categories collapsed for common support)
dsgn_renters <- readRDS(
  "../Output/Datasets/4.1.finalDesign_VLIrenters_subsidyAmount.rds"
  )

 # Filter Public Housing
dsgn_pubHous <- subset(
  dsgn_renters,
  pubHous == 1 &
    subsidy_amount > 0.         # Remove units with negative predicted subsides
)

 # Filter Housing Vouchers
dsgn_vouch <- subset(
  dsgn_renters,
  Vouch == 1 &
    subsidy_amount > 0.         # Remove units with negative predicted subsides
)


###############################################################################
# 2. Estimate the Generalized Propensity Score
################################################################################

indep_vars <- c("OMB13CBSA",  "HINCP", "HSHLDTYPE",  "MULTIGEN", 
                "NUMADULTS", "NUMELDERS",  "NUMOLDKIDS", "NUMYNGKIDS", 
                "PARTNER", "DISHH", "HHAGE", "HHCITSHP", "HHGRAD", 
                "HHRACE", "HHSEX", "HHSPAN"
              )

years <- c(2015, 2017, 2019, 2021, 2023)

 # Helper function
gps_column <- function(dsgn) {
  
  # Create empty vectors for GPS values (same length as full dataset)
  n_total <- nrow(dsgn$variables)
  gps_vec <- rep(NA_real_, n_total)       # GPS at the actual subsidy level
  mu_vec <- rep(NA_real_, n_total)        # parameter of the GPS distribution
  sigma_vec <- rep(NA_real_, n_total)     # parameter of the GPS distribution
  
  # Loop through each year
  for (year in years) {
    cat("\n=== Estimating GPS for year:", year, "===\n")
    
    # Subset to this year
    dsgn_year <- subset(dsgn, YEAR == year)
    df <- dsgn_year$variables
    
    # GPS MODEL: UNWEIGHTED regression with WEIGHT as predictor
    formula_gps <- as.formula(
      paste("subsidy_amount ~", paste(c("WEIGHT", indep_vars), collapse = " + "))
    )
    
    gps_model <- lm(formula_gps, data = df)
    
    # Calculate GPS components
    mu <- fitted(gps_model)                 # parameter for the GPS distribution
    sigma_val <- sigma(gps_model)           # parameter for the GPS distribution
    observed_subsidy <- df$subsidy_amount 
    gps_fitted <- dnorm(observed_subsidy, mean = mu, sd = sigma_val)
        # GPS at the actual subsidy level
    
    # Find indices for this year in full dataset
    year_indices <- which(dsgn$variables$YEAR == year)
    
    stopifnot(all(dsgn$variables$CONTROL[year_indices] == df$CONTROL))
    
    cat("Year:", year, "| N obs:", length(year_indices), "\n")
    
    # Assign to vectors
    gps_vec[year_indices] <- gps_fitted
    mu_vec[year_indices] <- mu
    sigma_vec[year_indices] <- rep(sigma_val, length(year_indices))
    
    cat("GPS range:", round(range(gps_fitted, na.rm = TRUE), 8), "\n")
    cat("Mean(mu):", round(mean(mu), 2), " SD(sigma):", round(sigma_val, 2), "\n")
  }
  
  # Assign completed vectors to dataset
  dsgn$variables$gps <- gps_vec
  dsgn$variables$gps_mu <- mu_vec
  dsgn$variables$gps_sigma <- sigma_vec
  
  cat("\n=== GPS Estimation Complete ===\n")
  cat("Total obs with GPS:", sum(!is.na(gps_vec)), "/", n_total, "\n")
  
  return(dsgn)
}

dsgn_pubHous  <- gps_column(dsgn_pubHous)
dsgn_vouch    <- gps_column(dsgn_vouch)

################################################################################
# 3. Function: estimate outcome models per year
################################################################################
outcome_models <- function(outcome, design) {
  
  years <- unique(design$variables$YEAR)
  results <- list()
  
  formula <- as.formula(paste(
      outcome,
      "~ subsidy_amount + I(subsidy_amount^2) +
       gps + I(gps^2) + subsidy_amount:gps"))
  
  for (year in years) {
    cat("\n=== Estimating outcome model for year:", year, "===\n")
    dsgn_year <- subset(design, YEAR == year)
    
    model <- svyglm(formula, design = dsgn_year)
    results[[as.character(year)]] <- model
  }
  
  cat("\n=== All years complete ===\n")
  results
}

 # Run functions
ratio_pubHous_mdls <- outcome_models("log(Affordability_Ratio)", dsgn_pubHous)
resid_pubHous_mdls <- outcome_models("ResidInc", dsgn_pubHous)

ratio_vouch_mdls <- outcome_models("log(Affordability_Ratio)", dsgn_vouch)
resid_vouch_mdls <- outcome_models("ResidInc", dsgn_vouch)

################################################################################
# 4. Function: Calculate mu(t) for a given program
################################################################################
mu_hats <- function(model, design_obj, program) {
  
  # Define treatment grid
  t_grid <- seq(100, 800, 8)
  
  # Extract variables from survey design
  vars <- design_obj$variables
  
  # GPS parameters (from GPS estimation step)
  mu_i <- vars$gps_mu      # E[T|X] for each observation
  sd_i <- vars$gps_sigma   # SD(T|X) - typically constant
  
  # Survey weights for population averaging
  w <- vars$WEIGHT
  
  # For each treatment level t, compute E[Y(t)]
  mu_hat <- vapply(t_grid, function(t) {
    
    # Step 1: Compute counterfactual GPS at treatment level t
    # GPS(t, X_i) = f(t | X_i)
    r_it <- dnorm(t, mean = mu_i, sd = sd_i)
    
    # Step 2: Create counterfactual dataset
    # Keep all original covariates but set treatment = t and GPS = r_it
    newdata <- vars
    newdata$subsidy_amount <- t
    newdata$gps <- r_it
    
    # Step 3: Predict counterfactual outcome Y_i(t)
    yhat <- predict(model, newdata = newdata, type = "response")
    
    # Step 4: Population-weighted average E[Y(t)]
    weighted.mean(yhat, w = w, na.rm = TRUE)
    
  }, numeric(1))
  
  # Return data frame with treatment levels and expected outcomes
  out <- data.frame(t = t_grid, mu_hat = mu_hat)
  names(out)[names(out) == "mu_hat"] <- program
  
  return(out)
}

################################################################################
# 5. Function: Calculate the dose responses per programm 
################################################################################
list_doses <- function(pub_models, vouch_models) {
  
  yrs <- seq(2015, 2023, 2)
  out <- vector("list", length(yrs))
  names(out) <- as.character(yrs)
  
  for (yr in yrs) {
    cat("Computing dose-response for year:", yr, "\n")
    
    yr_str <- as.character(yr)
    
    pubHous_mdl <- pub_models[[yr_str]]
    vouch_mdl <- vouch_models[[yr_str]]
    
    pubHous_dsgn   <- subset(dsgn_pubHous, YEAR == yr)
    vouch_dsgn <- subset(dsgn_vouch, YEAR == yr)
    
    
    pub_curve <- mu_hats(pubHous_mdl, pubHous_dsgn, "PH")
    vouch_curve <- mu_hats(vouch_mdl, vouch_dsgn, "HV")
    
    df <- left_join(pub_curve, vouch_curve, by = "t")
    
    out[[yr_str]] <- df
  }
  cat("\n✓ All dose-response curves complete!\n\n")
  out
}

 # Run functions
ds_ratio <- list_doses(ratio_pubHous_mdls, ratio_vouch_mdls)
ds_resid <- list_doses(resid_pubHous_mdls, resid_vouch_mdls)

################################################################################
# 6. Plot dose response functions per outcome variable
################################################################################
plot_dose_response_faceted <- function(dose_data, 
                                       outcome_name,
                                       filename,
                                       y_label) {
  
  # Convert list to long format
  dr_long <- bind_rows(
    lapply(names(dose_data), function(yr) {
      dose_data[[yr]] %>%
        mutate(YEAR = as.numeric(yr)) %>%
        pivot_longer(
          cols = c(PH, HV), 
          names_to = "Program", 
          values_to = "Expected_Outcome"
        )
    })
  )
  
  # Recode program names
  dr_long <- dr_long %>%
    mutate(
      Program = recode(Program, 
                       "PH" = "Public Housing",
                       "HV" = "Vouchers")
    )
  
  # Create faceted plot
  p <- ggplot(dr_long, aes(x = t, y = Expected_Outcome, color = Program)) +
    geom_line(size = 1.3, alpha = 0.9) +
    facet_wrap(~ YEAR, ncol = 3, scales = "free_y") +
    
    scale_color_manual(
      values = c("Public Housing" = "steelblue", 
                 "Vouchers" = "coral")
    ) +
    
    labs(
      x = "Monthly Subsidy Amount ($)",
      y = y_label,
    ) +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "bottom",
      legend.title = element_blank(),
      legend.text = element_text(size = 16),
      axis.title = element_text(size = 18),
      axis.text.x = element_text(size = 14),
      axis.text.y = element_text(size = 14),
      strip.text = element_text(size = 20),
      panel.grid.minor = element_blank()
    )
  
  ggsave(paste0("../Output/Images/", filename), p, width = 14, height = 10, dpi = 300)

  return(p)
}

 # Run functions
plot_dose_response_faceted(
  ds_ratio,
  outcome_name = "Housing Cost Burden",
  filename = "4.2.ds_ratio.png",
  y_label = "Expected log(Burden Ratio)"
)

plot_dose_response_faceted(
  ds_resid,
  outcome_name = "Residual Income",
  filename = "4.2.ds_resid.png",
  y_label = "Expected Residual Income ($)"
)

################################################################################
# 7. Calculate and plot marginal treatment effects
################################################################################
calculate_marginal_effects <- function(dose_data) {
  
  # Convert to long format
  dr_long <- bind_rows(
    lapply(names(dose_data), function(yr) {
      dose_data[[yr]] %>%
        mutate(YEAR = as.numeric(yr)) %>%
        pivot_longer(cols = c(PH, HV), 
                     names_to = "Program", 
                     values_to = "Expected_Outcome")
    })
  ) %>%
    mutate(Program = recode(Program, 
                            "PH" = "Public Housing",
                            "HV" = "Vouchers"))
  
  # Calculate marginal effects (discrete derivative)
  me_data <- dr_long %>%
    arrange(Program, YEAR, t) %>%
    group_by(Program, YEAR) %>%
    mutate(
      # Marginal effect = change in outcome / change in subsidy
      marginal_effect = (lead(Expected_Outcome) - Expected_Outcome) / 
        (lead(t) - t),
      # Use midpoint of interval for x-axis
      t_mid = (t + lead(t)) / 2
    ) %>%
    filter(!is.na(marginal_effect)) %>%
    ungroup()
  
  return(me_data)
}

# Calculate marginal effects
me_resid <- calculate_marginal_effects(ds_resid)

# Plot marginal effects
p_marginal <- ggplot(me_resid, 
                     aes(x = t_mid, y = marginal_effect, color = Program)) +
  geom_line(size = 1.3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", size = 0.6) +
  facet_wrap(~ YEAR, ncol = 3, scales = "free") +
  
  scale_color_manual(
    values = c("Public Housing" = "steelblue", "Vouchers" = "coral")
  ) +
  
  labs(
    x = "Monthly Subsidy Amount ($)",
    y = "Marginal Effect (∂E[Y]/∂t)",
    title = "Marginal Effects: Change in Residual Income per $1 Subsidy Increase"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 16),
    axis.title = element_text(size = 18),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(size = 14),
    strip.text = element_text(size = 20),
    panel.grid.minor = element_blank()
  )

ggsave("../Output/Images/4.2.ms_resid.png", 
       p_marginal, width = 14, height = 10, dpi = 300)

me_ratio <- calculate_marginal_effects(ds_ratio)

# Plot marginal effects
p_marginal <- ggplot(me_ratio, 
                     aes(x = t_mid, y = marginal_effect, color = Program)) +
  geom_line(size = 1.3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", size = 0.6) +
  facet_wrap(~ YEAR, ncol = 3, scales = "free") +
  
  scale_color_manual(
    values = c("Public Housing" = "steelblue", "Vouchers" = "coral")
  ) +
  
  labs(
    x = "Monthly Subsidy Amount ($)",
    y = "Marginal Effect (∂E[Y]/∂t)",
    title = "Marginal Effects: Change in log(Ratio) per $1 Subsidy Increase"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 16),
    axis.title = element_text(size = 18),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(size = 14),
    strip.text = element_text(size = 20),
    panel.grid.minor = element_blank()
  )

ggsave("../Output/Images/4.2.ms_ratio.png", 
       p_marginal, width = 14, height = 10, dpi = 300)


