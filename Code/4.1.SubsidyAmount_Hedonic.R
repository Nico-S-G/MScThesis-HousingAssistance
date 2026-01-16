################################################################################
# Marginal Treatment Effects 1
#   1. Get data from the survey object
#   2. Hedonic model for housing consumption of unassisted VLI households
#   3. Predict market rent for all households
#   4. Calculate the subsidy amount
#   5. Export as survey object
################################################################################

library(dplyr)
library(tidyverse)
library(purrr)
library(broom)
library(modelsummary)
library(survey)

################################################################################
# 1. Get data from the survey object
################################################################################
renters_dsgn <- readRDS("../Output/Datasets/1.4.finalDesign_VLIrenters.rds")

dta_renters <- renters_dsgn$variables

################################################################################
#   2. Hedonic model for housing consumption of unassisted VLI households
################################################################################
# hedonic models use onle VLI households to focus on this market segment

# Filter for Assistance Status
dta_nonassist <- dta_renters %>% filter(assisted == 0)

# Define housing characteristics
geographic    <- "OMB13CBSA"

structural    <- c("ENTRYSYS", "GARAGE", "PORCH", "BLD", "YRBUILT", "GUTREHB",
                   "BATHROOMS", "BEDROOMS", "DINING", "FINROOMS", "KITCHENS",
                   "LAUNDY", "STORIES", "ACPRIMARY", "FIREPLACE", "HEATTYPE",
                   "ADEQUACY", "UPKEEP", "MAINTAMT", "REMODAMT"
                  )

neighborhood  <- c("NEARABAND", "NEARTRASH", "NHQPCRIME", "NHQPUBTRN",
                   "NHQSCHOOL", "NHQSCRIME", "RATINGHS", "RATINGNH",
                   "HRATE", "NRATE"
                  )

hedonic_vars <- c(
    "RENT",          
    geographic,      
    structural,      
    neighborhood     
  )

 # Hedonic model
hedonic_models <- dta_nonassist  %>%
  group_by(YEAR) %>%
  group_modify(~{
    dat <- .x %>%
      # keep only the variables we care about
      select(all_of(hedonic_vars)) %>%
      # drop variables that are constant within this YEAR
      select(where(~ n_distinct(.) > 1)) %>%
      # make sure RENT is non-missing and positive
      filter(!is.na(RENT), RENT > 0) %>%
      droplevels()
    
    # build formula: log(RENT) ~ all other columns
    fmla <- as.formula(
      paste(
        "log(RENT) ~",
        paste(setdiff(names(dat), "RENT"), collapse = " + ")
      )
    )
    
    mod <- lm(fmla, data = dat, na.action = na.exclude)
    
    tibble(
      model = list(mod),
      smear = mean(exp(residuals(mod)), na.rm = TRUE),
      n_obs = nrow(dat)
    )
  }) %>%
  ungroup()

# Tables for the Appendix
# models_list <- hedonic_models$model
# names(models_list) <- hedonic_models$YEAR
# modelsummary(models_list, output = "../Output/Appendix/Regressions/hedonic_models.png")

################################################################################
# 3. Predict market rent for all households
################################################################################
pred_all <- dta_renters |>
  group_by(YEAR) |>
  group_modify(~{
    dat_year <- .x            # all renters for this YEAR
    year_val <- .y$YEAR[[1]]  # the YEAR value
    
    # 1. pick the hedonic model for this YEAR (estimated on non-assisted)
    mod_row <- hedonic_models |>
      filter(YEAR == year_val)
    
    mod   <- mod_row$model[[1]]   # lm object
    smear <- mod_row$smear[[1]]   # Duan smearing factor
    
    # 2. variables actually used in this model
    needed <- setdiff(names(mod$model), "log(RENT)")
    dat_pred <- dat_year[, needed, drop = FALSE]
    
    # 3. align factor levels with the model (handles "new levels" like ACPRIMARY = 11)
    for (v in names(mod$xlevels)) {
      if (v %in% names(dat_pred)) {
        dat_pred[[v]] <- factor(dat_pred[[v]], levels = mod$xlevels[[v]])
      }
    }
    
    # 4. predict only where all predictors are observed
    ok <- complete.cases(dat_pred)
    
    log_hat <- rep(NA_real_, nrow(dat_pred))   # full-length vector
    if (any(ok)) {
      log_hat[ok] <- predict(
        mod,
        newdata   = dat_pred[ok, , drop = FALSE],
        na.action = na.exclude
      )
    }
    
    # 5. back-transform with smearing
    rent_hat <- exp(log_hat) * smear
    
    tibble(
      CONTROL         = dat_year$CONTROL,
      rent_market_hat = rent_hat
    )
  }) |>
  ungroup()

# Join the predicted market rents in the dataset
dta_renters <- dta_renters %>%
  left_join(pred_all, by = c("YEAR","CONTROL"))

###############################################################################
# Check results: Get Summary Statistics of the hedonic model
# Distributions of actual vs predicted rent
# summary(dta_renters$RENT)
# summary(dta_renters$rent_market_hat)

# Correlation for NON-assisted
# dta_renters |>
#  filter(assisted == 0, !is.na(rent_market_hat)) |>
#  summarise(cor_RENT_hat = cor(RENT, rent_market_hat))
###############################################################################

################################################################################
# 4. Calculate the subsidy amount
################################################################################
dta_renters <- dta_renters %>% mutate(
          subsidy_amount = as.numeric(ifelse(RENTSUB %in% c(1,2), 
                                             rent_market_hat - RENT, 
                                             0)
                                      )
        )

################################################################################
#   5. Export as survey object
################################################################################
 # Redefine surve object
dsgn_renters <- svrepdesign(
  data             = dta_renters,
  weights          = ~WEIGHT,
  repweights       = "REPWEIGHT[0-9]+",       
  type             = "Fay",
  rho              = 0.5,
  combined.weights = TRUE,
  mse              = TRUE
)

 # Export
saveRDS(dsgn_renters,
        "../Output/Datasets/4.1.finalDesign_VLIrenters_subsidyAmount.rds")
