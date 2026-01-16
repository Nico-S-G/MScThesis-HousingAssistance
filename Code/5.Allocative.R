################################################################################
# ALLOCATIVE EFFICIENCY
#   1. Import Survey object and get data for hedonic regressions
#   2. Hedonic model: housing consumption of unassisted
#   3. Update income of assisted households with the subsidy amount
#   4. Predict counterfactual housing demand of assisted with cash transfer
#   5. Calculate allocative inefficiency (in-sample)
#   6. Redefine survey object (population estimates)
#   7. Figure 1: Histogram of allocative inefficiency (per Year and program)
################################################################################
# Compares actual housing consumption to counterfactual with cash transfers

library(tidyverse)
library(broom)
library(survey)

################################################################################
#   1. Import Survey object and get data for hedonic regressions
################################################################################
dsgn_renters <- readRDS("../Output/Datasets/4.1.finalDesign_VLIrenters_subsidyAmount.rds")

 # Get data (run unweighted hedonic regressions)
dta <- dsgn_renters$variables

################################################################################
# 2. Hedonic model: housing consumption of unassisted
################################################################################
# Demand-side model:
# housing consumption as a function of household characteristics

# Define set of non-assisted households
dta_nonassist <- dta %>% filter(assisted == 0)

# Create Log(income)
dta_nonassist <- dta_nonassist %>% mutate(LOGINC = log(HINCP))

# Define household characteristics for hedonic model
vars <- c("OMB13CBSA",  "LOGINC", "HSHLDTYPE",  "MULTIGEN", 
          "NUMADULTS", "NUMELDERS",  "NUMOLDKIDS", "NUMYNGKIDS", 
          "PARTNER", "DISHH", "HHAGE", "HHCITSHP", "HHGRAD", 
          "HHRACE", "HHSEX", "HHSPAN"
         )


# Estimate models by year
rent_models <- dta_nonassist %>%
  group_by(YEAR) %>%
  group_modify(~{
    dat <- .x %>%
      # Keep only relevant variables
      select(all_of(vars), RENT) %>%
      # Drop variables that are constant within this year
      select(where(~ n_distinct(.) > 1)) %>%
      # Ensure positive rent
      filter(!is.na(RENT), RENT > 0) %>%
      droplevels()
    
    # Build formula: log(RENT) ~ all characteristics
    fmla <- as.formula(
      paste("log(RENT) ~", 
            paste(setdiff(names(dat), "RENT"), collapse = " + "))
    )
    
    # Estimate hedonic model (unweighted - standard for prediction)
    mod <- lm(fmla, data = dat, na.action = na.exclude)
    
    # Store model and diagnostics
    tibble(
      model = list(mod),
      smear = mean(exp(residuals(mod)), na.rm = TRUE),  # Duan smearing factor
      r_squared = summary(mod)$r.squared,
      n_obs = nrow(dat)
    )
  }) %>%
  ungroup()

rent_models %>% 
  select(YEAR, r_squared, n_obs) %>%
  mutate(r_squared = round(r_squared, 3)) %>%
  print()

################################################################################
# 3. Update income of assisted households with the subsidy amount
################################################################################

dta_assisted <- dta %>% 
  filter(
    assisted == 1,
    is.finite(subsidy_amount),
    is.finite(RENT),
    RENT > 0
  ) %>%
  mutate(
    # COUNTERFACTUAL: Income if they received cash instead of in-kind subsidy
    income_counterfactual = HINCP + subsidy_amount,
    LOGINC = log(income_counterfactual)
  ) %>%
  # Ensure positive counterfactual income
  filter(income_counterfactual > 0)

################################################################################
# 4. Predict counterfactual housing demand of assisted with cash transfer
################################################################################
pred_assisted <- dta_assisted %>%
  group_by(YEAR) %>%
  group_modify(~{
    dat_year <- .x            # Assisted households for this year
    year_val <- .y$YEAR[[1]]  # Year value
    
    # Get hedonic model for this year
    mod_row <- rent_models %>% filter(YEAR == year_val)
    mod <- mod_row$model[[1]]      # Fitted model
    smear <- mod_row$smear[[1]]    # Smearing factor
    
    # Extract variables used in model
    needed <- setdiff(names(mod$model), "log(RENT)")
    dat_pred <- dat_year[, needed, drop = FALSE]
    
    # Align factor levels with training data
    for (v in names(mod$xlevels)) {
      if (v %in% names(dat_pred)) {
        dat_pred[[v]] <- factor(dat_pred[[v]], levels = mod$xlevels[[v]])
      }
    }
    
    # Predict only where all predictors are observed
    ok <- complete.cases(dat_pred)
    
    log_hat <- rep(NA_real_, nrow(dat_pred))
    if (any(ok)) {
      log_hat[ok] <- predict(
        mod,
        newdata = dat_pred[ok, , drop = FALSE],
        na.action = na.exclude
      )
    }
    
    # Retransform with smearing correction
    rent_counterfactual <- exp(log_hat) * smear
    
    tibble(
      CONTROL = dat_year$CONTROL,
      rent_counterfactual = rent_counterfactual
    )
  }) %>%
  ungroup()

################################################################################
#   5. Calculate allocative innefficiency (in-sample)
################################################################################

dta_assisted <- dta_assisted %>%
  left_join(pred_assisted, by = c("YEAR", "CONTROL")) %>%
  mutate(
    rent_actual = rent_market_hat,  # Actual rent paid + subsidy (equals hedonic)
    allocative_inefficiency = rent_actual - rent_counterfactual,
    overconsume = allocative_inefficiency > 0,  # Over-consumption indicator
    abs_inefficiency = abs(allocative_inefficiency)
  )

# Count missing predictions
n_missing <- sum(is.na(dta_assisted$allocative_inefficiency))
if (n_missing > 0) {
  cat("WARNING:", n_missing, "households missing counterfactual predictions\n")
}

cat("Allocative inefficiency calculated for", 
    sum(!is.na(dta_assisted$allocative_inefficiency)), "households\n\n")

################################################################################
#   6. Redefine survey object (population estimates)
################################################################################
dsgn_assisted <- svrepdesign(
  data             = dta_assisted,
  weights          = ~WEIGHT,
  repweights       = "REPWEIGHT[0-9]+",       
  type             = "Fay",
  rho              = 0.5,
  combined.weights = TRUE,
  mse              = TRUE
)

################################################################################
#   7. Figure 1: Histogram of allocative inefficiency (per Year and program)
################################################################################
# Prepare data for weighted histogram
plot_data_hist <- dta_assisted %>%
  filter(!is.na(allocative_inefficiency)) %>%
  mutate(Program = ifelse(Vouch == 1, "Vouchers", "Public Housing"))

# Create histogram faceted by YEAR and PROGRAM
p_histogram_facets <- plot_data_hist %>%
  ggplot(aes(x = allocative_inefficiency, weight = WEIGHT, fill = Program, y = after_stat(density))) +
  geom_histogram(bins = 100, alpha = 0.6, position = "identity") +
  #geom_density(alpha = 0.3, adjust = 1.1) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black", size = 0.8) +
  facet_wrap(~YEAR) +
  coord_cartesian(xlim = c(-1000, 1000)) +
  scale_fill_manual(
    values = c("Public Housing" = "steelblue", "Vouchers" = "coral")
  ) +
  theme_minimal(base_size = 11) +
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

ggsave("../Output/Images/5.alloc_hist.png", 
       plot = p_histogram_facets,
       width = 10, 
       height = 10,
       dpi = 300)

################################################################################
#   8. Figure 1: ECDF of allocative inefficiency (per Year and program)
################################################################################

weighted_ecdf_data <- plot_data_hist %>%
  group_by(YEAR, Program) %>%
  arrange(YEAR, Program, allocative_inefficiency) %>%
  mutate(
    cum_weight = cumsum(WEIGHT),
    total_weight = sum(WEIGHT),
    ecdf_weighted = cum_weight / total_weight
  ) %>%
  ungroup()

# Create CDF plot faceted by year
p_cdf_facets <- weighted_ecdf_data %>%
  ggplot(aes(x = allocative_inefficiency, y = ecdf_weighted, color = Program)) +
  geom_step(size = 1.2, alpha = 0.8) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black", size = 0.8) +
  geom_hline(yintercept = 0.5, linetype = "dotted", color = "gray50", size = 0.5) +
  facet_wrap(~ YEAR, ncol = 3) +
  coord_cartesian(xlim = c(-500, 1000)) +
  scale_color_manual(
    values = c("Public Housing" = "steelblue", "Vouchers" = "coral")
  ) +
  scale_y_continuous(labels = scales::percent_format(), breaks = seq(0, 1, 0.25)) +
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

ggsave("../Output/Images/5.alloc_ecdf.png", 
       plot = p_cdf_facets,
       width = 10, 
       height = 10,
       dpi = 300)
