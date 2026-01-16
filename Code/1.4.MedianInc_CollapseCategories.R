################################################################################
# Data Preparation 3
#    1. Define outcome variables and program dummies
#    2. Make Survey Object
#    3. Calculate Median incomes (by year and "statistical office" region)
#    4. Save full survey design for analysis
#    5. Collapse sparse categories (for VLI renters)
#    6. Save very low-income survey design for analysis
################################################################################

library(tidyverse)
library(haven)
library(readxl)
library(matrixStats)
library(gt)
library(patchwork)
library(ggplot2)
library(gridExtra)
library(survey)

# Import Raw1 data
dta <- readRDS("../Output/Datasets/1.3.dta_raw2.rds")

################################################################################
# 1. Define outcome variables and program dummies
################################################################################
dta <- dta %>%
  mutate(
  # Create Affordability definitions
    Affordability_Ratio = ifelse(
      TENURE == 2 & TOTHCAMT > 0, 
      TOTHCAMT / (HINCP / 12), 
      NA_real_),
    ResidInc = ifelse(
      TENURE == 2,
      (HINCP / 12) - TOTHCAMT,
      NA_real_),
  
  # Create Program Dummies
    pubHous  = ifelse(RENTSUB == 1, 1,0),
         Vouch    = ifelse(RENTSUB == 2, 1,0),
         assisted = ifelse(RENTSUB %in% c(1,2),1,0),
         program  = case_when(
           RENTSUB == 1  ~ "Public Housing",
           RENTSUB == 2  ~ "Voucher",
           TRUE          ~ "Unassisted"
         ),
  
  # Create Tenure labels
    TENURE_label = case_when(
      TENURE == 1 ~ "Owner",
      TENURE == 2 ~ "Renter",
      TRUE ~ NA_character_
    )
  )

################################################################################
# 2. Make survey object
################################################################################
 # AHS replication-weighted survey design (Fay)
dsgn_full <- svrepdesign(
  data             = dta,
  weights          = ~WEIGHT,
  repweights       = "REPWEIGHT[0-9]+",       
  type             = "Fay",
  rho              = 0.5,
  combined.weights = TRUE,
  mse              = TRUE
)

################################################################################
# 3. Calculate Median incomes (by year and "statistical office" region)
################################################################################
# Calculate Median Income
MedianInc_tbl <- svyby(
  ~HINCP,
  ~YEAR + OMB13CBSA,
  design = dsgn_full,
  FUN = svyquantile,
  quantiles = 0.5,
  ci = FALSE,
  na.rm = TRUE,
  keep.var = FALSE
)

# Add column to the full design
dsgn_full <- update(
  dsgn_full,
  MedianInc = MedianInc_tbl$statistic[
    match(
      paste(YEAR, OMB13CBSA),
      paste(MedianInc_tbl$YEAR, MedianInc_tbl$OMB13CBSA)
    )
  ]
)

################################################################################
# 4. Save full survey design for analysis
################################################################################
saveRDS(dsgn_full, "../Output/Datasets/1.4.finalDesign_full.rds")

################################################################################
# 5. Collapse sparse categories (for VLI renters)
################################################################################
 # Filter for very low-income renters
dsgn_renters <- subset(
  dsgn_full,
    TENURE == 2 &                       # renters
    HINCP < 0.5 * MedianInc &           # below 50% median income (VLI)
    HINCP/12 > 300 &                    # Trimming rule
    is.finite(Affordability_Ratio) &
    is.finite(ResidInc)
)

# Redefine variables to ensure common support (collapse categories with few observations)

 # Helper functions
 # Check each variable for common support (in each year) - discrete

check_support_year <- function(var, data = dsgn_renters$variables, treat = "assisted") {
  
  for (year in unique(data$YEAR)) {
    d <- data[data$YEAR == year, ]
    
    cat("\n=== Checking:", var, "for YEAR:", year, "===\n")
    
    tab <- table(d[[treat]], d[[var]], useNA = "ifany")
    print(tab)
    
    total_n <- colSums(tab)
    small <- names(total_n[total_n < 10])
    single_group <- names(which(apply(tab, 2, function(x) sum(x > 0) == 1)))
    
    if (length(small) > 0) {
      cat("\n⚠️ Categories with < 10 observations:\n")
      print(small)
    } else {
      cat("\n✓ No small-sample categories\n")
    }
    
    if (length(single_group) > 0) {
      cat("\n❗ Categories appearing in ONLY one group (separation risk):\n")
      print(single_group)
    } else {
      cat("\n✓ No single-group categories\n")
    }
  }
}

 # Function to check continuous variable support - for income
check_continuous_support <- function(var, data = dsgn_renters$variables, treat = "assisted") {
  
  for (year in unique(data$YEAR)) {
    d <- data[data$YEAR == year, ]
    
    cat("\n=== Checking:", var, "for YEAR:", year, "===\n")
    
    # Range for treated
    range_treated <- range(d[[var]][d[[treat]] == 1], na.rm = TRUE)
    mean_treated <- mean(d[[var]][d[[treat]] == 1], na.rm = TRUE)
    
    # Range for control
    range_control <- range(d[[var]][d[[treat]] == 0], na.rm = TRUE)
    mean_control <- mean(d[[var]][d[[treat]] == 0], na.rm = TRUE)
    
    cat("Treated - Min:", range_treated[1], "Max:", range_treated[2], "Mean:", round(mean_treated, 0), "\n")
    cat("Control - Min:", range_control[1], "Max:", range_control[2], "Mean:", round(mean_control, 0), "\n")
    
    # Check if ranges overlap
    overlap_min <- max(range_treated[1], range_control[1])
    overlap_max <- min(range_treated[2], range_control[2])
    
    if (overlap_min < overlap_max) {
      cat("✓ Ranges overlap: [", overlap_min, ",", overlap_max, "]\n")
      pct_overlap <- ((overlap_max - overlap_min) / 
                        max(range_treated[2], range_control[2]) - min(range_treated[1], range_control[1])) * 100
    } else {
      cat("❌ NO OVERLAP!\n")
    }
  }
}

 # Check common support for each variable in the renters dataset (manually)

 # HSHLDTYPE
 # four categories
 # 1 - Married Couple
 # 2 - Single Parent
 # 3 - Living Alone
 # 4 - Other Nonfamily
dsgn_renters <- update(
  dsgn_renters,
  HSHLDTYPE = {
    x <- as.character(HSHLDTYPE)
    x[x %in% c("2", "3")] <- "2"
    x[x %in% c("4", "6")] <- "3"
    x[x %in% c("5", "7")] <- "4"
    droplevels(factor(x))
  }
)

 # MULTIGEN 
 # Collapse to binary
dsgn_renters <- update(
  dsgn_renters,
  MULTIGEN = {
    x <- as.character(MULTIGEN)
    x[x == "1"] <- "0"
    x[x %in% c("2", "3", "4", "5", "6")] <- "1"
    droplevels(factor(x))
  }
)

 # PARTNER
 # Collapse to binary
dsgn_renters <- update(
  dsgn_renters,
  PARTNER = {
    x <- as.character(PARTNER)
    x[x != "0"] <- "1"
    droplevels(factor(x))
  }
)

 # DISHH
 # Collapse to binary
dsgn_renters <- update(
  dsgn_renters,
  DISHH = {
    x <- as.character(DISHH)
    x[x != "1"] <- "0"
    droplevels(factor(x))
  }
)

 # HHCITSHP
 # Collapse to binary
dsgn_renters <- update(
  dsgn_renters,
  HHCITSHP = {
    x <- as.character(HHCITSHP)
    x[x %in% c("1", "2", "3", "4")] <- "1"
    x[x == "5"] <- "0"
    droplevels(factor(x))
  }
)

 # HHGRAD
 # Collapse to four categories:
 # 0 - less than High School
 # 1 - High School
 # 2 - Some College
 # 3 - College+
dsgn_renters <- update(
  dsgn_renters,
  HHGRAD = {
    x <- as.character(HHGRAD)
    x[x %in% c("31", "32", "33", "34", "35", "36", "37", "38")] <- "0"
    x[x == "39"] <- "1"
    x[x %in% c("40", "41", "42", "43")] <- "2"
    x[x %in% c("44", "45", "46", "47")] <- "3"
    droplevels(factor(x))
  }
)

 # HHRACE
 # Three Categories
 # 1 - white
 # 2 - black
 # 3 - other
dsgn_renters <- update(
  dsgn_renters,
  HHRACE = {
    x <- as.character(HHRACE)
    x[!(x %in% c("01","02")) ] <- "3"
    x[x == "01"] <- "1"
    x[x == "02"] <- "2"
    droplevels(factor(x))
  }
)

 # HHSEX
 # 1 is Male
dsgn_renters <- update(
  dsgn_renters,
  HHSEX = {
    x <- as.character(HHSEX)
    x[x == "2"] <- "0"
    droplevels(factor(x))
  }
)

 # HHSPAN
dsgn_renters <- update(
  dsgn_renters,
  HHSPAN = {
    x <- as.character(HHSPAN)
    x[x == "2"] <- "0"
    droplevels(factor(x))
  }
)

 # Save Data for GPS model
saveRDS(dsgn_renters, "../Output/Datasets/1.4.finalDesign_VLIrenters.rds")
