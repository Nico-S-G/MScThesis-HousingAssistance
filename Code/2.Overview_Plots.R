################################################################################
# Plots for the Overview Narrative
#    1. Add decile breaks to make distinguish across deciles and create subsets
#    2. Figure #1: Shares of Renters and Owners
#    3. Figure #2: Share of Renters across deciles
#    4. Figure #3: Renters across deciles
#    5. Figure #4: Affordability ratio by decile (unassisted renters)
#    6. Figure #5: Public Housing assistance across deciles
#    7. Figure #6: Housing Vouchers assistance across deciles
################################################################################

library(tidyverse)
library(patchwork)
library(survey)

# Import data (see define_dataset.r)
dta_raw <- readRDS("../Output/Datasets/1.4.finalDesign_full.rds")

################################################################################
# 1. Add decile breaks to distinguish across deciles and create subsets
# Note: no distinction across OMB13CBSA
################################################################################
# Remove messy observations
dta_all <- subset(dta_raw, !is.na(HINCP) & HINCP > 0)

# Compute delice breaks
decile_breaks <- svyby(
  ~HINCP,
  ~YEAR,
  design = dta_all,
  FUN = svyquantile,
  quantiles = seq(0, 1, by = 0.1),
  ci = FALSE,
  na.rm = TRUE,
  keep.var = FALSE
)

breaks_by_year <- setNames(
  lapply(seq_len(nrow(decile_breaks)),
         function(i) as.numeric(decile_breaks[i,
                                              setdiff(names(decile_breaks),
                                                      "YEAR")])),
  as.character(decile_breaks$YEAR)
)

# Update survey design
dta_all <- update(
  dta_all,
  decile = mapply(
    function(hincp, yr) {
      b <- breaks_by_year[[as.character(yr)]]
      if (is.null(b)) return(NA_integer_)
      as.integer(cut(hincp, breaks = b, labels = 1:10, include.lowest = TRUE))
    },
    HINCP, YEAR
  )
)

# Create Subsets
dta_renters_owners <- subset(dta_all, TENURE %in% c(1,2))
dta_renters        <- subset(dta_all, TENURE == 2)

################################################################################
# 2. Figure #1: Shares of Renters and Owners
################################################################################
# Calculate shares
shares <- svyby(
    ~TENURE_label,
    ~YEAR + TENURE_label,
    design = dta_all,
    FUN = svytotal,
    keep.var = FALSE
  ) %>%
  mutate(
    total = case_when(
      TENURE_label == "Owner" ~ `statistic.TENURE_labelOwner`,
      TENURE_label == "Renter" ~ `statistic.TENURE_labelRenter`,
      TRUE ~ NA_real_)
  ) %>%
  select(YEAR, TENURE_label, total) %>%
  group_by(YEAR) %>%
  mutate(share = 100 * total / sum(total)) %>%
  ungroup()

p1 <- shares %>%                            # Panel A: Total
  ggplot(aes(x = factor(YEAR),y = total/1e6, fill = TENURE_label)) + 
  geom_col(position = "dodge", alpha = 0.7, width = 0.6) +
  scale_fill_manual(
    values = c(
      "Owner" = "cornflowerblue", 
      "Renter" = "darkgoldenrod1")) +
  labs(
    x = NULL,
    y = "Households (millions)",
    fill = NULL,
    title = "Panel A: Number of Households by Tenure") +
  theme_minimal(base_size = 16) +
  theme(
    legend.position = "null",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.title = element_text(hjust = 0, size = 16, face = "bold"),
    axis.title.y = element_text(size = 16),
    axis.title.x = element_text(size = 16),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)
  )

p2 <- shares %>%                                  # Panel B: Shares
  ggplot(aes(x = factor(YEAR),y = share, color = TENURE_label, group = TENURE_label)) + 
  geom_line(linewidth = 1, alpha = 0.5) +
  geom_point(size = 3) +
  scale_y_continuous(limits = c(30,70)) +
  scale_color_manual(values = c("Owner" = "cornflowerblue", "Renter" = "darkgoldenrod1")) +
  labs(
    x = "Year",
    y = "Share (%)",
    color = NULL,
    title = "Panel B: Share of Owner and Renter Households") +
  theme_minimal(base_size = 16) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_blank(),
    legend.position = "bottom",
    plot.title = element_text(size = 16, face = "bold", hjust = 0),
    axis.title.y = element_text(size = 16),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)
  )

I1_hh_byTenure <- p1/p2
ggsave("../Output/Images/2.1.HH_byTenure.png", 
       plot   = I1_hh_byTenure,
       width  = 10, 
       height = 10,
       dpi    = 300)

################################################################################
# 3. Figure #2: Share of Renters across deciles
################################################################################
decile_composition <- svyby(
    ~TENURE_label,
    ~YEAR + decile + TENURE_label,
    design = dta_all,
    FUN = svytotal,
    keep.var = FALSE
  ) %>%
  mutate(
    n = case_when(
      TENURE_label == "Owner" ~ `statistic.TENURE_labelOwner`,
      TENURE_label == "Renter" ~ `statistic.TENURE_labelRenter`,
      TRUE ~ NA_real_
    )
  ) %>%
  select(YEAR, decile, TENURE_label, n) %>%
  group_by(YEAR, decile) %>%
  mutate(share = 100 * n / sum(n)) %>%
  ungroup()

# Example for main: 2019
I2_hh_byDecile_2019 <- decile_composition %>%
  filter(YEAR == 2019) %>%
  ggplot(aes(x = decile, y = share, fill = TENURE_label)) +
  geom_col(position = "stack", alpha = 0.6) +
  scale_fill_manual(values = c("Owner" = "cornflowerblue", "Renter" = "darkgoldenrod1")) +
  scale_x_continuous(breaks = 1:10) + 
  labs(
    x = "Income decile",
    y = "Share (%)",
    fill = NULL,
  ) +
  theme_minimal(base_size = 16) +
  theme(
    legend.position = "bottom",
    panel.grid.major.x = element_blank()
  )

ggsave("../Output/Images/2.2.HH_byDecile_2019.png", 
       plot = I2_hh_byDecile_2019,
       width = 10, 
       height = 3,
       dpi = 300)

# All Years for appendix 
A2_hh_byDecile_all <- decile_composition %>%          
  ggplot(aes(x = decile, y = share, fill = TENURE_label)) +
  geom_col(position = "stack", alpha = 0.6) +
  scale_fill_manual(values = c("Owner" = "cornflowerblue", "Renter" = "darkgoldenrod1")) +
  scale_x_continuous(breaks = 1:10) +
  facet_grid(YEAR ~ .) +
  labs(
    x = "Income decile",
    y = "Share (%)",
    fill = NULL,
  ) +
  theme_minimal(base_size = 16) +
  theme(
    legend.position = "bottom",
    panel.grid.major.x = element_blank()
  )

ggsave("../Output/Appendix/Figures/2.2.A.HH_byDecile_all.png", 
       plot = A2_hh_byDecile_all,
       width = 10, 
       height = 10,
       dpi = 300)

################################################################################
# 4. Figure #3: Renters across deciles
################################################################################
shares_renters <- dta_renters$variables %>%
  group_by(YEAR, decile) %>%
  summarise(w = sum(WEIGHT), .groups = "drop") %>%
  group_by(YEAR) %>%
  mutate(share = 100 * w / sum(w)) %>%
  ungroup()

# Example for main: 2019
I3_renters_decile <- shares_renters %>% 
  filter(YEAR == 2019) %>%
  ggplot(aes(x = decile, y = share)) +
  geom_col(width = 0.7, alpha = 0.8) +
  scale_x_continuous(breaks = 1:10) +
  labs(
    x = "Income decile",
    y = "Share of renters (%)",
  ) +
  theme_minimal(base_size = 14)

ggsave("../Output/Images/2.3.renters_decile_2019.png", 
       plot = I3_renters_decile,
       width = 10, 
       height = 3,
       dpi = 300)

# All Years for appendix
A3_renters_decile <- shares_renters %>% 
  ggplot(aes(x = decile, y = share)) +
  geom_col(width = 0.7, alpha = 0.8) +
  scale_x_continuous(breaks = 1:10) +
  facet_grid(YEAR ~ .) +
  labs(
    x = "Income decile",
    y = "Share of renters (%)",
  ) +
  theme_minimal(base_size = 14)

ggsave("../Output/Appendix/Figures/2.3.A.renters_decile.png", 
       plot = A3_renters_decile,
       width = 10, 
       height = 10,
       dpi = 300)

################################################################################
# 5. Figure #4: Affordability ratio by decile (unassisted renters)
################################################################################
dta_unassisted <- subset(
  dta_renters, 
    assisted == 0 & 
    !is.na(Affordability_Ratio) & 
    is.finite(Affordability_Ratio))

afford_by_decile <- svyby(
    ~Affordability_Ratio,
    ~YEAR + decile,
    design = dta_unassisted,
    FUN = svyquantile,
    quantiles = 0.5,
    ci = FALSE,
    na.rm = TRUE,
    keep.var = FALSE
  )

# Example for main: 2019
I4_renters_decile <- afford_by_decile %>%
  filter(YEAR == 2019) %>%
  ggplot(aes(x = decile, y = statistic)) +
  geom_col(alpha = 0.8, fill = "gray50") +
  geom_hline(yintercept = 0.30, linetype = "dashed", color = "red", linewidth = 0.5) +
  scale_x_continuous(breaks = 1:10) +
  labs(
    x = "Income decile",
    y = "Affordability Ratio"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid.major.x = element_blank()
  )

ggsave("../Output/Images/2.4.afford_unassisted_2019.png", 
       plot = I4_renters_decile,
       width = 10, 
       height = 4,
       dpi = 300)

# Appendix: all years
A4_affordability_decile <- afford_by_decile %>%
  ggplot(aes(x = decile, y = statistic)) +
  geom_col(alpha = 0.8, fill = "gray50") +
  geom_hline(yintercept = 0.30, linetype = "dashed", color = "red", linewidth = 0.5) +
  scale_x_continuous(breaks = 1:10) +
  facet_grid(YEAR ~ .) +
  labs(
    x = "Income decile",
    y = "Affordability Ratio"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid.major.x = element_blank()
  )

ggsave("../Output/Appendix/Figures/2.4.A.afford_unassisted.png", 
       plot = A4_affordability_decile,
       width = 10, 
       height = 10,
       dpi = 300)

################################################################################
# 6. Figure #5: Public Housing assistance across deciles
################################################################################
dta_pubHous <- subset(dta_renters, pubHous == 1)

shares_renters_pubHous <- dta_pubHous$variables %>%
  group_by(YEAR, decile) %>%
  summarise(w = sum(WEIGHT), .groups = "drop") %>%
  group_by(YEAR) %>%
  mutate(share = 100 * w / sum(w)) %>%
  ungroup()

# Example for main: 2019
I5_pubHous_decile <- shares_renters_pubHous %>%
  filter(YEAR == 2019) %>%
  ggplot(aes(x = decile, y = share)) +
  geom_col(width = 0.7, alpha = 0.8, fill = "coral") +
  scale_x_continuous(breaks = 1:10) +
  labs(
    x = "Income decile",
    y = "Share of Public Housing (%)"
  ) +
  theme_minimal(base_size = 14)

ggsave("../Output/Images/2.5.pubHous_2019.png", 
       plot = I5_pubHous_decile,
       width = 10, 
       height = 4,
       dpi = 300)

# Appendix: all years
A5_pubHous_decile <- shares_renters_pubHous %>% 
  ggplot(aes(x = decile, y = share)) +
  geom_col(width = 0.7, alpha = 0.8, fill = "coral") +
  scale_x_continuous(breaks = 1:10) +
  facet_grid(YEAR ~ .) +
  labs(
    x = "Income decile",
    y = "Share of Public Housing (%)"
  ) +
  theme_minimal(base_size = 14)

ggsave("../Output/Appendix/Figures/2.5.A.pubHous_decile.png", 
       plot = A5_pubHous_decile,
       width = 10, 
       height = 10,
       dpi = 300)

################################################################################
# 7. Figure #6: Housing Vouchers assistance across deciles
################################################################################
dta_vouch <- subset(dta_renters, Vouch == 1)

shares_renters_vouch <- dta_vouch$variables %>%
  group_by(YEAR, decile) %>%
  summarise(w = sum(WEIGHT), .groups = "drop") %>%
  group_by(YEAR) %>%
  mutate(share = 100 * w / sum(w)) %>%
  ungroup()

# Example for main: 2019
I6_vouch_decile <- shares_renters_vouch %>%
  filter(YEAR == 2019) %>%
  ggplot(aes(x = decile, y = share)) +
  geom_col(width = 0.7, alpha = 0.8, fill = "darkseagreen") +
  scale_x_continuous(breaks = 1:10) +
  labs(
    x = "Income decile",
    y = "Share of Housing Vouchers (%)"
  ) +
  theme_minimal(base_size = 14)

ggsave("../Output/Images/2.6.vouch_2019.png", 
       plot = I6_vouch_decile,
       width = 10, 
       height = 4,
       dpi = 300)

# Appendix: all years
A6_vouch_decile <- shares_renters_vouch %>% 
  ggplot(aes(x = decile, y = share)) +
  geom_col(width = 0.7, alpha = 0.8, fill = "darkseagreen") +
  scale_x_continuous(breaks = 1:10) +
  facet_grid(YEAR ~ .) +
  labs(
    x = "Income decile",
    y = "Share of Housing Vouchers (%)"
  ) +
  theme_minimal(base_size = 14)

ggsave("../Output/Appendix/Figures/2.6.A.vouch_decile.png", 
       plot = A6_vouch_decile,
       width = 10, 
       height = 10,
       dpi = 300)