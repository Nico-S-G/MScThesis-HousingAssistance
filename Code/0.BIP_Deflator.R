###############################################################################
# Index for calculating real values
###############################################################################

library(tidyr)
library(dplyr)

# Get Deflator to calculate real values
# Source: https://ir.mit.edu/projects/cpi-u/
p_index <- tribble(
  ~year, ~cpi,
  2015, 238.6,
  2017, 245.0,
  2019, 256.1,
  2021, 271.7,
  2023, 305.1
)

base_year_p <- 305.1
p_index <- p_index %>% mutate(BIP_deflator = base_year_p / cpi)

colnames(p_index) <- c("YEAR", "cpi", "BIP_deflator")

saveRDS(p_index, file = "../Output/Datasets/0.1.BIP_Deflator.rds")