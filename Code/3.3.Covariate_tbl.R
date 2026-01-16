################################################################################
# Average Treatment Effects 3: Covariate Balance Table
#   1. Rename variables for the table
#   2. Make table for the Household Head characteristics
#   3. Make table for the Household Composition characteristics
################################################################################

library(survey)
library(tableone)
library(kableExtra)
library(dplyr)

# Import Data
dsgn_sub <- readRDS("../Output/Datasets/1.4.finalDesign_VLIrenters.rds")

###############################################################################
#  1. Rename variables for the table
###############################################################################
dta_tbl <- dsgn_sub$variables %>%
  mutate(
    # Household Head
    # Rename for clarity
    Income    = HINCP,
    Age       = HHAGE,
    Education = HHGRAD,
    Race      = HHRACE,
    Latin     = HHSPAN,
    Citizen   = HHCITSHP,
    Male      = HHSEX,

    # Race
    Race = case_when(
      Race == 1 ~ "White",
      Race == 2 ~ "Black",
      Race == 3 ~ "Other",
    ),

   # Education
     Education = case_when(
       Education == 0 ~ "Less than HS",
       Education == 1 ~ "High School",
       Education == 2 ~ "Some College",
       Education == 3 ~ "College+"
     ),
     Education = factor(Education,
      levels = c(
        "Less than HS",
        "High School",
        "Some College",
        "College+"
      )
     ),
   
   # Household Composition
     Type      = HSHLDTYPE,
     Multigen  = MULTIGEN,
     Adults    = NUMADULTS,
     Elders    = NUMELDERS,
     Oldkids   = NUMOLDKIDS,
     Youngkids = NUMYNGKIDS,
     Partner   = PARTNER,
     Disabled  = DISHH,
   
   # Type
    Type = case_when(
      Type == 1 ~ "Married",
      Type == 2 ~ "Single Parent",
      Type == 2 ~ "Alone",
      Type == 3 ~ "Nonfamily"
    )
  )
  
#  Create survey object with updated data
dsgn_tbl <- svrepdesign(
  data = dta_tbl,
  weights = ~WEIGHT,
  repweights = "REPWEIGHT[0-9]+",
  type = "JK1",
)
################################################################################
# 2. Make table for the Household Head characteristics
################################################################################
head_table <- svyCreateTableOne(
  vars = c("Income", "Age", "Male", "Citizen",
           "Latin", "Race", "Education"),
  strata = "program",
  data = dsgn_tbl,
  factorVars = c("Male", "Education", "Citizen",
                 "Race", "Latin"),
  test = FALSE
)

# Convert to data frame with percentages
table_head <- print(head_table,
                      showAllLevels = FALSE,
                      printToggle = FALSE,
                      format = "p",
                      explain = FALSE,
                      noSpaces = TRUE,
                      catDigits = 2,
                      contDigits = 2) 
rownames(table_head) <- gsub(" = 1", "", rownames(table_head))

# Prettify table
tbl_head_pty <- table_head %>%
  kbl(format = "html",
      col.names = c("", "Public Housing", "Unassisted", "Voucher"),
      align = c("l", "r", "r", "r")) %>%
  kable_classic(full_width = FALSE, font_size = 14) %>%
  row_spec(0, bold = TRUE) %>%
  pack_rows("", 8, 10) %>%
  pack_rows("", 12, 15)

tbl_head_pty %>%
  save_kable("../Output/Tables/3.3.Head_covariates.png",
             zoom = 2.5,
             expand = NULL)

################################################################################
# 3. Make table for the Household Composition characteristics
################################################################################

composition_table <- svyCreateTableOne(
  vars = c("Type", "Multigen", "Partner", "Disabled", "Adults", "Elders",
           "Oldkids", "Youngkids"),
  strata = "program",
  data = dsgn_tbl,
  factorVars = c("Type", "Multigen", "Partner", "Disabled"),
  test = FALSE
)

table_composition <- print(composition_table,
                    showAllLevels = FALSE,
                    printToggle = FALSE,
                    format = "p",
                    explain = FALSE,
                    noSpaces = TRUE,
                    catDigits = 2,
                    contDigits = 2) 
rownames(table_composition) <- gsub(" = 1", "", rownames(table_composition))

# Prettify table
tbl_composition_pty <- table_composition %>%
  kbl(format = "html",
      col.names = c("", "Public Housing", "Unassisted", "Voucher"),
      align = c("l", "r", "r", "r")) %>%
  kable_classic(full_width = FALSE, font_size = 14) %>%
  row_spec(0, bold = TRUE) %>%
  pack_rows("", 3, 5)

tbl_composition_pty %>%
  save_kable("../Output/Tables/3.3.Composition_covariates.png", 
             zoom = 2.5,
             expand = NULL)
