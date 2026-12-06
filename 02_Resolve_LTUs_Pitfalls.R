###############################################################################################

# Project: Invertebrate Biodiversity in Farmland Hedgerow Study
# Script Purpose: Resolve parent-child LTU conflicts to prepare data for abundance, richness/diversity, and composition analysis
# Author: Mary Buford Turnage
# Version Control: GitHub Repo: https://github.com/MB-Turnage/Invertebrates2024.git

###############################################################################################

#### Packages ####
library(readxl)
library(dplyr)
library(tidyr)


#### Settings ####
data_dir <- "/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets"
code_dir <- "~/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Code/Chapter 2/Invertebrates_2024/Invertebrates_2024"

habitat_types <- c("Native", "NonNative", "Field", "Fence")
sample_cols   <- c("farm", "habitat_type")   # what one "sample" is; add "site_number" here if you change your sample unit
tax_cols      <- c("phylum", "class", "superorder", "order", "family",
                   "subfamily", "tribe", "genus", "species")

#### Load data ####
long_pitfall <- read_excel(file.path(data_dir, "Inverts_Data_R_Version.xlsx"),
                           sheet = "long_pitfall") %>%           # name the sheet explicitly
  filter(!is.na(farm), habitat_type %in% habitat_types)

# Hedgerow metrics: one row per farm x habitat_type
hedge_metrics <- read.csv(file.path(code_dir, "pitfall_hedge_data.csv")) %>%
  distinct(farm, habitat_type, mean_height, mean_canopy_layers)

# Should print nothing - each farm x habitat must have exactly one set of hedge metrics
hedge_metrics %>% count(farm, habitat_type) %>% filter(n > 1)

###start here next, look at claude's workflow

#### build matrix ####
habitat_types <- c("Native", "NonNative", "Field", "Fence")

build_matrix <- function(long_pitfall) {
  farm_list <- unique(na.omit(long_pitfall$farm))
  scaffold <- expand_grid(farm = farm_list, habitat_type = habitat_types)
  
  counts <- long_pitfall %>%
    filter(!is.na(LTU)) %>%
    group_by(farm, habitat_type, LTU) %>%
    summarise(abundance = sum(abundance, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = LTU, values_from = abundance, values_fill = 0)
  
  scaffold %>%
    left_join(counts, by = c("farm", "habitat_type")) %>%
    mutate(across(-c(farm, habitat_type), ~ replace_na(.x, 0)))
}

pitfall_matrix <- build_matrix(long_pitfall)
