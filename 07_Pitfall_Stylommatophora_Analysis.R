#### Pitfall Trap Stylommatophora Analysis ####
# Project: Invertebrate Biodiversity in Farmland Hedgerow Study
# Script Purpose: Focal taxon abundance, richness and community composition analyses

#### Packages ####
library(dplyr)
library(tidyr)
library(ggplot2)
library(vegan)
library(permute)
library(glmmTMB) 
library(lme4)
library(DHARMa)   
library(emmeans)   

#### Settings ####
code_dir <- "~/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Code/Chapter 2/Invertebrates_2024/Invertebrates_2024"
habitat_levels <- c("Native", "NonNative", "Fence", "Field")
habitat_cols   <- c("Native" = "#1b7837", "NonNative" = "#d95f02",
                    "Fence" = "#7570b3", "Field" = "#8c510a")

#### Load data ####

# total individuals per sample (including coarse parents), richness from the sample-level rule 
# (keep parent only if no finer LTU children are in sample, assign parent to most abundant child in sample)
# used for: abundance and richness models
pitfall_summary <- read.csv(file.path(code_dir, "pitfall_sample_summary.csv")) %>%           
  mutate(farm = factor(farm),
         habitat_type = factor(habitat_type, levels = habitat_levels))

# check.names = FALSE stops read.csv from altering LTU column names

# main composition data, counts LTUs per sample after APTC-S with order-level-or-coarser parents removed where a descendent was caught
# used for nmds, permdisp, permanova, mvabund, and sensitivity checks
pitfall_matrix <- read.csv(file.path(code_dir, "pitfall_composition_matrix_nocoarse.csv"),
                           check.names = FALSE)

# same but with coarse parents assigned to a child instead of removed
pitfall_matrix_full <- read.csv(file.path(code_dir, "pitfall_composition_matrix.csv"),
                                check.names = FALSE)


#### FOCAL TAXON SUBSET ####
# (after pitfall_matrix_full is read in, before "Checks before using").
# Everything after it then runs on the focal group only, with no other changes.
#
# focal_rank / focal_taxon pick the group, e.g. (change or duplicate as needed)
#   "order",  "coleoptera"  -> all beetles
#   "family", "carabidae"   -> ground beetles only
#   "class",  "arachnida"   -> spiders + harvestmen


library(readxl)

focal_rank  <- "order"
focal_taxon <- "stylommatophora"
out_suffix  <- paste0("_", focal_taxon)   # added to saved file names so nothing is overwritten

data_dir <- "/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets"

long_pitfall <- read_excel(file.path(data_dir, "Inverts_Data_R_Version.xlsx"), sheet = "long_pitfall") %>%
  filter(!is.na(LTU), !is.na(farm), habitat_type %in% habitat_levels)

## 1. Which LTUs belong to the focal group ##
# Includes the coarse "opiliones" LTU itself; it only remains in samples with no finer beetle ID
focal_ltus <- long_pitfall %>%
  filter(.data[[focal_rank]] == focal_taxon) %>%
  distinct(LTU) %>%
  pull(LTU)

length(focal_ltus)   # number of focal LTUs in the data
focal_ltus

## 2. Subset both composition matrices to the focal LTUs ##
# Use the no-coarse matrix as the main one: in the full APTC-S matrix, class- or phylum-level
# parents (e.g. "insecta") may have been reassigned to a beetle, which would mix non-beetle
# individuals into the beetle data. In the no-coarse version that can't happen.
pitfall_matrix      <- pitfall_matrix      %>% select(farm, habitat_type, any_of(focal_ltus))
pitfall_matrix_full <- pitfall_matrix_full %>% select(farm, habitat_type, any_of(focal_ltus))

## 3. Rebuild the sample summary for the focal group ##
# Abundance = every individual in the group (from the long data, like the main summary)
# Richness  = focal LTUs present in each sample of the matrix (= the sample-level rule)
focal_abundance <- long_pitfall %>%
  filter(.data[[focal_rank]] == focal_taxon) %>%
  group_by(farm, habitat_type) %>%
  summarise(abundance = sum(abundance, na.rm = TRUE), .groups = "drop")

focal_richness <- pitfall_matrix %>%
  mutate(richness = rowSums(pick(-farm, -habitat_type) > 0)) %>%
  select(farm, habitat_type, richness)

pitfall_summary <- pitfall_summary %>%
  select(farm, habitat_type, any_of(c("mean_height", "mean_canopy_layers"))) %>%
  mutate(farm = as.character(farm), habitat_type = as.character(habitat_type)) %>%
  left_join(focal_abundance, by = c("farm", "habitat_type")) %>%
  left_join(focal_richness,  by = c("farm", "habitat_type")) %>%
  mutate(abundance = replace_na(abundance, 0),
         richness  = replace_na(richness, 0),
         farm = factor(farm),
         habitat_type = factor(habitat_type, levels = habitat_levels))

## 4. How much data is there? ##
cat("Focal individuals:", sum(pitfall_summary$abundance),
    "| samples with none:", sum(pitfall_summary$abundance == 0), "of", nrow(pitfall_summary), "\n")
summary(pitfall_summary$abundance)
table(pitfall_summary$habitat_type, pitfall_summary$abundance > 0)   # samples with any focal taxa, by habitat


#### Checks before using ####
taxa_cols <- setdiff(names(pitfall_matrix), c("farm", "habitat_type"))

matrix_check <- pitfall_matrix %>%
  mutate(total_matrix    = rowSums(pick(all_of(taxa_cols))),
         richness_matrix = rowSums(pick(all_of(taxa_cols)) > 0)) %>%
  select(farm, habitat_type, total_matrix, richness_matrix) %>%
  mutate(habitat_type = factor(habitat_type, levels = habitat_levels)) %>%
  full_join(pitfall_summary %>% select(farm, habitat_type, abundance, richness),
            by = c("farm", "habitat_type"))

# Richness must match exactly (APTC-S removes the same parents as the sample-level rule).
# Matrix totals can be LOWER than summary abundance (dropped coarse parents), never higher.
stopifnot(
  nrow(matrix_check) == nrow(pitfall_summary),
  all(matrix_check$richness_matrix == matrix_check$richness),
  all(matrix_check$total_matrix <= matrix_check$abundance)
)
sum(colSums(pitfall_matrix[, taxa_cols]) == 0)   # LTUs with zero total; should be 0

length(taxa_cols)
taxa_cols
dim(pitfall_matrix)

# run only abundance for this one, check zero inflation too

# Do some habitats catch more invertebrates than others?
# Uses ALL individuals (from the sample summary), not the composition matrix.
# Negative binomial because insect counts are usually overdispersed. - checked and it was
# Farm as a random effect: samples on the same farm are not independent.

# without hedgerow metrics
stylo_abun_1 <- glmmTMB(
  abundance ~ habitat_type + (1 | farm),
  data = pitfall_summary,
  family = nbinom1())

summary(stylo_abun_1) # AIC: 103

# with hedgerow metrics
stylo_abun_2 <- glmmTMB(
  abundance ~ habitat_type + mean_height + (1 | farm),
  data = pitfall_summary,
  family = nbinom1())

summary(stylo_abun_2) # AIC: 105

# with hedgerow metrics
stylo_abun_3 <- glmmTMB(
  abundance ~ habitat_type + mean_canopy_layers + (1 | farm),
  data = pitfall_summary,
  family = nbinom1())

summary(stylo_abun_3) # AIC: 104

