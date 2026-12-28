#### Light Trap Coleoptera Analysis ####
# Project: Invertebrate Biodiversity in Farmland Hedgerow Study
# Script Purpose: Focal taxon abundance, richness and community composition analyses

# Notes: made this to see if these patterns match the pitfall trap ones. Essentially one trap had a ton of beetles and the 
# rest didn't. Might be useful for comparing ID lists but that is all.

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
light_summary <- read.csv(file.path(code_dir, "light_sample_summary.csv")) %>%           
  mutate(farm = factor(farm),
         habitat_type = factor(habitat_type, levels = habitat_levels))

# check.names = FALSE stops read.csv from altering LTU column names

# main composition data, counts LTUs per sample after APTC-S with order-level-or-coarser parents removed where a descendent was caught
# used for nmds, permdisp, permanova, mvabund, and sensitivity checks
light_matrix <- read.csv(file.path(code_dir, "light_composition_matrix_nocoarse.csv"),
                         check.names = FALSE)

# same but with coarse parents assigned to a child instead of removed
light_matrix_full <- read.csv(file.path(code_dir, "light_composition_matrix.csv"),
                              check.names = FALSE)


#### FOCAL TAXON SUBSET ####
# (after pan_matrix_full is read in, before "Checks before using").
# Everything after it then runs on the focal group only, with no other changes.
#
# focal_rank / focal_taxon pick the group, e.g. (change or duplicate as needed)
#   "order",  "coleoptera"  -> all beetles
#   "family", "carabidae"   -> ground beetles only
#   "class",  "arachnida"   -> spiders + harvestmen


library(readxl)

focal_rank  <- "order"
focal_taxon <- "coleoptera"
out_suffix  <- paste0("_", focal_taxon)   # added to saved file names so nothing is overwritten

data_dir <- "/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets"

long_light <- read_excel(file.path(data_dir, "Inverts_Data_R_Version.xlsx"), sheet = "light") %>%
  filter(!is.na(LTU), !is.na(farm), habitat_type %in% habitat_levels)

## 1. Which LTUs belong to the focal group ##
# Includes the coarse "coleoptera" LTU itself; it only remains in samples with no finer beetle ID
focal_ltus <- long_light %>%
  filter(.data[[focal_rank]] == focal_taxon) %>%
  distinct(LTU) %>%
  pull(LTU)

length(focal_ltus)   # number of focal LTUs in the data
focal_ltus

## 2. Subset both composition matrices to the focal LTUs ##
# Use the no-coarse matrix as the main one: in the full APTC-S matrix, class- or phylum-level
# parents (e.g. "insecta") may have been reassigned to a beetle, which would mix non-beetle
# individuals into the beetle data. In the no-coarse version that can't happen.
light_matrix      <- light_matrix      %>% select(farm, habitat_type, any_of(focal_ltus))
light_matrix_full <- light_matrix_full %>% select(farm, habitat_type, any_of(focal_ltus))

## 3. Rebuild the sample summary for the focal group ##
# Abundance = every individual in the group (from the long data, like the main summary)
# Richness  = focal LTUs present in each sample of the matrix (= the sample-level rule)
focal_abundance <- long_light %>%
  filter(.data[[focal_rank]] == focal_taxon) %>%
  group_by(farm, habitat_type) %>%
  summarise(abundance = sum(abundance, na.rm = TRUE), .groups = "drop")

focal_richness <- light_matrix %>%
  mutate(richness = rowSums(pick(-farm, -habitat_type) > 0)) %>%
  select(farm, habitat_type, richness)

light_summary <- light_summary %>%
  select(farm, habitat_type, any_of(c("mean_height", "mean_canopy_layers"))) %>%
  mutate(farm = as.character(farm), habitat_type = as.character(habitat_type)) %>%
  left_join(focal_abundance, by = c("farm", "habitat_type")) %>%
  left_join(focal_richness,  by = c("farm", "habitat_type")) %>%
  mutate(abundance = replace_na(abundance, 0),
         richness  = replace_na(richness, 0),
         farm = factor(farm),
         habitat_type = factor(habitat_type, levels = habitat_levels))

## 4. How much data is there? ##
cat("Focal individuals:", sum(light_summary$abundance),
    "| samples with none:", sum(light_summary$abundance == 0), "of", nrow(light_summary), "\n")
summary(light_summary$abundance)
table(light_summary$habitat_type, light_summary$abundance > 0)   # samples with any focal taxa, by habitat


#### Checks before using ####
taxa_cols <- setdiff(names(light_matrix), c("farm", "habitat_type"))
if (length(taxa_cols) < 3) {
  message("Only ", length(taxa_cols), " taxon/taxa in this group: run the abundance section only.")
}

matrix_check <- light_matrix %>%
  mutate(total_matrix    = rowSums(pick(all_of(taxa_cols))),
         richness_matrix = rowSums(pick(all_of(taxa_cols)) > 0)) %>%
  select(farm, habitat_type, total_matrix, richness_matrix) %>%
  mutate(habitat_type = factor(habitat_type, levels = habitat_levels)) %>%
  full_join(light_summary %>% select(farm, habitat_type, abundance, richness),
            by = c("farm", "habitat_type"))

# Richness must match exactly (APTC-S removes the same parents as the sample-level rule).
# Matrix totals can be LOWER than summary abundance (dropped coarse parents), never higher.
stopifnot(
  nrow(matrix_check) == nrow(light_summary),
  all(matrix_check$richness_matrix == matrix_check$richness),
  all(matrix_check$total_matrix <= matrix_check$abundance)
)
sum(colSums(light_matrix[, taxa_cols]) == 0)   # LTUs with zero total; should be 0

#### ABUNDANCE ####
# Do some habitats catch more invertebrates than others?
# Uses ALL individuals (from the sample summary), not the composition matrix.
# Negative binomial because insect counts are usually overdispersed. - checked and it was
# Farm as a random effect: samples on the same farm are not independent.
# total abundance
sum(light_summary$abundance)

# top abundance per habitat type #
top_n <- 5   # how many taxa to show per habitat

top_by_habitat <- light_matrix %>%
  pivot_longer(-c(farm, habitat_type), names_to = "taxon", values_to = "abundance") %>%
  mutate(habitat_type = factor(habitat_type, levels = habitat_levels)) %>%
  group_by(habitat_type, taxon) %>%
  summarise(total     = sum(abundance),
            n_present = sum(abundance > 0),       # samples it was caught in
            n_samples = n(),
            .groups = "drop_last") %>%
  mutate(pct = round(100 * total / sum(total), 1)) %>%   # % of that habitat's catch
  slice_max(total, n = top_n, with_ties = FALSE) %>%
  mutate(rank = row_number(),
         present = paste0(n_present, "/", n_samples)) %>%
  ungroup()

top_by_habitat %>% select(habitat_type, rank, taxon, total, pct, present) %>% print(n = Inf)

#glmms
col_abund_1 <- glmmTMB(
  abundance ~ habitat_type + (1 | farm),
  data = light_summary,
  family = nbinom2())

summary(col_abund_1) # AIC: 119

# Residual checks - look for: no pattern in plots, non-significant dispersion/outlier tests
res_abund <- simulateResiduals(col_abund_1)
plot(res_abund)
testDispersion(res_abund) # looks good

# with interaction with btw habitat type and height
col_abund_2 <- glmmTMB(
  abundance ~ habitat_type * mean_height + (1 | farm),
  data = light_summary,
  family = nbinom2())

summary(col_abund_2) # AIC: 122

# without interaction
col_abund_3 <- glmmTMB(
  abundance ~ habitat_type + mean_height + (1 | farm),
  data = light_summary,
  family = nbinom2()
)

summary(col_abund_3) # AIC: 120

# with interaction with btw habitat type and height
col_abund_4 <- glmmTMB(
  abundance ~ habitat_type * mean_canopy_layers + (1 | farm),
  data = light_summary,
  family = nbinom2())

summary(col_abund_4) # AIC: 121

# with interaction with btw habitat type and height
col_abund_5 <- glmmTMB(
  abundance ~ habitat_type + mean_canopy_layers + (1 | farm),
  data = light_summary,
  family = nbinom2())

summary(col_abund_5) # AIC: 120


# with interaction with btw habitat type and height
col_abund_null <- glmmTMB(
  abundance ~ 1 + (1 | farm),
  data = light_summary,
  family = nbinom2())

summary(col_abund_null) # AIC: 120


# Overall habitat effect (likelihood ratio test: model with vs without habitat)


drop1(tri_abund_2, test = "Chisq")                   # refits model using abundance ~ 1 + (1 | farm), compares how well the two models fit
drop1(tri_abund_3, test = "Chisq") 
drop1(tri_abund_4, test = "Chisq") 

# Pairwise habitat comparisons, back on the count scale, Holm-adjusted
tri_abund_2_emmeans <- emmeans(tri_abund_2, pairwise ~ habitat_type, type = "response", adjust = "holm")  # holm adjusts for 6 pairwise tests being done at once, if I took out the adjust command I would get Tukey - that is the emmeans default
tri_abund_2_emmeans

tri_abund_4_emmeans <- emmeans(tri_abund_4, pairwise ~ habitat_type, type = "response", adjust = "holm")  # holm adjusts for 6 pairwise tests being done at once, if I took out the adjust command I would get Tukey - that is the emmeans default
tri_abund_4_emmeans


# test whether these differences are statistically meaningful
pairs(tri_abund_2_emmeans, type = "response") # adjust = "none")  # remove the adjust part if I want the Tukey method

# test whether these differences are statistically meaningful
pairs(tri_abund_4_emmeans, type = "response") # adjust = "none")  # remove the adjust part if I want the Tukey method



