#### Light Trap Lepidoptera Analysis ####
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
focal_taxon <- "lepidoptera"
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
top_n_lep <- 5   # how many taxa to show per habitat

top_by_habitat_lep <- light_matrix %>%
  pivot_longer(-c(farm, habitat_type), names_to = "taxon", values_to = "abundance") %>%
  mutate(habitat_type = factor(habitat_type, levels = habitat_levels)) %>%
  group_by(habitat_type, taxon) %>%
  summarise(total     = sum(abundance),
            n_present = sum(abundance > 0),       # samples it was caught in
            n_samples = n(),
            .groups = "drop_last") %>%
  mutate(pct = round(100 * total / sum(total), 1)) %>%   # % of that habitat's catch
  slice_max(total, n = top_n_lep, with_ties = FALSE) %>%
  mutate(rank = row_number(),
         present = paste0(n_present, "/", n_samples)) %>%
  ungroup()

top_by_habitat_lep %>% select(habitat_type, rank, taxon, total, pct, present) %>% print(n = Inf)

# adding in hedgerow specific average variables to use in place of the interaction term
light_summary <- light_summary %>%
  group_by(habitat_type) %>%
  mutate(height_c = mean_height - mean(mean_height)) %>%
  ungroup() %>%
  mutate(
    height_native    = ifelse(habitat_type == "Native",    height_c, 0),
    height_nonnative = ifelse(habitat_type == "NonNative", height_c, 0)
  )

light_summary <- light_summary %>%
  group_by(habitat_type) %>%
  mutate(layers_c = mean_canopy_layers - mean(mean_canopy_layers)) %>%
  ungroup() %>%
  mutate(
    layers_native    = ifelse(habitat_type == "Native",    layers_c, 0),
    layers_nonnative = ifelse(habitat_type == "NonNative", layers_c, 0)
  )

#glmms
lep_abund_1 <- glmmTMB(
  abundance ~ habitat_type + (1 | farm),
  data = light_summary,
  family = nbinom1())

summary(lep_abund_1) # AIC: 181

# Residual checks - look for: no pattern in plots, non-significant dispersion/outlier tests
res_abund <- simulateResiduals(lep_abund_1)
plot(res_abund)
testDispersion(res_abund) # looks good

# with interaction with btw habitat type and height
lep_abund_2 <- glmmTMB(
  abundance ~ habitat_type + height_native + height_nonnative + (1 | farm),
  data = light_summary,
  family = nbinom1())

summary(lep_abund_2) # AIC: 172

# without interaction
lep_abund_3 <- glmmTMB(
  abundance ~ habitat_type + height_c + (1 | farm),
  data = light_summary,
  family = nbinom1()
)

summary(lep_abund_3) # AIC: 175

# with interaction with btw habitat type and height
lep_abund_4 <- glmmTMB(
  abundance ~ habitat_type + layers_native + layers_nonnative + (1 | farm),
  data = light_summary,
  family = nbinom1())

summary(lep_abund_4) # AIC: 167

# with interaction with btw habitat type and height
lep_abund_5 <- glmmTMB(
  abundance ~ habitat_type + layers_c + (1 | farm),
  data = light_summary,
  family = nbinom1())

summary(lep_abund_5) # AIC: 181


lep_abund_null <- glmmTMB(
  abundance ~ 1 + (1 | farm),
  data = light_summary,
  family = nbinom1())

summary(lep_abund_null) # AIC: 176

# Overall habitat effect (likelihood ratio test: model with vs without habitat)

drop1(lep_abund_2, test = "Chisq") 
drop1(lep_abund_4, test = "Chisq") 

# Pairwise habitat comparisons, back on the count scale, Holm-adjusted
lep_abund_2_emmeans <- emmeans(lep_abund_2, pairwise ~ habitat_type, type = "response") #adjust = "holm")  # holm adjusts for 6 pairwise tests being done at once, if I took out the adjust command I would get Tukey - that is the emmeans default
lep_abund_2_emmeans

lep_abund_4_emmeans <- emmeans(lep_abund_4, pairwise ~ habitat_type, type = "response")# adjust = "holm")  # holm adjusts for 6 pairwise tests being done at once, if I took out the adjust command I would get Tukey - that is the emmeans default
lep_abund_4_emmeans


#### RICHNESS ####
# Do some habitats have more kinds of invertebrates
# Uses richness from the sample-level rule (sample summary).
# Start with Poisson. Richness is often UNDERdispersed; if testDispersion says so,
# switch family to genpois (generalised Poisson) and re-check.

# no hedgerow metrics
lep_richness_1 <- glmmTMB(
  richness ~ habitat_type + (1 | farm),
  data = light_summary,
  family = poisson())                  # to fix underdispersion

summary(lep_richness_1) # AIC: 126

res_rich <- simulateResiduals(lep_richness_1)
plot(res_rich)
testDispersion(res_rich)

# with interaction with btw habitat type and height
lep_richness_2 <- glmmTMB(
  richness ~ habitat_type * mean_height + (1 | farm),
  data = light_summary,
  family = poisson())

summary(lep_richness_2) # 115

# with interaction with btw habitat type and height
lep_richness_2a <- glmmTMB(
  richness ~ habitat_type + height_native + height_nonnative + (1 | farm),
  data = light_summary,
  family = poisson())

summary(lep_richness_2a) # 115

# without interaction with btw habitat type and height
lep_richness_3 <- glmmTMB(
  richness ~ habitat_type + mean_height + (1 | farm),
  data = light_summary,
  family = poisson())

summary(lep_richness_3) # 121

# without interaction with btw habitat type and height
lep_richness_3a <- glmmTMB(
  richness ~ habitat_type + height_c + (1 | farm),
  data = light_summary,
  family = poisson())

summary(lep_richness_3a) # 121

# with interaction with btw habitat type and canopy
lep_richness_4 <- glmmTMB(
  richness ~ habitat_type * mean_canopy_layers + (1 | farm),
  data = light_summary,
  family = poisson())

summary(lep_richness_4) # 111

lep_richness_4a <- glmmTMB(
  richness ~ habitat_type + layers_native + layers_nonnative + (1 | farm),
  data = light_summary,
  family = poisson())

summary(lep_richness_4a) # 111

# without interaction with btw habitat type and canopy
lep_richness_5 <- glmmTMB(
  richness ~ habitat_type + mean_canopy_layers + (1 | farm),
  data = light_summary,
  family = poisson())

summary(lep_richness_5) # 127

# without interaction with btw habitat type and canopy
lep_richness_5a <- glmmTMB(
  richness ~ habitat_type + layers_c + (1 | farm),
  data = light_summary,
  family = poisson())

summary(lep_richness_5a) # 127


lep_rich_null <- glmmTMB(
  richness ~ 1 + (1|farm),
  data = light_summary,
  family = poisson()
)

summary(lep_rich_null) #121

drop1(lep_richness_2a, test = "Chisq")

drop1(lep_richness_4a, test = "Chisq")

light_rich_emmeans2 <- emmeans(lep_richness_2a, pairwise ~ habitat_type, type = "response", adjust = "holm") 
light_rich_emmeans2


light_rich_emmeans4 <- emmeans(lep_richness_4a, pairwise ~ habitat_type, type = "response", adjust = "holm") 
light_rich_emmeans4


# test: richness rises with the number of individuals caught. To check whether habitat - do i need this?
# differences in richness are just differences in catch size, add log(abundance) as a covariate:
# "do habitats differ in the number of taxa, even when they've caught the same number of individuals?"
lep_rich_ab <- glmmTMB(richness ~ habitat_type + log(abundance) + (1 | farm),
                              family = poisson(), 
                              data = filter(light_summary, abundance > 0))

summary(lep_rich_ab) # answer: yes, Fence and Field have fewer taxa than hedgerows at the same catch size, while Native and NonNative are about the same

## Plot abundance and richness ##
light_summary %>%
  pivot_longer(c(abundance, richness), names_to = "response", values_to = "value") %>%
  ggplot(aes(habitat_type, value, colour = habitat_type)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.15, size = 2) +
  facet_wrap(~ response, scales = "free_y") +
  scale_colour_manual(values = habitat_cols, guide = "none") +
  labs(x = "Habitat", y = NULL) +
  theme_bw()


#### COMMUNITY COMPOSITION ####
# Do habitats have different mixtures of taxa regardless of totals

### Prepare matrix for vegan ###
set.seed(42)

# Bray-Curtis = sum of differences / sum of totals. For two empty samples that's 0/0,
# which is undefined, so samples with no catch can't be included.
# Remove only samples with zero beetles (Bray-Curtis is undefined for empty samples)
light_matrix <- light_matrix[rowSums(light_matrix[, taxa_cols]) > 0, ]

light_comm <- light_matrix %>% select(all_of(taxa_cols)) %>% as.data.frame()
rownames(light_comm) <- paste(light_matrix$farm, light_matrix$habitat_type, sep = "_")

light_meta <- light_matrix %>%
  select(farm, habitat_type) %>%
  mutate(farm = factor(farm),
         habitat_type = factor(habitat_type, levels = habitat_levels))

light_t    <- sqrt(light_comm)
light_bray <- vegdist(light_t, method = "bray")
perm_ctrl    <- how(nperm = 999, blocks = light_meta$farm)

stopifnot(attr(light_bray, "Size") == nrow(light_meta))
# set minimum sample size #
#min_n <- 5
#keep  <- rowSums(pitfall_comm) >= min_n
#table(pitfall_meta$habitat_type, keep)   # what you'd lose, by habitat
#pitfall_comm <- pitfall_comm[keep, ]
#pitfall_meta <- droplevels(pitfall_meta[keep, ])


### Transform and dissimilarity ###
light_t    <- sqrt(light_comm)
light_bray <- vegdist(light_t, method = "bray")

#### NMDS ###
# stress levels were far too low, going to set a minimum sample size for composition analysis
# "Composition can't be meaningfully estimated for fewer than 5 individuals"
nmds_light <- metaMDS(light_t, distance = "bray", k = 2, trymax = 100, autotransform = FALSE) # usable
nmds3        <- metaMDS(light_t, distance = "bray", k = 3, trymax = 100, autotransform = FALSE)
nmds_light$stress
nmds3$stress 

# stress levels too low, can't do nmds




#### PERMANOVA ###
# Permutations are restricted within farms, so the farm term's p-value is not a valid test;
# farm is in the model to remove farm-to-farm variation. Report the habitat_type row.
set.seed(42)
light_perm <- adonis2(light_bray ~ farm + habitat_type,
                        data = light_meta, permutations = perm_ctrl, by = "terms")
light_perm

# Pairwise PERMANOVA
bray_mat <- as.matrix(light_bray)
pairs    <- combn(levels(light_meta$habitat_type), 2, simplify = FALSE)

set.seed(42)
pw <- lapply(pairs, function(p) {
  keep <- light_meta$habitat_type %in% p
  m <- droplevels(light_meta[keep, ])
  d <- as.dist(bray_mat[keep, keep])
  a <- adonis2(d ~ farm + habitat_type, data = m,
               permutations = how(nperm = 999, blocks = m$farm), by = "terms")
  data.frame(comparison = paste(p, collapse = " vs "),
             F  = a["habitat_type", "F"],
             R2 = a["habitat_type", "R2"],
             p  = a["habitat_type", "Pr(>F)"])
}) %>% bind_rows()
pw$p_holm <- p.adjust(pw$p, method = "holm")
pw

####  MODEL-BASED COMPOSITION  MVABUND ####
# trying in place of permanova to try and deal with the permadisp problem (can't tell if difference is from spread or composition)
# instead fits a negative binomial model to each taxon - handles abundant taxa vary more (Wharton et al. 2012)
# also tells you which taxa drive the habitat differences, which PERMANOVA can't
# Uses pitfall_comm and pitfall_meta from the composition section.

library(mvabund)
library(permute)

comm_mv <- mvabund(light_comm)

## 1. Optional: look at the mean-variance relationship (why negative binomial is needed) ##
meanvar.plot(comm_mv)   # points rising steeply = variance grows faster than the mean

## 2. Fit the model ##
m_mv <- manyglm(comm_mv ~ farm + habitat_type, data = light_meta, family = "negative.binomial")

## 3. Residual check ##
# Dunn-Smyth residuals vs fitted: want a shapeless cloud, no fan or U shape
plot(m_mv)

## 4. Resampling restricted within farms ##
# Each row of perm_id is one shuffle of the sample order, only within farms.
set.seed(42)
perm_id <- shuffleSet(n = nrow(light_meta), nset = 999,
                      control = how(blocks = light_meta$farm))

## 5. Overall test (multivariate) ##
# Tip: first run with nset = 99 above to check it works, then rerun with 999 (can take a while).
# Farm's row is not a valid test (resampling is within farms); report the habitat_type row.
mv_anova <- anova(m_mv, bootID = perm_id, resamp = "pit.trap", test = "LR")
mv_anova

## 6. Pairwise habitat comparisons ##
# Adjusted for multiple testing within the function (free step-down method)
mv_pairwise <- anova(m_mv, bootID = perm_id, resamp = "pit.trap", test = "LR",
                     pairwise.comp = light_meta$habitat_type)
mv_pairwise$pairwise.comp.table   # problem: this is giving all the same p-value which seems like a red flag


## 7. Which taxa drive the habitat effect? ##
# p.uni = "adjusted" adds a test for every LTU, adjusted for multiple testing (slow)
mv_uni <- anova(m_mv, bootID = perm_id, resamp = "pit.trap", test = "LR", p.uni = "adjusted")

stopifnot(identical(make.names(colnames(light_comm)), colnames(mv_uni$uni.test)))

taxa_contrib <- tibble(
  LTU      = colnames(light_comm),
  deviance = mv_uni$uni.test["habitat_type", ],
  p_adj    = mv_uni$uni.p["habitat_type", ]
) %>%
  mutate(pct_of_total = 100 * deviance / sum(deviance)) %>%
  arrange(desc(deviance)) %>%
  mutate(cum_pct = cumsum(pct_of_total))  # top contributors; often a handful explain most of the effect

taxa_contrib  # top contributors; often a handful explain most of the effect

## 8. Direction: which habitat has more of each top taxon? ##
top_taxa <- taxa_contrib$LTU[1:10]

light_comm %>%
  mutate(habitat_type = light_meta$habitat_type) %>%
  select(habitat_type, all_of(top_taxa)) %>%
  pivot_longer(-habitat_type, names_to = "LTU", values_to = "abundance") %>%
  group_by(LTU, habitat_type) %>%
  summarise(n_present = sum(abundance > 0),   # samples it was caught in
            n_samples = n(),                  # samples in that habitat
            max       = max(abundance),       # biggest single catch
            .groups = "drop") %>%
  mutate(present = paste0(n_present, "/", n_samples)) %>%
  select(LTU, habitat_type, present, max) %>%
  pivot_wider(names_from = habitat_type, values_from = c(present, max)) %>%
  arrange(match(LTU, top_taxa))

## 9. Save ##
write.csv(taxa_contrib, file.path(code_dir, "pitfall_mvabund_coleoptera_contributions.csv"), row.names = FALSE)


#### DIVERSITY (Shannon and Simpson) ####
# Uses pitfall_comm (main no-coarse matrix, raw counts - NOT square-root transformed;
# diversity indices need the real proportions) and pitfall_meta from the composition section.


## 1. Calculate the indices for each sample ##
# shannon_H     = Shannon index H
# gini_simpson  = 1 - Simpson's D: probability two random individuals are DIFFERENT taxa (0-1)
# hill1         = exp(H)             -> "effective number of taxa", Shannon version
# hill2         = 1 / Simpson's D    -> "effective number of taxa", Simpson version (inverse Simpson)
# Hill numbers are in units of taxa, so they sit on the same scale as richness:
#   richness (q = 0) >= hill1 (q = 1) >= hill2 (q = 2). The gap shows how uneven the sample is.

diversity_tbl <- light_meta %>%
  mutate(sample       = rownames(light_comm),
         shannon_H    = diversity(light_comm, index = "shannon"),
         gini_simpson = diversity(light_comm, index = "simpson"),
         hill2        = diversity(light_comm, index = "invsimpson"),
         hill1        = exp(shannon_H)) %>%
  left_join(light_summary %>%
              select(farm, habitat_type, richness, abundance, height_c, height_native, height_nonnative, layers_native, layers_nonnative, layers_c),
            by = c("farm", "habitat_type"))

# Sanity checks
stopifnot(all(diversity_tbl$hill2 <= diversity_tbl$hill1 + 1e-9),
          all(diversity_tbl$hill1 <= diversity_tbl$richness + 1e-9))
summary(diversity_tbl[, c("richness", "hill1", "hill2", "shannon_H", "gini_simpson")])

## 2. Models ##
# Hill numbers are positive and right-skewed, so they are modelled on the log scale
# (Gaussian mixed model of log(hill)). Farm as a random effect, as before.
# emmeans back-transforms automatically, so results come out as ratios between habitats.

# Shannon (Hill 1)
shannon1 <- glmmTMB(
  log(hill1) ~ habitat_type + (1 | farm),   # family defaults to gaussian
  data = diversity_tbl)

summary(shannon1) # AIC: 52

shannon2 <- glmmTMB(
  log(hill1) ~ habitat_type + height_native + height_nonnative + (1 | farm),
  data = diversity_tbl)

summary(shannon2) # 47

shannon3 <- glmmTMB(
  log(hill1) ~ habitat_type + height_c + (1 | farm),
  data = diversity_tbl)

summary(shannon3) # 51

shannon4 <- glmmTMB(
  log(hill1) ~ habitat_type + layers_native + layers_nonnative + (1 | farm),
  data = diversity_tbl)

summary(shannon4) # 54

shannon5 <- glmmTMB(
  log(hill1) ~ habitat_type + layers_c + (1 | farm),
  data = diversity_tbl)

summary(shannon5) # 52

shannon_null <- glmmTMB(
  log(hill1) ~ 1 + (1 | farm),
  data = diversity_tbl)

summary(shannon_null) # 48



# Simpson (Hill 2)
simpson1 <- glmmTMB(
  log(hill2) ~ habitat_type + (1 | farm),
  data = diversity_tbl)

summary(simpson1) # AIC: 48

simpson2 <- glmmTMB(
  log(hill2) ~ habitat_type + height_nonnative + height_native + (1 | farm),
  data = diversity_tbl)

summary(simpson2) # AIC: 43

simpson3 <- glmmTMB(
  log(hill2) ~ habitat_type + height_c + (1 | farm),
  data = diversity_tbl)

summary(simpson3) # AIC: 47

simpson4 <- glmmTMB(
  log(hill2) ~ habitat_type + layers_nonnative + layers_native + (1 | farm),
  data = diversity_tbl)

summary(simpson4) # AIC: 50

simpson5 <- glmmTMB(
  log(hill2) ~ habitat_type + layers_c + (1 | farm),
  data = diversity_tbl)

summary(simpson5) # AIC: 48

simpson_null <- glmmTMB(
  log(hill2) ~ 1 + (1 | farm),
  data = diversity_tbl)

summary(simpson_null) # AIC: 44




