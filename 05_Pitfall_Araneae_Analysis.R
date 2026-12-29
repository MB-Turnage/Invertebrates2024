#### Pitfall Trap Araneae Analysis ####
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
focal_taxon <- "araneae"
out_suffix  <- paste0("_", focal_taxon)   # added to saved file names so nothing is overwritten

data_dir <- "/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets"

long_pitfall <- read_excel(file.path(data_dir, "Inverts_Data_R_Version.xlsx"), sheet = "long_pitfall") %>%
  filter(!is.na(LTU), !is.na(farm), habitat_type %in% habitat_levels)

## 1. Which LTUs belong to the focal group ##
# Includes the coarse "araneae" LTU itself; it only remains in samples with no finer spider ID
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

#### ABUNDANCE ####
# Do some habitats catch more invertebrates than others?
# Uses ALL individuals (from the sample summary), not the composition matrix.
# Negative binomial because insect counts are usually overdispersed. - checked and it was
# Farm as a random effect: samples on the same farm are not independent.

# without hedgerow metrics
araneae_abun_1 <- glmmTMB(
  abundance ~ habitat_type + (1 | farm),
  data = pitfall_summary,
  family = nbinom1())

summary(araneae_abun_1) # AIC: 280 - used in postoc tests 

# with interaction with btw habitat type and height
araneae_abun_2 <- glmmTMB(
  abundance ~ habitat_type * mean_height + (1 | farm),
  data = pitfall_summary,
  family = nbinom1())

summary(araneae_abun_2) # AIC: 278 - best fit but post hoc tests look weird

# without interaction
araneae_abun_3 <- glmmTMB(
  abundance ~ habitat_type + mean_height + (1 | farm),
  data = pitfall_summary,
  family = nbinom1()
)
summary(araneae_abun_3) # AIC: 282

# with interaction with btw habitat type and canopy layers
araneae_abund_4 <- glmmTMB(
  abundance ~ habitat_type * mean_canopy_layers + (1 | farm),
  data = pitfall_summary,
  family = nbinom1())

summary(araneae_abund_4) # AIC: 284

# without interaction with btw habitat type and canopy layers
araneae_abund_5 <- glmmTMB(
  abundance ~ habitat_type + mean_canopy_layers + (1 | farm),
  data = pitfall_summary,
  family = nbinom1())

summary(araneae_abund_5) # AIC: 282

# Residual checks - look for: no pattern in plots, non-significant dispersion/outlier tests
res_abund <- simulateResiduals(araneae_abun_2)
plot(res_abund)
testDispersion(res_abund) # 

# Overall habitat effect (likelihood ratio test: model with vs without habitat)

drop1(araneae_abun_2, test = "Chisq")                   # refits model using abundance ~ 1 + (1 | farm), compares how well the two models fit

# Pairwise habitat comparisons, back on the count scale, Holm-adjusted
aranea_emmeans <- emmeans(araneae_abun_2, pairwise ~ habitat_type, type = "response", adjust = "holm")  # holm adjusts for 6 pairwise tests being done at once, if I took out the adjust command I would get Tukey - that is the emmeans default

aranea_emmeans

# test whether these differences are statistically meaningful
pairs(aranea_emmeans, type = "response") # adjust = "none")  # remove the adjust part if I want the Tukey method

#### ABUNDANCE with centered heights and canopy layers ####

# centers height around the average of each hedgerow type, so 0 for native means the average height of native, etc.
# fences and fields get 0 because they only have one height each
pitfall_summary <- pitfall_summary %>%
  group_by(habitat_type) %>%
  mutate(height_c = mean_height - mean(mean_height)) %>%
  ungroup() %>%
  mutate(
    height_native    = ifelse(habitat_type == "Native",    height_c, 0),
    height_nonnative = ifelse(habitat_type == "NonNative", height_c, 0)
  )

pitfall_summary <- pitfall_summary %>%
  group_by(habitat_type) %>%
  mutate(layers_c = mean_canopy_layers - mean(mean_canopy_layers)) %>%
  ungroup() %>%
  mutate(
    layers_native    = ifelse(habitat_type == "Native",    layers_c, 0),
    layers_nonnative = ifelse(habitat_type == "NonNative", layers_c, 0)
  )

araneae_abund_6 <- glmmTMB(
  abundance ~ habitat_type + height_native + height_nonnative + (1 | farm),
  data = pitfall_summary, 
  family = nbinom1()
)
summary(araneae_abund_6) # 278 - same as with the interaction

res_abund <- simulateResiduals(araneae_abund_6)
plot(res_abund)
testDispersion(res_abund)

araneae_abund_7 <- glmmTMB(
  abundance ~ habitat_type + height_c + (1 | farm),
  data = pitfall_summary, 
  family = nbinom1()
)

summary(araneae_abund_7) #282

araneae_abund_8 <- glmmTMB(
  abundance ~ habitat_type + layers_native + layers_nonnative + (1 | farm),
  data = pitfall_summary, 
  family = nbinom1()
)
summary(araneae_abund_8) #284

araneae_abund_9 <- glmmTMB(
  abundance ~ habitat_type + layers_c + (1 | farm),
  data = pitfall_summary, 
  family = nbinom1()
)
summary(araneae_abund_9) #284


drop1(araneae_abund_6, test = "Chisq")  

aranea_emmeans_6 <- emmeans(araneae_abund_6, pairwise ~ habitat_type, type = "response") # adjust = "holm")  # holm adjusts for 6 pairwise tests being done at once, if I took out the adjust command I would get Tukey - that is the emmeans default

aranea_emmeans_6

#### RICHNESS ####
# Do some habitats have more kinds of invertebrates
# Uses richness from the sample-level rule (sample summary).
# Start with Poisson. Richness is often UNDERdispersed; if testDispersion says so,
# switch family to genpois (generalised Poisson) and re-check.

# no hedgerow metrics
araneae_richness_1 <- glmmTMB(
  richness ~ habitat_type + (1 | farm),
  data = pitfall_summary,
  family = genpois())                  # to fix underdispersion

summary(araneae_richness_1) # AIC: 91 - best fit

# with interaction with btw habitat type and height
araneae_richness_2 <- glmmTMB(
  richness ~ habitat_type * mean_height + (1 | farm),
  data = pitfall_summary,
  family = genpois())

summary(araneae_richness_2) # 95

# without interaction with btw habitat type and height
araneae_richness_3 <- glmmTMB(
  richness ~ habitat_type + mean_height + (1 | farm),
  data = pitfall_summary,
  family = genpois())

summary(araneae_richness_3) # 93

# with interaction with btw habitat type and canopy
araneae_richness_4 <- glmmTMB(
  richness ~ habitat_type * mean_canopy_layers + (1 | farm),
  data = pitfall_summary,
  family = genpois())

summary(araneae_richness_4) # 92

# without interaction with btw habitat type and canopy
araneae_richness_5 <- glmmTMB(
  richness ~ habitat_type + mean_canopy_layers + (1 | farm),
  data = pitfall_summary,
  family = genpois())

summary(araneae_richness_5) # 91


res_rich <- simulateResiduals(araneae_richness_1)
plot(res_rich)
testDispersion(res_rich)


# test: richness rises with the number of individuals caught. To check whether habitat
# differences in richness are just differences in catch size, add log(abundance) as a covariate:
# "do habitats differ in the number of taxa, even when they've caught the same number of individuals?"
araneae_rich_ab <- glmmTMB(richness ~ habitat_type + log(abundance) + (1 | farm),
                              family = genpois(), 
                              data = filter(pitfall_summary, abundance > 0))

summary(araneae_rich_ab) # answer: yes, Fence and Field have fewer taxa than hedgerows at the same catch size, while Native and NonNative are about the same

## Plot abundance and richness ##
pitfall_summary %>%
  pivot_longer(c(abundance, richness), names_to = "response", values_to = "value") %>%
  ggplot(aes(habitat_type, value, colour = habitat_type)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.15, size = 2) +
  facet_wrap(~ response, scales = "free_y") +
  scale_colour_manual(values = habitat_cols, guide = "none") +
  labs(x = "Habitat", y = NULL) +
  theme_bw()



#### RICHNESS with centered heights and canopy layers ####

## Note: only need to run this part if it wasnt run in abundance above ##
# centers height around the average of each hedgerow type, so 0 for native means the average height of native, etc.
# fences and fields get 0 because they only have one height each
#pitfall_summary <- pitfall_summary %>%
#  group_by(habitat_type) %>%
#  mutate(height_c = mean_height - mean(mean_height)) %>%
#  ungroup() %>%
#  mutate(
#    height_native    = ifelse(habitat_type == "Native",    height_c, 0),
#    height_nonnative = ifelse(habitat_type == "NonNative", height_c, 0)
#  )

#pitfall_summary <- pitfall_summary %>%
#  group_by(habitat_type) %>%
#  mutate(layers_c = mean_canopy_layers - mean(mean_canopy_layers)) %>%
#  ungroup() %>%
#  mutate(
#    layers_native    = ifelse(habitat_type == "Native",    layers_c, 0),
#    layers_nonnative = ifelse(habitat_type == "NonNative", layers_c, 0)
#  )

araneae_rich_6 <- glmmTMB(
  richness ~ habitat_type + height_native + height_nonnative + (1 | farm),
  data = pitfall_summary, 
  family = genpois()
)
summary(araneae_rich_6) # 95- same as with the interaction

res_abund <- simulateResiduals(araneae_rich_6)
plot(res_abund)
testDispersion(res_abund)

araneae_rich_7 <- glmmTMB(
  richness ~ habitat_type + height_c + (1 | farm),
  data = pitfall_summary, 
  family = genpois()
)

summary(araneae_rich_7) # 93

araneae_rich_8 <- glmmTMB(
  richness ~ habitat_type + layers_native + layers_nonnative + (1 | farm),
  data = pitfall_summary, 
  family = genpois()
)
summary(araneae_rich_8) # 92

araneae_rich_9 <- glmmTMB(
  richness ~ habitat_type + layers_c + (1 | farm),
  data = pitfall_summary, 
  family = genpois()
)
summary(araneae_rich_9) # 91

anova(araneae_richness_1, araneae_rich_9)

drop1(araneae_rich_9, test = "Chisq")  

aranea_rich_emmeans_1 <- emmeans(araneae_richness_1, pairwise ~ habitat_type, type = "response") # adjust = "holm")  # holm adjusts for 6 pairwise tests being done at once, if I took out the adjust command I would get Tukey - that is the emmeans default
aranea_rich_emmeans_1

aranea_rich_emmeans_9<- emmeans(araneae_rich_9, pairwise ~ habitat_type, type = "response") # adjust = "holm")  # holm adjusts for 6 pairwise tests being done at once, if I took out the adjust command I would get Tukey - that is the emmeans default
aranea_rich_emmeans_9



#### COMMUNITY COMPOSITION ####
# Do habitats have different mixtures of taxa regardless of totals

### Prepare matrix for vegan ###
set.seed(42)

# Bray-Curtis = sum of differences / sum of totals. For two empty samples that's 0/0,
# which is undefined, so samples with no catch can't be included.
# Remove only samples with zero beetles (Bray-Curtis is undefined for empty samples)
pitfall_matrix <- pitfall_matrix[rowSums(pitfall_matrix[, taxa_cols]) > 0, ]

pitfall_comm <- pitfall_matrix %>% select(all_of(taxa_cols)) %>% as.data.frame()
rownames(pitfall_comm) <- paste(pitfall_matrix$farm, pitfall_matrix$habitat_type, sep = "_")

pitfall_meta <- pitfall_matrix %>%
  select(farm, habitat_type) %>%
  mutate(farm = factor(farm),
         habitat_type = factor(habitat_type, levels = habitat_levels))

pitfall_t    <- sqrt(pitfall_comm)
pitfall_bray <- vegdist(pitfall_t, method = "bray")
perm_ctrl    <- how(nperm = 999, blocks = pitfall_meta$farm)

stopifnot(attr(pitfall_bray, "Size") == nrow(pitfall_meta))
# set minimum sample size #
#min_n <- 5
#keep  <- rowSums(pitfall_comm) >= min_n
#table(pitfall_meta$habitat_type, keep)   # what you'd lose, by habitat
#pitfall_comm <- pitfall_comm[keep, ]
#pitfall_meta <- droplevels(pitfall_meta[keep, ])


### Transform and dissimilarity ###
pitfall_t    <- sqrt(pitfall_comm)
pitfall_bray <- vegdist(pitfall_t, method = "bray")

#### NMDS ###
# stress levels were far too low, going to set a minimum sample size for composition analysis
# "Composition can't be meaningfully estimated for fewer than 5 individuals"
nmds_pitfall <- metaMDS(pitfall_t, distance = "bray", k = 2, trymax = 100, autotransform = FALSE) # usable
nmds3        <- metaMDS(pitfall_t, distance = "bray", k = 3, trymax = 100, autotransform = FALSE)
nmds_pitfall$stress
nmds3$stress 

# stress levels still too low even with minimum set, can't do nmds




#### PERMANOVA ###
# Permutations are restricted within farms, so the farm term's p-value is not a valid test;
# farm is in the model to remove farm-to-farm variation. Report the habitat_type row.
set.seed(42)
pitfall_perm <- adonis2(pitfall_bray ~ farm + habitat_type,
                        data = pitfall_meta, permutations = perm_ctrl, by = "terms")
pitfall_perm

# Pairwise PERMANOVA
bray_mat <- as.matrix(pitfall_bray)
pairs    <- combn(levels(pitfall_meta$habitat_type), 2, simplify = FALSE)

set.seed(42)
pw <- lapply(pairs, function(p) {
  keep <- pitfall_meta$habitat_type %in% p
  m <- droplevels(pitfall_meta[keep, ])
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

comm_mv <- mvabund(pitfall_comm)

## 1. Optional: look at the mean-variance relationship (why negative binomial is needed) ##
meanvar.plot(comm_mv)   # points rising steeply = variance grows faster than the mean

## 2. Fit the model ##
m_mv <- manyglm(comm_mv ~ farm + habitat_type, data = pitfall_meta, family = "negative.binomial")

## 3. Residual check ##
# Dunn-Smyth residuals vs fitted: want a shapeless cloud, no fan or U shape
plot(m_mv)

## 4. Resampling restricted within farms ##
# Each row of perm_id is one shuffle of the sample order, only within farms.
set.seed(42)
perm_id <- shuffleSet(n = nrow(pitfall_meta), nset = 999,
                      control = how(blocks = pitfall_meta$farm))

## 5. Overall test (multivariate) ##
# Tip: first run with nset = 99 above to check it works, then rerun with 999 (can take a while).
# Farm's row is not a valid test (resampling is within farms); report the habitat_type row.
mv_anova <- anova(m_mv, bootID = perm_id, resamp = "pit.trap", test = "LR")
mv_anova

## 6. Pairwise habitat comparisons ##
# Adjusted for multiple testing within the function (free step-down method)
mv_pairwise <- anova(m_mv, bootID = perm_id, resamp = "pit.trap", test = "LR",
                     pairwise.comp = pitfall_meta$habitat_type)
mv_pairwise$pairwise.comp.table

## 7. Which taxa drive the habitat effect? ##
# p.uni = "adjusted" adds a test for every LTU, adjusted for multiple testing (slow)
mv_uni <- anova(m_mv, bootID = perm_id, resamp = "pit.trap", test = "LR", p.uni = "adjusted")

taxa_contrib <- tibble(
  LTU      = colnames(mv_uni$uni.test),
  deviance = mv_uni$uni.test["habitat_type", ],        # each LTU's contribution to the habitat effect
  p_adj    = mv_uni$uni.p["habitat_type", ]
) %>%
  mutate(pct_of_total = 100 * deviance / sum(deviance)) %>%
  arrange(desc(deviance)) %>%
  mutate(cum_pct = cumsum(pct_of_total))

taxa_contrib %>% print(n = 20)   # top contributors; often a handful explain most of the effect

## 8. Direction: which habitat has more of each top taxon? ##
top_taxa <- taxa_contrib$LTU[1:10]

pitfall_comm %>%
  mutate(habitat_type = pitfall_meta$habitat_type) %>%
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
write.csv(taxa_contrib, file.path(code_dir, "pitfall_mvabund_araneae_contributions.csv"), row.names = FALSE)

