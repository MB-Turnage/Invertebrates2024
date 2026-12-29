#### Pitfall Trap Analysis ####
# Project: Invertebrate Biodiversity in Farmland Hedgerow Study
# Script Purpose: Pitfall abundance, richness and community composition analyses
# Inputs (from 02_Resolve_LTUs_Pitfalls.R):
#   pitfall_sample_summary.csv              - abundance + richness per sample (all individuals)
#   pitfall_composition_matrix_nocoarse.csv - APTC-S, order-level parents excluded (MAIN)
#   pitfall_composition_matrix.csv          - full APTC-S (SENSITIVITY)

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

# total abundance
sum(pitfall_summary$abundance)

# top abundance per habitat type #
top_n <- 5   # how many taxa to show per habitat

top_by_habitat <- pitfall_matrix %>%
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


# total abundance
sum(pitfall_summary$abundance)



# without hedgerow metrics
abund_1 <- glmmTMB(
  abundance ~ habitat_type + (1 | farm),
  data = pitfall_summary,
  family = nbinom1())

summary(abund_1) # AIC: 405

# with interaction with btw habitat type and height
abund_2 <- glmmTMB(
  abundance ~ habitat_type * mean_height + (1 | farm),
  data = pitfall_summary,
  family = nbinom1())

summary(abund_2) # AIC: 401

#alt interaction model
abund_2a <- glmmTMB(
  abundance ~ habitat_type + height_native + height_nonnative + (1 | farm),
  data = pitfall_summary,
  family = nbinom1())

summary(abund_2a) # AIC: 401

# without interaction
abund_3 <- glmmTMB(
  abundance ~ habitat_type + mean_height + (1 | farm),
  data = pitfall_summary,
  family = nbinom1()
)

summary(abund_3) # AIC: 400 - best fit - different results than 3a - ask Sara

# without interaction
abund_3a <- glmmTMB(
  abundance ~ habitat_type + height_c + (1 | farm),
  data = pitfall_summary,
  family = nbinom1()
)

summary(abund_3a) # AIC: 400 

# with interaction with btw habitat type and canopy layers
abund_4 <- glmmTMB(
  abundance ~ habitat_type * mean_canopy_layers + (1 | farm),
  data = pitfall_summary,
  family = nbinom1())

summary(abund_4) # AIC: 406

# with interaction with btw habitat type and canopy layers
abund_4a <- glmmTMB(
  abundance ~ habitat_type + layers_native + layers_nonnative + (1 | farm),
  data = pitfall_summary,
  family = nbinom1())

summary(abund_4a) # AIC: 406

abund_5 <- glmmTMB(
  abundance ~ habitat_type + layers_c + (1 | farm),
  data = pitfall_summary,
  family = nbinom1())

summary(abund_5) # AIC: 405

abund_null <- glmmTMB(
  abundance ~ 1 + (1 | farm),
  data = pitfall_summary,
  family = nbinom1())

summary(abund_null) # AIC: 411

# Residual checks - look for: no pattern in plots, non-significant dispersion/outlier tests
res_abund <- simulateResiduals(abund_2a)
plot(res_abund)
testDispersion(res_abund) # looks good

# Overall habitat effect (likelihood ratio test: model with vs without habitat)

drop1(abund_3, test = "Chisq")                   # refits model using abundance ~ 1 + (1 | farm), compares how well the two models fit

# Pairwise habitat comparisons, back on the count scale, Holm-adjusted
abund_3_emmeans <- emmeans(abund_3, pairwise ~ habitat_type, type = "response", adjust = "holm")  # holm adjusts for 6 pairwise tests being done at once, if I took out the adjust command I would get Tukey - that is the emmeans default

abund_3_emmeans

# test whether these differences are statistically meaningful
pairs(abund_3_emmeans, type = "response") # adjust = "none")  # remove the adjust part if I want the Tukey method

#### RICHNESS ####
# Do some habitats have more kinds of invertebrates
# Uses richness from the sample-level rule (sample summary).
# Start with Poisson. Richness is often UNDERdispersed; if testDispersion says so,
# switch family to genpois (generalised Poisson) and re-check.

# no hedgerow metrics
richness_1 <- glmmTMB(
  richness ~ habitat_type + (1 | farm),
  data = pitfall_summary,
  family = genpois())                  # to fix underdispersion

summary(richness_1) # AIC: 174

# with interaction with btw habitat type and height
richness_2 <- glmmTMB(
  richness ~ habitat_type * mean_height + (1 | farm),
  data = pitfall_summary,
  family = genpois())

summary(richness_2) # 173

richness_2a <- glmmTMB(
  richness ~ habitat_type + height_native + height_nonnative + (1 | farm),
  data = pitfall_summary,
  family = genpois())

summary(richness_2a) # 173

# without interaction with btw habitat type and height
richness_3 <- glmmTMB(
  richness ~ habitat_type + mean_height + (1 | farm),
  data = pitfall_summary,
  family = genpois())

summary(richness_3) # 174

richness_3a <- glmmTMB(
  richness ~ habitat_type + height_c + (1 | farm),
  data = pitfall_summary,
  family = genpois())

summary(richness_3a) # 174

# with interaction with btw habitat type and canopy
richness_4 <- glmmTMB(
  richness ~ habitat_type * mean_canopy_layers + (1 | farm),
  data = pitfall_summary,
  family = genpois())

summary(richness_4) # 178

richness_4a <- glmmTMB(
  richness ~ habitat_type + layers_native + layers_nonnative + (1 | farm),
  data = pitfall_summary,
  family = genpois())

summary(richness_4a) # 178

# without interaction with btw habitat type and canopy
richness_5 <- glmmTMB(
  richness ~ habitat_type + mean_canopy_layers + (1 | farm),
  data = pitfall_summary,
  family = genpois())

summary(richness_5) # 176

richness_5a <- glmmTMB(
  richness ~ habitat_type + layers_c + (1 | farm),
  data = pitfall_summary,
  family = genpois())

summary(richness_5a) # 176

richness_null <- glmmTMB(
  richness ~ 1 + (1 | farm),
  data = pitfall_summary,
  family = genpois())

summary(richness_null) # 181


res_rich <- simulateResiduals(richness_1)
plot(res_rich)
testDispersion(res_rich)

drop1(richness_1, test = "Chisq")
emmeans(richness_1, pairwise ~ habitat_type, type = "response", adjust = "holm") 

drop1(richness_2, test = "Chisq")
emmeans(richness_2, pairwise ~ habitat_type, type = "response", adjust = "holm") # doesn't work because of the fence/field single values

drop1(richness_3, test = "Chisq")
emmeans(richness_3, pairwise ~ habitat_type, type = "response", adjust = "holm") # in this one, Native/Field is the only significant comparison
# moving forward with richness_3 for that reason

# test: richness rises with the number of individuals caught. To check whether habitat
# differences in richness are just differences in catch size, add log(abundance) as a covariate:
# "do habitats differ in the number of taxa, even when they've caught the same number of individuals?"
m_rich_ab <- glmmTMB(richness ~ habitat_type + log(abundance) + (1 | farm),
                      family = genpois(), 
                      data = filter(pitfall_summary, abundance > 0))

summary(m_rich_ab) # answer: yes, Fence and Field have fewer taxa than hedgerows at the same catch size, while Native and NonNative are about the same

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


#### COMMUNITY COMPOSITION ####
# Do habitats have different mixtures of taxa regardless of totals

### Prepare matrix for vegan ###
set.seed(42)

# Bray-Curtis = sum of differences / sum of totals. For two empty samples that's 0/0,
# which is undefined, so samples with no catch can't be included.
pitfall_matrix <- pitfall_matrix[rowSums(pitfall_matrix[, taxa_cols]) > 0, ]

pitfall_comm <- pitfall_matrix %>%
  select(all_of(taxa_cols)) %>%
  as.data.frame()

rownames(pitfall_comm) <- paste(pitfall_matrix$farm, pitfall_matrix$habitat_type, sep = "_")

pitfall_meta <- pitfall_matrix %>%
  select(farm, habitat_type) %>%
  mutate(farm = factor(farm),
         habitat_type = factor(habitat_type, levels = habitat_levels))


### Transform and dissimilarity ###
pitfall_t    <- sqrt(pitfall_comm)
pitfall_bray <- vegdist(pitfall_t, method = "bray")

#### NMDS ###
nmds_pitfall <- metaMDS(pitfall_t, distance = "bray", k = 2, trymax = 100, autotransform = FALSE) # usable
nmds3        <- metaMDS(pitfall_t, distance = "bray", k = 3, trymax = 100, autotransform = FALSE)
nmds_pitfall$stress
nmds3$stress 

# if nmds_pitfall is around 1.5-2 and nmds3 is lower, 3D represents the data better so use that (which is what I will do)

#stressplot(nmds_pitfall) # not needed now
stressplot(nmds3)

scores3 <- as.data.frame(scores(nmds3, display = "sites")) %>%
  bind_cols(pitfall_meta)

scores3_long <- bind_rows(
  scores3 %>% transmute(habitat_type, x = NMDS1, y = NMDS2, panel = "NMDS1 vs NMDS2"),
  scores3 %>% transmute(habitat_type, x = NMDS1, y = NMDS3, panel = "NMDS1 vs NMDS3")
)

cent3_long <- scores3_long %>%
  group_by(panel, habitat_type) %>%
  summarise(cx = mean(x), cy = mean(y), .groups = "drop")

ggplot(scores3_long, aes(x, y, colour = habitat_type)) +
  stat_ellipse(aes(fill = habitat_type), geom = "polygon", type = "norm",
               level = 0.95, alpha = 0.12, colour = "black", linewidth = 0.4) +
  geom_segment(data = left_join(scores3_long, cent3_long, by = c("panel", "habitat_type")),
               aes(x = cx, y = cy, xend = x, yend = y), linewidth = 0.3, alpha = 0.7) +
  geom_point(size = 3) +
  geom_point(data = cent3_long, aes(cx, cy, fill = habitat_type),
             shape = 22, size = 4, colour = "black") +
  facet_wrap(~ panel) +
  scale_colour_manual(values = habitat_cols) +
  scale_fill_manual(values = habitat_cols) +
  coord_equal() +
  labs(x = NULL, y = NULL, colour = "Habitat", fill = "Habitat",
       title = "Pitfall trap community composition",
       subtitle = paste("NMDS (k = 3), Bray-Curtis, stress =", round(nmds3$stress, 3))) +
  theme_bw()


# Re-check the outlier - it may have changed after resolving LTUs
scores3 %>% arrange(NMDS1) %>% head(3)
summary(rowSums(pitfall_comm))
# I think it looks fine but will check later with sensitivity

#### PERMDISP ###
# tests whether habitats differ in how variable their communities are (spread, not about which taxa are present)
perm_ctrl <- how(nperm = 999, blocks = pitfall_meta$farm)

bd_centroid <- betadisper(pitfall_bray, pitfall_meta$habitat_type, type = "centroid")
bd_median   <- betadisper(pitfall_bray, pitfall_meta$habitat_type, type = "median")

set.seed(42)
bd_centroid_test <- permutest(bd_centroid, pairwise = TRUE, permutations = perm_ctrl)
bd_centroid_test
p.adjust(bd_centroid_test$pairwise$permuted, method = "holm")

set.seed(42)
bd_median_test <- permutest(bd_median, pairwise = TRUE, permutations = perm_ctrl)
bd_median_test
p.adjust(bd_median_test$pairwise$permuted, method = "holm")

# Interpretation: Communities in different habitat types are not equally variable, fence samples are more similar to each other than hedgerow samples
# NonNative–Fence difference is the strongest. 
# Native–Fence is significant with centroid and borderline with median, so describe it as somewhat less robust. 
# Field is in between and doesn't differ from any habitat. 

bd_centroid        # "Average distance to centroid" for each habitat, larger values mean more variation
boxplot(bd_centroid, col = habitat_cols[levels(pitfall_meta$habitat_type)])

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
  summarise(mean_abundance = mean(abundance), .groups = "drop") %>%
  pivot_wider(names_from = habitat_type, values_from = mean_abundance) %>%
  arrange(match(LTU, top_taxa))

## 9. Save ##
write.csv(taxa_contrib, file.path(code_dir, "pitfall_mvabund_taxa_contributions.csv"), row.names = FALSE)

#### Table to present composition results ####
# Put "A vs B" and "A-B" labels into one consistent, alphabetical form
std_pair <- function(x) sapply(strsplit(x, " vs |-"),
                               function(s) paste(sort(trimws(s)), collapse = " vs "))

permdisp_holm <- p.adjust(bd_centroid_test$pairwise$permuted, method = "holm")

pairwise_table <- pw %>%
  mutate(pair = std_pair(comparison)) %>%
  select(pair, comparison, F, R2, p_permanova = p, p_permanova_holm = p_holm) %>%
  left_join(tibble(pair = std_pair(rownames(mv_pairwise$pairwise.comp.table)),
                   LR_mvabund = mv_pairwise$pairwise.comp.table[, "Observed statistic"],
                   p_mvabund_adj = mv_pairwise$pairwise.comp.table[, "Free Stepdown Adjusted P-Value"]),
            by = "pair") %>%
  left_join(tibble(pair = std_pair(names(permdisp_holm)),
                   p_permdisp_holm = permdisp_holm),
            by = "pair") %>%
  select(-pair) %>%
  mutate(across(c(F, R2, LR_mvabund), ~ round(.x, 2)),
         across(starts_with("p_"), ~ round(.x, 3)))

pairwise_table
write.csv(pairwise_table, file.path(code_dir, "pitfall_pairwise_results2.csv"), row.names = FALSE)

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

diversity_tbl <- pitfall_meta %>%
  mutate(sample       = rownames(pitfall_comm),
         shannon_H    = diversity(pitfall_comm, index = "shannon"),
         gini_simpson = diversity(pitfall_comm, index = "simpson"),
         hill2        = diversity(pitfall_comm, index = "invsimpson"),
         hill1        = exp(shannon_H)) %>%
  left_join(pitfall_summary %>%
              select(farm, habitat_type, richness, abundance, mean_height, mean_canopy_layers),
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
  log(hill1) ~ habitat_type + (1 | farm),
  data = diversity_tbl)

summary(shannon1) # AIC: 23

shannon2 <- glmmTMB(
  log(hill1) ~ habitat_type * mean_height + (1 | farm),
  data = diversity_tbl)

summary(shannon2) # 22

shannon2a <- glmmTMB(
  log(hill1) ~ habitat_type + height_native + height_nonnative + (1 | farm),
  data = diversity_tbl)

summary(shannon2a) # 22

shannon3 <- glmmTMB(
  log(hill1) ~ habitat_type + mean_height + (1 | farm),
  data = diversity_tbl)

summary(shannon3) # 24

shannon_null <- glmmTMB(
  log(hill1) ~ 1 + (1 | farm),
  data = diversity_tbl)

summary(shannon_null) # 28

res_hill1 <- simulateResiduals(shannon1)
plot(res_hill1)

drop1(shannon1, test = "Chisq")
shannon1_emmeans <- emmeans(shannon1, pairwise ~ habitat_type, type = "response", adjust = "holm")
shannon1_emmeans

pairs(shannon1_emmeans, type = "response") # adjust = "none")  # remove the adjust part if I want the Tukey method

# Simpson (Hill 2)
simpson1 <- glmmTMB(
  log(hill2) ~ habitat_type + (1 | farm),
  data = diversity_tbl)

summary(simpson1) # AIC: 34

simpson2 <- glmmTMB(
  log(hill2) ~ habitat_type * mean_height + (1 | farm),
  data = diversity_tbl)

summary(simpson2) # AIC: 34

simpson3 <- glmmTMB(
  log(hill2) ~ habitat_type + mean_height + (1 | farm),
  data = diversity_tbl)

summary(simpson3) # AIC: 36

res_hill2 <- simulateResiduals(simpson1)
plot(res_hill2)

drop1(simpson1, test = "Chisq")
simpson1_emmeans <- emmeans(simpson1, pairwise ~ habitat_type, type = "response", adjust = "holm")
simpson1_emmeans
pairs(simpson1_emmeans, type = "response") # adjust = "none")  # remove the adjust part if I want the Tukey method


## 3. Optional: allow for catch size ##
# Shannon is somewhat sensitive to how many individuals were caught; Simpson much less so.
# As with richness, adding log(abundance) asks: do habitats differ at the same catch size?
shannon_ab <- glmmTMB(log(hill1) ~ habitat_type + log(abundance) + (1 | farm), data = diversity_tbl)
summary(shannon_ab)
drop1(shannon_ab, test = "Chisq")

simpson_ab <- glmmTMB(log(hill2) ~ habitat_type + log(abundance) + (1 | farm), data = diversity_tbl)
summary(simpson_ab)
drop1(simpson_ab, test = "Chisq")

## 4. Optional: if you prefer to report the raw Shannon index H instead of Hill 1 ##
# H is roughly symmetric, so it can be modelled directly
# m_H <- glmmTMB(shannon_H ~ habitat_type + (1 | farm), data = diversity_tbl)
# plot(simulateResiduals(m_H)); drop1(m_H, test = "Chisq")
# emmeans(m_H, pairwise ~ habitat_type, adjust = "holm")   # differences in H, not ratios

## 5. Sensitivity: without the 5-individual sample ##
# Diversity from a very small catch is mostly chance
small_sample <- diversity_tbl$sample[which.min(diversity_tbl$abundance)]
small_sample
m_hill1_noout <- update(shannon1, data = filter(diversity_tbl, sample != small_sample))
m_hill2_noout <- update(simpson1, data = filter(diversity_tbl, sample != small_sample))
drop1(m_hill1_noout, test = "Chisq")
drop1(m_hill2_noout, test = "Chisq")

## 6. Plot: richness, Shannon and Simpson side by side (all in units of taxa) ##
diversity_tbl %>%
  select(habitat_type, richness, hill1, hill2) %>%
  pivot_longer(-habitat_type, names_to = "index", values_to = "value") %>%
  mutate(index = factor(index, levels = c("richness", "hill1", "hill2"),
                        labels = c("Richness (q = 0)", "Shannon diversity (q = 1)",
                                   "Simpson diversity (q = 2)"))) %>%
  ggplot(aes(habitat_type, value, colour = habitat_type)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.15, size = 2) +
  facet_wrap(~ index, scales = "free_y") +
  scale_colour_manual(values = habitat_cols, guide = "none") +
  labs(x = "Habitat", y = "Effective number of taxa") +
  theme_bw()

## 7. Save ##
write.csv(diversity_tbl, file.path(code_dir, "pitfall_diversity2.csv"), row.names = FALSE)







# next: 

# consider individual group models (coleoptera, etc)
# write up casually the results and what they mean
# and/or run pan and light traps

