###############################################################################################

# Project: Invertebrate Biodiversity in Farmland Hedgerow Study
# Script Purpose: Resolve parent-child LTU conflicts in light traps to prepare data for abundance, richness/diversity, and composition analysis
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

# Mixed resolution (taxonomix sufficiency): orders in which MORE of than this share of individuals were identified to order are analyzed at order level. 
# Set before looking at results
coarsen_threshold <- 0.5

#### Summarizing Specimen Per Rank ####
rank_levels <- c("species", "genus", "tribe", "subfamily", "family",
                 "order", "superorder", "class", "phylum")

ids <- read_excel(file.path(data_dir, "Inverts_Data_R_Version.xlsx"), sheet = "light") %>%
  filter(!is.na(LTU), abundance > 0) %>%
  mutate(LTU_rank = factor(LTU_rank, levels = rank_levels),
         order    = coalesce(order, "(above order)"))       # for specimens that have no order (annelid, etc) adds "(above order)" to the order column to replace the NA

## 1. Overall: individuals and LTUs at each rank
ids %>%
  group_by(LTU_rank) %>%
  summarise(individuals = sum(abundance), LTUs = n_distinct(LTU), .groups = "drop") %>%
  mutate(pct_individuals = round(100 * individuals / sum(individuals), 1),
         cum_pct = cumsum(pct_individuals))

## 2. By order: % of each order's individuals identified to each rank
ids %>%
  group_by(order, LTU_rank) %>%
  summarise(individuals = sum(abundance), .groups = "drop_last") %>%
  mutate(total = sum(individuals),
         pct = round(100 * individuals / total)) %>%
  select(order, total, LTU_rank, pct) %>%
  pivot_wider(names_from = LTU_rank, values_from = pct, values_fill = 0,
              names_expand = TRUE, names_prefix = "rank_") %>%
  arrange(desc(total)) %>%
  print(n = Inf)

## 3. By habitat: is identification equally good everywhere?
ids %>%
  mutate(resolution = case_when(LTU_rank %in% c("species", "genus") ~ "species/genus",
                                LTU_rank %in% c("tribe", "subfamily", "family") ~ "family-level",
                                TRUE ~ "order or coarser")) %>%
  group_by(habitat_type, resolution) %>%
  summarise(individuals = sum(abundance), .groups = "drop_last") %>%
  mutate(pct = round(100 * individuals / sum(individuals), 1)) %>%
  select(-individuals) %>%
  pivot_wider(names_from = resolution, values_from = pct)

## 4. How much is actually ambiguous? (run in the 02 script, where present_flagged exists)
# present_flagged %>%
#   summarise(pct_individuals_ambiguous = 100 * sum(abundance[is_ambiguous]) / sum(abundance),
#             pct_rows_ambiguous = 100 * mean(is_ambiguous))


#### Load data ####
long_light <- read_excel(file.path(data_dir, "Inverts_Data_R_Version.xlsx"),
                       sheet = "light") %>%           # name the sheet explicitly
  filter(!is.na(farm), habitat_type %in% habitat_types)

long_light_raw <- long_light


#### MIXED RESOLUTION: analyse poorly identified orders at order level ####
# For each order, the share of its individuals identified only to order.
# Orders above coarsen_threshold have every LTU relabelled as the order name, so e.g. all
# Diptera become one "diptera" LTU. This is done BEFORE everything else, so the sample summary,
# ambiguity rule and APTC-S below all work on the mixed-resolution data.

order_resolution <- long_light %>%
  filter(!is.na(LTU), !is.na(order), abundance > 0) %>%
  group_by(order) %>%
  summarise(individuals    = sum(abundance),
            share_order_id = sum(abundance[LTU_rank == "order"]) / sum(abundance),
            .groups = "drop") %>%
  mutate(analysed_at_order = share_order_id > coarsen_threshold) %>%
  arrange(desc(individuals))

order_resolution %>% print(n = Inf)                            # this table goes in the methods or supplementary information

order_level <- order_resolution$order[order_resolution$analysed_at_order]
order_level

long_light <- long_light %>%
  mutate(coarsen  = !is.na(order) & order %in% order_level,              # makes a temporary TRUE/FALSE column, gets TRUE if it has an order and is one of the orders in order_level, everything else gets FALSE
         LTU      = if_else(coarsen, order, LTU),                        # flagged TRUE rows get their order as their LTU
         LTU_rank = if_else(coarsen, "order", LTU_rank),                 # flagged TRUE rows get order as their LTU_rank 
         across(c(family, subfamily, tribe, genus, species),             # clear only the ranks BELOW order
                ~ if_else(coarsen, NA_character_, .x))) %>%
  group_by(LTU) %>%                                                      # groups all the LTUs that now match (i.e., diptera)
  mutate(across(c(superorder, class, phylum),                            # takes the superorder, class, and phylum from the first one and fills in those columns for all of those order to make sure they match
                ~ if_else(coarsen, dplyr::first(na.omit(.x)), .x))) %>%
  ungroup() %>%                                                         # removes the grouping so the code below still runs
  select(-coarsen)                                                      # removes the temporary column

# Checks: no individuals lost, and each coarsened order is now a single LTU
stopifnot(sum(long_light$abundance, na.rm = TRUE) == sum(long_light_raw$abundance, na.rm = TRUE))
long_light %>%
  filter(order %in% order_level, abundance > 0) %>%
  distinct(order, LTU) %>%
  count(order)                       # every n should be 1

cat("LTUs before:", n_distinct(long_light_raw$LTU[long_light_raw$abundance > 0], na.rm = TRUE),
    "| after mixed resolution:", n_distinct(long_light$LTU[long_light$abundance > 0], na.rm = TRUE), "\n")      

#### View hedgerow metrics ####
# Hedgerow metrics: one row per farm x habitat_type
hedge_metrics <- read.csv(file.path(code_dir, "pitfall_hedge_data.csv")) %>%  # important: taking from pitfall hedge data because the light hedge data is missing the traps that were zeros
  distinct(farm, habitat_type, mean_height, mean_canopy_layers)

# Should print nothing - each farm x habitat must have exactly one set of hedge metrics
hedge_metrics %>% count(farm, habitat_type) %>% filter(n > 1)


#### Sample list ####
# Samples from the light data PLUS traps that caught nothing (they have no rows in the data,
# so they have to be added from LightTrapZeros.csv). Downstream joins fill them with 0.

light_zeros <- read.csv(file.path(data_dir, "LightTrap_Zeros.csv")) %>%   # change folder if the file is elsewhere
  janitor::clean_names() %>%                                            # e.g. "Site Number" -> site_number
  mutate(farm = as.character(farm),
         habitat_type = as.character(habitat_type))

# Values must match the light data exactly, or they become new "samples" by mistake
setdiff(light_zeros$habitat_type, habitat_types)      # should print character(0)
setdiff(light_zeros$farm, unique(long_light$farm))    # any farm listed here: check spelling

samples <- long_light %>%
  distinct(across(all_of(sample_cols))) %>%
  mutate(across(everything(), as.character)) %>%
  bind_rows(light_zeros %>% select(all_of(sample_cols))) %>%
  distinct() %>%
  arrange(farm, habitat_type)

# Design check: every farm should now have all 4 habitats
samples %>% count(farm)                                               # every n should be 4
expand_grid(farm = unique(samples$farm), habitat_type = habitat_types) %>%
  anti_join(samples, by = sample_cols)                                # combinations still missing (should be none)

#### SAMPLE SUMMARY TABLE (abundance + richness) ####

## 1. Abundance of each LTU present in each sample (abundance > 0) ##
present <- long_light %>%
  filter(!is.na(LTU)) %>%
  group_by(across(all_of(sample_cols)), LTU) %>%
  summarise(abundance = sum(abundance, na.rm = TRUE), .groups = "drop") %>%
  filter(abundance > 0)

## 2. Lineage: every ancestor of every LTU ##
lineage <- long_light %>%
  filter(!is.na(LTU)) %>%
  select(LTU, all_of(tax_cols)) %>%
  distinct()

# Should print nothing - each LTU must have exactly one lineage (otherwise fix in cleaning script)
lineage %>% count(LTU) %>% filter(n > 1)

# makes a lookup table for each LTU, which name sits above it in the taxonomy
ancestors <- lineage %>%
  pivot_longer(all_of(tax_cols), names_to = "ancestor_rank", values_to = "ancestor") %>%
  filter(!is.na(ancestor), ancestor != LTU) %>%
  distinct(LTU, ancestor)

## 3. Sample-level rule: a present LTU is ambiguous if it is an ancestor of another LTU
##    present in the SAME sample. Ambiguous LTUs are not counted toward richness. ##
ambiguous <- present %>%
  inner_join(ancestors, by = "LTU", relationship = "many-to-many") %>%  # each present LTU -> its ancestors
  select(all_of(sample_cols), LTU = ancestor) %>%
  distinct() %>%
  semi_join(present, by = c(sample_cols, "LTU"))                        # keep ancestors that were actually caught

## 4. Per-sample numbers ##
abundance_tbl <- long_light %>%
  group_by(across(all_of(sample_cols))) %>%
  summarise(abundance = sum(abundance, na.rm = TRUE), .groups = "drop")

present_flagged <- present %>%                                                           # list of sample x LTU pairs made above
  left_join(ambiguous %>% mutate(is_ambiguous = TRUE), by = c(sample_cols, "LTU")) %>%   # joins to ambiguous, if row matches something in ambiguous, it gets TRUE, otherwise it gets FALSE 
  mutate(is_ambiguous = coalesce(is_ambiguous, FALSE))                                   # replaces NAs with FALSE

richness_tbl <- present_flagged %>%                                                      # one row per sample x LTU pairs X ambiguous
  group_by(across(all_of(sample_cols))) %>%                                              # splits table into one group per sample
  summarise(                                                                             # collapses each group into one row
    n_LTU_raw   = n(),                                                                   # counts the rows in each group, so this is the number of different LTUs caught in that sample
    n_ambiguous = sum(is_ambiguous),                                                     # returns groups to ordinary table
    .groups = "drop"
  ) %>%
  mutate(richness = n_LTU_raw - n_ambiguous)                                             # adds the final column: LTUs minus ambiguous

## 5. Assemble: one row per sample, zero-catch samples kept as 0 ##
light_sample_summary <- samples %>%
  left_join(abundance_tbl, by = sample_cols) %>%
  left_join(richness_tbl,  by = sample_cols) %>%
  mutate(across(c(abundance, n_LTU_raw, n_ambiguous, richness), ~ replace_na(.x, 0))) %>%
  left_join(hedge_metrics, by = c("farm", "habitat_type")) %>%
  arrange(farm, habitat_type)

## 6. Checks ##
stopifnot(
  nrow(light_sample_summary) == nrow(samples),                          # join added no rows
  all(light_sample_summary$richness <= light_sample_summary$n_LTU_raw),
  all(light_sample_summary$richness >= (light_sample_summary$abundance > 0))  # any catch -> richness >= 1
)
sum(light_sample_summary$abundance) == sum(long_light$abundance, na.rm = TRUE)  # should be TRUE

# Which LTUs were treated as ambiguous, and where (look through this once)
ambiguous %>% arrange(LTU) %>% print(n = Inf)

light_sample_summary

## 7. Save ##
write.csv(light_sample_summary, file.path(code_dir, "light_sample_summary.csv"), row.names = FALSE)


#### APTC-S: ASSIGN PARENT TO CHILD, SAMPLE VARIANT (Meredith et al. 2019) ####
# In each sample where an ambiguous parent was caught WITH a descendant, its whole count is
# assigned to the most numerous descendant in that sample. Where no descendant was caught,
# the parent stays as its own LTU. Uses present, ancestors, ambiguous, present_flagged from above.

## 1. Find the target for each ambiguous parent in each sample ##
# Candidates = descendants caught in the same sample that are NOT themselves ambiguous there
# (i.e. the finest IDs). This avoids ordering problems with nested parents
# (e.g. coleoptera + acrossidius + acrossidius_tasmaniae all go to acrossidius_tasmaniae).

terminal <- present_flagged %>%                                         # finest ID level and abundance
  filter(!is_ambiguous) %>%
  select(all_of(sample_cols), child = LTU, child_abundance = abundance)

aptc_targets <- ambiguous %>%
  rename(parent = LTU) %>%                                            # takes ambiguous table (columns: farm, habitat_type, LTU), renames LTU to parent
  inner_join(ancestors %>% rename(child = LTU, parent = ancestor),    # in ancestors (columns: LTU, ancestor), and renames LTU to child and ancestor to parent
             by = "parent", relationship = "many-to-many") %>%        # joins ambiguous to ancestors via parent column (joins LTUs with child LTUs in same sample (ambiguous) with lookup table for LTUs with next value up in lineage)
  inner_join(terminal, by = c(sample_cols, "child")) %>%              # joins that to terminal (finest level of taxonomic ID for each farm x hab type)
  group_by(across(all_of(sample_cols)), parent) %>%                   # groups data by sample
  arrange(desc(child_abundance), child, .by_group = TRUE) %>%         # sorts rows within each group, "desc(child_abundance) puts the most numeric child first, "child" breaks ties alphabetically, ". by_group" sorts inside the group rather than across the whole table
  slice_head(n = 1) %>%                                               # keeps top row of each group (most numerous child, target)
  ungroup()

## 2. Reassignment log (one row per parent per sample it was reassigned in) ##
aptc_log <- aptc_targets %>%
  left_join(present %>% select(all_of(sample_cols), parent = LTU, parent_abundance = abundance),
            by = c(sample_cols, "parent")) %>%
  select(all_of(sample_cols), parent, parent_abundance, assigned_to = child, child_abundance_before = child_abundance) %>%
  arrange(parent)

# Ties: parents whose top two candidate children had equal counts (worth reporting in methods)
aptc_ties <- ambiguous %>%
  rename(parent = LTU) %>%
  inner_join(ancestors %>% rename(child = LTU, parent = ancestor), by = "parent", relationship = "many-to-many") %>%
  inner_join(terminal, by = c(sample_cols, "child")) %>%
  group_by(across(all_of(sample_cols)), parent) %>%
  filter(child_abundance == max(child_abundance)) %>%
  filter(n() > 1) %>%
  ungroup()
cat("Samples x parents with a tie for most numerous child:",
    nrow(distinct(select(aptc_ties, all_of(c(sample_cols, "parent"))))), "\n")

## 3. Apply: relabel each reassigned parent as its target child, then re-sum ##
aptc_counts <- present %>%
  left_join(aptc_log %>% select(all_of(sample_cols), LTU = parent, assigned_to),
            by = c(sample_cols, "LTU")) %>%
  mutate(LTU = coalesce(assigned_to, LTU)) %>%
  group_by(across(all_of(sample_cols)), LTU) %>%
  summarise(abundance = sum(abundance), .groups = "drop")

## 4. Composition matrix (samples x LTUs) ##
light_composition_matrix <- samples %>%
  left_join(aptc_counts %>% pivot_wider(names_from = LTU, values_from = abundance, values_fill = 0),
            by = sample_cols) %>%
  mutate(across(-all_of(sample_cols), ~ replace_na(.x, 0))) %>%
  arrange(farm, habitat_type)

## 5. Checks ##
# a) No individuals gained or lost
stopifnot(sum(aptc_counts$abundance) == sum(present$abundance))                  # will stop code if any check fails

# b) LTUs per sample after APTC-S must equal richness in the sample summary
#    (APTC-S and the sample-level richness rule remove exactly the same parents)
richness_check <- aptc_counts %>%
  group_by(across(all_of(sample_cols))) %>%
  summarise(n_LTU_after_aptc = n(), .groups = "drop") %>%
  full_join(light_sample_summary %>% select(all_of(sample_cols), richness), by = sample_cols) %>%
  mutate(n_LTU_after_aptc = replace_na(n_LTU_after_aptc, 0L))
stopifnot(all(richness_check$n_LTU_after_aptc == richness_check$richness))

# c) Matrix totals match the sample summary abundance, sample by sample
matrix_totals <- light_composition_matrix %>%
  mutate(total = rowSums(across(-all_of(sample_cols)))) %>%
  select(all_of(sample_cols), total) %>%
  left_join(light_sample_summary %>% select(all_of(sample_cols), abundance), by = sample_cols)
stopifnot(all(abs(matrix_totals$total - matrix_totals$abundance) < 1e-9))

## 6. Overview for methods section ##
aptc_summary <- aptc_log %>%
  group_by(parent) %>%
  summarise(n_samples_reassigned = n(),
            individuals_reassigned = sum(parent_abundance),
            assigned_to = paste(sort(unique(assigned_to)), collapse = "; "),
            .groups = "drop") %>%
  left_join(present %>% group_by(parent = LTU) %>%
              summarise(n_samples_caught = n(), .groups = "drop"), by = "parent") %>%
  mutate(n_samples_kept_as_parent = n_samples_caught - n_samples_reassigned) %>%
  arrange(desc(individuals_reassigned))

cat("Individuals reassigned:", sum(aptc_log$parent_abundance),
    "of", sum(present$abundance), "\n")
aptc_summary %>% print(n = Inf)

## 7. Save ##
write.csv(light_composition_matrix, file.path(code_dir, "light_composition_matrix.csv"), row.names = FALSE)
write.csv(aptc_log,     file.path(code_dir, "light_aptc_log.csv"),     row.names = FALSE)
write.csv(aptc_summary, file.path(code_dir, "light_aptc_summary.csv"), row.names = FALSE)

#### APTC-S: Without order-level parents ####

#### SENSITIVITY: APTC-S WITHOUT ORDER-LEVEL (OR COARSER) PARENTS ###
# Same steps as the main APTC-S section, except parents at order, superorder, class or phylum
# level are NOT reassigned. In samples where one of their descendants was caught, they are
# dropped (like the 'level' option in Cuffney et al. 2007). In samples where no descendant
# was caught, they stay as their own LTU, as in the main version.
# Run AFTER the main APTC-S section (uses present, ancestors, ambiguous, terminal, samples,
# light_sample_summary).


coarse_ranks <- c("order", "superorder", "class", "phylum")                # this is where I could drop order and just remove the higher categories if I wanted

## 1. Split ambiguous parents into fine (reassigned) and coarse (dropped) ##
ltu_ranks <- long_light %>%
  filter(!is.na(LTU)) %>%
  distinct(LTU, LTU_rank)

coarse_ltus <- ltu_ranks$LTU[ltu_ranks$LTU_rank %in% coarse_ranks]

ambiguous_fine   <- ambiguous %>% filter(!LTU %in% coarse_ltus)
ambiguous_coarse <- ambiguous %>% filter(LTU %in% coarse_ltus)

## 2. Find the target for each fine ambiguous parent in each sample ##
aptc_targets_nocoarse <- ambiguous_fine %>%
  rename(parent = LTU) %>%
  inner_join(ancestors %>% rename(child = LTU, parent = ancestor),
             by = "parent", relationship = "many-to-many") %>%       # parent -> all its descendants
  inner_join(terminal, by = c(sample_cols, "child")) %>%              # ...that were caught here
  group_by(across(all_of(sample_cols)), parent) %>%
  arrange(desc(child_abundance), child, .by_group = TRUE) %>%         # most numerous first; ties -> alphabetical
  slice_head(n = 1) %>%
  ungroup()

## 3. Reassignment log ##
aptc_log_nocoarse <- aptc_targets_nocoarse %>%
  left_join(present %>% select(all_of(sample_cols), parent = LTU, parent_abundance = abundance),
            by = c(sample_cols, "parent")) %>%
  select(all_of(sample_cols), parent, parent_abundance,
         assigned_to = child, child_abundance_before = child_abundance) %>%
  arrange(parent)

## 4. Coarse parents set aside (caught with a descendant in the same sample) ##
coarse_dropped <- present %>%
  semi_join(ambiguous_coarse, by = c(sample_cols, "LTU"))

coarse_dropped %>%
  group_by(LTU) %>%
  summarise(n_samples = n(), individuals = sum(abundance), .groups = "drop") %>%
  arrange(desc(individuals)) %>%
  print(n = Inf)

## 5. Apply: drop coarse parents, relabel reassigned parents, re-sum ##
aptc_counts_nocoarse <- present %>%
  anti_join(ambiguous_coarse, by = c(sample_cols, "LTU")) %>%
  left_join(aptc_log_nocoarse %>% select(all_of(sample_cols), LTU = parent, assigned_to),
            by = c(sample_cols, "LTU")) %>%
  mutate(LTU = coalesce(assigned_to, LTU)) %>%
  group_by(across(all_of(sample_cols)), LTU) %>%
  summarise(abundance = sum(abundance), .groups = "drop")

## 6. Composition matrix ##
light_composition_matrix_nocoarse <- samples %>%
  left_join(aptc_counts_nocoarse %>% pivot_wider(names_from = LTU, values_from = abundance, values_fill = 0),
            by = sample_cols) %>%
  mutate(across(-all_of(sample_cols), ~ replace_na(.x, 0))) %>%
  arrange(farm, habitat_type)

## 7. Checks ##
# a) Individuals conserved, apart from the dropped coarse parents
stopifnot(sum(aptc_counts_nocoarse$abundance) == sum(present$abundance) - sum(coarse_dropped$abundance))

# b) LTUs per sample still equal richness in the sample summary
richness_check_nocoarse <- aptc_counts_nocoarse %>%
  group_by(across(all_of(sample_cols))) %>%
  summarise(n_LTU_after_aptc = n(), .groups = "drop") %>%
  full_join(light_sample_summary %>% select(all_of(sample_cols), richness), by = sample_cols) %>%
  mutate(n_LTU_after_aptc = replace_na(n_LTU_after_aptc, 0L))

stopifnot(all(richness_check_nocoarse$n_LTU_after_aptc == richness_check_nocoarse$richness))

# c) Every reassigned parent went to one of its own descendants
stopifnot(nrow(anti_join(aptc_log_nocoarse, ancestors,
                         by = c("assigned_to" = "LTU", "parent" = "ancestor"))) == 0)

## 8. Overview ##
aptc_summary_nocoarse <- aptc_log_nocoarse %>%
  group_by(parent) %>%
  summarise(n_samples_reassigned   = n(),
            individuals_reassigned = sum(parent_abundance),
            assigned_to = paste(sort(unique(assigned_to)), collapse = "; "),
            .groups = "drop") %>%
  left_join(present %>% group_by(parent = LTU) %>%
              summarise(n_samples_caught = n(), .groups = "drop"), by = "parent") %>%
  mutate(n_samples_kept_as_parent = n_samples_caught - n_samples_reassigned) %>%
  arrange(desc(individuals_reassigned))

cat("Individuals reassigned:", sum(aptc_log_nocoarse$parent_abundance), "of", sum(present$abundance), "\n")
cat("Coarse-parent individuals dropped:", sum(coarse_dropped$abundance), "\n")
cat("LTU columns - main:", ncol(light_composition_matrix) - length(sample_cols),
    "| no coarse:", ncol(light_composition_matrix_nocoarse) - length(sample_cols), "\n")

## 9. Save ##
write.csv(light_composition_matrix_nocoarse, file.path(code_dir, "light_composition_matrix_nocoarse.csv"), row.names = FALSE)
write.csv(aptc_log_nocoarse,     file.path(code_dir, "light_aptc_log_nocoarse.csv"),     row.names = FALSE)
write.csv(aptc_summary_nocoarse, file.path(code_dir, "light_aptc_summary_nocoarse.csv"), row.names = FALSE)


# How big is the coarse reassignment overall?
coarse_moved <- aptc_log %>%
  left_join(ltu_ranks, by = c("parent" = "LTU")) %>%
  filter(LTU_rank %in% coarse_ranks)

sum(coarse_moved$parent_abundance) / sum(present$abundance)   # share of all individuals

# Cases where a big coarse count was piled onto a small child
coarse_moved %>%
  mutate(ratio = parent_abundance / child_abundance_before) %>%
  arrange(desc(ratio)) %>%
  select(farm, habitat_type, parent, parent_abundance, assigned_to, child_abundance_before, ratio)

# move on to 03b_LightTrap_Analysis
