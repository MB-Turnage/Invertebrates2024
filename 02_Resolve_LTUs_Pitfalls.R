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


#### Sample list ####
# Only samples that actually exist in the data. (expand_grid of farm x habitat would also create
# rows for combinations that were never sampled, which would show up as fake zero-catch samples.)
# not sure I need this as all combinations were sampled - leaving in for now, maybe just redundant
samples <- long_pitfall %>%
  distinct(across(all_of(sample_cols)))


#### Build matrix (raw, unresolved LTUs) ####
build_matrix <- function(long_data) {
  counts <- long_data %>%
    filter(!is.na(LTU)) %>%
    group_by(across(all_of(sample_cols)), LTU) %>%
    summarise(abundance = sum(abundance, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = LTU, values_from = abundance, values_fill = 0)
  
  samples %>%
    left_join(counts, by = sample_cols) %>%
    mutate(across(-all_of(sample_cols), ~ replace_na(.x, 0)))
}

pitfall_matrix <- build_matrix(long_pitfall)

#### SAMPLE SUMMARY TABLE (abundance + richness) ####

## 1. Abundance of each LTU present in each sample (abundance > 0) ##
present <- long_pitfall %>%
  filter(!is.na(LTU)) %>%
  group_by(across(all_of(sample_cols)), LTU) %>%
  summarise(abundance = sum(abundance, na.rm = TRUE), .groups = "drop") %>%
  filter(abundance > 0)

## 2. Lineage: every ancestor of every LTU ##
lineage <- long_pitfall %>%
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
abundance_tbl <- long_pitfall %>%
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
pitfall_sample_summary <- samples %>%
  left_join(abundance_tbl, by = sample_cols) %>%
  left_join(richness_tbl,  by = sample_cols) %>%
  mutate(across(c(abundance, n_LTU_raw, n_ambiguous, richness), ~ replace_na(.x, 0))) %>%
  left_join(hedge_metrics, by = c("farm", "habitat_type")) %>%
  arrange(farm, habitat_type)

## 6. Checks ##
stopifnot(
  nrow(pitfall_sample_summary) == nrow(samples),                          # join added no rows
  all(pitfall_sample_summary$richness <= pitfall_sample_summary$n_LTU_raw),
  all(pitfall_sample_summary$richness >= (pitfall_sample_summary$abundance > 0))  # any catch -> richness >= 1
)
sum(pitfall_sample_summary$abundance) == sum(long_pitfall$abundance, na.rm = TRUE)  # should be TRUE

# Which LTUs were treated as ambiguous, and where (look through this once)
ambiguous %>% arrange(LTU) %>% print(n = Inf)

pitfall_sample_summary

## 7. Save ##
write.csv(pitfall_sample_summary, file.path(code_dir, "pitfall_sample_summary.csv"), row.names = FALSE)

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
pitfall_composition_matrix <- samples %>%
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
  full_join(pitfall_sample_summary %>% select(all_of(sample_cols), richness), by = sample_cols) %>%
  mutate(n_LTU_after_aptc = replace_na(n_LTU_after_aptc, 0L))
stopifnot(all(richness_check$n_LTU_after_aptc == richness_check$richness))

# c) Matrix totals match the sample summary abundance, sample by sample
matrix_totals <- pitfall_composition_matrix %>%
  mutate(total = rowSums(across(-all_of(sample_cols)))) %>%
  select(all_of(sample_cols), total) %>%
  left_join(pitfall_sample_summary %>% select(all_of(sample_cols), abundance), by = sample_cols)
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
write.csv(pitfall_composition_matrix, file.path(code_dir, "pitfall_composition_matrix.csv"), row.names = FALSE)
write.csv(aptc_log,     file.path(code_dir, "pitfall_aptc_log.csv"),     row.names = FALSE)
write.csv(aptc_summary, file.path(code_dir, "pitfall_aptc_summary.csv"), row.names = FALSE)
l