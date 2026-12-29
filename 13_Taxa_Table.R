#### Table of all taxa collected and identified ####

# Purpose: to make a table with all of the invertebrates identified for each trap type


#### Pitfall Trap Table ####
data_dir <- "/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets"
code_dir <- "~/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Code/Chapter 2/Invertebrates_2024/Invertebrates_2024"

habitat_types <- c("Native", "NonNative", "Field", "Fence")
sample_cols   <- c("farm", "habitat_type")   # what one "sample" is; add "site_number" here if you change your sample unit
tax_cols      <- c("phylum", "class", "superorder", "order", "family",
                   "subfamily", "tribe", "genus", "species")


#### Summarizing Specimen Per Rank ###
rank_levels <- c("species", "genus", "tribe", "subfamily", "family",
                 "order", "superorder", "class", "phylum")

ids <- read_excel(file.path(data_dir, "Inverts_Data_R_Version.xlsx"), sheet = "long_pitfall") %>%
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


#### 4. Master taxon table: pitfall traps ###
# One row per LTU, with its full taxonomy, abundance in each habitat type,
# the total, and the number of habitats it was found in.

pitfall_taxa <- ids %>%
  mutate(habitat_type = factor(habitat_type, levels = habitat_types)) %>%
  group_by(LTU, LTU_rank, across(all_of(tax_cols)), habitat_type) %>%
  summarise(abundance = sum(abundance), .groups = "drop") %>%
  pivot_wider(names_from = habitat_type, values_from = abundance,
              values_fill = 0, names_expand = TRUE) %>%
  mutate(total      = rowSums(across(all_of(habitat_types))),
         n_habitats = rowSums(across(all_of(habitat_types)) > 0)) %>%
  mutate(trap_type = "pitfall", .before = 1) %>%
  arrange(across(all_of(tax_cols)))

print(pitfall_taxa, n = Inf)

# Check: any LTU appearing on more than one row has inconsistent taxonomy
# between spreadsheet rows (e.g. a typo in family or genus)
pitfall_taxa %>% count(LTU) %>% filter(n > 1)

# Optional export
write.csv(pitfall_taxa, file.path(data_dir, "pitfall_taxa_master.csv"))

           
#### Pan Trap Table ####
data_dir <- "/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets"
code_dir <- "~/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Code/Chapter 2/Invertebrates_2024/Invertebrates_2024"

habitat_types <- c("Native", "NonNative", "Field", "Fence")
sample_cols   <- c("farm", "habitat_type")   # what one "sample" is; add "site_number" here if you change your sample unit
tax_cols      <- c("phylum", "class", "superorder", "order", "family",
                   "subfamily", "tribe", "genus", "species")


#### Summarizing Specimen Per Rank ###
rank_levels <- c("species", "genus", "tribe", "subfamily", "family",
                 "order", "superorder", "class", "phylum")

ids <- read_excel(file.path(data_dir, "Inverts_Data_R_Version.xlsx"), sheet = "long_pan") %>%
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


#### 4. Master taxon table: pan traps ###
# One row per LTU, with its full taxonomy, abundance in each habitat type,
# the total, and the number of habitats it was found in.

pan_taxa <- ids %>%
  mutate(habitat_type = factor(habitat_type, levels = habitat_types)) %>%
  group_by(LTU, LTU_rank, across(all_of(tax_cols)), habitat_type) %>%
  summarise(abundance = sum(abundance), .groups = "drop") %>%
  pivot_wider(names_from = habitat_type, values_from = abundance,
              values_fill = 0, names_expand = TRUE) %>%
  mutate(total      = rowSums(across(all_of(habitat_types))),
         n_habitats = rowSums(across(all_of(habitat_types)) > 0)) %>%
  mutate(trap_type = "pan", .before = 1) %>%
  arrange(across(all_of(tax_cols)))

print(pan_taxa, n = Inf)

# Check: any LTU appearing on more than one row has inconsistent taxonomy
# between spreadsheet rows (e.g. a typo in family or genus)
pan_taxa %>% count(LTU) %>% filter(n > 1)

# Optional export
write.csv(pan_taxa, file.path(data_dir, "pan_taxa_master.csv"))


#### Light Trap Table ####
data_dir <- "/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets"
code_dir <- "~/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Code/Chapter 2/Invertebrates_2024/Invertebrates_2024"

habitat_types <- c("Native", "NonNative", "Field", "Fence")
sample_cols   <- c("farm", "habitat_type")   # what one "sample" is; add "site_number" here if you change your sample unit
tax_cols      <- c("phylum", "class", "superorder", "order", "family",
                   "subfamily", "tribe", "genus", "species")


#### Summarizing Specimen Per Rank ###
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


#### 4. Master taxon table: light traps ###
# One row per LTU, with its full taxonomy, abundance in each habitat type,
# the total, and the number of habitats it was found in.

light_taxa <- ids %>%
  mutate(habitat_type = factor(habitat_type, levels = habitat_types)) %>%
  group_by(LTU, LTU_rank, across(all_of(tax_cols)), habitat_type) %>%
  summarise(abundance = sum(abundance), .groups = "drop") %>%
  pivot_wider(names_from = habitat_type, values_from = abundance,
              values_fill = 0, names_expand = TRUE) %>%
  mutate(total      = rowSums(across(all_of(habitat_types))),
         n_habitats = rowSums(across(all_of(habitat_types)) > 0)) %>%
  mutate(trap_type = "light", .before = 1) %>%
  arrange(across(all_of(tax_cols)))

print(light_taxa, n = Inf)

# Check: any LTU appearing on more than one row has inconsistent taxonomy
# between spreadsheet rows (e.g. a typo in family or genus)
light_taxa %>% count(LTU) %>% filter(n > 1)

# Optional export
write.csv(light_taxa, file.path(data_dir, "light_taxa_master.csv"))

