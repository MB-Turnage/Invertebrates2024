###############################################################################################

# Project: Invertebrate Biodiversity in Farmland Hedgerow Study
# Script Purpose: Initial Data Cleaning, produces "Invert_Data_R_Version"
# Author: Mary Buford Turnage
# Date Created: 2025-03-19
# Last Modified: 2026-08-27
# Version Control: GitHub Repo: https://github.com/MB-Turnage/Invertebrates2024.git

###############################################################################################

#### Packages ####
# install.packages("janitor") # If needed #
library(janitor)

# install.packages("openxlsx") # If needed #
library(openxlsx)

# install.packages("cli") #If needed #
library(cli)

# install.packages("writexl")
library(writexl)

## Load necessary packages ##
library(dplyr)
library(tidyr)
library(readxl)
library(ggplot2)
library(stringr)

##### Data Cleaning ######

## Read in the master "Inverts_2024" dataset ##
master <- readxl::read_excel("/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets/Inverts_2024.xlsx") #renamed Inverts_2024

## Check that all the sheet names are correct ##
sheet_names <- getSheetNames("/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets/Inverts_2024.xlsx")
print(sheet_names) # i.e, "Pitfall_Traps_Original", "Pan Traps", etc

## Read in the sheets for Pitfall Traps, Pan Traps, and Light Traps ##
pan <- read_excel("/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets/Inverts_2024.xlsx", sheet = "Pan Traps")
light <- read_excel("/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets/Inverts_2024.xlsx", sheet = "Light Traps")
pitfall <- read_excel("/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets/Inverts_2024.xlsx", sheet = "Pitfall_Traps_Original")

## Clean column names for easier reference - "Pitfall_Traps_Original " has a space in the Inverts_2024.xlxs ##
pitfall <- janitor::clean_names(pitfall)
pan <- clean_names(pan)
light <- clean_names(light)

## Replace the blanks with zeros ## 
id_cols <- c("site_name", "farm", "region", "trap_type", "habitat_type", "site_number")

pitfall <- pitfall %>%
  filter(!is.na(site_name)) %>%                      # drop empty Excel rows
  mutate(across(-all_of(id_cols),
                ~ replace_na(as.numeric(.x), 0)))     # blank = 0, for every count column

pan[1:33, 6:39][is.na(pan[1:33, 6:39])] <- 0 

## Light is in a different format, so checking if the count column is string ##
str(light)

## Converting abundance column to numeric ##
light$abundance <- as.numeric(light$abundance)

## Replacing blanks or NAs with zeros ##
light$abundance[is.na(light$abundance)] <- 0

###### Pan Trap Data Cleaning #######

## Transform pan to long format ##
long_pan <- pan %>%
    tidyr::pivot_longer(cols = -c(site_name, farm, region, trap_type, habitat_type, site_number), 
               names_to = "invert_type", 
               values_to = "abundance")



## Add a columns for taxonomic levels. This code can be updated for any additional columns that need to be added without overwriting the values that have been moved ##

long_pan <- long_pan %>%
  mutate(
    phylum = if(! "phylum" %in% names(.)) NA else phylum,
    class = if (! "class" %in% names(.)) NA else class,
    superorder = if (! "superorder" %in% names(.)) NA else superorder,
    order = if (!"order" %in% names(.)) NA else order,
    family = if (!"family" %in% names(.)) NA else family,
    subfamily = if (! "subfamily" %in% names(.)) NA else subfamily,
    tribe = if (!"tribe" %in% names(.)) NA else tribe,
    genus = if (!"genus" %in% names(.)) NA else genus
  ) %>%
  relocate(phylum, .after = habitat_type) %>%
  relocate(class, .after = phylum) %>%
  relocate(superorder, .after = class) %>%
  relocate(order, .after = superorder) %>%
  relocate(family, .after = order) %>%
  relocate(subfamily, .after = family)%>%
  relocate(tribe, .after = subfamily) %>%
  relocate(genus, .after = tribe)

long_pan <- long_pan %>%                             # Renaming "invert type" to species
  rename(species = invert_type)

## Moving values from "species" into their correct taxonomic group columns ##

# Moving values to order based on their character strings #
long_pan <- long_pan %>%
  mutate(
    order = ifelse(species %in% c("coleoptera", "araneae", "orthoptera", "diptera", "hymenoptera", "lepidoptera", "opiliones", "lithobiomorpha", "stylommatophora", "neuroptera", "hemiptera", "amphipoda"), species, order),     # Move selected values
    species = ifelse(species %in% c("coleoptera", "araneae", "orthoptera", "diptera", "hymenoptera", "lepidoptera", "opiliones", "lithobiomorpha", "stylommatophora", "neuroptera", "hemiptera", "amphipoda"), NA_character_, species)     # Replace with "NA"
  )

# Moving values to family #
long_pan <- long_pan %>%
  mutate(
    family = ifelse(species %in% c("carabidae", "staphylinidae", "curculionidae", "latridiidae", "lynphiidae", "chrysopidae", "reduviidae"), species, family),  # Move selected values to family
    species = ifelse(species %in% c("carabidae", "staphylinidae", "curculionidae", "latridiidae", "lynphiidae", "chrysopidae", "reduviidae"), NA_character_, species)    # Replace with "NA"
  )

# Moving values to subfamily #
long_pan <- long_pan %>%
  mutate(
    subfamily = ifelse(species %in% c("harpalinae"), species, subfamily),
    species = ifelse(species %in% c("harpalinae"), NA_character_, species)
  )

# Moving values to tribe #
long_pan <- long_pan %>% 
  mutate(
    tribe = ifelse(species %in% c("stenolophini", "pentagonicini"), species, tribe),
    species = ifelse(species %in% c("stenolophini", "pentagonicini"), NA_character_, species)
  )

# Moving values to genus #
long_pan <- long_pan %>%
  mutate(
    genus = ifelse(species %in% c("sitona", "coccinella", "anoteropsis", "bobilla", "megaselia", "wiseana"), species, genus), 
    species = ifelse(species %in% c("sitona", "coccinella", "anoteropsis", "bobilla", "megaselia", "wiseana"), NA_character_, species)
  )

# Moving values to phylum and superorder #
long_pan <- long_pan %>%
  mutate(
    phylum = ifelse(species %in% c("annelid"), species, phylum),
    species = ifelse(species %in% c("annelid"), NA_character_, species)
  )

long_pan <- long_pan %>%
  mutate(
    superorder = ifelse(species %in% c("mite", "mites"), species, superorder),
    species = ifelse(species %in% c("mite", "mites"), NA_character_, species)
  )

# Filling the higher taxonomic cells #
long_pan <- long_pan %>%
  mutate(phylum = coalesce(phylum, "arthropoda"))  # filling all the NAs in with arthropoda


long_pan <- long_pan %>%
  mutate(phylum = recode(phylum, "annelid" = "annelida")) # editing annelid to be annelida


# Using case_when to make multiple condition based assignments, more flexible than #ifelse, if family is NA and [species] is a specific value, it fills the missing column with the corresponding value, if no conditions are met, it keeps the existing value

long_pan <- long_pan %>%
  mutate(
    genus = case_when(
      is.na(genus) & species == "coccinella_undecimpunctata" ~ "coccinella",
      is.na(genus) & species == "cartodere_bifasciata" ~ "cartodere",
      is.na(genus) & species == "peris_rapae" ~ "pieris",                          # peris_rapae is spelled wrong, it should be pieris_rapae
      is.na(genus) & species == "oponga_omoscopa" ~ "oponga",
      TRUE ~ genus
    ),
    
    tribe = case_when(
      is.na(tribe) & genus == "coccinella" ~ "coccinellini",
      is.na(tribe) & genus == "sitona" ~ "sitonini",
      is.na(tribe) & genus == "cartodere" ~ "cartoderini",
      is.na(tribe) & genus == "pieris" ~ "pierini",
      is.na(tribe) & genus == "bobilla" ~ "nemobiini",
      TRUE ~ tribe
    ), 
    
    subfamily = case_when(
      is.na(subfamily) & tribe == "coccinellini" ~ "coccinellinae",
      is.na(subfamily) & tribe == "sitonini" ~ "entiminae",
      is.na(subfamily) & tribe == "cartoderini" ~ "latridiinae",
      is.na(subfamily) & tribe == "pierini" ~"pierinae",
      is.na(subfamily) & genus == "oponga" ~ "hieroxestinae",
      is.na(subfamily) & tribe == "stenolophini" ~ "harpalinae",
      is.na(subfamily) & tribe == "pentagonicini" ~ "harpalinae",
      is.na(subfamily) & genus == "anoteropsis" ~ "artoriinae",
      is.na(subfamily) & tribe == "nemobiini" ~ "nemobiinae",
      is.na(subfamily) & genus == "megaselia" ~ "phorinae",
      TRUE ~ subfamily
      ),
      
    family = case_when(                                                           
      is.na(family) & subfamily == "coccinellinae" ~ "coccidellidae",                    
      is.na(family) & subfamily == "entiminae" ~ "curculionidae",
      is.na(family) & subfamily == "latridiinae"~ "latridiidae",
      is.na(family) & subfamily == "harpalinae" ~ "carabidae",
      is.na(family) & subfamily == "pierinae" ~ "pieridae",
      is.na(family) & subfamily == "hieroxestinae" ~ "tineidae",
      is.na(family) & subfamily == "artoriinae" ~ "lycosidae",
      is.na(family) & subfamily == "nemobiinae" ~ "trigonidiidae",
      is.na(family) & subfamily == "phorinae" ~ "phoridae",
      is.na(family) & genus == "wiseana" ~ "hepialidae",
      TRUE ~ family                                                               
    ), 
    
    order = case_when(
      family %in% c("coccidellidae", "curculionidae", "latridiidae", "carabidae", "staphylinidae") ~ "coleoptera",
      family %in% c("pieridae", "tineidae", "hepialidae") ~ "lepidoptera",
      family %in% c("lycosidae","lynphiidae") ~ "araneae",
      family %in% c("trigonidiidae") ~ "orthoptera",
      family %in% c("phoridae") ~ "diptera",
      family %in% c("chrysopidae") ~ "neuroptera",
      family %in% c("reduviidae") ~ "hemiptera",
      TRUE ~ order
    ),
    
    superorder = case_when(
      order %in% c("amphipoda") ~ "peracarida",
      order %in% c("coleoptera", "lepidoptera", "diptera", "hymenoptera") ~ "endopterygota",
      order %in% c("opiliones") ~ "parasitiformes",
      order %in% c("neuroptera") ~ "neuropterida",
      order %in% c("hemiptera") ~ "codylognatha",
      order %in% c("orthoptera") ~ "orthopterida",
      TRUE ~ superorder
    ),
    
    class = case_when(
      order %in% c("coleoptera", "lepidoptera", "orthoptera", "diptera", "neuroptera", "hemiptera", "hymenoptera") ~ "insecta",
      order %in% c("araneae", "opiliones") ~ "arachnida",
      superorder %in% c("mite", "mites") ~ "arachnida",
      order %in% c("amphipoda") ~ "malacostraca",
      order %in% c("lithobiomorpha") ~ "chilopoda",
      order %in% c("stylommatophora") ~ "gastropoda",
      TRUE ~ class
    ),
    
    phylum = case_when(
      order %in% c("stylommatophora") ~ "mollusca",
      TRUE ~ phylum
    )
  )

# add LTU column #
long_pan <- long_pan %>%
  mutate(across(c(phylum, class, superorder, order, family, subfamily, tribe, genus, species),
                ~ na_if(trimws(as.character(.x)), ""))) %>%
  mutate(
    LTU = coalesce(species, genus, tribe, subfamily, family, order, superorder, class, phylum),
    LTU_rank = case_when(
      !is.na(species)    ~ "species",
      !is.na(genus)      ~ "genus",
      !is.na(tribe)      ~ "tribe",
      !is.na(subfamily)  ~ "subfamily",
      !is.na(family)     ~ "family",
      !is.na(order)      ~ "order",
      !is.na(superorder) ~ "superorder",
      !is.na(class)      ~ "class",
      !is.na(phylum)     ~ "phylum",
      TRUE ~ "unidentified"
    )
  )

# Quick check: how many individuals landed at each rank
long_pan %>% count(LTU_rank, sort = TRUE)


###### Light Traps Data Cleaning #######

## Adding taxonomic columns to match long_pan ##

light <- light %>%
  mutate(
    phylum = if(! "phylum" %in% names(.)) NA_character_ else phylum,
    class = if (! "class" %in% names(.)) NA_character_ else class,
    superorder = if (! "superorder" %in% names(.)) NA_character_ else superorder,
    order = if (!"order" %in% names(.)) NA_character_ else order,
    family = if (!"family" %in% names(.)) NA_character_ else family,
    subfamily = if (! "subfamily" %in% names(.)) NA_character_ else subfamily,
    tribe = if (!"tribe" %in% names(.)) NA_character_ else tribe,
    genus = if (!"genus" %in% names(.)) NA_character_ else genus
  ) %>%
  relocate(phylum, .after = date) %>%
  relocate(class, .after = phylum) %>%
  relocate(superorder, .after = class) %>%
  relocate(order, .after = superorder) %>%
  relocate(family, .after = order) %>%
  relocate(subfamily, .after = family)%>%
  relocate(tribe, .after = subfamily) %>%
  relocate(genus, .after = tribe)

# fixing species names (or names of values in species column to start)
#light <- light %>%
 # mutate(
 #   species = str_replace_all(species, c(
 #     "Huhu" = "Prionoplus reticularis",
  #    "Flesh fly" = "Sarcophagidae"
      
 #   ))
#  )

# fixing issues in order spelling
light <- light %>%
  mutate(
    order = str_replace_all(order, c(
      "Coleopetera" = "Coleoptera",
      "Coleoptera" = "Coleoptera",
      "Coleotpera" = "Coleoptera",
      "coleoptera" = "Coleoptera"
    )))


light <- light %>%
  mutate(
    order = str_replace_all(order, c(
      "Hymenotpera" = "Hymenoptera"))
  )

light <- light %>%
  mutate(
    order = str_replace_all(order, c(
      "Lepidopera" = "Lepidoptera"))
  )

## Filling in taxonomic values for light trap datasheet ##

light <- light %>%
  mutate(phylum = coalesce(phylum, "arthropoda")) # filling all the NAs in with arthropoda

light <- light %>%
  mutate(class = coalesce(class, "insecta"))

## Changing "rove" to staphylinidae and other small corrections ##
light <- light %>%
  mutate(species = ifelse(species == "Rove", "staphylinidae", species),         # Replace "Rove" with staphylinidae in species column
         family = ifelse(species == "staphylinidae", "staphylinidae", family),  # Move staphylinidae to family column
         species = ifelse(species == "staphylinidae", NA_character_, species))             # Replace staphylinidae with NA

light <- light %>%
  mutate(species =ifelse(species == "	Diving Beelte", "dytiscidae", species),
         family = ifelse(species == "dytiscidae", "dytiscidae", family),
         species = ifelse(species == "dytiscidae", NA_character_, species))

# Moving values to genus #
light <- light %>%
  mutate(
    genus = ifelse(species %in% c("Pseudocoremia", "Odontria", "Amblyptilia", "Capua", "Eudonia", "Coleophora", "Orocrambus", "Staphylinidae", "Wisiena"), species, genus), 
    species = ifelse(species %in% c("Pseudocoremia", "Odontria", "Amblyptilia", "Capua", "Eudonia", "Coleophora", "Orocrambus", "Staphylinidae", "Wisiena"), NA_character_, species),
    genus = ifelse(genus %in% c("Pseudocoremia", "Odontria", "Amblyptilia", "Capua", "Eudonia", "Coleophora", "Orocrambus", "Staphylinidae", "Wisiena"), tolower(genus), genus))

# Moving values to tribe #
light <- light %>%
  mutate(
    tribe = ifelse(species %in% c("Lebiini"), species, tribe), 
    species = ifelse(species %in% c("Lebiini"), NA_character_, species),
    tribe = ifelse(tribe %in% c("Lebiini"), tolower(tribe), tribe))

# Moving values to subfamily #
light <- light %>%
  mutate(
    subfamily = ifelse(species %in% c("Licininae", "Pselaphinae"), species, subfamily), 
    species = ifelse(species %in% c("Licininae", "Pselaphinae"), NA_character_, species),
    subfamily = ifelse(subfamily %in% c("Licininae", "Pselaphinae"), tolower(subfamily), subfamily))

# Moving values to family #
light <- light %>%
  mutate(
    family = ifelse(species %in% c("Geometridae", "Crambidae", "Carabidae", "Hydrophilidae", "Sarcophagidae", "Chironimidae", "Lygaeidae", "Syrphidae", "Muscidae", "Scirtidae", "Tortricidae"), species, family),
    species = ifelse(species %in% c("Geometridae", "Crambidae", "Carabidae", "Hydrophilidae", "Sarcophagidae", "Chironimidae", "Lygaeidae", "Syrphidae", "Muscidae", "Scirtidae", "Tortricidae"), NA_character_, species),
    family = ifelse(family %in% c("Geometridae", "Crambidae", "Carabidae", "Hydrophilidae", "Sarcophagidae", "Chironimidae", "Lygaeidae", "Syrphidae", "Muscidae", "Scirtidae", "Tortricidae"), tolower(family), family))
  

light <- light %>%
  mutate(
    genus = case_when(
      is.na(genus) & species == "Epyaxa rosearia" ~ "epyaxa",
      is.na(genus) & species == "Orocrambus flexuosellus" ~ "orocrambus",
      is.na(genus) & species == "Eudonia submarginalis" ~ "eudonia",
      is.na(genus) & species == "Forficula auricularia" ~ "forficula",
      is.na(genus) & species == "Acrossidius tasmaniae" ~ "acrossidius",
      is.na(genus) & species == "Hygraula nitens" ~ "hygraula",
      is.na(genus) & species == "Chloroclystis inductata" ~ "chloroclystis",
      is.na(genus) & species == "Netelia ephippiata" ~ "netelia",
      is.na(genus) & species == "Hydriomena deltoidata" ~ "hydriomena",
      is.na(genus) & species == "Xanthorhoe semifissata" ~ "xanthorhoe",
      is.na(genus) & species == "Agonochelia antipodium" ~ "agonochelia",
      is.na(genus) & species == "Barea exarcha" ~ "barea",
      is.na(genus) & species == "Cydia succedana" ~ "cydia",
      is.na(genus) & species == "Epiphyas postivittana" ~ "epiphyas",
      is.na(genus) & species == "Eudonia leptalaea" ~ "eudonia",
      is.na(genus) & species == "Helastia corcularia" ~ "helastia",
      is.na(genus) & species == "Homodotis megapilata" ~ "homodotis",
      is.na(genus) & species == "Cartodere bifasciata" ~ "cartodere",
      is.na(genus) & species == "Prionoplus reticularis" ~ "prionoplus",
      is.na(genus) & species == "Ichneutica atristriga" ~ "ichneutica",
      is.na(genus) & species == "Ichneutica mutans" ~ "ichneutica",
      is.na(genus) & species == "Ichneutica plena" ~ "ichneutica",
      is.na(genus) & species == "Monocrepidius exsul" ~ "monocrepidius",
      is.na(genus) & species == "Notagonum submetallicum" ~ "notagonum",
      is.na(genus) & species == "Orocrambus ramosellus" ~ "orocrambus",
      is.na(genus) & species == "Tebenna micalis" ~ "tebenna",
      is.na(genus) & species == "Uresiphita maorialis" ~ "uresiphita",

      TRUE ~ genus
    ),
    
    tribe = case_when(
      is.na(tribe) & genus == "Pseudocoremia" ~ "boarmiini",
      is.na(tribe) & genus == "epyaxa" ~ "xanthorhoini",
      is.na(tribe) & genus == "orocrambus" ~ "crambini",
      is.na(tribe) & genus == "Odontria" ~ "liparetrini",
      is.na(tribe) & genus == "forficula" ~ "forficulini",
      is.na(tribe) & genus == "Amblyptilia" ~ "platyptiliini",
      is.na(tribe) & genus == "acrossidius" ~ "aphodiini",
      is.na(tribe) & genus == "Capua" ~ "archipini",
      is.na(tribe) & genus == "prionoplus" ~ "rhipidocerini",
      is.na(tribe) & genus == "notagonum" ~ "platynini",
      is.na(tribe) & genus == "orocrambus" ~ "crambini",
      TRUE ~ tribe
    ), 
    
    subfamily = case_when(
      is.na(subfamily) & tribe == "boarmiini" ~ "ennominae",
      is.na(subfamily) & tribe == "xanthorhoini" ~ "larentiinae",
      is.na(subfamily) & tribe == "crambini" ~ "crambinae",
      is.na(subfamily) & tribe == "liparetrini" ~ "melolonthinae",
      is.na(subfamily) & genus == "scopariinae" ~ "crambinae",
      is.na(subfamily) & tribe == "forficulini" ~ "forficulinae",
      is.na(subfamily) & tribe == "aphodiini" ~ "aphodiinae",
      is.na(subfamily) & tribe == "archipini" ~ "tortricinae",
      is.na(subfamily) & tribe == "rhipidocerini" ~ "prioninae",
      is.na(subfamily) & tribe == "platynini" ~ "platyninae",
      is.na(subfamily) & tribe == "crambini" ~ "crambinae",
      
      TRUE ~ subfamily
    ),
    
    family = case_when(                                                           
      is.na(family) & subfamily == "ennominae" ~ "geometridae",                    
      is.na(family) & subfamily == "larentiinae" ~ "geometridae",
      is.na(family) & subfamily == "crambinae"~ "crambidae",
      is.na(family) & subfamily == "melolonthinae"~ "scarabaeidae",
      is.na(family) & subfamily == "forficulinae" ~"forficulidae",
      is.na(family) & tribe == "platyptiliini" ~ "pterophoridae",
      is.na(family) & genus == "eudonia" ~ "crambidae",
      is.na(family) & subfamily == "aphodiinae" ~ "scarabaeidae",
      is.na(family) & genus == "hygraula" ~ "crambidae",
      is.na(family) & subfamily == "tortricinae" ~ "tortricidae",
      is.na(family) & genus == "chloroclystis" ~ "geometridae",
      is.na(family) & genus == "Wisiena" ~ "hepialidae",   #Wisiena spelled differently in pan trap sheet
      is.na(family) & genus == "netelia" ~ "ichneumonidae",
      is.na(family) & genus == "hydriomena" ~ "geometridae",
      is.na(family) & genus == "xanthorhoe" ~ "geometridae",
      is.na(family) & genus == "agonochelia" ~ "carabidae",
      is.na(family) & genus ==  "barea" ~ "oecophoridae",
      is.na(family) & genus == "helastia" ~ "geometridae",
      is.na(family) & genus == "prionoplus" ~ "cerambycidae",
      is.na(family) & genus == "cartodere" ~ "latridiidae",
      is.na(family) & genus == "cydia" ~ "tortricidae",
      is.na(family) & genus == "epiphyas" ~ "tortricidae",
      is.na(family) & genus == "homodotis" ~"geometridae",
      is.na(family) & genus == "amblyptilia" ~ "pterophoridae",
      is.na(family) & genus == "ichneutica" ~ "noctuidae",
      is.na(family) & tribe == "lebiini" ~ "carabidae",
      is.na(family) & genus == "monocrepidius" ~ "elateridae",
      is.na(family) & subfamily == "platyninae" ~ "carabidae",
      is.na(family) & genus == "tebenna" ~ "choreutidae",
      is.na(family) & genus == "uresiphita" ~ "crambidae",
      is.na(family) & genus == "capua" ~ "tortricidae",
    
      
      TRUE ~ family                                                               
    ), 
    
        superorder = case_when(
      order %in% c("coleoptera", "lepidoptera", "diptera", "hymenoptera") ~ "endopterygota",
      order %in% c("opiliones") ~ "parasitiformes",
      order %in% c("neuroptera") ~ "neuropterida",
      order %in% c("hemiptera") ~ "codylognatha",
      order %in% c("orthoptera") ~ "orthopterida",
      TRUE ~ superorder
    ),
  )



# standardise lower cases
light <- light %>%
  mutate(
    order = ifelse(order %in% c("Coleoptera", "Hymenoptera", "Lepidoptera", "Dermaptera", "Diptera", "Trichoptera"), tolower(order), order))

light <- light %>%
  mutate(
    species = ifelse(species %in% c("Epyaxa rosearia", "Orocrambus flexuosellus", "Eudonia submarginalis", "Acrossidius tasmaniae", "Agonochelia antipodium", 
                                    "Chloroclystis inductata", "Cydia succedana", "Epiphyas postivittana", "Barea exarcha", "Eudonia leptalaea", "Forficula auricularia",
                                    "Helastia corcularia", "Homodotis megapilata", "Cartodere bifasciata", "Hydriomena deltoidata", "Prionoplus reticularis",
                                    "Hygraula nitens", "Ichneutica atristriga", "Ichneutica mutans", "Ichneutica plena", "Monocrepidius exsul", "Notagonum submetallicum",
                                    "Netelia ephippiata", "Orocrambus ramosellus", "Tebenna micalis", "Uresiphita maorialis", "Xanthorhoe semifissata"), tolower(species), species))



# add LTU column #
light <- light %>%
  mutate(across(c(phylum, class, superorder, order, family, subfamily, tribe, genus, species),
                ~ na_if(trimws(as.character(.x)), ""))) %>%
  mutate(
    LTU = coalesce(species, genus, tribe, subfamily, family, order, superorder, class, phylum),
    LTU_rank = case_when(
      !is.na(species)    ~ "species",
      !is.na(genus)      ~ "genus",
      !is.na(tribe)      ~ "tribe",
      !is.na(subfamily)  ~ "subfamily",
      !is.na(family)     ~ "family",
      !is.na(order)      ~ "order",
      !is.na(superorder) ~ "superorder",
      !is.na(class)      ~ "class",
      !is.na(phylum)     ~ "phylum",
      TRUE ~ "unidentified"
    )
  )

# Quick check: how many individuals landed at each rank
light %>% count(LTU_rank, sort = TRUE)

###### Pitfall Trap Cleaning ######

## Transform pitfall to long format ##

pitfall <- pitfall %>%
  mutate(across(
    -c("site_name", "farm", "region", "trap_type", "habitat_type", "site_number"),  # keep these as-is
    ~ suppressWarnings(as.numeric(.))
  ))

long_pitfall <- pitfall %>%
  tidyr::pivot_longer(
    cols = -c("site_name", "farm", "region", "trap_type", "habitat_type", "site_number"),
    names_to = "invert_type",
    values_to = "abundance"
  )

long_pitfall <- long_pitfall %>%
  mutate(
    phylum = if(! "phylum" %in% names(.)) NA else phylum,
    class = if (! "class" %in% names(.)) NA else class,
    superorder = if (! "superorder" %in% names(.)) NA else superorder,
    order = if (!"order" %in% names(.)) NA else order,
    family = if (!"family" %in% names(.)) NA else family,
    subfamily = if (! "subfamily" %in% names(.)) NA else subfamily,
    tribe = if (!"tribe" %in% names(.)) NA else tribe,
    genus = if (!"genus" %in% names(.)) NA else genus
  ) %>%
  relocate(phylum, .after = "habitat_type") %>%
  relocate(class, .after = phylum) %>%
  relocate(superorder, .after = class) %>%
  relocate(order, .after = superorder) %>%
  relocate(family, .after = order) %>%
  relocate(subfamily, .after = family)%>%
  relocate(tribe, .after = subfamily) %>%
  relocate(genus, .after = tribe)


long_pitfall <- long_pitfall %>%                             # Renaming "invert type" to species
  rename(species = invert_type)

### Moving values from "species" into their correct taxonomic group columns ###

## Correcting Spelling Errors ##

# Correcting Staphylininae to Staphylinidae #
long_pitfall <- long_pitfall %>%
  mutate(
    family = str_replace_all(family, c(
      "staphylininae" = "staphylinidae")))

# Correcting Curculionoidea to Curculionidae"
long_pitfall <- long_pitfall %>%
  mutate(
    species = str_replace_all(species, c(
      "curculionoidea" = "curculionidae")))

# Correcting Listronotus.boneriensis to Listronotus.bonariensis #
long_pitfall <- long_pitfall %>%
  mutate(
    species = str_replace_all(species, c(
      "listronotus.boneriensis" = "listronotus.bonariensis")))

# Correcting Lycosideae to Lycosidae #
long_pitfall <- long_pitfall %>%
  mutate(
    species = str_replace_all(species, c(
      "lycosideae" = "lycosidae")))

# Correcting Amphipod to Amphipoda #
long_pitfall <- long_pitfall %>%
  mutate(
    species = str_replace_all(species, c(
      "amphipod" = "amphipoda")))

# Correcting Assian_bug -> Stenolemus fraterculus (Assassin Bug) #
long_pitfall <- long_pitfall %>%
  mutate(
    species = str_replace_all(species, c(
      "assian_bug" = "stenolemus_fraterculus")))

# Correcting milipede to diplopoda #
long_pitfall <- long_pitfall %>%
  mutate(
    species = str_replace_all(species, c(
      "millipede" = "diplopoda")))

# Correcting "Sciarodia" to "Sciaridae" #
long_pitfall <- long_pitfall %>%
  mutate(
    species = str_replace_all(species, c(
      "sciarodia" = "sciaridae")))

# Correcting 	Pleioplectron_simplex...61 and Pleioplectron_simplex...108 to Pleioplectron simplex #
long_pitfall <- long_pitfall %>%
  mutate(
    species = str_replace_all(species, c(
      "pleioplectron_simplex...61" = "pleioplectron simplex")))

long_pitfall <- long_pitfall %>%
  mutate(
    species = str_replace_all(species, c(
      "pleioplectron_simplex...108" = "pleioplectron simplex")))

# Correcting slater to Porcellio scaber
long_pitfall <- long_pitfall %>%
  mutate(
    species = str_replace_all(species, c(
      "slater" = "porcellio_scaber")))




## Moving values to order based on their character strings ##
long_pitfall <- long_pitfall %>%
  mutate(
    order = ifelse(species %in% c("coleoptera", "julida", "araneae", "orthoptera", "diptera", "hymenoptera", "lepidoptera", "opiliones", "lithobiomorpha", "stylommatophora", "neuroptera", "hemiptera", "amphipoda", "dermaptera", "isopoda", "thysanoptera"), species, order),     # Move selected values
    species = ifelse(species %in% c("coleoptera", "julida", "araneae", "orthoptera", "diptera", "hymenoptera", "lepidoptera", "opiliones", "lithobiomorpha", "stylommatophora", "neuroptera", "hemiptera", "amphipoda", "dermaptera", "isopoda", "thysanoptera"), NA_character_, species)     # Replace with "NA"
  )

# Moving values to family #
long_pitfall <- long_pitfall %>%
  mutate(
    family = ifelse(species %in% c("carabidae", "talitridae", "sciaridae", "miridae", "cicadellidae", "aphidae", "tetragnathidae", "gnphosidae", "theridiidae", "salticidae", "lycosidae",  "anthicidae", "cerambycidae", "curculionidae", "latridiidae", "lynphiidae", "chrysopidae", "reduviidae", "henicopidae", "ichneumonioidea", "tineidae", "muscidae", "proctotrupidae"), species, family),  # Move selected values to family
    species = ifelse(species %in% c("carabidae", "talitridae", "sciaridae", "miridae", "cicadellidae", "aphidae", "tetragnathidae", "gnphosidae", "theridiidae", "salticidae", "lycosidae",  "anthicidae", "cerambycidae", "curculionidae", "latridiidae", "lynphiidae", "chrysopidae", "reduviidae", "henicopidae", "ichneumonioidea", "tineidae", "muscidae", "proctotrupidae"), NA_character_, species))    # Replace with "NA" 


# Moving values to subfamily #
long_pitfall <- long_pitfall %>%
  mutate(
    subfamily = ifelse(species %in% c("harpalinae", "deltocephalinae", "orsillinae", "staphylininae"), species, subfamily),
    species = ifelse(species %in% c("harpalinae", "deltocephalinae", "orsillinae", "staphylininae"), NA_character_, species)
  )

# Moving values to tribe #
long_pitfall <- long_pitfall %>% 
  mutate(
    tribe = ifelse(species %in% c("stenolophini", "pentagonicini", "epuraeini", "alysiini"), species, tribe),
    species = ifelse(species %in% c("stenolophini", "pentagonicini", "epuraeini", "alysiini"), NA_character_, species)
  )

# Moving values to genus #
long_pitfall <- long_pitfall %>%
  mutate(
    genus = ifelse(species %in% c("somatidia", "nuncia", "deroceras", "cotes", "algidia", "allotrochosina", "cambridgea","steatoda", "sidymella", "odontria", "sitona", "mecodema", "coccinella", "anoteropsis", "listronotus", "bobilla", "megaselia", "wiseana", "labarrus", "xylotoles", "chalepistes", "acrossidius", "lithobius", "orocrambus", "hemerobiidae"), species, genus), 
    species = ifelse(species %in% c("somatidia", "nuncia", "deroceras", "cotes", "algidia", "allotrochosina", "cambridgea","steatoda", "sidymella", "odontria", "sitona", "mecodema", "coccinella", "anoteropsis", "listronotus", "bobilla", "megaselia", "wiseana", "labarrus", "xylotoles", "chalepistes", "acrossidius", "lithobius", "orocrambus", "hemerobiidae"), NA_character_, species)
  )

# Moving values to phylum, class, and superorder #
long_pitfall <- long_pitfall %>%
  mutate(
    phylum = ifelse(species %in% c("annelid"), species, phylum),
    species = ifelse(species %in% c("annelid"), NA_character_, species)
  )

long_pitfall <- long_pitfall %>%
  mutate(
    class = ifelse(species %in% c("collembola", "diplopoda"), species, class),
    species = ifelse(species %in% c("collembola", "diplopoda"), NA_character_, species)
  )

long_pitfall <- long_pitfall %>%
  mutate(
    superorder = ifelse(species %in% c("Mite", "Mites"), species, superorder),
    species = ifelse(species %in% c("Mite", "Mites"), NA_character_, species)
  )

# Filling the higher taxonomic cells #
long_pitfall <- long_pitfall %>%
  mutate(phylum = coalesce(phylum, "arthropoda"))  # filling all the NAs in with arthropoda


long_pitfall <- long_pitfall %>%
  mutate(phylum = recode(phylum, "annelid" = "annelida")) # editing annelid to be annelida

long_pitfall <- long_pitfall %>%
  mutate(
    genus = case_when(
      is.na(genus) & species == "coccinella_undecimpunctata" ~ "coccinella",
      is.na(genus) & species == "cartodere_bifasciata" ~ "cartodere",
      is.na(genus) & species == "peris_rapae" ~ "pieris",                          # peris_rapae is spelled wrong, it should be pieris_rapae
      is.na(genus) & species == "oponga_omoscopa" ~ "oponga",
      is.na(genus) & species == "notagonum_submetallicum" ~ "notagonum",
      is.na(genus) & species == "anisodactylus_biontatus" ~ "anisodactylus",
      is.na(genus) & species == "harpalus_affinis" ~ "harpalus",
      is.na(genus) & species == "mecodema_moniliferum" ~ "mecodema",
      is.na(genus) & species == "sitona_lepidus" ~ "sitona",
      is.na(genus) & species == "labarrus_lividus" ~ "labarrus",
      is.na(genus) & species == "monocrepidius_exsul" ~ "monocrepidius",
      is.na(genus) & species == "epitimetes_lutosus" ~"epitimetes",
      is.na(genus) & species == "hylastes_ater" ~ "hylastes",
      is.na(genus) & species == "otiorhynchus_rugosostriatus" ~ "otiorhynchus",
      is.na(genus) & species == "otiorhynchus_ovatus" ~ "otiorhynchus",
      is.na(genus) & species == "pittosporobius_crassus" ~ "pittosporobius",
      is.na(genus) & species == "listronotus.bonariensis" ~ "listronotus",
      is.na(genus) & species == "acrossidius_tasmaniae" ~ "acrossidius",
      is.na(genus) & species == "naupactus_leucoloma" ~ "naupactus",
      is.na(genus) & species == "allotrochosina_schauinsladi" ~ "allotrochosina",
      is.na(genus) & species == "bobilla_nigrova" ~ "bobilla",
      is.na(genus) & species == "forficula_dentata" ~ "forficula",
      is.na(genus) & species == "stenolemus_fraterculus" ~ "stenolemus",
      is.na(genus) & species == "lithobius_forticatus" ~ "lithobius",
      is.na(genus) & species == "micromus_tasmaniae" ~ "micromus",
      is.na(genus) & species == "pleioplectron_simplex" ~ "pleioplectron",
      is.na(genus) & species == "odiaglyptus biformis" ~ "odiaglyptus",
      is.na(genus) & species == "nyctemera_annulata" ~ "nyctemera",
      is.na(genus) & species == "phalangium_opilio" ~ "phalangium",
      is.na(genus) & species == "nelima_doriae" ~ "nelima",
      is.na(genus) & species == "ophyiulus_pilosus" ~ "ophyiulus",
      is.na(genus) & species == "porcellio scaber" ~ "porcellio",
      TRUE ~ genus
    ),
    
    tribe = case_when(
      is.na(tribe) & genus == "coccinella" ~ "coccinellini",
      is.na(tribe) & genus == "sitona" ~ "sitonini",
      is.na(tribe) & genus == "cartodere" ~ "cartoderini",
      is.na(tribe) & genus == "pieris" ~ "pierini",
      is.na(tribe) & genus == "bobilla" ~ "nemobiini",
      is.na(tribe) & genus == "notagonum" ~ "platynini",
      is.na(tribe) & genus == "anisodactylus" ~ "harpalini",
      is.na(tribe) & genus == "harpalus" ~ "harpalini",
      is.na(tribe) & genus == "mecodema" ~ "broscini",
      is.na(tribe) & genus == "somatidia" ~ "parmenini",
      is.na(tribe) & genus == "labarrus" ~ "aphodiini",
      is.na(tribe) & genus == "xylotoles" ~ "dorcadiini",
      is.na(tribe) & genus == "chalepistes" ~ "tropiphorini",
      is.na(tribe) & genus == "epitimetes" ~ "otiorhynchini",
      is.na(tribe) & genus == "hylastes" ~ "hylastini",
      is.na(tribe) & genus == "otiorhynchus" ~ "otiorhynchini",
      is.na(tribe) & genus == "pittosporobius" ~ "eugnomini",
      is.na(tribe) & genus == "listronotus" ~ "listroderini",
      is.na(tribe) & genus == "acrossidius" ~ "aphodiini",
      is.na(tribe) & genus == "naupactus" ~ "naupactini",
      is.na(tribe) & genus == "odontria" ~ "liparetrini",
      is.na(tribe) & genus == "stenolemus" ~ "emesini",
      is.na(tribe) & genus == "pleioplectron" ~ "macropathini",
      is.na(tribe) & genus == "orocrambus" ~ "crambini",
      is.na(tribe) & genus == "ophyiulus" ~ "leptoiulini",
      is.na(tribe) & genus == "monocrepidius" ~ "oophorini",
      TRUE ~ tribe
    ), 
    
    subfamily = case_when(
      is.na(subfamily) & tribe == "coccinellini" ~ "coccinellinae",
      is.na(subfamily) & tribe == "sitonini" ~ "entiminae",
      is.na(subfamily) & tribe == "cartoderini" ~ "latridiinae",
      is.na(subfamily) & tribe == "pierini" ~"pierinae",
      is.na(subfamily) & genus == "oponga" ~ "hieroxestinae",
      is.na(subfamily) & tribe == "stenolophini" ~ "harpalinae",
      is.na(subfamily) & tribe == "pentagonicini" ~ "harpalinae",
      is.na(subfamily) & genus == "anoteropsis" ~ "artoriinae",
      is.na(subfamily) & tribe == "nemobiini" ~ "nemobiinae",
      is.na(subfamily) & genus == "megaselia" ~ "phorinae",
      is.na(subfamily) & tribe == "platynini" ~ "platyninae",
      is.na(subfamily) & tribe == "harpalini" ~ "harpalinae",
      is.na(subfamily) & tribe == "broscini" ~ "broscinae",
      is.na(subfamily) & tribe == "aphodiini" ~ "aphodiinae",
      is.na(subfamily) & genus == "oophorini" ~ "agrypninae",
      is.na(subfamily) & tribe == "dorcadiini" ~ "lamiinae",
      is.na(subfamily) & tribe == "tropiphorini" ~ "entiminae",
      is.na(subfamily) & tribe == "otiorhynchini" ~ "entiminae", 
      is.na(subfamily) & tribe == "hylastini" ~ "scolytinae",
      is.na(subfamily) & tribe == "eugnomini" ~ "curculioninae",
      is.na(subfamily) & tribe == "listroderini" ~ "cyclominae",
      is.na(subfamily) & tribe == "naupactini" ~ "entiminae",
      is.na(subfamily) & tribe == "liparetrini" ~ "melolonthinae",
      is.na(subfamily) & genus == "steatoda" ~ "latrodectinae",
      is.na(subfamily) & genus == "sidymella" ~ "stephanopinae",
      is.na(subfamily) & genus == "cambridgea" ~ "porteriinae",
      is.na(subfamily) & genus == "allotrochosina" ~ "venoniinae",
      is.na(subfamily) & genus == "algidia" ~ "triaenonychinae",
      is.na(subfamily) & tribe == "alysiini" ~ "alysiinae",
      is.na(subfamily) & genus == "cotes" ~ "lemodinae",
      is.na(subfamily) & genus == "deroceras" ~ "agriolimacinae",
      is.na(subfamily) & genus == "forficula" ~ "forficulinae",
      is.na(subfamily) & tribe == "emesini" ~ "emesinae",
      is.na(subfamily) & tribe == "macropathini" ~ "macropathinae",
      is.na(subfamily) & genus == "odiaglyptus" ~ "tetracneminae",
      is.na(subfamily) & genus == "nyctemera" ~ "arctiinae",
      is.na(subfamily) & tribe == "crambini" ~ "crambinae",
      is.na(subfamily) & genus == "phalangium" ~ "phalangiinae",
      is.na(subfamily) & genus == "nuncia" ~ "triaenonychinae",
      is.na(subfamily) & genus == "nelima" ~ "leiobuninae", 
      is.na(subfamily) & tribe == "leptoiulini" ~ "julinae",
      is.na(subfamily) & tribe == "epuraeini" ~ "epuraeinae",
      TRUE ~ subfamily
    ),
    
    family = case_when(                                                           
      is.na(family) & subfamily == "coccinellinae" ~ "coccidellidae",                    
      is.na(family) & subfamily == "entiminae" ~ "curculionidae",
      is.na(family) & subfamily == "latridiinae"~ "latridiidae",
      is.na(family) & subfamily == "harpalinae" ~ "carabidae",
      is.na(family) & subfamily == "pierinae" ~ "pieridae",
      is.na(family) & subfamily == "hieroxestinae" ~ "tineidae",
      is.na(family) & subfamily == "artoriinae" ~ "lycosidae",
      is.na(family) & subfamily == "nemobiinae" ~ "trigonidiidae",
      is.na(family) & subfamily == "phorinae" ~ "phoridae",
      is.na(family) & genus == "wiseana" ~ "hepialidae",
      is.na(family) & subfamily == "platyninae" ~ "carabidae",
      is.na(family) & subfamily == "broscinae" ~ "carabidae",
      is.na(family) & subfamily == "epuraeinae" ~ "nitidulidae",
      is.na(family) & tribe == "parmenini" ~ "cerambycidae",
      is.na(family) & subfamily == "aphodiinae" ~ "scarabaeidae",
      is.na(family) & subfamily == "agrypninae" ~ "elateridae",
      is.na(family) & subfamily == "lamiinae" ~ "cerambycidae",
      is.na(family) & subfamily == "scolytinae" ~ "curculionidae",
      is.na(family) & subfamily == "curculioninae" ~ "curculionidae",
      is.na(family) & subfamily == "cyclominae" ~ "curculionidae",
      is.na(family) & subfamily == "melolonthinae" ~ "scarabaeidae",
      is.na(family) & subfamily == "latrodectinae" ~ "theridiidae",
      is.na(family) & subfamily == "stephanopinae" ~ "thomisidae",
      is.na(family) & subfamily == "porteriinae" ~ "desidae",
      is.na(family) & subfamily == "venoniinae" ~ "lycosidae",
      is.na(family) & subfamily == "triaenonychinae" ~ "triaenonychidae",
      is.na(family) & subfamily == "alysiinae" ~ "braconidae",
      is.na(family) & subfamily == "lemodinae" ~ "anthicidae",
      is.na(family) & subfamily == "deltocephalinae" ~ "cicadellidae",
      is.na(family) & subfamily == "agriolimacinae" ~ "agriolimacidae",
      is.na(family) & subfamily == "forficulinae" ~ "forficulidae",
      is.na(family) & subfamily == "emesinae" ~ "reduviidae",
      is.na(family) & genus == "lithobius" ~ "lithobiidae",
      is.na(family) & genus == "micromus" ~ "hemerobiidae",
      is.na(family) & subfamily == "macropathinae" ~ "rhaphidophoridae",
      is.na(family) & subfamily == "tetracneminae" ~ "encyrtidae",
      is.na(family) & subfamily == "arctiinae" ~ "erebidae",
      is.na(family) & subfamily == "crambinae" ~ "crambidae",
      is.na(family) & subfamily == "orsillinae" ~ "lygaeidae",
      is.na(family) & subfamily == "phalangiinae" ~ "phalangiidae",
      is.na(family) & subfamily == "leiobuninae" ~ "sclerosomatidae",
      is.na(family) & subfamily == "julinae" ~ "julidae",
      is.na(family) & genus == "porcellio" ~ "porcellionidae",
      is.na(family) & subfamily == "staphylininae" ~ "staphylinidae",
      is.na(family) & genus == "monocrepidius" ~ "elateridae",
      TRUE ~ family                                                               
    ), 
    
    order = case_when(
      family %in% c("cerambycidae", "coccidellidae", "anthicidae", "curculionidae", "latridiidae", "carabidae", "staphylinidae", "nitidulidae", "scarabaeidae", "elateridae") ~ "coleoptera",
      family %in% c("pieridae", "tineidae", "hepialidae", "erebidae", "crambidae") ~ "lepidoptera",
      family %in% c("lycosidae","lynphiidae", "theridiidae", "thomisidae", "tetragnathidae", "gnphosidae", "salticidae", "desidae") ~ "araneae",
      family %in% c("trigonidiidae", "rhaphidophoridae") ~ "orthoptera",
      family %in% c("phoridae", "muscidae", "sciaridae") ~ "diptera",
      family %in% c("chrysopidae", "hemerobiidae") ~ "neuroptera",
      family %in% c("reduviidae", "aphidae", "cicadellidae", "miridae", "lygaeidae") ~ "hemiptera",
      family %in% c("triaenonychidae", "phalangiidae", "sclerosomatidae") ~ "opiliones",
      family %in% c("braconidae", "ichneumonioidea", "proctotrupidae", "encyrtidae") ~ "hymenoptera",
      family %in% c("agriolimacidae") ~ "stylommatophora",
      family %in% c("forficulidae") ~ "dermaptera",
      family %in% c("henicopidae", "lithobiidae") ~ "lithobiomorpha",
      family %in% c("talitridae") ~ "amphipoda",
      species %in% c("wingless_diptera", "unknown_diptera") ~ "diptera",
      family %in% c("julidae") ~ "julida",
      family %in% c("porcellionidae") ~ "isopoda",
      TRUE ~ order
    ),
    
    superorder = case_when(
      order %in% c("amphipoda") ~ "peracarida",
      order %in% c("coleoptera", "lepidoptera", "diptera", "hymenoptera") ~ "endopterygota",
      order %in% c("opiliones") ~ "parasitiformes",
      order %in% c("heuroptera") ~ "neuropterida",
      order %in% c("hemiptera") ~ "codylognatha",
      order %in% c("orthoptera") ~ "orthopterida",
      order %in% c("julida") ~ "juliformia",
      TRUE ~ superorder
    ),
    
    class = case_when(
      order %in% c("coleoptera", "lepidoptera", "orthoptera", "diptera", "neuroptera", "hemiptera", "hymenoptera", "dermaptera", "thysanoptera") ~ "insecta",
      order %in% c("araneae", "opiliones") ~ "arachnida",
      superorder %in% c("mite", "mites") ~ "arachnida",
      order %in% c("amphipoda", "isopoda") ~ "malacostraca",
      order %in% c("lithobiomorpha") ~ "chilopoda",
      order %in% c("stylommatophora") ~ "gastropoda",
      order %in% c("julida") ~ "diplopoda",
      TRUE ~ class
    ),
    
    phylum = case_when(
      order %in% c("stylommatophora") ~ "mollusca",
      TRUE ~ phylum
    )
  )

# add LTU column #
long_pitfall <- long_pitfall %>%
  mutate(across(c(phylum, class, superorder, order, family, subfamily, tribe, genus, species),
                ~ na_if(trimws(as.character(.x)), ""))) %>%
  mutate(
    LTU = coalesce(species, genus, tribe, subfamily, family, order, superorder, class, phylum),
    LTU_rank = case_when(
      !is.na(species)    ~ "species",
      !is.na(genus)      ~ "genus",
      !is.na(tribe)      ~ "tribe",
      !is.na(subfamily)  ~ "subfamily",
      !is.na(family)     ~ "family",
      !is.na(order)      ~ "order",
      !is.na(superorder) ~ "superorder",
      !is.na(class)      ~ "class",
      !is.na(phylum)     ~ "phylum",
      TRUE ~ "unidentified"
    )
  )

# Quick check: how many individuals landed at each rank
long_pitfall %>% count(LTU_rank, sort = TRUE)


#### Save cleaned data ####
## Save light, long_pan, and long_pitfall into .xlsx files ####
my_list <- list(
  long_pitfall = long_pitfall,
  long_pan = long_pan,
  light = light
)

write_xlsx(my_list, "/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets/Inverts_Data_R_Version.xlsx")

#### Add in hedgerow data ####

## Read in each sheet seperately - not sure if I actually need ot have the master in here ##
long_pitfall <- read_excel('/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets/Inverts_Data_R_Version.xlsx', sheet = "long_pitfall")
light <- read_excel('/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets/Inverts_Data_R_Version.xlsx', sheet = "light")
long_pan <- read_excel('/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets/Inverts_Data_R_Version.xlsx', sheet = "long_pan")

# Convert to tibbles #
long_pitfall<-as_tibble(long_pitfall)
long_pitfall

light<-as_tibble(light)
light

long_pan<-as_tibble(long_pan)
long_pan

hedge_data<-read.csv('/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets/Hedgerows_Inverts.csv')
head(hedge_data)

hedge_data <- as_tibble(hedge_data)


long_pan %>%
  select(farm, habitat_type) %>%
  distinct() %>%
  arrange(farm, habitat_type) %>%
  print(n = 50)



#### Creating columns and calculating mean hedgerow heights ####
hedge_data <- hedge_data %>%
  mutate(                                                               # mutate() is used to add new columns or modify existing ones
    mean_height = rowMeans(                                             # creates new column called mean_height, rowMeans calculates the mean across columns for each row 
      select(., height_at_0m, height_at_25m, height_at_50m),            # select() picks specific columns from the tibble, "." refers to the data coming from hedge_tibble (the data frame for the call to focus on?)
      na.rm = TRUE))                                                    # na.rm = TRUE ignores any missing or NA values when calculating the mean, if "na.rm = FALSE" and a value was "NA", the resulting mean would be "NA"

# Creating columns and calculating mean canopy layers
hedge_data <- hedge_data %>%
  mutate(
    mean_canopy_layers = rowMeans(
      select(., vert_layers_0, vert_layers_25, vert_layers_50),
      na.rm = TRUE
    )
  )

# Prepping data sets for join - changing the names in 
hedge_data <- hedge_data%>% 
  dplyr::rename(
    habitat_type = Type_of_Hedgerow,
    farm = Farm                                                      # new_name = old_name pattern
  ) %>%
  dplyr::mutate(
    habitat_type = case_when(                                         # changes values conditionally
      habitat_type == "native" ~ "Native",
      habitat_type == "nonnative" ~ "NonNative",
      habitat_type == 'mix' ~ "Mix",
      TRUE ~ habitat_type                                             # keep all other values unchanged
    )
  )




# Join mean and mean canopy layers to each invert tibble

# pitfall
pitfall_hedge_data <- long_pitfall %>%
  left_join(
    hedge_data %>%
      select(farm, habitat_type, mean_height, mean_canopy_layers),    # selects four columns from hedge_tibble, creates a smaller version of hedge tibble containing only those variables
    by = c("farm", "habitat_type"),                                                                          # then joins long_pitfall to the smaller version of hedge_tibble, matches rows where Farm and Habitat_Type are the same in both tibbles
    relationship = "many-to-many"                                                                            # tells R that its fine that there are multiple rows in long_pitfall that match each row in hedge_tibble
  )

# Convert bird_hedge_data back to a tibble
pitfall_hedge_data <- as_tibble(pitfall_hedge_data)

# Add values to fill NAs in the fence and field habitat types in mean_height and mean_canopy layers

# Filling in values for fence and field heights #
pitfall_hedge_data <- pitfall_hedge_data %>%
  mutate(
    mean_height = case_when(
      habitat_type == "Fence" & is.na(mean_height) ~ 1,
      habitat_type == "Field" & is.na(mean_height) ~ 0.72, 
      TRUE ~ mean_height
    )
  )

# Filling in values for fence and field canopy layers
pitfall_hedge_data <- pitfall_hedge_data %>%
  mutate(
    mean_canopy_layers = case_when(
      habitat_type == "Fence" & is.na(mean_canopy_layers) ~ 0.5,
      habitat_type == "Field" & is.na(mean_canopy_layers) ~ 0.1,
      TRUE ~ mean_canopy_layers
    )
  )


# Export the dataset as a csv for backup
write.csv(pitfall_hedge_data, "~/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Code/Chapter 2/Invertebrates_2024/Invertebrates_2024/pitfall_hedge_data.csv")



# pan
pan_hedge_data <- long_pan %>%
  left_join(
    hedge_data %>%
      select(farm, habitat_type, mean_height, mean_canopy_layers),    
    by = c("farm", "habitat_type"),                                                                          
    relationship = "many-to-many"                                                                            
  )

# Convert bird_hedge_data back to a tibble
pan_hedge_data <- as_tibble(pan_hedge_data)

# Add values to fill NAs in the fence and field habitat types in mean_height and mean_canopy layers

# Filling in values for fence and field heights #
pan_hedge_data <- pan_hedge_data %>%
  mutate(
    mean_height = case_when(
      habitat_type == "Fence" & is.na(mean_height) ~ 1,
      habitat_type == "Field" & is.na(mean_height) ~ 0.72, 
      TRUE ~ mean_height
    )
  )

# Filling in values for fence and field canopy layers
pan_hedge_data <- pan_hedge_data %>%
  mutate(
    mean_canopy_layers = case_when(
      habitat_type == "Fence" & is.na(mean_canopy_layers) ~ 0.5,
      habitat_type == "Field" & is.na(mean_canopy_layers) ~ 0.1,
      TRUE ~ mean_canopy_layers
    )
  )


# Export the dataset as a csv for backup
write.csv(pan_hedge_data, "~/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Code/Chapter 2/Invertebrates_2024/Invertebrates_2024/pan_hedge_data.csv")

# light
light_hedge_data <- light %>%
  left_join(
    hedge_data %>%
      select(farm, habitat_type, mean_height, mean_canopy_layers),    
    by = c("farm", "habitat_type"),                                                                          
    relationship = "many-to-many"                                                                            
  )

# Convert bird_hedge_data back to a tibble
light_hedge_data <- as_tibble(light_hedge_data)

# Add values to fill NAs in the fence and field habitat types in mean_height and mean_canopy layers

# Filling in values for fence and field heights #
light_hedge_data <- light_hedge_data %>%
  mutate(
    mean_height = case_when(
      habitat_type == "Fence" & is.na(mean_height) ~ 1,
      habitat_type == "Field" & is.na(mean_height) ~ 0.72, 
      TRUE ~ mean_height
    )
  )

# Filling in values for fence and field canopy layers
light_hedge_data <- light_hedge_data %>%
  mutate(
    mean_canopy_layers = case_when(
      habitat_type == "Fence" & is.na(mean_canopy_layers) ~ 0.5,
      habitat_type == "Field" & is.na(mean_canopy_layers) ~ 0.1,
      TRUE ~ mean_canopy_layers
    )
  )


# Export the dataset as a csv for backup
write.csv(light_hedge_data, "~/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Code/Chapter 2/Invertebrates_2024/Invertebrates_2024/light_hedge_data.csv")

#### building farm x location x LTU matrices and aggregating categories - pitfall ####
# One row per sample, one column per LTU, counts in cells

# long dataset with hedgerow metrics
long_pitfall <- read.csv("~/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Code/Chapter 2/Invertebrates_2024/Invertebrates_2024/pitfall_hedge_data.csv")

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

pitfall_matrix <- build_matrix(pitfall_hedge_data)

# save as csv
# Export the dataset as a csv for backup
#cd "/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Code/Chapter 2/Invertebrates_2024/Invertebrates_2024"write.csv(pitfall_matrix, "~/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Code/Chapter 2/Invertebrates_2024/Invertebrates_2024/pitfall_matrix.csv")


###############################################################################################
# Pitfall data audit
# Run AFTER the cleaning script (through the line that builds pitfall_matrix), so that
# hedge_data, pitfall_hedge_data and pitfall_matrix are in memory.
# Nothing here modifies your data; it only prints checks.
###############################################################################################

library(dplyr)
library(tidyr)
library(readxl)
library(janitor)
library(stringr)

data_dir <- "/Users/marybufordturnage/Library/CloudStorage/OneDrive-UniversityofCanterbury 2/PhD_General/Data/Data Spreadsheets/Chapter 2/Invert_Spreadsheets"
raw_file   <- file.path(data_dir, "Inverts_2024.xlsx")
clean_file <- file.path(data_dir, "Inverts_Data_R_Version.xlsx")

id_cols       <- c("site_name", "farm", "region", "trap_type", "habitat_type", "site_number")
tax_cols      <- c("phylum", "class", "superorder", "order", "family",
                   "subfamily", "tribe", "genus", "species")
habitat_types <- c("Native", "NonNative", "Field", "Fence")   # same as in build_matrix()

# Fresh copy of the cleaned long data (the cleaning script overwrites long_pitfall later on)
lp <- read_excel(clean_file, sheet = "long_pitfall")

# ---------------------------------------------------------------------------------------------
# CHECK 1: Do the grand totals agree at every step?
# raw sheet -> long_pitfall -> after hedge join -> matrix. They should all be equal.
# ---------------------------------------------------------------------------------------------
raw_txt <- read_excel(raw_file, sheet = "Pitfall_Traps_Original", col_types = "text") %>%
  clean_names()

raw_total <- raw_txt %>%
  select(-any_of(id_cols)) %>%
  mutate(across(everything(), ~ suppressWarnings(as.numeric(.x)))) %>%
  as.matrix() %>% sum(na.rm = TRUE)

matrix_total <- pitfall_matrix %>%
  select(-farm, -habitat_type) %>%
  as.matrix() %>% sum(na.rm = TRUE)

cat("\n==== CHECK 1: grand totals (should all match) ====\n")
print(tibble(
  step  = c("raw sheet", "long_pitfall", "pitfall_hedge_data (after join)", "pitfall_matrix"),
  total = c(raw_total,
            sum(lp$abundance, na.rm = TRUE),
            sum(pitfall_hedge_data$abundance, na.rm = TRUE),
            matrix_total)
)) # looks like they do all match

cat("Rows in long_pitfall:", nrow(lp),
    "| rows after hedge join:", nrow(pitfall_hedge_data),
    "(a bigger number after the join means rows were duplicated)\n") # looks like they are the same

# ---------------------------------------------------------------------------------------------
# CHECK 2: Does hedge_data have more than one row per farm x habitat_type?
# If so, the many-to-many join copies every invert row once per hedge row -> double counting.
# ---------------------------------------------------------------------------------------------
cat("\n==== CHECK 2: hedge_data rows per farm x habitat_type (any n > 1 = double counting) ====\n")
print(hedge_data %>% count(farm, habitat_type) %>% filter(n > 1), n = Inf)

# it doesn't look like it

# ---------------------------------------------------------------------------------------------
# CHECK 3: Abundance in habitat types / farms that build_matrix() drops
# The scaffold only keeps Native, NonNative, Field, Fence. Anything else (Mix, typos,
# "Non-native", trailing spaces, NA farm) is silently left out of the matrix.
# ---------------------------------------------------------------------------------------------
cat("\n==== CHECK 3: abundance that never reaches the matrix ====\n")
print(
  pitfall_hedge_data %>%
    filter(!habitat_type %in% habitat_types | is.na(farm)) %>%
    group_by(farm, habitat_type) %>%
    summarise(rows = n(), abundance = sum(abundance, na.rm = TRUE), .groups = "drop"),
  n = Inf
)

# ---------------------------------------------------------------------------------------------
# CHECK 4: Cells in the raw sheet that are not numbers
# as.numeric() inside suppressWarnings() turns these into NA, and they are lost as counts.
# ---------------------------------------------------------------------------------------------
cat("\n==== CHECK 4: non-numeric count cells in the raw sheet (these were lost) ====\n")
print(
  raw_txt %>%
    mutate(excel_row = row_number() + 1) %>%
    pivot_longer(-c(excel_row, any_of(id_cols)), names_to = "column", values_to = "value") %>%
    filter(!is.na(value), is.na(suppressWarnings(as.numeric(value)))) %>%
    select(excel_row, any_of(c("farm", "habitat_type")), column, value),
  n = Inf
)
# all good

cat("\nColumns that look like totals/notes (these would become fake LTUs):\n")
print(names(raw_txt)[str_detect(names(raw_txt), "total|note|comment|sum|^x\\d")])

# yes, anoteropsis - false positive becasue it has the word "note" in it lol

# note - there are tons of rows that have NA/blank abundances, checked with claude and learned this is from this line in my cleaning "pitfall[1:95, 6:50][is.na(pitfall[1:95, 6:50])] <- 0" which dictates which rows to fill with
# zero, but this will not affect the matrix since the code treats NA and O the same

# ---------------------------------------------------------------------------------------------
# CHECK 5: Names the cleaning code meant to fix but didn't
# clean_names() turns "Pleioplectron_simplex...61" into "pleioplectron_simplex_61",
# "Mite" into "mite", and spaces/dots into "_", so several fixes never match.
# ---------------------------------------------------------------------------------------------
cat("\n==== CHECK 5: leftover suspicious names (duplicates, capitals, spaces, dots) ====\n")
print(
  lp %>%
    filter(str_detect(LTU, "_\\d+$|\\.\\.\\.|[A-Z]| |\\.|aa$")) %>%
    group_by(LTU, LTU_rank) %>%
    summarise(abundance = sum(abundance, na.rm = TRUE), .groups = "drop"),
  n = Inf
)


cat("\nLTUs with no order assigned (taxonomy chain broke somewhere):\n")
print(
  lp %>%
    filter(abundance > 0, is.na(order),
           !LTU_rank %in% c("superorder", "class", "phylum")) %>%
    group_by(LTU, LTU_rank, genus, tribe, subfamily, family) %>%
    summarise(abundance = sum(abundance, na.rm = TRUE), .groups = "drop"),
  n = Inf
)
# 13 LTUs with no order assigned - #### start here with gnphosidae tomorrow - already fixed a few - get out all errors in these data sheets

# ---------------------------------------------------------------------------------------------
# CHECK 6: Trace one LTU from long data to matrix
# Searches the LTU AND every taxonomic column, partial match, ignoring case.
# ---------------------------------------------------------------------------------------------
trace_ltu <- function(pattern) {
  cat("\n==== TRACE:", pattern, "====\n")
  hits <- lp %>%
    filter(if_any(all_of(c(tax_cols, "LTU")),
                  ~ str_detect(coalesce(as.character(.x), ""), regex(pattern, ignore_case = TRUE))))
  
  cat("Rows in long_pitfall mentioning it:\n")
  print(hits %>%
          group_by(LTU, LTU_rank, species, genus, family) %>%
          summarise(rows = n(), nonzero_rows = sum(abundance > 0, na.rm = TRUE),
                    abundance = sum(abundance, na.rm = TRUE), .groups = "drop"))
  
  cat("\nBy farm x habitat in long_pitfall vs after join vs matrix:\n")
  ltus <- unique(hits$LTU)
  long_sum <- hits %>% group_by(farm, habitat_type, LTU) %>%
    summarise(long = sum(abundance, na.rm = TRUE), .groups = "drop")
  join_sum <- pitfall_hedge_data %>% filter(LTU %in% ltus) %>%
    group_by(farm, habitat_type, LTU) %>%
    summarise(after_join = sum(abundance, na.rm = TRUE), .groups = "drop")
  mat_sum <- pitfall_matrix %>%
    select(farm, habitat_type, any_of(ltus)) %>%
    pivot_longer(-c(farm, habitat_type), names_to = "LTU", values_to = "matrix")
  
  print(long_sum %>%
          full_join(join_sum, by = c("farm", "habitat_type", "LTU")) %>%
          full_join(mat_sum,  by = c("farm", "habitat_type", "LTU")) %>%
          filter(coalesce(long, 0) + coalesce(after_join, 0) + coalesce(matrix, 0) > 0) %>%
          mutate(mismatch = coalesce(long, 0) != coalesce(matrix, 0)),
        n = Inf)
}

trace_ltu("acrossid")   # partial match also catches "acrossidus" typos

# looks good - no acrossid mismatches, could/should check for others

# ---------------------------------------------------------------------------------------------
# CHECK 7: Parent-child LTU pairs (for your aggregation step later)
# e.g. "acrossidius" (genus) alongside "acrossidius_tasmaniae" (species)
# ---------------------------------------------------------------------------------------------
cat("\n==== CHECK 7: LTUs that are ancestors of other LTUs ====\n")
ltu_tab <- lp %>%
  filter(abundance > 0) %>%
  distinct(LTU, LTU_rank, genus, tribe, subfamily, family, order)

print(
  ltu_tab %>%
    pivot_longer(c(genus, tribe, subfamily, family, order),
                 names_to = "parent_rank", values_to = "parent") %>%
    filter(!is.na(parent), parent != LTU, parent %in% ltu_tab$LTU) %>%
    distinct(parent, parent_rank, child = LTU, child_rank = LTU_rank) %>%
    arrange(parent, child),
  n = Inf
)

# quite a few