## CCN Data Library ########
## contact: wolfejax@si.edu

## Hook script for Dataset: Deshar et al 2026

# load necessary libraries
library(tidyverse)
library(readxl)
library(lubridate)
library(leaflet)

# load in helper functions
source("scripts/1_data_formatting/curation_functions.R") # For curation
source("scripts/1_data_formatting/qa_functions.R") # For QAQC

## Read in data
raw_plants <- read_csv("data/primary_studies/Deshar_et_al_2026/original/Deshar_et_al_2026_forest_structure.csv")
raw_biomass <- read_csv("data/primary_studies/Deshar_et_al_2026/original/Deshar_et_al_2026_tree_biomass.csv")
# not synthesizing harvest data yet

## 1. Curation ####

## ...Plots ####
# plots <- raw_plants |> 
#   drop_na(latitude) |> 
#   removeEmptyCols() |>  
#   distinct(study_id, country_or_territory_id, site_id, plot_id, year, month, latitude, longitude, position_method, position_notes) |> 
#   mutate(habitat = "mangrove")

## ... Vegetation ####

plants <- raw_plants |> drop_na(latitude) |> 
  mutate(plot_id = paste(site_id, plot_id, sep = " "),
         habitat = "mangrove") |> 
  removeEmptyCols() |> select(-hl_cm)
  # select(-c(country_or_territory_id, year, month, latitude, longitude, position_method, position_notes, hl_cm))
  

## 2. QAQC ####

# Conducted for data release

# Check col and varnames
# testTableCols(table_names)
# testTableVars(table_names)
# testRequired(table_names)
# testConditional(table_names)

## 3. Study Citations ####

library(RefManageR)

deshar_bib <- ReadBib("data/primary_studies/Deshar_et_al_2026/original/Deshar_et_al_2026_associated_publications.bib") |> 
  as.data.frame() |> 
  mutate(study_id = "Deshar_et_al_2026", 
         bibliography_id = case_when(month == "Aug" ~ paste0(word(author, 2,2), "_et_al_", year, "_Aug"),
                                     T ~ paste0(word(author, 2,2), "_et_al_", year)),
         publication_type = "associated source")

data_bib <- as.data.frame(GetBibEntryWithDOI("10.25573/serc.33969121")) %>% 
  mutate(bibliography_id = "Deshar_et_al_2026_data", 
         study_id = "Deshar_et_al_2026", 
         publication_type = "primary dataset") %>% 
  remove_rownames() %>% 
  select(study_id, bibliography_id, publication_type, everything())

write_csv(bind_rows(deshar_bib, data_bib), "data/primary_studies/Deshar_et_al_2026/derivative/Deshar_et_al_2026_study_citations.csv") 

## 4. Write files ####

# Adjust the filepaths to output to the correct derivative folder
# write_excel_csv(plots, "data/primary_studies/Deshar_et_al_2026/derivative/Deshar_et_al_2026_plots.csv")
write_excel_csv(plants, "data/primary_studies/Deshar_et_al_2026/derivative/Deshar_et_al_2026_forest_structure.csv")

