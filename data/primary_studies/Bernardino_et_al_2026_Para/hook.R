## CCN Data Library ########
## contact: walkers3@si.edu

## Hook script for Dataset: Bernardino et al 2026 Para

# load necessary libraries
library(tidyverse)
library(readxl)
library(lubridate)
library(leaflet)

# load in helper functions
source("scripts/1_data_formatting/curation_functions.R") # For curation
source("scripts/1_data_formatting/qa_functions.R") # For QAQC

## Read in data
raw_plants <- read_csv("data/primary_studies/Bernardino_et_al_2026_Para/original/Bernardino_et_al_2026_Para_forest_structure.csv")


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
         habitat = "mangrove", 
         study_id = "Bernardino_et_al_2026_Para") |> 
  removeEmptyCols() 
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

Bernardino_Para_bib <- ReadBib("data/primary_studies/Bernardino_et_al_2026_Para/original/Bernardino_et_al_2026_Para_associated_publications.bib") |> 
  as.data.frame() |> 
  mutate(study_id = "Bernardino_et_al_2026_Para",
         bibliography_id = paste0(word(author, 3,3), "_et_al_", year),
         publication_type = "associated source") |>
  remove_rownames()

data_bib <- as.data.frame(GetBibEntryWithDOI("10.25573/serc.32084916")) %>% 
  mutate(bibliography_id = "Bernardino_et_al_2026_Para_data", 
         study_id = "Bernardino_et_al_2026_Para", 
         publication_type = "primary dataset") %>% 
  remove_rownames() %>% 
  select(study_id, bibliography_id, publication_type, everything())

write_csv(bind_rows(Bernardino_Para_bib, data_bib), "data/primary_studies/Bernardino_et_al_2026_Para/derivative/Bernardino_et_al_2026_Para_study_citations.csv") 

## 4. Write files ####

# Adjust the filepaths to output to the correct derivative folder
write_excel_csv(plants, "data/primary_studies/Bernardino_et_al_2026_Para/derivative/Bernardino_et_al_2026_Para_plants.csv")

