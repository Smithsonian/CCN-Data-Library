## CCN Data Library ########
## contact: walkers3@si.edu

## Hook script for Dataset: Hanemann et al. 2026 


# load necessary libraries
library(tidyverse)
library(readxl)
library(lubridate)
library(leaflet)

# load in helper functions
source("scripts/1_data_formatting/curation_functions.R") # For curation
source("scripts/1_data_formatting/qa_functions.R") # For QAQC

## Read in data
raw_plants <- read_csv("data/primary_studies/Hanemann_et_al_2026/original/Hanemann_et_al_2026_forest_structure.csv")


## 1. Curation ####

## ...Plots ####
# plots <- raw_plants |> 
#   drop_na(latitude) |> 
#   removeEmptyCols() |>  
#   distinct(study_id, country_or_territory_id, site_id, plot_id, year, month, latitude, longitude, position_method, position_notes) |> 
#   mutate(habitat = "mangrove")

## ... Vegetation ####

plants <- raw_plants |> drop_na(latitude) |> 
  #mutate(plot_id = paste(site_id, plot_id, sep = " "),
         mutate(habitat = "mangrove") |> 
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

# Branoff_bib <- ReadBib("data/primary_studies/Branoff_2026/original/Branoff_2026_associated_publications.bib") |> 
#   as.data.frame() |> 
#   mutate(study_id = "Branoff_2026",
#          bibliography_id = paste0(word(author, 3,3), "_and_", word(author, 6,6), "_",year),
#          publication_type = "associated source") |>
#   remove_rownames()

data_bib <- as.data.frame(GetBibEntryWithDOI("10.25573/serc.32984075")) %>% 
  mutate(bibliography_id = "Hanemann_et_al_2026_data", 
         study_id = "Hanemann_et_al_2026", 
         publication_type = "primary dataset") %>% 
  remove_rownames() %>% 
  select(study_id, bibliography_id, publication_type, everything())

write_csv(data_bib, "data/primary_studies/Hanemann_et_al_2026/derivative/Hanemann_et_al_2026_study_citations.csv")

## 4. Write files ####

# Adjust the filepaths to output to the correct derivative folder
write_excel_csv(plants, "data/primary_studies/Hanemann_et_al_2026/derivative/Hanemann_et_al_2026_plants.csv")

