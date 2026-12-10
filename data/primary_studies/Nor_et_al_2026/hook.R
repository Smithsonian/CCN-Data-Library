## CCN Data Library ########
## contact: wolfejax@si.edu

## Hook script for Dataset: Nor et al 2026

# load necessary libraries
library(tidyverse)
library(readxl)
library(lubridate)
library(leaflet)

# load in helper functions
source("scripts/1_data_formatting/curation_functions.R") # For curation
source("scripts/1_data_formatting/qa_functions.R") # For QAQC

# create derivative folder if it doesn't exist
dir.create("data/primary_studies/Nor_et_al_2026/derivative", showWarnings = F)

## Read in data
raw_plants <- read_csv("data/primary_studies/Nor_et_al_2026/original/Nor_et_al_2026_forest_structure.csv")

## 1. Curation ####

## ... Vegetation ####

# still deciding whether to break things into plots here or after the synthesis
# plots <- raw_plants |>
#   drop_na(latitude) |>
#   removeEmptyCols() |>
#   select(-c(plot_area_ha:tree_notes)) |> 
#   distinct() |> 
#   mutate(habitat = "mangrove")

plants <- raw_plants |> 
  mutate(habitat = "mangrove")
# in the case that this info will live in a plot-level table
# select(-c(year, latitude, longitude, position_method, position_notes)) 


## 2. QAQC ####

# Conducted for data release
# testIDs(cores, plants, id_var = "site_id")

# Check col and varnames
# testTableCols(table_names)
# testTableVars(table_names)
# testRequired(table_names)
# testConditional(table_names)

## 3. Study Citations ####

library(RefManageR)

Nor_bib <- ReadBib("data/primary_studies/Nor_et_al_2026/original/Nor_et_al_2026_associated_publications.bib") |> 
  as.data.frame() |> 
  rownames_to_column("bibliography_") |> 
  mutate(study_id = "Nor_et_al_2026",
         publication_type = "associated source")

data_bib <- as.data.frame(GetBibEntryWithDOI("10.25573/serc.32690874")) %>% 
  mutate(bibliography_id = "Nor_et_al_2026_data", 
         study_id = "Nor_et_al_2026", 
         publication_type = "primary dataset") %>% 
  remove_rownames() %>% 
  select(study_id, bibliography_id, publication_type, everything())

write_csv(bind_rows(Nor_bib, data_bib), "data/primary_studies/Nor_et_al_2026/derivative/Nor_et_al_2026_study_citations.csv") 

## 4. Write files ####


# Adjust the filepaths to output to the correct derivative folder
# write_excel_csv(plots, "data/primary_studies/Nor_et_al_2026/derivative/Nor_et_al_2026_plots.csv")
write_excel_csv(plants, "data/primary_studies/Nor_et_al_2026/derivative/Nor_et_al_2026_plants.csv")

