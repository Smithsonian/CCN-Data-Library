## CCN Data Library ########
## contact: wolfejax@si.edu

## Hook script for Dataset: Ochoa et al 2026

# load necessary libraries
library(tidyverse)
library(readxl)
library(lubridate)
library(leaflet)

# load in helper functions
source("scripts/1_data_formatting/curation_functions.R") # For curation
source("scripts/1_data_formatting/qa_functions.R") # For QAQC

## Read in data
raw_plants <- read_csv("data/primary_studies/Ochoa_et_al_2026/original/Ochoa-Gómez_et_al_2026_forest_structure.csv")
raw_ds <- read_csv("data/primary_studies/Ochoa_et_al_2026/original/Ochoa-Gómez_et_al_2026_depthseries.csv")
raw_methods <- read_csv("data/primary_studies/Ochoa_et_al_2026/original/Ochoa-Gómez_et_al_2026_soil_methods.csv")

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
  removeEmptyCols() |> mutate(habitat = "mangrove")
# in the case that this info will live in a plot-level table
  # select(-c(year, month, day, state, estuary_or_basin_id, latitude, longitude, position_method)) 

## ... Soils ####

cores <- raw_ds |> 
  distinct(study_id, site_id, plot_id, core_id, year, month, day, latitude, longitude, position_method) |> 
  mutate(habitat = "mangrove")

depthseries <- raw_ds |> 
  select(-c(plot_id, year, month, day, latitude, longitude, position_method, fraction_carbonate))

methods <- raw_methods

## 2. QAQC ####

# Conducted for data release
testIDs(cores, plants, id_var = "site_id")

# Check col and varnames
# testTableCols(table_names)
# testTableVars(table_names)
# testRequired(table_names)
# testConditional(table_names)

## 3. Study Citations ####

library(RefManageR)

Ochoa_bib <- ReadBib("data/primary_studies/Ochoa_et_al_2026/original/Ochoa-Gómez_et_al_2026_associated_publications.bib") |> 
  as.data.frame() |> 
  rownames_to_column("bibliography_") |> 
  mutate(study_id = "Ochoa_et_al_2026",
         publication_type = "associated source")


data_bib <- as.data.frame(GetBibEntryWithDOI("10.25573/serc.32995916")) %>% 
  mutate(bibliography_id = "Ochoa_et_al_2026_data", 
         study_id = "Ochoa_et_al_2026", 
         publication_type = "primary dataset") %>% 
  remove_rownames() %>% 
  select(study_id, bibliography_id, publication_type, everything())

write_csv(bind_rows(Ochoa_bib, data_bib), "data/primary_studies/Ochoa_et_al_2026/derivative/Ochoa_et_al_2026_study_citations.csv") 

## 4. Write files ####

# Adjust the filepaths to output to the correct derivative folder
# write_excel_csv(plots, "data/primary_studies/Ochoa_et_al_2026/derivative/Ochoa_et_al_2026_plots.csv")
write_excel_csv(plants, "data/primary_studies/Ochoa_et_al_2026/derivative/Ochoa_et_al_2026_plants.csv")
write_excel_csv(depthseries, "data/primary_studies/Ochoa_et_al_2026/derivative/Ochoa_et_al_2026_depthseries.csv")
write_excel_csv(cores, "data/primary_studies/Ochoa_et_al_2026/derivative/Ochoa_et_al_2026_cores.csv")
write_excel_csv(methods, "data/primary_studies/Ochoa_et_al_2026/derivative/Ochoa_et_al_2026_methods.csv")

