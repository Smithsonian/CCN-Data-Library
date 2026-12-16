## CCN Data Library ####

## Soil core data curation script for Adotey et al 2024
## contact: Rose Cheney, cheneyr@si.edu

# load necessary libraries
library(tidyverse)
library(readxl)
library(lubridate)
library(leaflet)

# load in helper functions
source("scripts/1_data_formatting/curation_functions.R") # For curation
source("scripts/1_data_formatting/qa_functions.R") # For QAQC


#assign study id
id <- "Adotey_et_al_2024"

## Read files ####

methods_raw <- read.csv("data/primary_studies/Adotey_et_al_2024/original/Adotey_et_al_2024_methods.csv")
depthseries_raw <- read.csv("data/primary_studies/Adotey_et_al_2024/original/Adotey_et_al_2024_depthseries.csv")

plot_summary_raw <- read.csv("data/primary_studies/Adotey_et_al_2024/original/Adotey_et_al_2024_plots.csv")
plant_raw <- read.csv("data/primary_studies/Adotey_et_al_2024/original/Adotey_et_al_2024_plants.csv")

## ... Curate methods ####
methods <- methods_raw
methods <- reorderColumns("methods", methods)


## ... Curate depthseries ####
depthseries <- depthseries_raw %>% 
  select(-salinity, -pH, -percent_sand, -percent_silt, -percent_clay, -plot_id) 

depthseries <- reorderColumns("depthseries", depthseries)

## ... Curate cores ####
#pull plot-level locations
coords <- plot_summary_raw %>% select(site_id, plot_id, plot_center_latitude, plot_center_longitude)

#curate cores
cores <- depthseries %>% 
  select(study_id, site_id, core_id) %>% distinct() %>% 
  mutate(plot_id = str_sub(core_id, end = -3),
         habitat = "mangrove",
         salinity_class = "mesohaline",
         salinity_method = "measurement",
         position_method = "other low resolution",
         position_notes = "position at plot-level",
         vegetation_class = "forested", #mangroves
         vegetation_method = "field observation") %>% 
  full_join(coords) %>% 
  rename(latitude = plot_center_latitude,
         longitude = plot_center_longitude) |> 
  select(study_id, site_id, core_id, plot_id, everything())

# cores <- reorderColumns("cores", cores)


#notes - include impacts table?
# Kakum forest - unprotected, fuel wood and other degradation
# Amanzule forest - protected lands 


## ... Curate impacts ####
# impacts <- cores %>% 
#   select(study_id, site_id, core_id) %>% 
#   mutate()


## ... Curate plots ####
# plots <- plot_summary_raw %>% 
#   mutate(plot_shape = "rectangular",
#          plot_area = "5000", # 125m x 40m  DOUBLE CHECK
#          field_or_manipulation_code = "field",
#          soil_core_present = "Yes")


## ... Curate plants ####
plants <- plant_raw %>% 
  full_join(plot_summary_raw) %>% 
  rename(condition_live_or_dead = alive_or_dead,
         latitude = plot_center_latitude, 
         longitude = plot_center_longitude,
         tree_height_m = height,
         tree_id = plant_id,
         dbh_cm = diameter) |> 
  mutate(species_code = paste(genus, species),
         plot_area_ha = plot_area/10000, 
         condition_live_or_dead = recode(condition_live_or_dead, "alive" = "live"),
         impact_class = ifelse(site_id == "Amanzule", "natural", "firewood extraction")) |> 
  select(-c(genus, species, diameter_flag, plot_area))
  

## Add allometric equations table
allometric_eq <- data.frame(study_id = "Adotey_et_al_2024",
                            location_description = "Ghana",
                            allometric_eq_id = paste("Adotey_et_al_2024", "equation", c(1:8), sep = "_"),
                            allometric_eq_formula = rep(c("Ac = W * f",
                                                      "Bc = W * f",
                                                      "Wtop = .251 * p * DBH^2.46",
                                                      "Wr = .199 * p^.899 * DBH^2.22",
                                                      "Oc = 100 * (A * Nfas * 0.003) / Dw",
                                                      "Sc = B * T * Oc",
                                                      "Tree Density = No. of trees of a species / 0.01 (ha)",
                                                      "TBA = Sum of the basal area for all tree species / Area of sampling plot (m2)"), 3),
                            genus = c(rep("Rhizophora", 8), rep("Avicennia", 8), rep("Langucularia", 8)),
                            species = c(rep("mangle", 8), rep("germinans", 8), rep("racemosa", 8)),
                            alive_or_dead = "alive",
                            above_or_belowground = c("above", "below", "above", "below", "below", "below", NA, NA),
                            height_min = .6,
                            height_max = 18,
                            source_citation = c("Kauffman, J.; Donato, D. Protocols for the measurement, monitoring and reporting of structure, biomass and carbon stocks in mangrove forests. In Center for International Forestry; CIFOR: Bogor, Indonesia, 2012; Available online: http://www.amazonico.org/speclab/SiteAssets/SitePages/Methods/Mangrove-biomass-CIFOR.pdf (accessed on 27 May 2018)",
                                                "Kauffman, J.; Donato, D. Protocols for the measurement, monitoring and reporting of structure, biomass and carbon stocks in mangrove forests. In Center for International Forestry; CIFOR: Bogor, Indonesia, 2012; Available online: http://www.amazonico.org/speclab/SiteAssets/SitePages/Methods/Mangrove-biomass-CIFOR.pdf (accessed on 27 May 2018)",
                                                "Komiyama, A.; Poungparn, S.; Kato, S. Common allometric equations for estimating the tree weight of mangroves. J. Trop. Ecol. 2005, 21, 471–477",
                                                "Komiyama, A.; Poungparn, S.; Kato, S. Common allometric equations for estimating the tree weight of mangroves. J. Trop. Ecol. 2005, 21, 471–477",
                                                "Nelson, D.W.; Sommers, L.E. A rapid and accurate method for estimating organic carbon in soil. Proc. Indiana Acad. Sci. 1975, 84, 456–562.",
                                                "Adotey J, Acheampong E, Aheto DW, Blay J. Carbon Stocks Assessment in a Disturbed and Undisturbed Mangrove Forest in Ghana. Sustainability. 2022; 14(19):12782. https://doi.org/10.3390/su141912782",
                                                "Adotey J, Acheampong E, Aheto DW, Blay J. Carbon Stocks Assessment in a Disturbed and Undisturbed Mangrove Forest in Ghana. Sustainability. 2022; 14(19):12782. https://doi.org/10.3390/su141912782",
                                                "Adotey J, Acheampong E, Aheto DW, Blay J. Carbon Stocks Assessment in a Disturbed and Undisturbed Mangrove Forest in Ghana. Sustainability. 2022; 14(19):12782. https://doi.org/10.3390/su141912782"))


## Write files ####
write_csv(cores, "data/primary_studies/Adotey_et_al_2024/derivative/Adotey_et_al_2024_cores.csv")
write_csv(depthseries, "data/primary_studies/Adotey_et_al_2024/derivative/Adotey_et_al_2024_depthseries.csv")
write_csv(methods, "data/primary_studies/Adotey_et_al_2024/derivative/Adotey_et_al_2024_methods.csv")
# write_csv(impacts, "data/primary_studies/Adotey_et_al_2024/derivative/Adotey_et_al_2024_impacts.csv")

#write_csv(plots, "data/primary_studies/Adotey_et_al_2024/derivative/Adotey_et_al_2024_plot_summary.csv")
write_csv(plants, "data/primary_studies/Adotey_et_al_2024/derivative/Adotey_et_al_2024_plants.csv")
#write_csv(allometric_eq, "data/primary_studies/Adotey_et_al_2024/derivative/Adotey_et_al_2024_allometric_eq.csv")


## 4. Bibliography ####

study_citation_data <- data.frame(study_id = id, 
                             bibliography_id = "Adotey_et_al_2024_data",
                             publication_type = "primary dataset",
                             bibtype = "Misc", 
                             title = "Dataset: Carbon Stock Assessment in the Kakum and Amanzule Estuary Mangrove Forests, Ghana",
                             author = "Joshua Adotey, Denis Worlanyo Aheto, John Blay, Emmanuel Acheampong",
                             doi = "10.25573/serc.25148561",
                             url = "https://doi.org/10.25573/serc.25148561.v1",
                             year = "2024")

study_citation_paper <- data.frame(study_id = id, 
                                   bibliography_id = "Adotey_et_al_2022_article",
                                   publication_type = "article",
                                   bibtype = "Misc", 
                                   title = "Carbon Stock Assessment in the Kakum and Amanzule Estuary Mangrove Forests, Ghana",
                                   author = "Joshua Adotey,Emmanuel Acheampong, Denis Worlanyo Aheto, and John Blay",
                                   doi = " https://doi.org/10.3390/su141912782",
                                   url = "https://www.mdpi.com/2071-1050/14/19/12782",
                                   journal = "Sustainability",
                                   year = "2022")

study_citations <- full_join(study_citation_data, study_citation_paper)

# WriteBib(as.BibEntry(study_citations), "data/primary_studies/Adotey_et_al_2024/derivative/Adotey_et_al_2024_study_citations.csv")
write_csv(study_citations, "data/primary_studies/Adotey_et_al_2024/derivative/Adotey_et_al_2024_study_citations.csv")

# link to bibtex guide
# https://www.bibtex.com/e/entry-types/
