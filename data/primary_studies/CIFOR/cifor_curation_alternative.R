## CIFOR data ingestion - alternative data format 
# contact: Rose Cheney , cheneyr@si.edu

library(dplyr)
library(tidyverse)
library(readxl)
library(parzer)
library(leaflet)
library(lubridate)
library(RefManageR)


#helper functions
source("scripts/1_data_formatting/curation_functions.R") # For curation
source("scripts/1_data_formatting/qa_functions.R") # For QAQC
source("scripts/1_data_formatting/cifor_utility_functions.R") # for CIFOR

#curate alternative format CIFOR data 
#skipped -- files in SWAMP data format

#create list/join all 
cifor_soil <- synthCIFOR(data_type = "soil") #sediment
cifor_veg <- synthCIFOR(data_type = "vegetation") #biomass and necromass 

#missing geographic coordinate sheets (brazil sites)
geo_brazil <- read_xlsx("data/primary_studies/CIFOR/original/Kauffman_2019_BocaGrande_soil/Geographic Coordinate for SWAMP dataset-Mangrove soil carbon-Brazil-2017.xlsx",2)

brazil_coords <- geo_brazil %>% 
  dplyr::rename(subplot_id = `Sub-Plot`) %>% 
  mutate(latitude_brazil = parse_lat(Latitude),
         longitude_brazil = parse_lon(Longitude),
         site_id = case_when(Site == "Barreto" ~ "BAR",
                             Site == "Boca Grande" ~ "BOC",
                             Site == "Caete" ~ "CAET",
                             Site == "Furo Do Chato" ~ "FUR",
                             Site == "Furo Grande" ~ "FURO",
                             Site == "Mangue Sul" ~ "MAN",
                             Site == "Maruipe" ~ "MARU",
                             Site == "Sa˜o Caetano" ~ "CAE",
                             Site == 'Salina' ~ "SAL",
                             Site == "Marisma high" ~ "MARH",
                             Site == "Marisma medium" ~ "MARM",
                             Site == "Marisma low" ~ "MARL",
                             TRUE ~ NA),
         subplot_id = ifelse(No == 5, 5, subplot_id), # correct one mislabeled subplot
         Site = case_when(Site == "Marisma high" ~ "Marisma High",
                          Site == "Marisma medium" ~ "Marisma Medium",
                          Site == "Marisma low" ~ "Marisma Low",
                          TRUE ~ Site)) %>% 
  select(-c(No, Latitude, Longitude)) |> 
  # add_count(site_id, subplot_id) |>
  arrange(site_id, subplot_id)

## add missing lat long, taken from CIFOR metadata 
missing_site_position <- read_xlsx("data/primary_studies/CIFOR/missing_site_position.xlsx") %>% 
  distinct() |> 
  mutate(latitude = parse_lat(latitude),
         longitude = parse_lon(longitude))

missing_coords <- data.frame(site_id = "BER",
                             latitude = parse_lat("6 45 33.77 S"), 
                             longitude = parse_lon("110 32 45.54 E")) %>% 
  add_row(site_id = "TIM1",
          latitude = parse_lat("6 54 17.47 S"), 
          longitude = parse_lon("110 30 18.67 E")) %>% 
  add_row(site_id = "TIM2",
          latitude = parse_lat("6 54 17.47 S"), 
          longitude = parse_lon("110 30 18.67 E")) %>% 
  add_row(site_id = "MANG",
          latitude = -4.44888, 
          longitude = -37.78628) %>% 
  add_row(site_id = "REG",
          latitude = -4.47705, 
          longitude = -37.77948) %>% 
  bind_rows(missing_site_position) |> 
  mutate(position_method = "other low resolution",
         position_notes = "site-level coordinates") %>% 
  rename(site_latitude = latitude, site_longitude = longitude) 
  # add_row(site_id = "CIL", # no coordinates in the original data
  #         latitude = parse_lat(""), 
  #         longitude = parse_lon("")) %>%
# TIM and CA_ each have one row w/o coords

## Forest Structure ####

plant_coords <- cifor_veg %>% 
  rename(study_id = filename,
         site_id = `Site ID`, 
         plot_id = Plot, 
         subplot_id = `Sub-plot`, 
         latitude = Latitude, 
         longitude = Longitude, 
         dbh_cm = `DBH (cm)`,
         tree_id = `No ID`,
         species_code = `Species name (scientific)`,
         subplot_area_ha = `Sub-plot area (ha)`,
         plot_notes = notes) %>% 
  mutate(site_id = case_when(grepl("Maruipe", study_id) ~ "MARU", T ~ site_id)) %>% 
  left_join(brazil_coords) |> 
  left_join(missing_coords) |> 
  mutate(latitude = case_when(grepl("S|N", latitude) ~ parse_lat(latitude),
                              is.na(latitude) & !is.na(latitude_brazil) ~ latitude_brazil,
                              is.na(latitude) & !is.na(site_latitude) ~ site_latitude,
                              T ~ as.numeric(latitude)),
         longitude = case_when(grepl("W|E", longitude) ~ parse_lon(longitude), 
                               is.na(longitude) & !is.na(longitude_brazil) ~ longitude_brazil,
                               is.na(longitude) & !is.na(site_longitude) ~ site_longitude,
                               T ~ as.numeric(longitude)),
         year = case_when(grepl("-", `Data collection date (dd/mm/yyyy)`) ~ year(as.Date(`Data collection date (dd/mm/yyyy)`, format ="%Y-%m-%d")),
                          grepl("/", `Data collection date (dd/mm/yyyy)`) ~ year(as.Date(`Data collection date (dd/mm/yyyy)`,  format = "%d/%m/%Y")),
                          T ~ as.numeric(`Data collection date (dd/mm/yyyy)`)), # says there's NA coercion but all the years are there
         month = case_when(grepl("-", `Data collection date (dd/mm/yyyy)`) ~ month(as.Date(`Data collection date (dd/mm/yyyy)`, format ="%Y-%m-%d")),
                           grepl("/", `Data collection date (dd/mm/yyyy)`) ~ month(as.Date(`Data collection date (dd/mm/yyyy)`,  format = "%d/%m/%Y")),
                           T ~ NA),
         day = case_when(grepl("-", `Data collection date (dd/mm/yyyy)`) ~ day(as.Date(`Data collection date (dd/mm/yyyy)`, format ="%Y-%m-%d")),
                         grepl("/", `Data collection date (dd/mm/yyyy)`) ~ day(as.Date(`Data collection date (dd/mm/yyyy)`,  format = "%d/%m/%Y")),
                         T ~ NA))

plants <- plant_coords |>   
  mutate(study_id = gsub("_Data_Trees|Trees_dataset_", "", gsub(" |-", "_", study_id)),
         study_id = gsub("_Brazil|_Indonesia|_Senegal|_Vietnam|_Mangrove", "", study_id),
         study_id = recode(study_id, "SWAMP_Caet__2017" = "SWAMP_Caete_2017"),
         plot_id = paste0(site_id, "_", plot_id),
         subplot_id = paste0(plot_id, "_", subplot_id),

         dead_decay_class = case_when(`Status (live/1/2/3)` %in% c("1", "2", "3") ~ paste0("dc", `Status (live/1/2/3)`), T ~ NA),
         condition_live_or_dead = case_when(`Status (live/1/2/3)` %in% c("live", "L") ~ "live", 
                                            `Status (live/1/2/3)` %in% c("1", "2", "3", "D") ~ "dead",
                                            T ~ NA),
         dbh_cm = as.numeric(dbh_cm),
         subplot_area_ha = case_when(subplot_area_ha %in% c("Circular 2m diameter", "Circular 2m diamter") ~ (pi*2^2)/10000, # they mean radius, not diameter
                                     subplot_area_ha %in% c("Circular 7m diameter", "Circular 7m diamter") ~ (pi*7^2)/10000, 
                                     `Sub-plot design` == "Circular 7m diameter for trees >5cm DBH and 2m diameter for <5cm DBh" & dbh_cm >= 5 ~ (pi*7^2)/10000,
                                     `Sub-plot design` == "Circular 7m diameter for trees >5cm DBH and 2m diameter for <5cm DBh" & dbh_cm < 5 ~ (pi*2^2)/10000,
                                     # SWAMP Data-Trees-Bintuni Bay-West Papua-2018 Bintuni has incorrect plot area
                                     # they should probably be 10m radius, but there also might be some 2m radius as well
                                     study_id == "SWAMP Data-Trees-Bintuni Bay-West Papua-2018" & dbh_cm >= 5 ~ (pi*10^2)/10000, # CHECK WITH SIGIT
                                     study_id == "SWAMP Data-Trees-Bintuni Bay-West Papua-2018" & dbh_cm < 5 ~ (pi*2^2)/10000,
                                     T ~ round(as.numeric(subplot_area_ha), 5)),
         subplot_area_ha = case_when(is.na(subplot_area_ha) ~ (pi*7^2)/10000, T ~ subplot_area_ha), # all the Brazil Kauffman data in 2017/2016 was 7m radius
         species_code = str_to_sentence(gsub("-|+", "", gsub("[[:digit:]]", "", species_code))),
         species_code = case_when(species_code == "A marina" ~ "Avicennia marina",
                                  species_code %in% c("Avecennia alba", "A alba") ~ "Avicennia alba",
                                  species_code == "R apiculata" ~ "Rhizophora apiculata",
                                  species_code == "C decandra" ~ "Ceriops decandra", 
                                  # MANY MORE CORRECTIONS NEEDED
                                  T ~ species_code),
         stand_age = case_when(grepl("5 years", plot_notes) ~ 5,
                               grepl("50 year old", plot_notes) ~ 50,
                               grepl("25 years old", plot_notes) ~ 25,
                               grepl("10 years old", plot_notes) ~ 10,
                               plot_notes == "Regenerated forest (15 years old)" ~ 15,
                               TRUE ~ NA)) |>  
  select(-c(contains("summed"), contains("source"), contains("AGB"), contains("AGC"), contains("BGB"), contains("Typology"),
            contains("BGC"), contains("Basal"), contains("_brazil"), site_latitude, site_longitude, 
            `wood density (g/cm3)`, `volume (cm3)`, `Wood Mass AG (kg)`, `BG root mass (kg)`, `Sub-plot design`,
            `Species name (local)`, `Data collection date (dd/mm/yyyy)`, `Status (live/1/2/3)`, Site)) |> 
  select(study_id, site_id, plot_id, subplot_id, year, month, day, latitude, longitude, position_method, position_notes, subplot_area_ha, everything())

# View(curate_veg %>%  filter(is.na(latitude)))
# curate_veg %>%  distinct(species_code) %>% arrange(species_code)

# curate_veg %>% distinct(study_id, site_id, plot_id, subplot_id, latitude, longitude) %>% 
#   filter(longitude < -23) %>% 
#   leaflet() %>% addTiles() %>% addCircleMarkers(radius = 1, label = ~study_id)

coords <- plant_coords %>% distinct(site_id, plot_id, subplot_id, latitude, longitude) |> 
  drop_na(latitude) |>
  add_count(site_id, plot_id, subplot_id) |> 
  filter(n == 1) |> select(-n)

dates <- plant_coords %>% distinct(site_id, plot_id, subplot_id, year, month, day)

## Depthseries ####

#create depth min and max columns based on formatting of `Depth Interval`, 3 different formatting types
depthseries <- cifor_soil %>%  
  rename(site_id = `Site ID`, 
         plot_id = Plot,
         subplot_id = `Sub-plot`, 
         core_latitude = Latitude, core_longitude = Longitude) %>% 
  mutate(study_id = gsub("Data_Soil_carbon_", "", gsub(" |-", "_", filename)),
         study_id = gsub("_Brazil|_Indonesia|_Senegal|_Vietnam|_India", "", study_id),
         study_id = recode(study_id, 
                           "SWAMP_CanGio_2012" = "SWAMP_Can_Gio_2012",
                           "SWAMP_Berahan_kulon_2019" = "SWAMP_Berahankulon_2019",
                           "SWAMP_Bhitakarnika_2013" = "SWAMP_Bhitarkanita_2013", 
                           "SWAMP_Furo_de_Chato_2017" = "SWAMP_Furo_do_Chato_2017",
                           "SWAMP_Mangizal_Cauassu_2016" = "SWAMP_Manguezal_Cauassu_2016",
                           "SWAMP_Mauripe_2017" = "SWAMP_Maruipe_2017"), 
         # correct IDs so this can relate to the veg table
         site_id = case_when(plot_id == "Marisma High" ~ "MARH",
                             plot_id == "Marisma Low" ~ "MARL",
                             plot_id == "Marisma Medium" ~ "MARM",
                             site_id == "MAR" ~ "MARU",
                             site_id == "Buruway, Kaimana" ~ "BURU",
                             site_id == "Etna, Kaimana" ~ "ETNA",
                             site_id == "Arguni, Kaimana" ~ "ARGU",
                             site_id == "Kaimana City" ~ "KAI",
                             site_id == "DEM" ~ "BER",
                             grepl("Timbulsloko", filename) ~ "TIMB",
                             T ~ site_id),
         plot_id = case_when(plot_id == "Mangizal Cauassu" ~ "Manguezal Caussau",
                             plot_id == "Rio Barreto" ~ "Barreto",
                             plot_id == "Boca grande" ~ "Boca Grande",
                             plot_id == "Caete" ~ "Caeté Mangrove",
                             plot_id == "Furo de Chato" ~ "Furo do Chato",
                             plot_id == "Mounde" ~ "Moundé",
                             site_id == "BUN" ~ gsub("Bunaken ", "", plot_id),
                             site_id == "KBR" ~ gsub("Kubu Raya ", "", plot_id), 
                             site_id == "SEM" ~ gsub("Sembilang ", "", plot_id),
                             site_id == "TAN" ~ gsub("Tanjung Putting ", "", plot_id),
                             site_id == "TEM" ~ gsub("Teminabuan ", "", plot_id),
                             site_id == "BER" ~ gsub("MF0_", "", plot_id),
                             grepl("Timika", plot_id) ~ gsub("Timika ", "", plot_id),
                             T ~ plot_id),
       subplot_id = case_when(site_id == "CA_" ~ gsub("P", "", subplot_id), T ~ subplot_id),
         core_id = case_when(site_id == "Bintuni" ~ paste(site_id, subplot_id, sep = "_"), 
                             !is.na(subplot_id) ~ paste(site_id, plot_id, subplot_id, sep = "_"),
                             is.na(subplot_id) ~ paste(site_id, plot_id, sep = "_")),
         method_id = "CIFOR",
         `Depth interval (cm)` = case_when(is.na(`Depth interval (cm)`) & grepl("-", `Collected sample depth range (cm)`) ~ `Collected sample depth range (cm)`, 
                                           T ~ `Depth interval (cm)`)) %>% 
  left_join(coords) |> 
  left_join(brazil_coords |> select(-Site)) |> 
  left_join(missing_coords) |> 
  left_join(dates) |> 
  mutate(latitude = case_when(is.na(latitude) & !is.na(core_latitude) ~ as.numeric(core_latitude),
                              is.na(latitude) & !is.na(latitude_brazil) ~ as.numeric(latitude_brazil),
                              is.na(latitude) & !is.na(site_latitude) ~ as.numeric(site_latitude),
                              site_id == "TIMB" ~ parse_lat("6 54 17.47 S"), 
                              site_id == "BUN" ~ 1.694528,
                              site_id == "MANG" ~ -4.448883333,
                              site_id == "CA_" ~ 8.64705,
                              site_id == "CAN" ~ 10.48330,
                              site_id == "POR_C" ~ -4.53835,
                              site_id == "POR_CT" ~ -4.539933333,
                              site_id == "DEM" ~ -6.75938056,
                              site_id == "TIM" ~ -6.90485278,
                              site_id == "DJI" ~ 13.97611667,
                              site_id == "FURO" ~ parse_lat("S00 50.480"),
                              is.na(latitude) & site_id == "BHI" ~ 20.48278,
                              T ~ as.numeric(latitude)),
         longitude = case_when(is.na(longitude) & !is.na(core_longitude) ~ as.numeric(core_longitude),
                               is.na(longitude) & !is.na(longitude_brazil) ~ as.numeric(longitude_brazil),
                               is.na(longitude) & !is.na(site_longitude) ~ as.numeric(site_longitude),
                               site_id == "TIMB" ~ parse_lon("110 30 18.67 E"),
                               site_id == "BUN" ~ 124.803806,
                               site_id == "MANG" ~ -37.78628333,
                               site_id == "CA_" ~ 105.11574,
                               site_id == "CAN" ~ 106.94244,
                               site_id == "POR_C" ~ -37.78106667,
                               site_id == "POR_CT" ~ -37.78308333,
                               site_id == "DEM" ~ 110.54598333,
                               site_id == "TIM" ~ 110.50518611,
                               site_id == "DJI" ~ -16.61556667,
                               site_id == "FURO" ~ parse_lon("W046 38.316"),
                               is.na(longitude) & site_id == "BHI" ~ 86.69051,
                               T ~ as.numeric(longitude)),
         year = case_when(is.na(year) ~ as.numeric(str_sub(study_id, -4, -1)), T ~ year)) |> 
  # select(contains("latitude"), contains("longitude"), everything())
  
  separate(`Depth interval (cm)`, c("depth_min", "depth_max"), sep = "-", fill = "left", remove = FALSE) %>% 
  mutate(depth_max = trimws(str_remove_all(depth_max, "\\*")),
         fraction_carbon = round(as.numeric(`Carbon content (%)`)/100, 5),
         # fraction_nitrogen = as.numeric(`Nitrogen content (%)`)/100
         # plot_id = paste(site_id, `Sub-plot`, sep = "_"),
         # subplot_id = paste0(Plot, "_", subplot_id),
         dry_bulk_density = round(as.numeric(`Bulk density (g/cm3)`), 5),
         depth_min = case_when(is.na(depth_min) & `Collected sample depth range (cm)` == "270" ~ "100",
                               is.na(depth_min) & `Collected sample depth range (cm)` == "170" ~ "100",
                               is.na(depth_min) & `Collected sample depth range (cm)` == "125" ~ "100",
                               is.na(depth_min) & `Depth interval (cm)` == ">100" ~ "100",
                               is.na(depth_min) & !is.na(depth_max) ~ "100",
                               T ~ depth_min),
         depth_max = case_when(is.na(depth_max) & `Collected sample depth range (cm)` == "270" ~ "270",
                               is.na(depth_max) & `Collected sample depth range (cm)` == "170" ~ "170",
                               is.na(depth_max) & `Collected sample depth range (cm)` == "125" ~ "125",
                               depth_max == ">100" & !is.na(`Collected sample depth/depth range (cm)`) ~ `Collected sample depth/depth range (cm)`,
                               depth_max == ">100" & !is.na(`Soil organic matter depth (cm)`) ~ `Soil organic matter depth (cm)`,
                               depth_max == "1233" ~ "123", # could be 233, but better to be conservative
                               T ~ depth_max)) %>% 
  drop_na(depth_min) %>% 
  filter(!(depth_max == ">100" & is.na(fraction_carbon) & is.na(dry_bulk_density))) %>% 
  mutate(depth_interval_notes = ifelse(depth_max == ">100", "interval depth max is an estimate because author provided depth max as >100", NA),
         depth_max = case_when(depth_max == ">100" ~ "150", T ~ depth_max)) %>% 
  select(study_id, site_id, plot_id, core_id, method_id, latitude, longitude, position_method, position_notes, everything()) %>% 
  select(-c(contains("Mg C /ha"), contains("_Typology"), ...22, contains(" density"), contains("content"), core_latitude, core_longitude,
            site_latitude, site_longitude, latitude_brazil, longitude_brazil,
            `Carbon stocks (Mg/ha)`, `Soil N (Mg/ha)`, `C/N ratio`, contains("weight"), `Depth interval (cm)`, 
            `Auger volume (cm3)`, contains("Collected"), `Soil organic matter depth (cm)`, `Bag. No`, filename)) 
  # reorderColumns("depthseries", .)
# TODO: need missing coords, and core_id, and assign position method and notes

# View(depthseries %>% filter(is.na(`Sub-plot`)))

cores <- depthseries %>% distinct(study_id, site_id, plot_id, subplot_id, core_id, latitude, longitude, year, month, day) 

cores |> filter(is.na(latitude)) |> distinct(site_id) |> pull(site_id) # missing coordinates for 25 sites...
# plants |> filter(is.na(latitude)) |> distinct(site_id) |> pull(site_id) # Missing coords for 3 sites: "CIL" "TIM" "CA_"

# testIDs(plants, cores, id_var = "site_id")
testIDs(plants, cores, id_var = "study_id")


# cifor_depthseries3 <- cifor_soil %>% 
#   filter(!is.na(`Collected sample depth range (cm)`)) %>% 
#   separate(`Collected sample depth range (cm)`, c("depth_min", "depth_max"), sep = "-", remove = FALSE) %>% 
#   mutate(depth_interval_notes = ifelse(is.na(depth_min), "Reported depth interval categorized as depth_max", NA),
#          depth_min = case_when(depth_min == "270" ~ 100, 
#                                depth_min == "125" ~ 100,
#                                depth_min == "170" ~ 100,
#                                TRUE ~ as.numeric(depth_min)),
#          depth_max = case_when(`Collected sample depth range (cm)` == "270" ~ 270, 
#                                `Collected sample depth range (cm)` == "125" ~ 125,
#                                `Collected sample depth range (cm)` == "170" ~ 170,
#                                TRUE ~ as.numeric(depth_max))) %>% 
#   drop_na(depth_min) #remove 1 row of "woody debris" data, no core or depth interval


# cifor_depthseries2 <- cifor_soil %>% 
#   filter(!grepl("-",`Depth interval (cm)`)) %>% filter(is.na(`Collected sample depth range (cm)`)) %>% 
#   mutate(`Depth interval (cm)` = str_remove_all(`Depth interval (cm)`, ">"),
#          depth_interval_notes = "Recorded depth interval categorized as depth_max", 
#          depth_max = as.numeric(`Depth interval (cm)`),
#          depth_min = case_when(depth_max == 100 ~ 50,
#                                depth_max == 300 ~ 100,
#                                depth_max == 270 ~ 100,
#                                TRUE ~ depth_max - 50))

#join
# depthseries_join <- rbind(cifor_depthseries, cifor_depthseries2, cifor_depthseries3) 

#create core id and standardize variable names
# depthseries_core_id <- depthseries_join %>% 
#   mutate(subsite_code = paste(`Site ID`, Plot, `Sub-plot`, sep = "_")) %>% 
#   group_by(`Site ID`, Plot, `Sub-plot`, depth_min) %>% 
#   mutate(n_depths = n(),
#          core_replicate = 1:n()) %>% 
#   ungroup() %>% 
#   mutate(core_id = paste(`Site ID`, Plot,`Sub-plot`, core_replicate, sep = "_"),
#          fraction_carbon = as.numeric(`Carbon content (%)`),
#          fraction_carbon = fraction_carbon/100,
#          method_id = "CIFOR",
#          dry_bulk_density = as.numeric(`Bulk density (g/cm3)`),
#          depth_interval_notes = ifelse(`Depth interval (cm)` == ">100", "depth interval categorized as >100", depth_interval_notes),
#          depth_min = ifelse(`Site ID` == "Arguni, Kaimana" & is.na(depth_min), 100, depth_min),
#          depth_max = ifelse(`Site ID` == "Arguni, Kaimana" & is.na(depth_max), 300, depth_max),
#          core_id = str_remove_all(core_id, "_NA")) %>%
#   rename(study_id = filename) %>%
#   select(study_id, core_id, method_id, `Site ID`, fraction_carbon, dry_bulk_density, 
#          depth_min, depth_max, depth_interval_notes, Plot, `Sub-plot`) 
# 
# #spot fix depth interval error 
# depthseries <- depthseries_core_id %>% 
#   mutate(depth_min = ifelse(depth_min == 1183, 183, depth_min),
#          depth_max = ifelse(depth_max == 1233, 233, depth_max),
#          site_id = `Site ID`) %>% 
#   select(-Plot, -`Sub-plot`, -`Site ID`)

#reorder columns 
# depthseries <- reorderColumns("depthseries", depthseries)


##  Cores ####

#join core id by site, plot, subplot 
# core_id <- depthseries_core_id %>% 
#   select(core_id, Plot, `Sub-plot`, `Site ID`) %>% distinct()
#   
# cifor_soil <- left_join(cifor_soil, core_id, by = c("Site ID", "Plot", "Sub-plot"))
# 
# 
# #get any missing plot level position data from vegetation table 
# latlong.biomass <- cifor_veg %>% 
#   select(`Site ID`, Plot, `Sub-plot`, Latitude, Longitude, filename) %>%
#   filter(`Site ID` != "FUR") %>% filter(`Site ID` != "FURO") %>% 
#   mutate(Plot = case_when(Plot == "Barreto" ~ "Rio Barreto", 
#                           Plot == "Boca Grande" ~ "Boca grande",
#                           Plot == "Furo do Chato" ~ "Furo de Chato",
#                           Plot == "Moundé" ~ "Mounde",
#                           Plot == "Salinas" ~ "Salino",
#                           Plot == "Manguezal Caussau" ~ "Mangizal Cauassu",
#                           `Site ID` == "BUN" ~ paste("Bunaken", Plot, sep = " "),
#                           `Site ID` == "KBR" ~ paste("Kubu Raya", Plot, sep = " "),
#                           `Site ID` == "SEM" ~ paste("Sembilang", Plot, sep = " "),
#                           `Site ID` == "TAN" ~ paste("Tanjung Putting", Plot, sep = " "), 
#                           `Site ID` == "TEM" ~ paste("Teminabuan", Plot, sep = " "),
#                           `Site ID` == "CA_" ~ paste("_", Plot, sep = ""),
#                           TRUE ~ Plot)) %>% drop_na() %>%
#   select(`Site ID`, Plot, `Sub-plot`, Latitude, Longitude)
#   
# #start cores table with position data pulled from soils table// create core id 
# latlong.soil <- cifor_soil %>% 
#   select(`Site ID`, Plot, `Sub-plot`, Latitude, Longitude, filename, core_id) %>% distinct()


#join to fill in position data from veg
# latlong.full <- left_join(latlong.soil, latlong.biomass, by = c("Site ID", "Plot", "Sub-plot")) %>% 
#   mutate(Latitude = if_else(is.na(Latitude.x), Latitude.y, Latitude.x),
#          Longitude = if_else(is.na(Longitude.x), Longitude.y, Longitude.x)) %>% 
#                 rename(latitude = Latitude, 
#                        longitude = Longitude,
#                        site_id = `Site ID`) %>% 
#                 select(-Latitude.x, -Latitude.y, -Longitude.x, -Longitude.y) %>% distinct()

# cifor_cores <- latlong.full %>% 
#   mutate(latitude = case_when(site_id == "DEM" ~ "-6.75938056",
#                               site_id == "TIM" ~ "-6.90485278",
#                               site_id == "DJI" ~ "13.97611667",
#                               site_id == "FURO" ~ "S00 50.480",
#                               TRUE ~ latitude),
#          longitude = case_when(site_id == "DEM" ~ "110.54598333",
#                                site_id == "TIM" ~ "110.50518611",
#                                site_id == "DJI" ~ "-16.61556667",
#                                site_id == "FURO" ~ "W046 38.316",
#                                TRUE ~ longitude)) %>% 
#       select(filename, site_id,latitude, longitude, Plot, `Sub-plot`, core_id) %>% distinct()


#Convert and standardize all coords to lat long
  #extract each format, parse lat long, join 
# require(parzer)
# subset_1 <- cifor_cores[grepl("°", cifor_cores$latitude),] %>% 
#   separate(latitude, c(NA, "latitude"), sep= " ") %>% 
#   separate(longitude, c(NA, "longitude"), sep =  " ") %>% 
#   mutate(latitude = paste(latitude, "N", sep = ""),
#          longitude = paste(longitude, "E", sep = "")) %>% 
#   mutate(latitude = parzer::parse_lat(latitude),
#          longitude = parzer::parse_lon(longitude))
# 
# out_1 <- cifor_cores[!grepl("°", cifor_cores$latitude),]
# 
# cores1 <- rbind(subset_1, out_1) %>% fill()


#convert other format to lat lon and replace 
# subset_2 <- cores1 %>% filter(grepl("S", latitude)) %>% 
#                   mutate(latitude = parzer::parse_lat(latitude),
#                          longitude = parzer::parse_lon(longitude))
# 
# out_2 <- cores1 %>% filter(!grepl("S", latitude))
# 
# cores2 <- rbind(subset_2, out_2) %>% distinct()


#format cores table and add remaining site level position maunally 
cores_format <- cores2 %>% 
  mutate(latitude = as.numeric(latitude),
         longitude = as.numeric(longitude),
         position_method = "other low resolution",
         position_notes = case_when(is.na(latitude) ~ "position at site level", 
                                    site_id == "DEM"|site_id == "TIM"|site_id == "FURO"|site_id == "DJI" ~ "position at site level",
                        TRUE ~ "position at subplot level"),
         habitat = "mangrove",
         core_length_flag = "not specified") %>%
  rename(study_id = filename) %>% 
  select(-Plot, -`Sub-plot`) %>% distinct()

##add brazil position data and create matching core_id to merge 
# geo_brazil_filter <- geo_brazil %>% 
#   filter(!Site == "Maruipe") %>% filter(!site_id == "BAR") %>% filter(!site_id == "CAE") %>% 
#   filter(!site_id == "BOC") %>% filter(!site_id == "FURO") %>% filter(!site_id == "FURO") %>% 
#   filter(!site_id == "MAN") %>% filter(!site_id == "SAL") %>% 
#   mutate(subsite_code = paste(site_id, Site,`Sub-Plot`, sep = "_")) %>% 
#   group_by(site_id, Site, `Sub-Plot`, latitude, longitude) %>% 
#   mutate(core_replicate = 1:n()) %>% 
#   ungroup() %>% 
#   mutate(core_id = case_when(site_id == "CAET" ~ paste(site_id, "Caete",`Sub-Plot`, core_replicate, sep = "_"),
#                              site_id == "MAR" ~ paste(site_id, Site,`Sub-Plot`, core_replicate, sep = "_"),
#                              site_id == "FUR" ~ paste(site_id, "Furo de Chato",`Sub-Plot`, core_replicate, sep = "_"))) %>% 
#   select(site_id, core_id, latitude, longitude) %>% distinct()



# cores_join <- left_join(cores_format, geo_brazil_filter, by = c("site_id", "core_id")) %>% 
#   mutate(latitude = if_else(is.na(latitude.x), latitude.y, latitude.x),
#          longitude = if_else(is.na(longitude.x), longitude.y, longitude.x)) %>% 
#   select(-latitude.x, -latitude.y, -longitude.x, -longitude.y)
  



# cores <- cores_join %>% 
#   mutate(latitude = case_when(site_id == "BUN" ~ 1.694528,
#                               site_id == "MANG" ~ -4.448883333,
#                               site_id == "CA_" ~ 8.64705,
#                               site_id == "CAN" ~ 10.48330,
#                               site_id == "POR_C" ~ -4.53835,
#                               site_id == "POR_CT" ~ -4.539933333,
#                               is.na(latitude)|core_id == "BHI_BK1A_1_1" & site_id == "BHI" ~ 20.48278,
#                               TRUE ~ latitude),
#          longitude = case_when(site_id == "BUN" ~ 124.803806,
#                               site_id == "MANG" ~ -37.78628333,
#                               site_id == "CA_" ~ 105.11574,
#                               site_id == "CAN" ~ 106.94244,
#                               site_id == "POR_C" ~ -37.78106667,
#                               site_id == "POR_CT" ~ -37.78308333,
#                               is.na(longitude)|core_id == "BHI_BK1A_1_1" & site_id == "BHI" ~ 86.69051,
#                               TRUE ~ longitude)) %>% 
#   left_join(missing_site_position, by = "site_id") %>% 
#   mutate(latitude = if_else(is.na(latitude.x), latitude.y, latitude.x),
#          longitude = if_else(is.na(longitude.x), longitude.y, longitude.x),
#          core_id = str_remove_all(core_id, "_NA"),
#          position_notes = ifelse(core_id == "BHI_BK1A_1_1", "position at site level", position_notes)) %>% 
#   select(-latitude.x, -latitude.y, -longitude.x, -longitude.y) %>% distinct()

##extract year 
# cores <- cores %>% 
#   mutate(year = case_when(endsWith(study_id, "2017-Brazil") ~ 2017,
#                           endsWith(study_id, "2019") ~ 2019,
#                           endsWith(study_id, "2014")| endsWith(study_id, "Senegal") ~ 2014,
#                           endsWith(study_id, "India") ~ 2013,
#                           endsWith(study_id, "2011")|endsWith(study_id, "2011-Indonesia") ~ 2011,
#                           endsWith(study_id, "Vietnam") ~ 2012,
#                           endsWith(study_id, "2016-Brazil") ~ 2016,
#                           endsWith(study_id, "2017-Indonesia") ~ 2017,
#                           endsWith(study_id, "2016-Indonesia") ~ 2016,
#                           endsWith(study_id, "2015-Indonesia") ~ 2015,
#                           endsWith(study_id, "2018-Indonesia") ~ 2018,
#                           site_id == "TAN" ~ 2009))
# 
# cores <- reorderColumns("cores", cores) 


## Write Brazil Data for Workshop ####

# brazil_cifor <- plants %>% filter(longitude < -23)
# write_csv(brazil_cifor, "data/primary_studies/CIFOR/derivative_ALT/cifor_brazil_2026_forest_structure.csv")

# these study ID's wont match now..
dois <- data.frame(study_id = "SWAMP_Data_Trees_Acarau_Boca_Brazil_2016",
                   doi = "10.17528/CIFOR/DATA.00140") %>% 
  add_row(study_id = "SWAMP_Data_Trees_Barreto_Brazil_2017",
          doi = "10.17528/CIFOR/DATA.00132") %>% 
  add_row(study_id = "SWAMP_Data_Trees_Maruipe_Brazil_2017",
          doi = "10.17528/CIFOR/DATA.00125") %>% 
  add_row(study_id = "SWAMP_Data_Trees_Caetano_Brazil_2017",
          doi = "10.17528/CIFOR/DATA.00130") %>%
  add_row(study_id = "SWAMP_Data_Trees_Furo_do_Chato_Brazil_2017",
          doi = "10.17528/CIFOR/DATA.00128") %>%
  add_row(study_id = "SWAMP_Data_Trees_Furo_Grande_Brazil_2017",
          doi = "10.17528/CIFOR/DATA.00127") %>% 
  add_row(study_id = "SWAMP_Data_Trees_Manginho_Brazil_2016",
          doi = "10.17528/CIFOR/DATA.00139") %>% 
  add_row(study_id = "SWAMP_Data_Trees_Mangue_Sul_Brazil_2017",
          doi = "10.17528/CIFOR/DATA.00126") %>% 
  add_row(study_id = "SWAMP_Data_Trees_Manguezal_Cauassu_Brazil_2016",
          doi = "10.17528/CIFOR/DATA.00134") %>% 
  add_row(study_id = "SWAMP_Data_Trees_Boca_Grande_Brazil_2017",
          doi = "10.17528/CIFOR/DATA.00131") %>% 
  add_row(study_id = "SWAMP_Data_Trees_Rego_Oscuro_Brazil_2016",
          doi = "10.17528/CIFOR/DATA.00135") %>% 
  add_row(study_id = "SWAMP_Data_Trees_Salinas_Brazil_2017",
          doi = "10.17528/CIFOR/DATA.00124") %>% 
  add_row(study_id = "SWAMP_Data_Trees_Caet__Mangrove_Brazil_2017",
          doi = "10.17528/CIFOR/DATA.00129") %>% 
  mutate(doi = tolower(doi))

data_bib_list <- lapply(dois$doi, function(x) as.data.frame(GetBibEntryWithDOI(x))) 

article_bib <- as.data.frame(GetBibEntryWithDOI("10.1098/rsbl.2018.0208")) %>% 
  mutate(bibliography_id = "Kauffman_et_al_2018_article",
         month = "Sep")

# brazil_bibs <- do.call(rbind, data_bib_list) %>% 
#   full_join(dois) %>% 
#   mutate(bibliography_id = paste0(study_id, "_data")) %>% 
#   bind_rows(article_bib) %>% 
#   select(bibliography_id, study_id, everything()) %>% 
#   remove_rownames()
# 
# write_csv(brazil_bibs, "data/primary_studies/CIFOR/derivative_ALT/cifor_brazil_2026_associated_sources.csv")

###########

#pull site locations not included in cifor_veg 
# site_locations <- latlong.full %>% 
#   rename(plot_id = Plot) %>% 
#   mutate(sub_plot_id = paste0(plot_id, "_", `Sub-plot`),
#          latitude = as.numeric(latitude),
#          longitude = as.numeric(longitude)) %>% 
#   select(site_id, plot_id, sub_plot_id, latitude, longitude) %>% 
#   filter(!is.na(longitude)) %>% 
#   filter(!is.na(latitude))


#curate plot summary table 
#' plot_summary <- curate_veg %>%  
#'             mutate(position_method = "other low resolution",
#'                    position_notes = "plot level position",
#'                    harvest_or_allometry = "allometry",
#'                    plot_id = paste0(site_id, "_", Plot),
#'                    plot_shape = "circular",
#'                    plot_radius = 3.5,
#'                    plant_plot_detail_present = "yes",
#'                    coordinate_obscured_flag = "no obscuring",
#'                    field_or_manipulation_code = "field",
#'                    habitat = "mangrove",
#'                    basal_area_unit = ifelse(!is.na(`Basal area (m2/ha) summed per plot`), "m2/ha", NA),
#'                    stand_age = case_when(grepl("5 years", notes) ~ 5,
#'                                          grepl("50 year old", notes) ~ 50,
#'                                          grepl("25 years old", notes) ~ 25,
#'                                          grepl("10 years old", notes) ~ 10,
#'                                          notes == "Regenerated forest (15 years old)" ~ 15,
#'                                          TRUE ~ NA)) %>% 
#'              #'soil_core_present' --> if matching study id in 'cores'
#'             rename(aboveground_biomass = `AGB summed per plot (Mg/ha)`,
#'                    belowground_biomass = `BGB summed per plot (Mg/ha)`,
#'                    aboveground_carbon = `AGC summed per plot (MgC/ha)`,
#'                    belowground_carbon = `BGC summed per plot (MgC/ha)`,
#'                    basal_area = `Basal area (m2/ha) summed per plot`) %>% 
#'   select(study_id, site_id, plot_id, plot_shape, plot_radius, coordinate_obscured_flag, year, 
#'          month, day, stand_age, field_or_manipulation_code, habitat, plant_plot_detail_present, aboveground_biomass,
#'          belowground_biomass, aboveground_carbon, belowground_carbon, basal_area, basal_area_unit,
#'          plant_plot_detail_present) %>% distinct() 

#curate plant plot detail 
# plant_plot_detail <- curate_veg %>%
#   rename(species = `Species name (scientific)`,
#          sub_plot_area = `Sub-plot area (ha)`,
#          longitude = Longitude,
#          latitude = Latitude) %>% 
#   separate(species, into = c("genus", "species"), sep = " ") %>% #species not categorized per sub-plot, included in `plant`
#   mutate(plot_id = paste0(site_id, "_", Plot),
#          plot_shape = "circular",
#          plot_radius = 3.5,
#          area_unit = "m",
#          alive_or_dead = ifelse(`Status (live/1/2/3)` == "live", "live", "dead"),
#          harvest_or_allometry = "allometry",
#          sub_plot_id = paste0(plot_id, "_", `Sub-plot`),
#          allometric_eq_present = "yes",
#          plant_measurements_present = "yes") %>% 
#   select(study_id, site_id, plot_id, sub_plot_id, sub_plot_area, area_unit, longitude, latitude,
#          year, month, day, genus, species, harvest_or_allometry, alive_or_dead, allometric_eq_present, plant_measurements_present) %>% distinct() 


#curate plant 
# plant_curate <- curate_veg %>%
#   janitor::remove_empty(which = "cols") %>% 
#   rename(latitude = Latitude,
#          longitude = Longitude,
#          diameter = `DBH (cm)`,
#          sub_plot_area = `Sub-plot area (ha)`,
#          decay_class = `Status (live/1/2/3)`,
#          wood_mass = `Wood Mass AG (kg)`,
#          wood_density = `wood density (g/cm3)`,
#          wood_density_source = `source for density`,
#          allometric_eq_id = `source for allometry`,
#          aboveground_biomass = `Total AGB (kg)`, 
#          root_mass = `BG root mass (kg)`) %>% 
#   separate(`Species name (scientific)`, into = c("genus", "species"), sep = " ") %>% 
#   mutate(plot_id = paste0(site_id, "_", Plot),
#          sub_plot_id = paste0(plot_id, "_", `Sub-plot`),
#          basal_area = ifelse(!is.na(`Basal area per ha (m2)`), `Basal area per ha (m2)`, `Basal area per ha`),
#          basal_area_unit = ifelse(!is.na(basal_area), "m2", NA),
#          decay_class = case_when(decay_class == "live" ~ NA,
#                                  decay_class == "L" ~ NA,
#                                  TRUE ~ decay_class),
#          diameter_method = "dbh",
#          diameter_unit = "cm",
#          wood_density_unit = "g/cm3",
#          alive_or_dead = ifelse(is.na(decay_class), "live", "dead")) %>%
#   group_by(site_id, plot_id, sub_plot_id) %>% 
#   mutate(plant_rep = 1:n()) %>% 
#   ungroup() %>% 
#   mutate(plant_id = paste0(sub_plot_id, "_", plant_rep),
#          n_plants = 1) %>% # each measurement represents 1 plant 
#   select(-`Data collection date (dd/mm/yyyy)`, -`No ID`, -`Sub-plot`, -`AGB summed per plot (Mg/ha)`,
#          -`BGB summed per plot (Mg/ha)`, -`AGC summed per plot (MgC/ha)`, -`BGC summed per plot (MgC/ha)`, -plant_rep,
#          -`Basal area (m2/ha) summed per plot`, -notes, -`Sub-plot design`, -Macroscale_Typology, -Hydroperiod_Typology)

#spot fix species name --> correcting spelling and fill in genus names 
# plant <- plant_curate %>% 
#   mutate(allometric_eq_present = ifelse(!is.na(allometric_eq_id), "yes", "no"),
#          genus = case_when(grepl("marina", species) ~ "Avicennia",
#                            grepl("agolocha", species) & genus == "A" ~ "Aquilaria",
#                            grepl("agolocha", species) & genus == "E" ~ "Excoecaria",
#                            grepl("alba", species) ~ "Avicennia",
#                            grepl("apiculata", species) ~ "Rhizophora", 
#                            grepl("conniculatum", species) ~ "Aegiceras", #spell check 
#                            grepl("agalorcha", species) ~ "Aquilaria",
#                            grepl("trifoliata", species) |grepl("trifuliata", species) ~ "Derris",
#                            grepl("spinosa", species) ~ "Delbergia",
#                            grepl("decandra", species) ~ "Ceriops",
#                            grepl("Achanhus", genus) ~ "Acanthus",
#                            grepl("Hibicus", genus) ~ "Hibiscus",
#                            grepl("agalocha", species) ~ "Excoecaria",
#                            grepl("A", genus) & grepl("cormiculatum", species) ~ "Aegiceras",
#                            genus == "Unidentified"| genus == "Unrecorded" ~ NA,
#                            TRUE ~ genus),
#          species = case_when(grepl("officinalis", species) ~ "officinalis",
#                              grepl("ilicifolius", species) ~ "ilicifolius",
#                              grepl("decandra", species) ~ "decandra",
#                              grepl("alba", species) ~ "alba",
#                              grepl("cormiculatum", species) ~ "corniculatum",
#                              grepl("trifuliata", species) ~ "trifoliata",
#                              TRUE ~ species)) %>% 
#   select(study_id, site_id, plot_id, sub_plot_id, plant_id, year, month, day, genus, species, alive_or_dead, n_plants,
#          diameter, diameter_method, diameter_unit, basal_area, basal_area_unit, wood_density, wood_density_unit,
#          wood_density_source, wood_mass, allometric_eq_id, allometric_eq_present)

#list(unique(plant$genus))

## allometric_eq table 
# allometric_eq <- plant %>% 
#   select(study_id, allometric_eq_id, genus, species, alive_or_dead) %>% distinct() %>% 
#   filter(!is.na(allometric_eq_id))


#Allometric equations cited- 
  # Komiyama et al. 2005
  # Kauffman and Donato 2012
  # Kauffman and Cole 2012
  # Ong et al 2004
  # Comley and McGuinness 2005
  # Tarlan 2005
  # "using equations of Fromard for AG and Rm and those of Smith and Whelan for LR"
  # Komiyama et al. 2010
  # Clough and Scott 1989
  # Poungparn et al. 2002
  # Tamai et al. 1986


  
##. Methods ####

#Methods table from recommended methodology taken from Kauffman and Donato 2012, cited by CIFOR database 
methods <- cores %>% select(study_id) %>% distinct() %>% 
  data.frame(method_id = "CIFOR",
             coring_method = "gouge auger",
             roots_flag = "roots and rhizomes included",
             sediment_sieved_flag = "sediment not sieved",
             compaction_flag = "not specified",
             dry_bulk_density_temperature = 60,
             dry_bulk_density_flag = "to constant mass",
             carbon_measured_or_modeled = "measured",
             fraction_carbon_method = "EA",
             fraction_carbon_type = "total carbon", # DOUBLE CHECK
             carbonates_removed = "FALSE",
             carbonate_removal_method = "none specified") 

  

## 2. QAQC ####

## Mapping
leaflet(cores) %>%
  addTiles() %>% 
  addCircleMarkers(lng = ~longitude, lat = ~latitude, radius = 3, label = ~ site_id)

#check BHI core locations 
BHI <- cores %>% filter(cores$site_id == "BHI")
leaflet(BHI) %>% 
  addTiles() %>% 
  addCircleMarkers(lng = ~longitude, lat = ~latitude, radius = 3, label = ~ core_id)

## Table testing
table_names <- c("methods", "cores", "depthseries")

# Check col and varnames
testTableCols(table_names)
testTableVars(table_names)

# test required and conditional attributes
testRequired(table_names)
testConditional(table_names)

# test uniqueness
testUniqueCores(cores)
testUniqueCoords(cores)

# test relational structure of data tables
testIDs(cores, depthseries, by = "site")
testIDs(cores, depthseries, by = "core")

# test numeric attribute ranges
fractionNotPercent(depthseries)
#testNumericCols(depthseries)
test_numeric_vars(depthseries) ##testNumericCols producing error message 
test_numeric_vars(cores)

## 3. Write Curated Data ####

# write data to final folder

write_csv(methods, "data/primary_studies/CIFOR/derivative_ALT/cifor_alt_methods.csv")
write_csv(cores, "data/primary_studies/CIFOR/derivative_ALT/cifor_alt_cores.csv")
write_csv(depthseries, "data/primary_studies/CIFOR/derivative_ALT/cifor_alt_depthseries.csv")

write_csv(plot_summary, "data/primary_studies/CIFOR/derivative_ALT/cifor_alt_plot_summary.csv")
write_csv(plant_plot_detail, "data/primary_studies/CIFOR/derivative_ALT/cifor_alt_plant_plot_summary.csv")
write_csv(plant, "data/primary_studies/CIFOR/derivative_ALT/cifor_alt_plant.csv")
write_csv(allometric_eq, "data/primary_studies/CIFOR/derivative_ALT/cifor_alt_allometric_eq.csv")

# MAKE SURE TO RUN THE FINAL SECTION OF CODE AFTER THIS

## JW ----> Archived
## Citations 
#import DOIs
# 
# soil_citations <- read_xlsx("./data/primary_studies/CIFOR/CIFOR_docs/SWAMP_alt_bib.xlsx") %>% rename(doi = DOI) 
# 
# soil_bib_raw <- data_frame()
# for (i in soil_citations$doi) {
#   temp_df <- as.data.frame(GetBibEntryWithDOI(i))
#   soil_bib_raw <- rbind(soil_bib_raw, temp_df) %>% distinct()
# }
# 
# soil_bib <- soil_bib_raw %>% 
#   mutate(study_id = title,
#          bibliography_id = paste(study_id, "data", sep = "_"),
#          publication_type = "primary dataset")
# 
# #write bib
# bib_file <- soil_bib %>%
#   remove_rownames() %>% 
#   select(-c(study_id, publication_type)) %>% 
#   column_to_rownames("bibliography_id")
# 
# 
# WriteBib(as.BibEntry(bib_file), "./data/primary_studies/CIFOR/derivative_ALT/cifor_alt_study_citations.bib")
# 
# write_csv(bib_file, "./data/primary_studies/CIFOR/derivative_ALT/cifor_alt_study_citations.csv")


## JW Spotfixes ####

fixStudyID <- function(df){
  df_corrected <- df %>% mutate(study_id = gsub(" |-", "_", study_id)) 
  return(df_corrected)
}

alt_files <- dir("data/primary_studies/CIFOR/derivative_ALT/", pattern = ".csv")

for(file in alt_files){
  write_csv(
    read_csv(paste0("data/primary_studies/CIFOR/derivative_ALT/", file)) %>% fixStudyID(),
    paste0("data/primary_studies/CIFOR/derivative_ALT/", file)
  )
}

# Bibliography ####

# import DOIs
soil_citations_raw <- read_csv("./data/primary_studies/CIFOR/CIFOR_docs/SWAMP_alt_bib.csv") %>% 
  drop_na(study_id) %>% select(study_id, DOI) %>% rename(doi = DOI) %>% 
  fixStudyID() %>% distinct()

cifor_alt_cores <- read_csv("data/primary_studies/CIFOR/derivative_ALT/cifor_alt_cores.csv")

soil_citations <- full_join(cifor_alt_cores %>% distinct(study_id), soil_citations_raw) %>% 
  # patch in missing citations
  mutate(doi = case_when(study_id == "SWAMP_Data_Soil_carbon_Barreto_2017_Brazil" ~ "10.17528/CIFOR/DATA.00169",
                         study_id == "SWAMP_Data_Soil_carbon_Caetano_2017_Brazil" ~ "10.17528/CIFOR/DATA.00163",
                         study_id == "SWAMP_Data_Soil_carbon_Acarau_Boca_2016_Brazil"  ~ "10.17528/CIFOR/DATA.00171",
                         study_id == "SWAMP_Data_Soil_carbon_Baouth_2014_Senegal" ~ "10.17528/CIFOR/DATA.00155",
                         study_id == "SWAMP_Data_Soil_carbon_Caete_2017_Brazil" ~ "10.17528/CIFOR/DATA.00164",           
                         study_id == "SWAMP_Data_Soil_carbon_Cauassu_Leste_Shrimp_2016_Brazil" ~ "10.17528/CIFOR/DATA.00172",
                         study_id == "SWAMP_Data_Soil_carbon_Cauassu_Oeste_Shrimp_2016_Brazil" ~ "10.17528/CIFOR/DATA.00173", 
                         study_id == "SWAMP_Data_Soil_carbon_Cumbe_Leste_Camaro_2016_Brazil" ~ "10.17528/CIFOR/DATA.00174",
                         study_id == "SWAMP_Data_Soil_carbon_Cumbe_norte_Camarao_2016_Brazil" ~ "10.17528/CIFOR/DATA.00175",
                         study_id == "SWAMP_Data_Soil_carbon_Mangizal_Cauassu_2016_Brazil" ~ "10.17528/CIFOR/DATA.00176",
                         study_id == "SWAMP_Data_Soil_carbon_Manguinho_2016_Brazil" ~ "10.17528/CIFOR/DATA.00177", 
                         study_id == "SWAMP_Data_Soil_carbon_Porto_Ceu_Mangrove_2016_Brazil" ~ "10.17528/CIFOR/DATA.00178",
                         study_id == "SWAMP_Data_Soil_carbon_Porto_Ceu_Shrimp_2016_Brazil" ~ "10.17528/CIFOR/DATA.00179",
                         study_id == "SWAMP_Data_Soil_carbon_Paga_2014" ~ "10.17528/CIFOR/DATA.00214",
                         study_id == "SWAMP_Data_Soil_carbon_Bunaken_2011" ~ "10.17528/CIFOR/DATA.00141",
                         study_id == "SWAMP_Data_Soil_carbon_Cilacap_2011" ~ "10.17528/CIFOR/DATA.00142",
                         study_id == "SWAMP_Data_Soil_carbon_Sembilang_2011_Indonesia" ~ "10.17528/CIFOR/DATA.00144",
                         study_id == "SWAMP_Data_Soil_carbon_Tanjung_Puting_2009_Indonesia" ~ "10.17528/CIFOR/DATA.00145",
                         study_id == "SWAMP_Data_Soil_carbon_Teminabuan_2011_Indonesia" ~ "10.17528/CIFOR/DATA.00146", 
                         study_id == "SWAMP_Data_Soil_carbon_Timika_2011_Indonesia" ~ "10.17528/CIFOR/DATA.00147",
                         study_id == "SWAMP_Data_Soil_carbon_CanGio_2012_Vietnam" ~ "10.17528/CIFOR/DATA.00148",
                         T ~ doi),
         pub_doi = case_when(grepl("Brazil", study_id) ~ "10.1098/rsbl.2018.0208",
                             grepl("Indonesia", study_id) & doi != "10.17528/cifor/data.00192" ~ "10.1038/nclimate2734",
                             study_id == "SWAMP_Data_Soil_carbon_CanGio_2012_Vietnam" ~ "10.1007/s11273-015-9479-2",
                             grepl("Berahan|Timbulsloko", study_id) ~ "10.13057/biodiv/d211134",
                             doi == "10.17528/cifor/data.00215" | doi == "10.17528/cifor/data.00216" ~ "10.1371/journal.pone.0187749",
                             T ~ NA)) %>% 
  pivot_longer(-study_id, names_to = "publication_type", values_to = "doi") %>% 
  drop_na(doi) %>% 
  mutate(publication_type = recode(publication_type, 
                                   "doi" = "primary dataset",
                                   "pub_doi" = "associated source"),
         doi = tolower(doi))



# loop through and pull
soil_bibs <- data.frame()

for (i in unique(soil_citations$doi)) {
  temp_df <- as.data.frame(GetBibEntryWithDOI(i))
  soil_bibs <- bind_rows(soil_bibs, temp_df)
}

cifor_alt_study_citations <- soil_bibs %>% 
  remove_rownames() %>% 
  full_join(soil_citations %>% mutate(doi = tolower(doi)), multiple = "all") %>% 
  mutate(bibliography_id = case_when(publication_type == "primary dataset" ~ paste0(study_id, "_data"),
                                     publication_type == "associated source" & doi %in% c("10.1371/journal.pone.0187749", "10.17528/cifor/data.00155") ~ paste0("Kauffman_and_Bhomia_", year, "_article"),
                                     T ~ paste0(word(author), "_et_al_", year, "_article")),
         bibliography_id = recode(bibliography_id, "J._et_al_2018_article" = "Kauffman_et_al_2018_article")) %>% 
  filter(study_id != "SWAMP_Data_Soil_carbon_Furo_Grande_2017_Brazil") %>% 
  select(study_id, bibliography_id, publication_type, everything()) %>% 
  # needs manual addition
  add_row(study_id = "SWAMP_Data_Soil_carbon_Furo_Grande_2017_Brazil",
          bibliography_id = "SWAMP_Data_Soil_carbon_Furo_Grande_2017_Brazil_data",
          publication_type = "primary dataset",
          bibtype = "Misc",
          author = "Kauffman, J.B. and Bernardino, A.F. and Ferreira, T.O. and Giovannoni, L.R. and de O. Gomes, L.E. and Romero, D.J. and Jimenez, L.C.Z. and Ruiz, F.",
          publisher = "Center for International Forestry Research (CIFOR)",
          title = "SWAMP Dataset-Mangrove soil carbon-Furo Grande-2017",
          year = "2019",
          doi = "10.17528/CIFOR/DATA.00166",
          url = "https://doi.org/10.17528/CIFOR/DATA.00166"
  )


# write citations
write_csv(cifor_alt_study_citations, "./data/primary_studies/CIFOR/derivative_ALT/cifor_alt_study_citations.csv")

