## Script to Merge database version and date to the core-level table

library(tidyverse)

# load in data
core_history <- read_csv("docs/synthesis_resources/core_synthesis_history.csv")
cores <- read_csv("data/CCN_synthesis/CCN_cores.csv", guess_max = 17000)

# there is a more elegant way of this but here we are
v100 <- core_history %>% filter(version == "1.0.0") %>%
  mutate(study_id = recode(study_id, "Weston_et_al_2020" = "Weston_et_al_2023"))

v110 <- core_history %>% filter(version == "1.1.0") %>% filter(!(study_id %in% unique(v100$study_id)))

v120 <- core_history %>% filter(version == "1.2.0") %>% 
  filter(!(study_id %in% unique(v100$study_id))) %>% 
  filter(!(study_id %in% unique(v110$study_id)))

past_versions <- bind_rows(v100, v110, v120)

versioned_cores <- right_join(past_versions, cores) %>% 
  mutate(version = case_when(is.na(version) ~ "1.7.0", T ~ version),
         date = case_when(is.na(date) ~ as.Date("2025-11-19"), T ~ date)) %>% 
  rename(version_date = date)

write_csv(versioned_cores, "temp/sheena/CCN_versioned_cores.csv")


# load in data
core_history <- read_csv("docs/synthesis_resources/core_synthesis_history.csv") %>% 
  mutate(study_id = recode(study_id, "Weston_et_al_2020" = "Weston_et_al_2023")) 

ces <- readxl::read_xlsx("temp/nggi/stock_data/Hilary_core_level_withTypology.xlsx", guess_max = 2000) %>% 
  drop_na(stock_MgCha_100cm) %>% 
  select(study_id, site_id, core_id, habitat, Sed_setting, Geo_setting)

# read in core stocks and prepare the table for visualization 
cores <- read_csv("temp/nggi/stock_data/ccn_soilstock_20260824.csv") %>% 
  drop_na(stock_MgCha_100cm) %>% 
  # filter(habitat == "mangrove") %>% 
  # assign continent, region, hemisphere
  mutate(hemisphere = case_when(longitude < 19 ~ "AEP", T ~ "IWP"), # aep left and iwp right
         country = case_when(country == "Micronesia" ~ "Federated States of Micronesia", # only way for countrycode to assign 
                             admin_division == "Amapá" ~ "Brazil", 
                             T ~ country), 
         region = countrycode::countrycode(sourcevar = country,
                                           origin = "country.name",
                                           destination = "region"),
         continent = countrycode::countrycode(sourcevar = country,
                                              origin = "country.name",
                                              destination = "continent"), 
         # change names for plotting
         country = recode(country, 
                          "Federated States of Micronesia" = "Micronesia", 
                          "Democratic Republic of the Congo" = "Congo DRC",
                          "Russian Federation" = "Russia")) %>% 
  left_join(ces)

# Isolate previous versions of the core synthesis
count(core_history, date, version) # check core count per version

v2018 <- cores %>% 
  filter(study_id %in% c(core_history %>% 
                           filter(version == "0.0.0") %>% 
                           distinct(study_id) %>% pull(study_id))) %>% 
  select(study_id, site_id, core_id, hemisphere, country, region, continent, habitat, stock_MgCha_100cm) %>% 
  rename(stock_MgCha_100cm_v2018 = stock_MgCha_100cm)

v2019 <- cores %>% 
  filter(study_id %in% c(core_history %>% 
                           filter(version == "0.2.0") %>% 
                           distinct(study_id) %>% pull(study_id))) %>% 
  select(study_id, site_id, core_id, hemisphere, country, region, continent, habitat, stock_MgCha_100cm) %>% 
  rename(stock_MgCha_100cm_v2019 = stock_MgCha_100cm)

v2020 <- cores %>% 
  filter(study_id %in% c(core_history %>% 
                           filter(version == "0.5.0") %>% 
                           distinct(study_id) %>% pull(study_id))) %>% 
  select(study_id, site_id, core_id, hemisphere, country, region, continent, habitat, stock_MgCha_100cm) %>% 
  rename(stock_MgCha_100cm_v2020 = stock_MgCha_100cm)

v2022 <- cores %>% 
  filter(study_id %in% c(core_history %>% 
                           filter(version == "0.7.0") %>% 
                           distinct(study_id) %>% pull(study_id))) %>% 
  select(study_id, site_id, core_id, hemisphere, country, region, continent, habitat, stock_MgCha_100cm) %>% 
  rename(stock_MgCha_100cm_v2022 = stock_MgCha_100cm)

v2023 <- cores %>% 
  filter(study_id %in% c(core_history %>% 
                           filter(version == "1.1.1") %>% 
                           distinct(study_id) %>% pull(study_id))) %>% 
  select(study_id, site_id, core_id, hemisphere, country, region, continent, habitat, stock_MgCha_100cm) %>% 
  rename(stock_MgCha_100cm_v2023 = stock_MgCha_100cm)

v2024 <- cores %>% 
  filter(study_id %in% c(core_history %>% 
                           filter(version == "1.2.0") %>% 
                           distinct(study_id) %>% pull(study_id))) %>% 
  select(study_id, site_id, core_id, hemisphere, country, region, continent, habitat, stock_MgCha_100cm) %>% 
  rename(stock_MgCha_100cm_v2024 = stock_MgCha_100cm)

# Present day version is the full core-level table

# Create core table with different versions
versioned_cores <- full_join(v2018, v2019) %>% 
  full_join(v2020) %>%
  full_join(v2022) %>% 
  full_join(v2023) %>%
  full_join(v2024) %>% 
  full_join(cores) %>% 
  select(study_id, site_id, core_id, hemisphere, country, region, continent, habitat, Sed_setting, Geo_setting,
         contains("stock_MgCha_100cm")) %>% 
  # stock_MgCha_100cm, stock_MgCha_100cm_v2019, stock_MgCha_100cm_v2023) %>% 
  pivot_longer(cols = -c(study_id, site_id, core_id, hemisphere, country, region, continent, habitat, Sed_setting, Geo_setting), 
               names_to = "version", values_to = "stock_MgCha_100cm") %>% 
  mutate(version = case_when(version == "stock_MgCha_100cm" ~ "2025", 
                             T ~ str_sub(version, -4, -1))
         # Geo_setting = case_when(is.na(Geo_setting) ~ "Unclassified",
         #                         Sed_setting == "Carbonate" ~ "Carbonate",
         #                         T ~ Geo_setting),
         # Geo_setting = factor(Geo_setting, levels = c("Delta", "Estuary", "Lagoon", "Open coast", "Carbonate", "Unclassified"))
  ) %>% 
  drop_na(stock_MgCha_100cm) 