## Script to Merge database version and date to the core-level table

library(tidyverse)

# load in data
core_history <- read_csv("docs/synthesis_resources/core_synthesis_history.csv") %>% 
  mutate(study_id = recode(study_id, "Weston_et_al_2020" = "Weston_et_al_2023")) 

cores <- read_csv("data/CCN_synthesis/CCN_cores.csv", guess_max = 17000)

# # there is a more elegant way of this but here we are
# v100 <- core_history %>% filter(version == "1.0.0") %>%
#   mutate(study_id = recode(study_id, "Weston_et_al_2020" = "Weston_et_al_2023"))
# 
# v110 <- core_history %>% filter(version == "1.1.0") %>% filter(!(study_id %in% unique(v100$study_id)))
# 
# v120 <- core_history %>% filter(version == "1.2.0") %>% 
#   filter(!(study_id %in% unique(v100$study_id))) %>% 
#   filter(!(study_id %in% unique(v110$study_id)))
# 
# past_versions <- bind_rows(v100, v110, v120)
# 
# versioned_cores <- right_join(past_versions, cores) %>% 
#   mutate(version = case_when(is.na(version) ~ "1.7.0", T ~ version),
#          date = case_when(is.na(date) ~ as.Date("2025-11-19"), T ~ date)) %>% 
#   rename(version_date = date)
# 


# Isolate previous versions of the core synthesis
count(core_history, date, version) # check core count per version

v2018 <- core_history %>% filter(version == "0.0.0")
  # cores %>% 
  # filter(study_id %in% c(core_history %>% 
  #                          filter(version == "0.0.0") %>% 
  #                          distinct(study_id) %>% pull(study_id))) %>% 
  # select(study_id, site_id, core_id, country, habitat) |> 
  # mutate(version = "0.0.0", version_year = 2018)

v2019 <- core_history %>% filter(version == "0.2.0") %>% 
  filter(!(study_id %in% unique(v2018$study_id)))
  # cores %>% 
  # filter(study_id %in% c(core_history %>% 
  #                          filter(version == "0.2.0") %>% 
  #                          distinct(study_id) %>% pull(study_id))) %>% 
  # select(study_id, site_id, core_id, country, habitat) |> 
  # mutate(version = "0.2.0", version_year = 2019)

v2020 <- core_history %>% filter(version == "0.5.0") %>% 
  filter(!(study_id %in% unique(c(v2018$study_id, v2019$study_id))))
  # cores %>% 
  # filter(study_id %in% c(core_history %>% 
  #                          filter(version == "0.5.0") %>% 
  #                          distinct(study_id) %>% pull(study_id))) %>% 
  # select(study_id, site_id, core_id, country, habitat) |> 
  # mutate(version = "0.5.0", version_year = 2020)

v2022 <- core_history %>% filter(version == "0.7.0") %>% 
  filter(!(study_id %in% unique(c(v2018$study_id, v2019$study_id, v2020$study_id))))
  # cores %>% 
  # filter(study_id %in% c(core_history %>% 
  #                          filter(version == "0.7.0") %>% 
  #                          distinct(study_id) %>% pull(study_id))) %>% 
  # select(study_id, site_id, core_id, country, habitat) |> 
  # mutate(version = "0.7.0", version_year = 2022)

v2023 <- core_history %>% filter(version == "1.1.1") %>% 
  filter(!(study_id %in% unique(c(v2018$study_id, v2019$study_id, v2020$study_id, v2022$study_id))))
  # cores %>% 
  # filter(study_id %in% c(core_history %>% 
  #                          filter(version == "1.1.1") %>% 
  #                          distinct(study_id) %>% pull(study_id))) %>% 
  # select(study_id, site_id, core_id, country, habitat) |> 
  # mutate(version = "1.1.1", version_year = 2023)

v2024 <- core_history %>% filter(version == "1.2.0") %>% 
  filter(!(study_id %in% unique(c(v2018$study_id, v2019$study_id, v2020$study_id, v2022$study_id, v2023$study_id))))
  # cores %>% 
  # filter(study_id %in% c(core_history %>% 
  #                          filter(version == "1.2.0") %>% 
  #                          distinct(study_id) %>% pull(study_id))) %>% 
  # select(study_id, site_id, core_id, country, habitat) |> 
  # mutate(version = "1.2.0", version_year = 2024)

# Present day version is the full core-level table
v2025 <- cores |> filter(!(study_id %in% unique(core_history$study_id))) |>
  select(study_id, core_id) |> 
  mutate(version = "1.7.0", date = as.Date("2025-01-01"))

# Create core table with different versions
versioned_cores <- bind_rows(v2018,v2019,v2020,v2022,v2023,v2024,v2025) |> 
  full_join(cores |> select(study_id, site_id, core_id, country, latitude, longitude, habitat)) |> 
  drop_na(habitat) |> 
  rename(version_date = date) |> 
  mutate(version = case_when(is.na(version) ~ "1.7.0", T ~ version),
         version_date = case_when(is.na(version_date) ~ as.Date("2025-01-01"), T ~ version_date), 
         version_year = year(version_date))

## Write cores 
write_csv(versioned_cores, "temp/sheena/CCN_versioned_cores.csv")
