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
