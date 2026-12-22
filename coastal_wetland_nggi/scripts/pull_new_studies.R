library(tidyverse)

nggi_2022_bib <- read_csv("coastal_wetland_nggi/report/NGGI_2022_CAR_bibliography.csv")

core_n <- nrow(read_csv("data/CCN_cores.csv"))
cores <- read_csv("data/CCN_cores.csv", guess_max = core_n) %>% 
  filter(admin_division %in% c("Washington", "Oregon")) %>% 
  distinct(study_id, site_id, core_id, country, admin_division)

# present synth
curr_cores <- read_csv("https://ndownloader.figshare.com/files/53614454", guess_max = 17000) %>% 
  filter(admin_division %in% c("Washington", "Oregon")) %>% 
  distinct(study_id, site_id, core_id, country, admin_division)

new_cores <- anti_join(curr_cores, cores) %>% count(study_id, admin_division)


curr_bib <- read_csv("https://ndownloader.figshare.com/files/53614472", guess_max = 17000) %>% 
  filter(study_id == "Poppe_et_al_2024")

