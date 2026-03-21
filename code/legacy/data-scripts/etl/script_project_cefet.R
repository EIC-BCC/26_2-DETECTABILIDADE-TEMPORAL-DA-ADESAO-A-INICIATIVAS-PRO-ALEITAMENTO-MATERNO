### LOAD PACKAGES

t0 <- Sys.time()

pacman::p_load(tidyverse, rio, hablar)


### DATA IMPORT

tham_data <- import("../../sprints/moh/tham/IHAC_BLH_MC.csv")
glimpse(tham_data)

sinasc_trans <- import("../../sprints/sinasc/sinasc_data_treated/sinasc_trans_data/sinasc_trans_cefet_cnes_month.RData")
glimpse(sinasc_trans)

sim_trans <- import("../../sprints/sim/sim-do/sim_data_treated/sim_trans_data/sim_trans_cefet_cnes_month.RData")
glimpse(sim_trans)


### DATA WRANGLING

tham_data <- 
  tham_data %>% 
  mutate(CNES = str_pad(CNES, width = 7, side = "left", pad = 0L)) %>% 
  rename("CODE_CNES" = "CNES")

glimpse(tham_data)


### DATA CHECK

length(unique(tham_data$CODE_CNES)) # 472


length(unique(sinasc_trans$CODE_CNES)) # 21254

sinasc_trans %>% 
  group_by(FOUND_CNES) %>% 
  summarise(NU_CNES = n_distinct(CODE_CNES), .groups = "drop")


length(unique(sim_trans$CODE_CNES)) # 21254

sim_trans %>% 
  group_by(FOUND_CNES) %>% 
  summarise(NU_CNES = n_distinct(CODE_CNES), .groups = "drop")


length(setdiff(unique(tham_data$CODE_CNES), unique(sinasc_trans$CODE_CNES))) # PROBLEMA! (N: 19)
length(setdiff(unique(tham_data$CODE_CNES), unique(sim_trans$CODE_CNES))) # PROBLEMA! (N: 22)

length(setdiff(unique(sinasc_trans$CODE_CNES), unique(sim_trans$CODE_CNES))) # 10776
length(setdiff(unique(sim_trans$CODE_CNES), unique(sinasc_trans$CODE_CNES))) # PROBLEMA! (N: 1330)

tham_data %>% 
  filter(CODE_CNES %in% setdiff(unique(tham_data$CODE_CNES), unique(sinasc_trans$CODE_CNES)))


### DATA INTEGRATION

mortality_data <- 
  sinasc_trans %>% 
  left_join(sim_trans %>% 
              select(YEAR, MONTH, CODE_CNES, starts_with("NU_DEATH")), by = c("YEAR", "MONTH", "CODE_CNES")) %>% 
  left_join(tham_data %>% 
              select(CODE_CNES, starts_with("cred_")), by = "CODE_CNES") %>% 
  mutate(across(starts_with("NU_DEATH"), ~replace_na(., 0L))) %>% 
  mutate(MORTALITY_NEO_ALL = (NU_DEATH_NEO_ALL/NU_LB_ALL) * 1000) %>% 
  mutate(MORTALITY_NEO_0DAY = (NU_DEATH_NEO_0DAY/NU_LB_ALL) * 1000) %>% 
  mutate(MORTALITY_NEO_1to6DAYS = (NU_DEATH_NEO_1to6DAYS/NU_LB_ALL) * 1000) %>% 
  mutate(MORTALITY_NEO_0to6DAYS = (NU_DEATH_NEO_0to6DAYS/NU_LB_ALL) * 1000) %>% 
  mutate(MORTALITY_NEO_7to27DAYS = (NU_DEATH_NEO_7to27DAYS/NU_LB_ALL) * 1000) %>% 
  rationalize() %>% 
  select(YEAR, MONTH, FOUND_CNES, CODE_CNES, starts_with("cred_"), everything(.))

glimpse(mortality_data) # 6,121,152


# x <- mortality_data %>% filter(is.na(NU_DEATH_NEO_ALL))


### DATA SELFIE

format(object.size(mortality_data), units = "GB", digits = 3) # 0.758 Gb
print(summarytools::dfSummary(mortality_data, graph.col = F), method = "viewer", file = "./mortality_data_cefet_cnes.html")


### SAVE DATA

export(mortality_data, file = "./mortality_data_cefet.RData")

Sys.time() - t0 # 10.2019 mins

beepr::beep(8)


### THE END!

rm(list = ls())
gc()
