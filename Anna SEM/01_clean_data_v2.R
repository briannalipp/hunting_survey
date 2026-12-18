
# Data Cleaning for Hunting Support SEM


# ------------------------------------------------------------
# Load Packages
# ------------------------------------------------------------
library(dplyr)

# ------------------------------------------------------------
# Load Cleaned data w. weights
# ------------------------------------------------------------

# set directory where data is located
out_dir <- "C:/Users/ab206027/OneDrive - The University of Montana/Projects/Hunting DaTA"

all_data <- readRDS(file.path(out_dir, "personal_weights.rds")) 

# ------------------------------------------------------------
# Create new object w. variables for model
# ------------------------------------------------------------

hunt_data <- all_data %>%
  select(
    vsid, weight, 
    gender, age_cont, rural_urban, race_trinary,
    educ_binary, income_v1_15x, income_v2_pareto,
    political_ideology, id_consumptive, id_nonconsumptive,
    wvo_domination, wvo_mutualism,
    has_pets, hunter_status, eats_game_meat
  )

# Set model variables to remove non-complete cases
model_vars <- c("weight",
                "gender", "age_cont", "rural_urban", "race_trinary",
                "educ_binary", "income_v1_15x", "income_v2_pareto",
                "political_ideology", "id_consumptive", "id_nonconsumptive",
                "wvo_domination", "wvo_mutualism",
                "has_pets", "hunter_status", "eats_game_meat")

sum(complete.cases(hunt_data[model_vars])) # people who answered everything

hunt_data <- hunt_data %>% # drop those who didn't answer everything
  filter(complete.cases(across(all_of(model_vars))))


# ------------------------------------------------------------
# Recode variables to binary
# ------------------------------------------------------------

data_clean <- hunt_data %>%
  filter(gender %in% c("Male", "Female")) %>% # drops those who ID as "Other"
  mutate(
    male      = ifelse(gender == "Male", 1, 0),
    rural     = ifelse(rural_urban == "Rural", 1, 0),
    has_pets  = as.integer(has_pets),
    hispanic  = ifelse(race_trinary == "Hispanic", 1, 0),
    nonwhite  = ifelse(race_trinary == "Non-white non-Hispanic", 1, 0) 
    # white non-Hispanic is the reference group (0 for both of the above)
    )

# ------------------------------------------------------------
# Save data file locally
# ------------------------------------------------------------
saveRDS(hunt_data, file.path(out_dir, "AB_data.rds"))
