library(tidyverse)

set.seed(123)

# Number of participants and days
n_participants <- 120
n_days <- 3

# Participant-level data
participants <- tibble(
  participant_id = 1:n_participants,
  age = round(rnorm(n_participants, mean = 28, sd = 6)),
  gender = sample(c("F", "M", "NB"), n_participants, replace = TRUE, prob = c(0.6, 0.35, 0.05)),
  pss = round(rnorm(n_participants, mean = 18, sd = 6)),          # perceived stress
  rumination = round(rnorm(n_participants, mean = 40, sd = 12)),
  phq9 = round(rnorm(n_participants, mean = 8, sd = 4))
)

# Day-level data
daily <- expand_grid(
  participant_id = participants$participant_id,
  day = 1:n_days
) %>%
  mutate(
    sleep_hours = round(rnorm(n(), mean = 7, sd = 1), 1),
    daily_stress = pmin(pmax(round(rnorm(n(), mean = 4, sd = 2)), 0), 10),
    pos_affect = round(rnorm(n(), mean = 30, sd = 7)),
    neg_affect = round(rnorm(n(), mean = 15, sd = 6)),
    reaction_time = round(rnorm(n(), mean = 400, sd = 50))
  )

# Combine into one dataset
psych_data <- daily %>%
  left_join(participants, by = "participant_id") %>%
  select(participant_id, age, gender, pss, rumination, phq9,
         day, sleep_hours, daily_stress, pos_affect, neg_affect, reaction_time)

# Save CSV (optional)
# write_csv(psych_data, "psych_research_dataset.csv")

psych_data

# Filter participants with high stress
psych_highstress <- filter(psych_data, pss>20)

psych_data %>% filter(pss>20) %>% 
  mutate(week_hence = day + 7) %>% 
  group_by(gender) %>% 
  summarise(mean_dailystress = mean(daily_stress, na.rm = TRUE))

psych_data %>% group_by(gender) %>% 
  summarise(mean_dailystress = mean(daily_stress, na.rm = TRUE))
