library(tidyverse)
library(janitor)

df <- read_csv("data/telco_churn.csv") |> clean_names()

# Check: missing total_charges ellaam tenure = 0 aa?
df |> filter(is.na(total_charges)) |> select(tenure, monthly_charges, total_charges)

df <- df |>
  mutate(
    total_charges  = replace_na(total_charges, 0),
    senior_citizen = factor(senior_citizen, levels = c(0, 1), labels = c("No", "Yes"))
  ) |>
  select(-customer_id) |>
  mutate(across(where(is.character), as.factor))

# Feature engineering
df <- df |>
  mutate(
    tenure_group = cut(tenure, breaks = c(-1, 12, 24, 48, 72),
                       labels = c("0-1y", "1-2y", "2-4y", "4-6y")),
    avg_monthly_spend = ifelse(tenure == 0, monthly_charges, total_charges / tenure),
    num_services = (online_security == "Yes") + (online_backup == "Yes") +
      (device_protection == "Yes") + (tech_support == "Yes") +
      (streaming_tv == "Yes") + (streaming_movies == "Yes")
  )

saveRDS(df, "data/clean.rds")
glimpse(df)
sum(is.na(df))