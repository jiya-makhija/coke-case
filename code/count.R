library(here) 
library(readr)
library(dplyr)

df <- read_csv("/Users/jiyamakhija/Downloads/mgt159-project/coke_case_workspace/data/coke_pepsi_reddit_all.csv")

result <- df |>
  group_by(subreddit) |>
  summarise(
    has_coke  = any(grepl("coke|coca|cola", term, ignore.case = TRUE)),
    has_pepsi = any(grepl("pepsi",          term, ignore.case = TRUE)),
    .groups = "drop"
  ) |>
  mutate(category = case_when(
    has_coke  ~ "Coke",
    has_pepsi ~ "Pepsi",
    TRUE      ~ "Neither"
  )) |>
  count(category)

print(result)