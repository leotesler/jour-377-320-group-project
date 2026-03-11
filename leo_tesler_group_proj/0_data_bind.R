# Bind Year-by-Year data

# load libraries ----
library(tidyverse)
library(here)

# load data ----
data_21_v1 <- read_csv(here("raw_data_v1/gambling_2021_v1.csv")) |> 
  janitor::clean_names()
data_22_v1 <- read_csv(here("raw_data_v1/gambling_2022_v1.csv")) |> 
  janitor::clean_names() |> 
  rename(detail_type = total_wagers)
data_23_v1 <- read_csv(here("raw_data_v1/gambling_2023_v1.csv")) |> 
  janitor::clean_names() |> 
  rename(detail_type = total_wagers)
data_24_v1 <- read_csv(here("raw_data_v1/gambling_2024_v1.csv")) |> 
  janitor::clean_names() |> 
  rename(detail_type = total_wagers)
data_25_v1 <- read_csv(here("raw_data_v1/gambling_2025_v1.csv")) |> 
  janitor::clean_names() |> 
  rename(detail_type = total_wagers)

data_21_v2 <- read_csv(here("raw_data_v2/gambling_2021_v2.csv")) |> 
  janitor::clean_names()
data_22_v2 <- read_csv(here("raw_data_v2/gambling_2022_v2.csv")) |> 
  janitor::clean_names() |> 
  mutate(tier_1_wagers = as.numeric(tier_1_wagers),
         tier_1_handle = as.numeric(tier_1_handle),
         tier_2_wagers = as.numeric(tier_2_wagers),
         tier_2_handle = as.numeric(tier_2_handle),
         numerical_month = as.numeric(numerical_month),
         year = as.numeric(year))
data_23_v2 <- read_csv(here("raw_data_v2/gambling_2023_v2.csv")) |> 
  janitor::clean_names()
data_24_v2 <- read_csv(here("raw_data_v2/gambling_2024_v2.csv")) |> 
  janitor::clean_names()
data_25_v2 <- read_csv(here("raw_data_v2/gambling_2025_v2.csv")) |> 
  janitor::clean_names()

# bind and join ----
data_v1_full <- bind_rows(
  data_21_v1,
  data_22_v1,
  data_23_v1,
  data_24_v1,
  data_25_v1
) |> 
  filter(!is.na(year))

data_v2_full <- bind_rows(
  data_21_v2,
  data_22_v2,
  data_23_v2,
  data_24_v2,
  data_25_v2
)

handle <- data_v1_full |> 
  filter(detail_type == "Handle Details")

wager <- data_v1_full |> 
  filter(detail_type == "Wager Details")

data_full <- data_v2_full |> 
  left_join(data_v1_full, by = join_by(month, numerical_month, year, licensee, location_type))

data_full |> 
  filter(is.na(detail_type)) |> 
  select(year, month) |> 
  distinct()

data_v2_full |> 
  select(licensee) |> 
  arrange(licensee) |> 
  distinct() |> 
  print(n = Inf)

data_v2_full |> 
  left_join(data_v1_full, by = join_by(month, numerical_month, year, licensee, location_type),
            relationship = "one-to-many")
  

dir.create("clean_data")
write_csv(data_v1_full, "clean_data/data_full_v1.csv")
write_csv(data_v2_full, "clean_data/data_full_v2.csv")
