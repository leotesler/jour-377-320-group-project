# Analyze Data

# load libraries ----
library(tidyverse)
library(here)

# load data ----
data_v1 <- read_csv("clean_data/data_full_v1.csv")
data_v2 <- read_csv("clean_data/data_full_v2.csv")

# visualize changes ----
data_v1 |> 
  mutate(numerical_month = if_else(month == "July", 7,
                                   if_else(month == "August", 8,
                                           if_else(month == "September", 9,
                                                   if_else(month == "October", 10,
                                                           if_else(month == "November", 11,
                                                                   if_else(month == "December", 12, numerical_month))))))) |> 
  mutate(numerical_month = as.character(numerical_month),
         year = as.character(year),
         year_month = ymd(str_c(year, numerical_month, "01", sep = "-"))) |> 
  filter(detail_type == "Wager Details", location_type == "Total") |> 
  select(year_month, baseball, basketball, boxing_mma, football, golf,
         hockey, motor_race_event, other_event, other_sport, soccer, tennis) |> 
  group_by(year_month) |> 
  summarize(
    across(
      baseball:tennis,
      ~sum(.x, na.rm = TRUE)
    )
  ) |> 
  pivot_longer(cols = baseball:last_col(),
               names_to = "sport",
               values_to = "bets") |>
  filter(sport %in% c("football", "basketball", "baseball", "hockey", "golf", "tennis", "soccer", "other_sport")) |> 
  ggplot(aes(x = year_month, y = bets, colour = sport, group = sport)) +
  geom_line() +
  scale_color_discrete(
    labels = c(
      "baseball" = "Baseball",
      "basketball" = "Basketball",
      "football" = "Football",
      "golf" = "Golf",
      "hockey" = "Hockey",
      "soccer" = "Soccer",
      "tennis" = "Tennis",
      "other_sport" = "Other"
    )
  ) +
  labs(
    title = "Number of Bets By Sport Over Time, 2021-2025",
    subtitle = "Basketball, football, baseball have most volume, dropoff starts in late 2024",
    x = "Date",
    y = "# of Bets",
    color = "Sport",
    caption = "Source: Illinois Gaming Board, Graphic by Leo Tesler"
  ) +
  theme_minimal()

dir.create("plots")

ggsave(filename = "plots/bets_over_time.png")

# Percentage plot
data_v1_clean <- data_v1 |> 
  mutate(numerical_month = if_else(month == "July", 7,
                                   if_else(month == "August", 8,
                                           if_else(month == "September", 9,
                                                   if_else(month == "October", 10,
                                                           if_else(month == "November", 11,
                                                                   if_else(month == "December", 12, numerical_month))))))) |> 
  mutate(numerical_month = as.character(numerical_month),
         year = as.character(year),
         year_month = ymd(str_c(year, numerical_month, "01", sep = "-"))) |> 
  filter(detail_type == "Wager Details", location_type == "Total")

data_v1_clean |> 
  select(numerical_month, baseball, basketball, football, boxing_mma,
         golf, hockey, soccer, tennis, other_sport, motor_race_event) |> 
  group_by(numerical_month) |> 
  summarize(across(baseball:motor_race_event, ~mean(.x, na.rm = TRUE))) |> 
  pivot_longer(cols = baseball:last_col(), names_to = "sport", values_to = "avg_bets") |> 
  group_by(numerical_month) |> 
  mutate(percentage = avg_bets/sum(avg_bets, na.rm = TRUE)) |> 
  ungroup() |> 
  mutate(numerical_month = factor(
    as.numeric(numerical_month),
    levels = 1:12,
    labels = month.abb
  )) |> 
  ggplot(aes(x = numerical_month, y = percentage, colour = sport, group = sport)) +
  geom_line() +
  scale_color_discrete(
    labels = c(
      "baseball" = "Baseball",
      "basketball" = "Basketball",
      "football" = "Football",
      "golf" = "Golf",
      "hockey" = "Hockey",
      "soccer" = "Soccer",
      "tennis" = "Tennis",
      "other_sport" = "Other",
      "boxing_mma" = "Boxing/MMA",
      "motor_race_event" = "Motor Racing"
    )
  ) +
  labs(
    title = "Average Percentage Of Bets by Month, 2021-2025",
    subtitle = "Basketball, Football, Baseball dominate throughout the year",
    x = "Month",
    y = "% of Total Bets",
    caption = "Source: Illinois Gaming Board, Graphic by Leo Tesler",
    color = "Sport"
  )

ggsave(filename = "plots/average_pct_bets_month.png")
