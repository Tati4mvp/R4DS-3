#
#
#
#
#
#
#
#
#
#| message: false
library(tidyverse)
library(DBI)
library(duckdb)
library(dbplyr)
#
#
#
con <- dbConnect(duckdb(), "data/seda_2025.duckdb", read_only = TRUE)
dbplyr_dist <- tbl(con, "district_scores")
#
#
#
#| cache: true
#| cache.extra: !expr file.mtime("data/seda_2025.duckdb")
scores_2015 <- dbplyr_dist |>
  filter(year == 2015, !is.na(rla_score)) |>
  select(district_id, district_name, rla_2015 = rla_score)
scores_2023 <- dbplyr_dist |>
  filter(year == 2023, !is.na(rla_score)) |>
  select(district_id, rla_2023 = rla_score)
score_change <- scores_2015 |>
  inner_join(scores_2023, by = "district_id") |>
  mutate(score_change = rla_2023 - rla_2015) |>
  select(district_id, district_name, score_change) |>
  arrange(district_id) |>
  collect()
state_scores_2015 <- tbl(con, "state_scores") |>
  filter(year == 2015, !is.na(rla_score)) |>
  select(stateabb, state_name, rla_2015 = rla_score)
state_scores_2023 <- tbl(con, "state_scores") |>
  filter(year == 2023, !is.na(rla_score)) |>
  select(stateabb, rla_2023 = rla_score)
state_change <- state_scores_2015 |>
  inner_join(state_scores_2023, by = "stateabb") |>
  mutate(rla_change = rla_2023 - rla_2015) |>
  select(stateabb, state_name, rla_change) |>
  arrange(rla_change) |>
  collect()
state_change
#
#
#
dist_2023 <- dbplyr_dist |>
  filter(year == 2023, !is.na(rla_score)) |>
  collect()
district_count <- n_distinct(dist_2023$district_id)

ggplot(dist_2023, aes(x = rla_score)) +
  geom_histogram(bins = 30, color = "white") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    title = "Distribution of 2023 Reading Scores",
    subtitle = paste("Scores from", district_count, "districts"),
    x = "Reading score",
    y = "Number of districts",
    caption = "Source: SEDA 2025 database"
  )
#
#
#
score_change_plot <- score_change |>
  mutate(
    rla_change = score_change,
    direction = if_else(rla_change >= 0, "Positive", "Negative")
  )

ggplot(score_change_plot, aes(x = rla_change, fill = direction)) +
  geom_histogram(bins = 30, color = "white") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    title = "Distribution of District Reading Score Changes",
    subtitle = paste("2015 to 2023 changes for", n_distinct(score_change$district_id), "districts"),
    x = "Reading score change",
    y = "Number of districts",
    fill = "Change direction",
    caption = "Source: SEDA 2025 database"
  )
#
#
#
atus_con <- dbConnect(duckdb(), "data/atus.duckdb", read_only = TRUE)
dbplyr_act <- tbl(atus_con, "activities")
dbplyr_resp <- tbl(atus_con, "respondents")
dbplyr_codes <- tbl(atus_con, "activity_codes")
dbplyr_act |> summarise(n = n()) |> collect()
dbplyr_resp |> summarise(n = n()) |> collect()
dbplyr_codes |> summarise(n = n()) |> collect()
activity_counts <- dbplyr_act |>
  inner_join(dbplyr_codes, by = "activity_code") |>
  count(major_name, sort = TRUE) |>
  collect()
activity_counts
activity_duration <- dbplyr_act |>
  inner_join(dbplyr_codes, by = "activity_code") |>
  group_by(major_name) |>
  summarise(avg_duration_min = mean(duration_min, na.rm = TRUE)) |>
  arrange(desc(avg_duration_min)) |>
  collect()
activity_duration
respondent_counts <- dbplyr_resp |>
  count(sex, employment_status) |>
  collect()
respondent_counts
respondent_year_counts <- dbplyr_resp |>
  count(year) |>
  arrange(year) |>
  collect()
respondent_year_counts
weekday_not_lf_minutes <- dbplyr_resp |>
  filter(day_type == "Weekday", employment_status == "Not in labor force") |>
  inner_join(dbplyr_act, by = "tucaseid") |>
  inner_join(dbplyr_codes, by = "activity_code") |>
  group_by(tucaseid, major_name) |>
  summarise(minutes = sum(duration_min, na.rm = TRUE)) |>
  arrange(tucaseid, major_name) |>
  collect()
weekday_not_lf_minutes
#
#
#
#
