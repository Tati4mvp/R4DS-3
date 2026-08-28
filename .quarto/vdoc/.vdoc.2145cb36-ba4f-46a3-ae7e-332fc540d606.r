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
dbListTables(con)
dbplyr_dist <- tbl(con, "district_scores")
dbplyr_dist
dbplyr_dist |>
  count(year) |>
  collect() |>
  arrange(year)
dbplyr_dist |>
  filter(!is.na(rla_score)) |>
  group_by(year) |>
  summarise(mean_rla_score = mean(rla_score)) |>
  arrange(year) |>
  show_query()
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
  mutate(state_change = rla_2023 - rla_2015) |>
  select(stateabb, state_name, state_change) |>
  arrange(stateabb) |>
  collect()
state_change
dbDisconnect(con, shutdown = TRUE)
#
#
#
#
