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
dbDisconnect(con, shutdown = TRUE)
#
#
#
#
