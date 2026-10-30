
# packages
library(here)
library(tidyverse)
library(janitor)
library(lubridate)

# Load data
data <- read_csv(here("projects", 
                      "literature-tracking", 
                      "data", 
                      "2026-10-07_ala-publications.csv"
))

# Wrangle
# extract relevant date data in correct format, select columns
dataclean <- data |>
  clean_names() |> # clean column names
  mutate(
    date = lubridate::ymd(date, truncated = 2),
    date_added_clean = lubridate::ymd_hms(date_added),
    date_added_month = month(date_added_clean, label = TRUE),
    date_added_year = year(date_added_clean),
    year_month = lubridate::floor_date(date, "month") |> format("%Y-%m"),
    quarter = quarter(date, type = "year.quarter"),
    quarter_formatted = paste(year(date), quarter(date), sep = " Q"),
    quarter_formatted = factor(quarter, levels = sort(unique(quarter)), ordered = TRUE)
  ) |>
  select(title, date, author, publication_year, item_type, publication_title,
         publisher, place,
         doi, url, manual_tags, date_added, 
         date_added_clean, date_added_month, date_added_year, 
         place, year_month, quarter, quarter_formatted)

dataclean_filtered <- dataclean |>
  filter(if_any(everything(), ~ str_detect(., regex("department", ignore_case = TRUE))))


## Specify date range
publications_in_date_range <- dataclean |>
  filter(date_added_clean >= ymd("2025-07-01"),
         date_added_clean <= ymd("2026-06-30")) |>
  # filter(date >= ymd("2025-07-01"),
  #        date <= ymd("2026-06-30")) |>
  filter(publication_year %in% c("2025", "2026"))

# coding financial year
test <- dataclean |>
  mutate(
    fy_end = if_else(month(date) >= 7, year(date) + 1, year(date)),
    fin_year = if_else(
      fy_end <= 2010,                       # FY ending 30 June 2010 or earlier
      "Before 2010-11",
      paste0(fy_end - 1, "-", substr(fy_end, 3, 4))
    ),
    fin_year = factor(
      fin_year,
      levels = c("Before 2010-11",
                 sort(setdiff(unique(fin_year), "Before 2010-11")))
    )
  )


# test |>
#   group_by(fin_year) |>
#   count()

#### Numbers ####

# Total
total <- dataclean |> count()

# Financial year total
fin_total <- test |>
  slice_max(fin_year, n = 1, with_ties = TRUE) |>
  count()

# current quarter total
current_q <- paste(year(lubridate::today()), quarter(lubridate::today()), sep = " Q")

quarter_total <- dataclean |>
  filter(quarter == current_q) |>
  count()

publications_in_date_range |>
  count()

publications_in_date_range |>
  group_by(item_type) |>
  count(sort = TRUE)

# top journals
publications_in_date_range |>
  group_by(publication_title) |>
  count() |>
  arrange(desc(n)) |>
  drop_na(publication_title) |>
  head(20)


# Separate tags into separate rows (allowing more than one row per paper)
data_long <- dataclean |>
  mutate(tags = manual_tags |> as.character() |> strsplit(";")) |> # split names where there is a semicolon
  unnest(tags) |> 
  # select(manual_tags, tags)
  mutate(
    category = tags |> str_extract(".*(?= -)") |> str_trim(),
    tags = tags |> str_replace("^[^-]*-\\s*", "") |> str_trim() # trim whitespace around string 
  )

use <- data_long |>
  filter(category == "Use") |>
  group_by(tags) |>
  count() |> 
  arrange(desc(n))

# plot
bar_use <- ggplot(data = use) + 
  geom_bar(
    aes(x = reorder(tags, n), y = n, fill = tags),
    stat = "identity") + 
  ltc::scale_fill_ltc("paloma") + 
  coord_flip() + 
  pilot::theme_pilot(grid = "v",
                     axes = "") + 
  theme(
    legend.position = "none",
    axis.title.x = element_blank(),
    axis.title.y = element_blank()
  )


taxa <- data_long |>
  filter(category == "Taxa") |>
  group_by(tags) |>
  count() |> 
  arrange(desc(n))

# plot
bar_taxa <- ggplot(data = taxa) + 
  geom_bar(
    aes(x = reorder(str_wrap(tags, 20), n), y = n, fill = tags),
    stat = "identity") + 
  ltc::scale_fill_ltc("casa_natal") + 
  coord_flip() + 
  pilot::theme_pilot(grid = "v",
                     axes = "") + 
  theme(
    legend.position = "none",
    axis.title.x = element_blank(),
    axis.title.y = element_blank()
  )


# data_long |>
#   filter(category == "Use") |>
#   distinct(title)

topic <- data_long |>
  filter(category == "Topic") |>
  group_by(tags) |>
  count()

# plot
bar_topic <- ggplot(data = topic) + 
  geom_bar(
    aes(x = reorder(tags, n), y = n, fill = tags),
    stat = "identity") + 
  ltc::scale_fill_ltc("gaby") + 
  coord_flip() + 
  pilot::theme_pilot(grid = "v",
                     axes = "") + 
  theme(
    legend.position = "none",
    axis.title.x = element_blank(),
    axis.title.y = element_blank()
  )




## Time plot

by_month <- dataclean |>
  # filter(date_added_year > 2024) |>
  mutate(year = year(date)) |>
  # filter(year > 2024) |>
  group_by(year_month) |>
  count() |>
  mutate(year_month = ym(year_month))

bar_by_month <- ggplot(data = by_month,
       aes(x = year_month,
           y = n)) + 
  geom_bar(stat = "identity") +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  pilot::theme_pilot()


# quarterly
by_quarter <- dataclean |>
  # drop_na(date) |>
  mutate(quarter = floor_date(date, "quarter")) |>
  group_by(quarter) |>
  count()

bar_by_quarter <- ggplot(data = by_quarter,
                       aes(x = quarter,
                           y = n)) + 
  geom_bar(stat = "identity") +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  pilot::theme_pilot()

# quarterly
by_fin_year <- test |>
  drop_na(date) |>
  # mutate(quarter = floor_date(date, "quarter")) |>
  group_by(fin_year) |>
  count()

bar_by_fin_year <- ggplot(data = by_fin_year,
                       aes(x = fin_year,
                           y = n)) + 
  geom_bar(stat = "identity") +
  # scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  pilot::theme_pilot() + 
  theme(
    axis.text.x = element_text(angle = -40, hjust = 0)
  )

