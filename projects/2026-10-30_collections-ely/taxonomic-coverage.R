
library(readxl)
library(galah)
library(dplyr)
library(readr)
library(tidyr)
library(here)
library(ggplot2)
library(ltc)
library(geomtextpath) # remotes::install_github("AllanCameron/geomtextpath")
library(marquee)
library(ggnewscale)
library(showtext)
font_add_google("Roboto", "roboto")
showtext_auto()

# Data of all species on ALA
# IMPORTANT NOTE: This includes some non-native species with data on the ALA, meaning numbers differ to a list of  
#                 Australian taxa only
ala_species_and_counts <- read_csv(here("projects", "ala_complete-list", "data", "2026-10-30_ala-species-with_counts.csv"))

# species_joined <- ala_species_and_counts |>
#   select(species_name, vernacular_name, number_of_records) |>
#   right_join(species_all, 
#              join_by(species_name == scientific_name)
#   ) |>
#   replace_na(list(number_of_records = 0)) # replace NAs with 0s




## Using galah

galah_call() |>
  group_by(basisOfRecord) |>
  atlas_counts(type = "species")

# big overall totals
all_recorded_species <- galah_call() |>
  atlas_counts(type = "species")

all_obs <- galah_call() |>
  atlas_counts()


# total species observed from human observations vs preserved specimen
galah_call() |>
  filter(basisOfRecord == c("HUMAN_OBSERVATION", "PRESERVED_SPECIMEN")) |>
  group_by(basisOfRecord) |>
  atlas_counts(type = "species")


# As a test, here are all the observations by taxonRank
ranks <- search_all(fields, "taxonRank") |>
  show_values()

galah_call() |>
  filter(basisOfRecord == c("HUMAN_OBSERVATION", "PRESERVED_SPECIMEN")) |>
  group_by(taxonRank) |>
  atlas_counts()


# Number of observations identified to the rank of 'species'
# (in case the discrepancy between the total obs count above is unclear)

galah_call() |>
  identify("perameles") |>
  group_by(species) |>
  atlas_counts()

specimen <- galah_call() |>
  filter(basisOfRecord == "PRESERVED_SPECIMEN") |>
  group_by(species) |>
  atlas_counts(limit = 1e7)

humanobs <- galah_call() |>
  filter(basisOfRecord == c("HUMAN_OBSERVATION")) |>
  group_by(species) |>
  atlas_counts(limit = 1e7)

other <- galah_call() |>
  filter(!basisOfRecord %in% c("HUMAN_OBSERVATION", "PRESERVED_SPECIMEN")) |>
  group_by(species) |>
  atlas_counts(limit = 1e7)

# NOTE: tried subspecies, and it doesn't add substantially more info, so 
#       sticking to species only
# specimen_sub <- galah_call() |>
#   filter(basisOfRecord == "PRESERVED_SPECIMEN") |>
#   group_by(subspecies) |>
#   atlas_counts(limit = 1e7)
# 
# humanobs_sub <- galah_call() |>
#   filter(basisOfRecord == c("HUMAN_OBSERVATION")) |>
#   group_by(subspecies) |>
#   atlas_counts(limit = 1e7)


# Species unique to humanobs data
only_humanobs <- humanobs |>
  filter(!species %in% specimen$species) |>
  nrow()

# Species unique to specimen data
only_specimen <- specimen |>
  filter(!species %in% humanobs$species) |>
  nrow()

only_other <- other |>
  filter(!species %in% humanobs$species & !species %in% specimen$species) |>
  nrow()


# species with observations
with_counts <- ala_species_and_counts |>
  filter(!is.na(count)) |>
  nrow()


# proportion of species that have been observed
with_counts/nrow(ala_species_and_counts)

only_specimen/with_counts # proportion of observed species exclusively from specimens
only_humanobs/with_counts # proportion of observed species exclusively from human obs

# make an other category
only_other <- with_counts - (only_specimen + only_humanobs)
unobserved <- nrow(ala_species_and_counts) - with_counts


# tibble with stuff i wanna plot
species_data_summary <- tibble(
  source = c("only recorded by collections", "only recorded by citizen science", "recorded by one or more sources", "unrecorded species"),
  species = c(only_specimen, only_humanobs, only_other, unobserved),
  species_observed = with_counts,
  species_all = ala_species_and_counts |> nrow(),
  prop_observed = species/species_observed,
  prop_all = species/species_all
)

# formatting for plot
species_data_clean <- species_data_summary |>
  # arrange(desc(species)) %>%
  mutate(
    prop_observed_label = glue::glue("{round(prop_all*100, 1)}%", sep = ""),
    prop_all_label = glue::glue("{round(prop_all*100, 1)}%", sep = ""),
    # records_comma = scales::comma(records),
    prop_label = ifelse(prop_all < .02, NA_character_, scales::percent(prop_all, .1)),
    source_label = ifelse(source %in% c("unrecorded species"), NA_character_, source),
    lab.ypos = cumsum(prop_all) - 0.5*prop_all,
    # xmin = c(0, 49.6),
    # xmax = c(49.6, 100),
    # xdist = xmax - xmin
  )

recorded_or_not <- tibble(
  recorded = c("recorded species", "unrecorded species"),
  species = c(with_counts, nrow(ala_species_and_counts) - with_counts),
  species_all = ala_species_and_counts |> nrow(),
  prop_recorded = species/species_all
) 

## PLOT

pal <- ltc("alger", 5, "discrete")
pal <- ltc("franscoise", 7, "continuous")

# start angle
before_frac <- with(species_data_clean,
                    sum(prop_all[source %in% c("unrecorded species", "recorded by one or more sources")]) /
                      sum(prop_all))

start_angle <- pi / 2 - 2 * pi * before_frac   # 3 o'clock minus the unobserved slice



plot <- species_data_clean |>
  ggplot() +
  geom_col(aes(x = 1, y = prop_all, fill = source),
           colour = ifelse(species_data_clean$source %in% "unrecorded species", "white", NA), # separate recorded vs unrecorded
           linewidth = 1.5
           ) +
  # source labels
  geom_textpath(aes(x = 2, y = prop_all, label = source_label, colour = source),
                position = position_stack(vjust = 0.5),
                angle = 90,
                size = 5,
                family = "roboto") +
  # percentages
  geom_textpath(aes(x = 1, y = prop_all, label = prop_label, group = source),
                position = position_stack(vjust = 0.5),
                angle = 90,
                size = 5,
                colour = "white",
                family = "roboto") +
  scale_fill_manual(values = c(
    "unrecorded species" = "grey80",
    "recorded by one or more sources" = "#ACAB80",
    "only recorded by collections" = "#305027",
    "only recorded by citizen science" = "#8698BC"
  )) +
  scale_colour_manual(values = c(
    "unrecorded species" = "grey60",
    "recorded by one or more sources" = "#94936f",
    "only recorded by collections" = "#305027",
    "only recorded by citizen science" = "#8698BC"
  )) +
  xlim(-1, 3) +
  pilot::theme_pilot(grid = "", axes = "") +
  coord_polar(theta = "y", start = start_angle, direction = -1) + 
  guides(fill = guide_legend(title = "")) + 
  theme(
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    axis.text.x = element_text(family = "roboto", colour = "white", face = "bold"),
    axis.text.y = element_blank(),
    legend.position = "none",
    plot.margin = margin(t=.5, l=.5, b=.5, r=.5, unit = "cm")
  ) 

plot

# create inside lane for second grouping of labels
lane <- recorded_or_not |>
  arrange(desc(recorded)) |>
  mutate(ymax = cumsum(prop_recorded),
         ymin = ymax - prop_recorded,
         ymin = ymin + .003,
         ymax = ymax - .003
         ) |>
  pivot_longer(c(ymin, ymax), values_to = "y")

# add inside lane
plot +
  ggnewscale::new_scale_colour() +
  geom_textline(
    data = lane,
    aes(x = .3, y = y, label = recorded, group = recorded, colour = recorded),
    orientation = "y",
    hjust = 0.5,
    linewidth = .9,
    size = 4,
    gap = TRUE,
    family = "roboto"
  ) + 
  scale_colour_manual(values = c(
    "unrecorded species" = "grey60",
    "recorded species" = "#5b7649"
  ))

# Optional title
# marquee_title <- marquee::marquee_glue(
#   "Taxonomic coverage of {scales::comma(nrow(ala_species_and_counts))} described species in the Atlas of Living Australia"
#   )
# 
# plot2 + 
#   labs(title = marquee_title) +
#   theme(
#     plot.title = element_marquee(width = unit(1, "npc")),
#     plot.title.position = "plot"
#   )


# save plot
showtext_opts(dpi = 350)
ggsave(here::here(
  "projects",
  "2026-10-30_collections-ely",
  "donut_taxonomic-source.png"
  ),
  dpi = 350,
  height = 9,
  width = 9
  )
