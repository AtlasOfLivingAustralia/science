
library(readxl)
library(galah)
library(dplyr)
library(tidyr)
library(here)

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


# Species unique to humanobs data
only_humanobs <- humanobs |>
  filter(!species %in% specimen$species) |>
  nrow()

# Species unique to specimen data
only_specimen <- specimen |>
  filter(!species %in% humanobs$species) |>
  nrow()


# species with observations
with_counts <- joined_with_counts |>
  filter(!is.na(count)) |>
  nrow()


# proportion of species that have been observed
with_counts/nrow(joined_with_counts)

only_specimen/with_counts # proportion of observed species exclusively from specimens
only_humanobs/with_counts # proportion of observed species exclusively from human obs


tibble(
  source = c("preserved specimen", "human observation"),
  species = c(only_specimen, only_humanobs),
  species_observed = with_counts,
  species_all = joined_with_counts |> nrow()
)