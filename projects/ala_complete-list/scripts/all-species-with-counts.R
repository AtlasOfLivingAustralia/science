# ---------------------------------------------------------------------------- #
# Title: Making complete ALA species list + counts
# Author: Dax Kellie
# Date: 30 Oct, 2026
# ---------------------------------------------------------------------------- #

library(readr)
library(dplyr)
library(here)
library(galah)

date <- "2026-10-30"

# list of kingdoms
# galah_call() |>
#   group_by(kingdom) |>
#   atlas_counts()

## HOW TO GET DATA:
# -- species
# Go to bie, search for kingdom, open desired kindom, navigate to classification tab
# Click 'download child taxa of xxx
# Find file in downloads, rename, save in ./data/ala/species/[date]/
# -- counts
# Go to biocache, search for kingdom, remove all data profile filters 
# (this is accomplished by clicking Settings on right side and unticking all boxes)
# On left bar under Taxon - Scientific name, click -> Choose more, Download button
# Find file in downloads, rename, save in ./data/ala/counts/[date]/


# species
animalia <- read_csv(here("data", "ala", "species", glue::glue(date), "animalia.csv"))
plantae <- read_csv(here("data", "ala", "species", glue::glue(date), "plantae.csv"))
fungi <- read_csv(here("data", "ala", "species", glue::glue(date), "fungi.csv"))
chromista <- read_csv(here("data", "ala", "species", glue::glue(date), "chromista.csv"))
protista <- read_csv(here("data", "ala", "species", glue::glue(date), "protista.csv"))
bacteria <- read_csv(here("data", "ala", "species", glue::glue(date), "bacteria.csv"))
archaea <- read_csv(here("data", "ala", "species", glue::glue(date), "archaea.csv"))
viruses <- read_csv(here("data", "ala", "species", glue::glue(date), "viruses.csv"))

# counts
c_animalia <- read_csv(here("data", "ala", "counts", glue::glue(date), "counts_animalia.csv")) |> mutate(kingdom = "Animalia")
c_plantae <- read_csv(here("data", "ala", "counts", glue::glue(date), "counts_plantae.csv")) |> mutate(kingdom = "Plantae")
c_fungi <- read_csv(here("data", "ala", "counts", glue::glue(date), "counts_fungi.csv")) |> mutate(kingdom = "Fungi")
c_chromista <- read_csv(here("data", "ala", "counts", glue::glue(date), "counts_chromista.csv")) |> mutate(kingdom = "Chromista")
c_protista <- read_csv(here("data", "ala", "counts", glue::glue(date), "counts_protista.csv")) |> mutate(kingdom = "Protista")
c_bacteria <- read_csv(here("data", "ala", "counts", glue::glue(date), "counts_bacteria.csv")) |> mutate(kingdom = "Bacteria")
c_archaea <- read_csv(here("data", "ala", "counts", glue::glue(date), "counts_archaea.csv")) |> mutate(kingdom = "Archaea")
c_viruses <- read_csv(here("data", "ala", "counts", glue::glue(date), "counts_viruses.csv")) |> mutate(kingdom = "Viruses")


# create a big ol' species list
joined <- animalia |>
  bind_rows(plantae, fungi, chromista, protista, bacteria, archaea, viruses) |>
  filter(taxonRank %in% c("species")) |>
  mutate(kingdom = stringr::str_to_sentence(kingdom)) # for avoiding many-to-many matching error

# create a big ol' counts list
counts_all <- bind_rows(c_animalia, c_plantae, c_fungi, c_chromista, c_protista, c_bacteria, c_archaea, c_viruses)


# duplication check
# duplicated <- joined |> count(scientificName) |> filter(n > 1)
# joined |> filter(scientificName %in% duplicated$scientificName) |> select(taxonRank, scientificName, kingdom)


# FULL dataset
joined_with_counts <- joined |>
  left_join(
    counts_all,
    join_by(scientificName == taxon_name, kingdom == kingdom)) |>
  select(taxonID, taxonRank, scientificName, count)


# save
write.csv(
  joined_with_counts,
  here::here("projects", "ala_complete-list", "data", "2026-10-30_ala-species-with_counts.csv")
  )



