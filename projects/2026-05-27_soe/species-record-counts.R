# ------------------------------------------------------------#
# Title: 

# ------------------------------------------------------------#


library(readxl)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(galah)
library(readr)
library(showtext)
font_add_google("Roboto", "roboto")
showtext_auto()

search_all(lists, "dr656") |>
  show_values()

counts <- galah_call() |>
  filter(species_list_uid == "dr656") |>
  group_by(scientificName) |>
  atlas_counts()

epbc_list <- read_csv(here::here("projects", "2026-05-27_soe", "data", "epbc-list.csv")) |>
  janitor::clean_names()

epbc_counts <- epbc_list |>
  left_join(counts, 
            join_by(scientific_name == scientificName)) |>
  replace_na(list(count = 0))

# percentages
# (this is where the idea of 40 or more records came from)
epbc_counts |>
  select(scientific_name, count) |>
  slice_max(order_by = count, prop = 0.75) |>
  arrange(count)




# Get data

all_animals <- read_csv(here::here("projects", "2026-05-27_soe", "data", "animalia-2026-06-11.csv")) |>
  janitor::clean_names() |>
  filter(taxon_rank %in% c("species", "subspecies"))

plants <- read_csv(here::here("projects", "2026-05-27_soe", "data", "plantae-2026-06-11.csv")) |>
  janitor::clean_names() |>
  filter(taxon_rank %in% c("species", "subspecies"))

fungi <- read_csv(here::here("projects", "2026-05-27_soe", "data", "fungi-2026-06-11.csv")) |>
  janitor::clean_names() |>
  filter(taxon_rank %in% c("species", "subspecies"))

# all_taxa <- read_excel(here::here("projects", "2026-05-27_soe", "data", "AllalaSpeciesChecklist25-2025-12-11.xlsx"),
#                        sheet = "All species") |>
#   janitor::clean_names()


# find classes to omit for invertebrate search
# vertebrata <- search_taxa("vertebrata")$taxon_concept_id
# galah_call() |>
#   identify(vertebrata) |>
#   filter(rank == class) |>
#   atlas_taxonomy()

birds <- all_animals |>
  filter(
    class == "AVES"
  )

reptiles <- all_animals |>
  filter(
    class == "REPTILIA"
  )

amphibians <- all_animals |>
  filter(
    class == "AMPHIBIA"
  )

inverts <- all_animals |>
  filter(
    !class %in% c("AMPHIBIA", "AVES", "MAMMALIA", "REPTILIA", "ACTINOPTERYGII", "CHONDRICHTHYES", "SARCOPTERYGII")
    )

fishes <- all_animals |>
  filter(
    order %in% c("MYXINIFORMES", "PETROMYZONIFORMES") | # jawless fish
    class %in% c("ACTINOPTERYGII", "SARCOPTERYGII", "CHONDRICHTHYES")
  )

mammals <- all_animals |>
  filter(
    class == "MAMMALIA"
  )



birds_filled |>
  mutate(
    n_category = case_when(
      count >= 10 ~ ">= 10 records",
      count >= 1 ~ ">= 1 record",
      count < 1 ~ "No records"
    )
  ) |>
  group_by(n_category) |>
  count()


# species stuff ----
# 
# get_records <- function(df) {
# 
#   # download occurrence records
#   result <- galah_call() |>
#     filter(taxonConceptID == df) |>
#     group_by(taxonConceptID) |>
#     atlas_counts()
# 
#   return(result)
# }


## BIRDS

get_records_split <- function(df) {
  
  # download occurrence records
  result <- galah_call() |>
    filter(taxonConceptID == df) |>
    filter(taxonRank %in% c("species", "subspecies")) |>
    group_by(taxonConceptID) |>
    atlas_counts()
  
  return(result)
}

birds_split <- birds |>
  group_split(grp = as.integer(gl(n(), 40, n())), .keep = FALSE) |>
  map(\(df)
      df |>
        pull(taxon_id))

birds_ala <- birds_split |>
  map(
    \(df)
    get_records_split(df),
    .progress = TRUE
  ) |>
  bind_rows() |>
  # remove duplicates
  filter(!duplicated(taxonConceptID))

birds_joined <- birds |>
  left_join(birds_ala,
            join_by(taxon_id == taxonConceptID))

birds_filled <- birds_joined |>
  replace_na(list(count = 0)) |>
  mutate(
    id_group = "birds"
  )

# Worth noting that some of these are not native to Australia
birds_filled |>
  filter(count == 0) |>
  pull(taxon_id) |>
  search_taxa()

readr::write_csv(birds_filled,
                 here::here("projects", "2026-05-27_soe", "data-counts", "birds.csv"))


## INVERTEBRATES

inverts_split <- inverts |>
  group_split(grp = as.integer(gl(n(), 40, n())), .keep = FALSE) |>
  map(\(df)
      df |>
        pull(taxon_id))

inverts_ala <- inverts_split |>
  map(
    \(df)
    get_records_split(df),
    .progress = TRUE
  ) |>
  bind_rows() |>
  # remove duplicates
  filter(!duplicated(taxonConceptID))

inverts_joined <- inverts |>
  left_join(inverts_ala,
            join_by(taxon_id == taxonConceptID))

inverts_filled <- inverts_joined |>
  replace_na(list(count = 0)) |>
  mutate(
    id_group = "invertebrates"
  )

# Worth noting that some of these are not native to Australia
inverts_filled |>
  filter(count == 0) |>
  pull(taxon_id) |>
  search_identifiers()


readr::write_csv(inverts_filled,
                 here::here("projects", "2026-05-27_soe", "data-counts", "inverts.csv"))



## REPTILES

reptiles_split <- reptiles |>
  group_split(grp = as.integer(gl(n(), 40, n())), .keep = FALSE) |>
  map(\(df)
      df |>
        pull(taxon_id))

reptiles_ala <- reptiles_split |>
  map(
    \(df)
    get_records_split(df),
    .progress = TRUE
  ) |>
  bind_rows() |>
  # remove duplicates
  filter(!duplicated(taxonConceptID))

reptiles_joined <- reptiles |>
  left_join(reptiles_ala,
            join_by(taxon_id == taxonConceptID))

reptiles_filled <- reptiles_joined |>
  replace_na(list(count = 0)) |>
  mutate(
    id_group = "reptiles"
  )

# Worth noting that some of these are not native to Australia
reptiles_filled |>
  filter(count == 0) |>
  pull(taxon_id) |>
  search_identifiers()


readr::write_csv(reptiles_filled,
                 here::here("projects", "2026-05-27_soe", "data-counts", "reptiles.csv"))


## AMPHIBIANS

amphibians_split <- amphibians |>
  group_split(grp = as.integer(gl(n(), 40, n())), .keep = FALSE) |>
  map(\(df)
      df |>
        pull(taxon_id))

amphibians_ala <- amphibians_split |>
  map(
    \(df)
    get_records_split(df),
    .progress = TRUE
  ) |>
  bind_rows() |>
  # remove duplicates
  filter(!duplicated(taxonConceptID))

amphibians_joined <- amphibians |>
  left_join(amphibians_ala,
            join_by(taxon_id == taxonConceptID))

amphibians_filled <- amphibians_joined |>
  replace_na(list(count = 0)) |>
  mutate(
    id_group = "amphibians"
  )

# Worth noting that some of these are not native to Australia
amphibians_filled |>
  filter(count == 0) |>
  pull(taxon_id) |>
  search_identifiers()


readr::write_csv(amphibians_filled,
                 here::here("projects", "2026-05-27_soe", "data-counts", "amphibians.csv"))



## Fishes

fishes_split <- fishes |>
  group_split(grp = as.integer(gl(n(), 40, n())), .keep = FALSE) |>
  map(\(df)
      df |>
        pull(taxon_id))

fishes_ala <- fishes_split |>
  map(
    \(df)
    get_records_split(df),
    .progress = TRUE
  ) |>
  bind_rows() |>
  # remove duplicates
  filter(!duplicated(taxonConceptID))

fishes_joined <- fishes |>
  left_join(fishes_ala,
            join_by(taxon_id == taxonConceptID))

fishes_filled <- fishes_joined |>
  replace_na(list(count = 0)) |>
  mutate(
    id_group = "fishes"
  )

# Worth noting that some of these are not native to Australia
fishes_filled |>
  filter(count == 0) |>
  pull(taxon_id) |>
  search_identifiers()


readr::write_csv(fishes_filled,
                 here::here("projects", "2026-05-27_soe", "data-counts", "fishes.csv"))



## MAMMALS

mammals_split <- mammals |>
  group_split(grp = as.integer(gl(n(), 40, n())), .keep = FALSE) |>
  map(\(df)
      df |>
        pull(taxon_id))

mammals_ala <- mammals_split |>
  map(
    \(df)
    get_records_split(df),
    .progress = TRUE
  ) |>
  bind_rows() |>
  # remove duplicates
  filter(!duplicated(taxonConceptID))

mammals_joined <- mammals |>
  left_join(mammals_ala,
            join_by(taxon_id == taxonConceptID))

mammals_filled <- mammals_joined |>
  replace_na(list(count = 0)) |>
  mutate(
    id_group = "mammals"
  )

# Worth noting that some of these are not native to Australia
mammals_filled |>
  filter(count == 0) |>
  pull(taxon_id) |>
  search_identifiers()


readr::write_csv(mammals_filled,
                 here::here("projects", "2026-05-27_soe", "data-counts", "mammals.csv"))





## PLANTS

plants_split <- plants |>
  group_split(grp = as.integer(gl(n(), 40, n())), .keep = FALSE) |>
  map(\(df)
      df |>
        pull(taxon_id))

plants_ala <- plants_split |>
  map(
    \(df)
    get_records_split(df),
    .progress = TRUE
  ) |>
  bind_rows() |>
  # remove duplicates
  filter(!duplicated(taxonConceptID))

plants_joined <- plants |>
  left_join(plants_ala,
            join_by(taxon_id == taxonConceptID))

plants_filled <- plants_joined |>
  replace_na(list(count = 0)) |>
  mutate(
    id_group = "plants"
  )

# check
plants_filled |>
  filter(count == 0) |>
  pull(taxon_id) |>
  search_identifiers()


readr::write_csv(plants_filled,
                 here::here("projects", "2026-05-27_soe", "data-counts", "plants.csv"))



## FUNGI


fungi_split <- fungi |>
  group_split(grp = as.integer(gl(n(), 40, n())), .keep = FALSE) |>
  map(\(df)
      df |>
        pull(taxon_id))

fungi_ala <- fungi_split |>
  map(
    \(df)
    get_records_split(df),
    .progress = TRUE
  ) |>
  bind_rows() |>
  # remove duplicates
  filter(!duplicated(taxonConceptID))

fungi_joined <- fungi |>
  left_join(fungi_ala,
            join_by(taxon_id == taxonConceptID))

fungi_filled <- fungi_joined |>
  replace_na(list(count = 0)) |>
  mutate(
    id_group = "fungi"
  )

# Worth noting that some of these are not native to Australia
fungi_filled |>
  filter(count == 0) |>
  pull(taxon_id) |>
  search_identifiers()


readr::write_csv(fungi_filled,
                 here::here("projects", "2026-05-27_soe", "data-counts", "fungi.csv"))


## MERGE ----

data_merged <- bind_rows(
  birds_filled, 
  inverts_filled,
  reptiles_filled,
  amphibians_filled,
  fishes_filled,
  mammals_filled,
  plants_filled,
  fungi_filled
)

readr::write_csv(data_merged,
                 here::here("projects", "2026-05-27_soe", "data-counts", "2026-06-11_ala-counts.csv"))


data_merged <- read_csv(
  here::here("projects", "2026-05-27_soe", "data-counts", "2026-06-11_ala-counts.csv")
)

## START HERE

data_with_categories <- data_merged |>
  mutate(
    n_category = case_when(
      count >= 100 ~ ">= 100 records",
      count >= 40 ~ ">= 40 records",
      count >= 10 ~ ">= 10 records",
      count >= 1 ~ ">= 1 record",
      count < 1 ~ "No records"
    )
  ) 

# number of species by category
species <- data_with_categories |>
  group_by(id_group, n_category) |>
  count() |>
  rename(n_species = n)

# number of records by category
records <- data_with_categories |>
  group_by(id_group, n_category) |>
  mutate(
    n_records = sum(count)
  ) |>
  select(id_group, n_category, n_records) |>
  distinct(id_group, n_category, n_records)

# join
categories <- records |>
  full_join(species)

# calculate proportions of species
cat_with_prop <- categories |>
  ungroup() |>
  group_by(id_group) |>
  mutate(
    total_sp = sum(n_species),
    total_records = sum(n_records)
  ) |>
  group_by(id_group, n_category) |>
  mutate(
    proportion_of_species = n_species / total_sp,
    prop_label = scales::percent(proportion_of_species, accuracy = 0.1)
  )

group_order <- cat_with_prop |>
  filter(n_category == ">= 100 records") |>
  arrange(desc(proportion_of_species)) |>
  pull(id_group)

cat_with_prop <- cat_with_prop |>
  mutate(id_group = factor(id_group, levels = group_order))

# save
write_csv(
  cat_with_prop,
  here::here("projects", "2026-05-27_soe", "data-counts", "2026-06-19_ala-proportions.csv")
)

# PLOT

ggplot() + 
  geom_bar(data = cat_with_prop,
           aes(
             x = n_category,
             y = proportion_of_species,
             fill = id_group
           ),
           stat = "identity",
           colour = NA) + 
    scale_x_discrete(limits = c(">= 100 records", ">= 40 records", ">= 10 records", ">= 1 record", "No records")) +
  scale_y_continuous(labels = scales::percent_format(), expand = c(0,0), limits = c(0, 1)) + 
  # scale_x_discrete(expand = c(0,0)) + 
  pilot::scale_fill_pilot() + 
  pilot::theme_pilot(grid = "h",
                     axes = "") +
  labs(
    y = "Proportion of species & subspecies",
    subtitle = "Number of records on the ALA by species & subspecies"
  ) +
  facet_wrap( ~ id_group, ncol = 8) + 
  theme(
    text = element_text(family = "Roboto"),
    legend.position = "none",
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5),
    axis.title.x = element_blank()
  )


# save
showtext_opts(dpi = 300)
ggsave(
  here::here("projects", "2026-05-27_soe", "plots", "ala-proportions.png"),
  dpi = 300,
  width = 11.5,
  height = 7
)


# records

# Calculate the y position for all labels (just above the tallest bar)
label_y <- max(cat_with_prop$total_records) * 1.02  # 2% above the max bar

cat_with_prop |>
  group_by(id_group) |>
  distinct(total_records) |>
  ggplot() + 
  geom_bar(aes(
             x = id_group,
             y = total_records,
             fill = id_group
           ),
           stat = "identity",
           colour = NA) + 
  # geom_text(aes(
  #             x = id_group,
  #             y = label_y,
  #             label = id_group
  #           ),
  #           size = 3,
  #           vjust = 0) +
  scale_y_continuous(labels = scales::label_comma(), expand = c(0,0)) +
  pilot::scale_fill_pilot() + 
  pilot::theme_pilot(grid = "h",
                     axes = "") +
  labs(
    y = "Number of records",
    subtitle = "Number of records on the ALA (identified to species & subspecies)"
  ) +

  theme(
    text = element_text(family = "Roboto"),
    legend.position = "none",
    axis.text.x = element_text(),
    axis.title.x = element_blank()
  )

# save
showtext_opts(dpi = 300)
ggsave(
  here::here("projects", "2026-05-27_soe", "plots", "ala-records.png"),
  dpi = 300,
  width = 11.5,
  height = 7
)
