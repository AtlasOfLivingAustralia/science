
library(readxl)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(galah)

data <- read_xlsx(here::here("projects", "2026-05-27_soe", "data", "cresswell_data.xlsx"),
                  sheet = "listings over time",
                  range = "A2:I236",
                  col_names = TRUE) |>
  janitor::clean_names()

# the `%/%` operator assigns each row a group number based on its position
# so every 9 rows gets a new number. Very cool
data_list <- split(data, (seq_len(nrow(data)) - 1) %/% 9)

data_edited <- data_list |>
  map(\(df)
      df |> 
        as_tibble() |>
        mutate(year = as_at_1_jan[[1]],
               total_critically_endangered = critically_endangered[[1]],
               total_endangered = endangered[[1]],
               total_vulnerable = vulnerable[[1]],
               total_extinct_in_the_wild = extinct_in_the_wild[[1]],
               total_conservation_dependent = conservation_dependent[[1]]
        ) |>
        rename(taxa_group = as_at_1_jan) |>
        slice(-1) |> 
        mutate(
          total_overall = sum(total)
        )) |>
  bind_rows()

data_edited |>
  select(total, total_overall, everything())

props <- data_edited |>
  mutate(across(1:7, ~replace_na(., 0))) |> # remove NAs
  mutate(
    prop_crit_end = critically_endangered / total_critically_endangered,
    prop_endangered = endangered / total_endangered,
    prop_vulnerable = vulnerable / total_vulnerable,
    prop_extinct = extinct_in_the_wild / total_extinct_in_the_wild,
    prop_cons_dep = conservation_dependent / total_conservation_dependent,
    prop_overall = total/total_overall
  ) |>
  select(taxa_group, year,
         prop_overall, prop_crit_end, prop_endangered, prop_vulnerable,
         prop_extinct, prop_cons_dep)


library(ggstream)

# Colourblind-safe palette using Okabe-Ito and Paul Tol verified hues
taxa_palette <- c(
  "Birds"             = "#C0394B", # muted crimson       (Tol bright)
  "Frogs"             = "#009E73", # teal green          (Okabe-Ito)
  "Fish - Freshwater" = "#74BBE8", # light blue
  "Fish - Marine"     = "#1A4A8A", # dark navy blue
  "Mammals"           = "#7B4A1E", # dark warm brown
  "Plants"            = "#228833", # green              (Tol bright)
  "Reptiles"          = "#DDCC77", # khaki              (Tol muted)
  "Other"             = "#BBBBBB"  # grey
)

props |>
  mutate(
    year = as.integer(year),
    taxa_group = forcats::fct_reorder(taxa_group, prop_overall, .fun = mean)
  ) |>
  ggplot(aes(x = year, y = prop_overall, fill = taxa_group)) +
  geom_stream(
    color = "white",
    extra_span = .013,
    type = "proportional",
    bw = .9
  ) +
  scale_fill_manual(values = taxa_palette) + 
  scale_x_continuous(
    name = "Year",
    expand = c(0, 0.1),
    breaks = c(2000, 2005, 2010, 2015, 2020, 2025)
  ) + 
  scale_y_continuous(
    name = "Proportion of threatened species",
    expand = c(0, .01),
    labels = scales::percent_format()
  ) + 
  pilot::theme_pilot()




# --- part 2

data2 <- read_xlsx(here::here("projects", "2026-05-27_soe", "data", "cresswell_data.xlsx"),
                  sheet = "proportions by taxa",
                  range = "A1:G8",
                  col_names = TRUE) |>
  janitor::clean_names()


sp_described <- data2 |>
  select(type, number_of_species_described_chapman_2009)

data_edited |>
  filter(as.integer(year) == 2026)


# proportion of overall species on epbc list

# taxonomic gaps ----------
### 1. records as a proportion of the ALA ---------

# all counts 152791235
all_counts <- galah_call() |>
  atlas_counts() |> 
  pull(count)

# vertebrate classes
vert_counts <- galah_call() |>
  filter(species_list_uid == "dr656") |>
  filter(taxonConceptID == search_taxa("Vertebrata")$taxon_concept_id) |>
  group_by(class) |> 
  distinct(speciesID) |>
  atlas_counts() 

# inverts
invert_counts <- galah_call() |>
  filter(species_list_uid == "dr656") |>
  filter(taxonConceptID == search_taxa("Animalia")$taxon_concept_id,
         taxonConceptID != search_taxa("Vertebrata")$taxon_concept_id) |>
  distinct(speciesID) |>
  atlas_counts() 

# plants and fungi
plant_counts <- galah_call() |> 
  filter(species_list_uid == "dr656") |>
  filter(taxonConceptID == search_taxa("Plantae")$taxon_concept_id) |>
  group_by(kingdom) |> 
  distinct(speciesID) |>
  atlas_counts() |>
  mutate(kingdom = "Plantae")

prop_of_ala <- invert_counts |> 
  mutate(type = "inverts") |> 
  bind_rows(plant_counts) |> 
  bind_rows(vert_counts) |> 
  mutate(group = case_when(
    type == "inverts" ~ "Invertebrates",
    kingdom == "Plantae" ~ "Plants",
    kingdom == "Fungi" ~ "Fungi",
    class == "Aves" ~ "Birds",
    class == "Mammalia" ~ "Mammals",
    class == "Reptilia" ~ "Reptiles", 
    class == "Amphibia" ~ "Amphibians",
    .default = "Fish"
  )) |> 
  group_by(group) |> 
  summarise(species_on_epbc = sum(count))
  # mutate(prop_ala = record_count/all_counts*100)

prop_of_ala


prop_of_species <- sp_described |>
  mutate(type = replace_values(type, "Plantae" ~ "Plants")) |>
  left_join(prop_of_ala, 
            join_by(type == group)) |>
  replace_na(list(species_on_epbc = 0)) |>
  mutate(
    prop_species = species_on_epbc / number_of_species_described_chapman_2009
  )

ggplot() +
  geom_bar(data = prop_of_species,
           aes(x = reorder(type, -prop_species),
               y = prop_species),
           fill = "forestgreen",
           stat = "identity") + 
  scale_y_continuous(
    name = "Proportion of described species on EPBC list",
    # expand = c(0, .01),
    labels = scales::percent_format()
  ) + 
  labs(x = "Taxonomic group") +
  pilot::theme_pilot()




# ----- # new section

data2 <- read_xlsx(here::here("projects", "2026-05-27_soe", "data", "cresswell_data.xlsx"),
                   sheet = "proportions by taxa",
                   range = "A1:G8",
                   col_names = TRUE) |>
  janitor::clean_names()

data2 <- data2 |>
  mutate(
    prop_known = number_of_species_described_chapman_2009/number_of_species_estimated_chapman_2009
  )

ggplot() + 
  geom_bar(
    data = data2,
    aes(x = reorder(type, -number_of_species_estimated_chapman_2009),
        y = number_of_species_estimated_chapman_2009),
    fill = "blue",
    colour = NA,
    stat = "identity"
  ) + 
  # scale_fill_manual(values = taxa_palette) +
  # scale_y_log10() + 
  pilot::theme_pilot()

data2 |>
  ggplot() +
  geom_bar(
    aes(x = reorder(type, -number_of_species_estimated_chapman_2009),
        y = prop_known),
    fill = "green",
    colour = NA,
    stat = "identity"
  ) + 
  # scale_fill_manual(values = taxa_palette) +
  # scale_y_log10() + 
  pilot::theme_pilot()



data2 |>
  mutate(type = forcats::fct_reorder(type, proportion_estimated_relative_to_total, .desc = TRUE)) |>
  arrange(type) |>
  mutate(
    ymax = cumsum(proportion_estimated_relative_to_total),
    ymin = ymax - proportion_estimated_relative_to_total,
    records_scaled = number_of_records_in_ala_2026 / max(number_of_records_in_ala_2026) * 3
  ) |>
  ggplot(aes(fill = ifelse(type == "Invertebrates", pilot::pilot_color("navy"), "transparent"))) +
  # Donut — explicit xmin/xmax ensures same ymin/ymax used for alignment
  geom_rect(aes(xmin = 0.5, xmax = 1.5, ymin = ymin, ymax = ymax), colour = NA) +
  # Radial bars aligned to donut slices
  # geom_rect(aes(xmin = 1.5, xmax = 1.5 + records_scaled, ymin = ymin, ymax = ymax), colour = NA) +
  xlim(-1, 2) +
  coord_polar(theta = "y") +
  scale_fill_identity() +
  pilot::theme_pilot()




data2 |>
  filter(type == "Invertebrates") |>
  ggplot() +
  geom_bar(aes(
    x = type, 
    y = proportion_estimated_relative_to_total
  ),
  fill = NA,
  colour = "grey60",
  stat = "identity"
  ) + 
  geom_bar(
    aes(
      x = type,
      y = proportion_described_relative_to_total
    ),
    fill = pilot::pilot_color("navy"),
    stat = "identity"
  ) + 
  coord_flip()

