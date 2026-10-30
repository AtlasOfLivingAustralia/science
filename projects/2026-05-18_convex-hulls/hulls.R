
# packages
library(redlistr) # devtools::install_github("red-list-ecosystem/redlistr")
library(galah)
library(sf)
library(dplyr)
library(lubridate)
library(units)
library(ggplot2)
library(terra)
library(tidyterra)
library(CoordinateCleaner)

galah_config(email = "dax.kellie@csiro.au")


# small list
taxa_list <- c("Aepyprymnus rufescens",
               "Aphelocephala leucopsis",
               "Artamus cyanopterus",
               "Callocephalon fimbriatum",
               "Calyptorhynchus lathami lathami",
               "Cercartetus nanus",
               "Chalinolobus dwyeri",
               "Chalinolobus nigrogriseus",
               "Climacteris picumnus",
               "Correa Baeuerlenii"
               )

# download species
occs <- galah_call() |>
  identify(taxa_list[1]) |>
  filter(basisOfRecord == "HUMAN_OBSERVATION") |>
  apply_profile(ALA) |>
  atlas_occurrences()

# remove points outside of Australian land mass
occs_clean <- occs |>
  filter(decimalLongitude < 156 & decimalLongitude > 110) |>
  filter(decimalLatitude > -44 & decimalLatitude < -10)

# do general spatial cleaning tests
coordinate_tests <- clean_coordinates(x = occs_clean, 
                                      species = "scientificName",
                                      outliers_mtp = 1,
                                      outliers_td = 100)
summary(coordinate_tests)

# clean using test results
occs_cleaned_more <- coordinate_tests |>
  tibble::as_tibble() |>
  filter(.otl == TRUE,
         .cap == TRUE,
         .sea == TRUE)

# convert points to spatvector object
vector <- occs_cleaned_more |>
  vect(geom=c("decimalLongitude", "decimalLatitude"), crs="EPSG:4326")

# generate convex hull
convex_hull2 <- vector |>
  hull()

# name the hull
convex_hull2$id <- "spec1"

# plot
ggplot() + 
  geom_sf(data = ozmaps::ozmap_country) + 
  geom_spatvector(data = vector) +
  geom_spatvector(data = convex_hull2,
                  alpha = 0.3,
                  fill = "lightblue")


# This is how to combine multiple and retain ID  
# rbind(convex_hull, convex_hull2) |>
#   st_as_sf()




# Alternative workflow using redlistr

# convert points to spatvector object
vector_lambert <- vector |>
  project("EPSG:3112") |>
  st_as_sf()

aus_lambert <- ozmaps::ozmap_country |> st_transform(st_crs(3112))

# plot
ggplot() + 
  geom_sf(data = aus_lambert) + 
  geom_sf(data = vector_lambert, colour = "forestgreen", alpha = 0.2)

# or using sf only
occs_sf <- occs_cleaned_more |>
  tidyr::drop_na(decimalLongitude) |>
  st_as_sf(coords = c("decimalLongitude", "decimalLatitude"), crs = 4326) |>
  st_transform(crs = 3112)

occs_sf |>
  mutate(
    year = year(eventDate)
  ) |>
  filter(year > 2010) |>
  getEOO() |>
  summary()

