
library(dplyr)
library(galah)

galah_config(email = "dax.kellie@csiro.au")

search_all(fields, "outlierLayerCount") |>
  show_values()

galah_call() |>
  filter(!is.na(outlierLayerCount),
         class != "Aves") |>
  group_by(scientificName) |>
  atlas_counts()

counts <- galah_call() |>
  # identify("Zeacumantus subcarinatus") |>
  filter(outlierLayer == "el894",
         !taxonRank %in% c("kingdom", "phylum", "class", "order", "family")) |>
  group_by(scientificName) |>
  atlas_counts(limit = 30000)

counts |>
  arrange(count) |>
  print(n = 30)

counts |>
  filter (count < 2)

taxa_subset <- counts |>
  slice(300:400) |>
  pull(scientificName)

total_records <- galah_call() |>
  filter(scientificName %in% taxa_subset) |>
  group_by(scientificName) |>
  atlas_counts()

total_records |>
  arrange(count)

total_records |>
  filter(count < 200) %>%
  summarise(prop = nrow(.) / 101)


taxa_split <- counts |>
  # slice(1:10000) |>
  group_split(grp = as.integer(gl(n(), 100, n())), .keep = FALSE)



get_total_count <- function(df) {
  
  # download occurrence records
  result <- galah_call() |>
    filter(
      scientificName %in% df$scientificName
    ) |>
    group_by(scientificName) |>
    atlas_counts()
  
  return(result)
}

# download record counts
total_counts <- taxa_split |>
  purrr::map(
    \(df)
    get_total_count(df)
  ) |>
  bind_rows()

taxa_less_than_100 <- total_counts |>
  filter(count < 101)

taxa_less_than_200 <- total_counts |>
  filter(count < 201)

nrow(taxa_less_than_200) / nrow(total_counts)


# density plot

library(ggplot2)

ggplot() +
  geom_density(data = total_counts,
               aes(x = count), 
               fill="#69b3a2", color="#e9ecef", alpha=0.8) +
  scale_x_log10() + 
  labs(title = "Total record number of taxa flagged with an environmental outlier",
       x = "Taxa's total records")
