library(tidyverse)

# Greenhouse gas emissions
ghg <- read_csv("data/greenhouse-gas-emissions-per-kilogram-of-food-product.csv") |>
  rename(ghg = `Greenhouse gas emissions per kilogram`) |>
  filter(Year == max(Year))

saveRDS(ghg, "data/ghg.rds")


# Land use
land <- read_csv("data/land-use-per-kilogram-of-food-product.csv") |>
  rename(land = `Land use per kilogram`) |>
  filter(Year == max(Year))

saveRDS(land, "data/land.rds")


# Freshwater
water <- read_csv("data/freshwater-withdrawals-per-kilogram-of-food-product.csv") |>
  rename(water = `Freshwater withdrawals per kilogram`) |>
  filter(Year == max(Year))

saveRDS(water, "data/water.rds")


# Milk comparison
milks <- read_csv("data/environmental-footprint-milks.csv") |>
  rename(
    land_use = `Land use`,
    ghg_emissions = `Greenhouse gas emissions`,
    freshwater = `Freshwater use`,
    eutro = Eutrophication
  )

saveRDS(milks, "data/milks.rds")


# Meat projections
prod_type <- read_csv("data/global-meat-projections-to-2050.csv") |>
  rename(
    beef = `Beef and Buffalo`,
    pork = Pigmeat,
    sheep = `Sheep and goat`,
    eggs = Eggs,
    poultry = Poultry
  ) |>
  filter(Entity == "World", Year <= 2023)

saveRDS(prod_type, "data/prod_type.rds")


# Aquaculture
aqua_world <- read_csv("data/aquaculture-farmed-fish-production.csv") |>
  rename(aquaculture = `Aquaculture production (metric tons)`) |>
  filter(Entity == "World", !is.na(aquaculture))

saveRDS(aqua_world, "data/aqua_world.rds")


# Meat consumption
meat_type <- read_csv("data/per-capita-meat-type.csv") |>
  rename(
    poultry = Poultry,
    beef = `Beef and buffalo`,
    sheep = `Sheep and goat`,
    pork = Pork,
    other = `Other meats`,
    seafood = `Fish and seafood`
  )

saveRDS(meat_type, "data/meat_type.rds")


# Feed conversion
feed <- read_csv("data/feed-required-to-produce-one-kilogram-of-meat-or-dairy-product.csv") |>
  rename(feed_ratio = `Feed conversion ratio (Alexander et al. (2016))`)

saveRDS(feed, "data/feed.rds")


# Survey
survey <- read_csv("data/survey-dietary-choices-sentience.csv")

saveRDS(survey, "data/survey.rds")