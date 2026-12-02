library(tidyverse)
library(dplyr)
species<-read_csv("2025_species_lists.csv", skip=5)

#species list from 2025
species<-species%>%
  select(-Invasive, -Native, -`Life form`, -Notes, -`Species Name`)

#changing presence absence to 1's and 0's
species_clean <- species %>%
  mutate(across(-`Common Name`, ~ ifelse(. %in% c("x", "f"), 1, 0)))

#summing species 
library(dplyr)

species_clean <- species_clean %>%
  mutate(species_sum = rowSums(across(-c(`Common Name`)), na.rm = TRUE))

species_clean <- species_clean %>%
  mutate(across(-c(`Common Name`, `Species Name`), as.numeric))
names(species_clean)

head(species_clean$species_sum)

library(dplyr)

species_clean <- species_clean %>%
  relocate(species_sum, .after = `Common Name`)


uncommon <- species_clean %>%
  filter(species_sum >= 4 & species_sum <= 10)
  


