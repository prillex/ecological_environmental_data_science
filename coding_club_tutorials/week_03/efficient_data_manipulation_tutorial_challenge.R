# Matt Prill
# prill.mattfb@gmail.com
# Efficient Data Manipulation Challenge 
# 12/10/22

trees <- read.csv("~/R/Coding Club and Data Science/Repositories/tutorial_data sets/Week 3 tutorial 1/week_3_tutorial_2/trees.csv")  # Data#
head(trees)

tree.gen <- trees %>%
  mutate(Genus = case_when(               # creates the genus column and specifies conditions
    grepl("Acer", LatinName) ~ "Acer",
    grepl("Fraxinus", LatinName) ~ "Fraxinus",
    grepl("Sorbus", LatinName) ~ "Sorbus",
    grepl("Betula", LatinName) ~ "Betula",
    grepl("Populus", LatinName) ~ "Populus",
    grepl("Laburnum", LatinName) ~ "Laburnum",
    grepl("Aesculus", LatinName) ~ "Aesculus",
    grepl("Fagus", LatinName) ~ "Fagus",
    grepl("Prunus", LatinName) ~ "Prunus",
    grepl("Pinus", LatinName) ~ "Pinus",
    grepl("Sambucus", LatinName) ~ "Sambucus",
    grepl("Crataegus", LatinName) ~ "Crataegus",
    grepl("Ilex", LatinName) ~ "Ilex",
    grepl("Quercus", LatinName) ~ "Quercus",
    grepl("Larix", LatinName) ~ "Larix",
    grepl("Salix", LatinName) ~ "Salix",
    grepl("Alnus", LatinName) ~ "Alnus")
  )


long <- (max(trees.genus$Easting) - min(trees.genus$Easting))/2 + min(trees.genus$Easting)
lat <- (max(trees.genus$Northing) - min(trees.genus$Northing))/2 + min(trees.genus$Northing)

tree.gens <- tree.gen %>%
  mutate(Quadrant = case_when(
    Easting < long & Northing > lat ~ 'NW',
    Easting < long & Northing < lat ~ 'SW',
    Easting > long & Northing > lat ~ 'NE',
    Easting > long & Northing < lat ~ 'SE')
  )

species_richness <- tree.gens %>%
  group_by(Quadrant) %>%
  summarise(richness = length(unique(CommonName)))
species_richness


# Calculate proportion of Acer Trees
proportions <- tree.gens %>%
  group_by(Quadrant, Genus) %>%
  tally() %>%
  group_by(Quadrant) %>%
  mutate(total = sum(n)) %>%       # sum the total of trees in a new column
  filter(Genus == 'Acer') %>%      # keep only acer
  mutate(percent = n/total * 100)  # Calculate the percentage


ggplot(proportions, aes(x =  Quadrant, y = percent, fill = Quadrant)) +  # Set axis
  geom_bar(stat = "identity") +  # Bar plot
  scale_y_continuous(expand = c(0,0), limits = c(0,100)) +  # Set y axis 
  theme_classic()
