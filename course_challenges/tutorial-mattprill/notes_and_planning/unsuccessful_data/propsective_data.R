europe <- read.csv("notes_and_planning/unsuccessful_data/europe.csv")
library(tidyverse)

europe %>% 
  ggplot(aes(x = area, y= pop)) +
  geom_point() +
  geom_smooth(se  = F)

europe %>% 
  ggplot(aes(x = log(area), y= pop)) +
  geom_point() +
  geom_smooth(se = F)

europe %>% 
  ggplot(aes(x = log(area), y = log(pop))) +
  geom_point() +
  geom_smooth(method = "lm")

cor.test (europe$area, europe$pop, method = "spearman")




world <- read.csv("notes_and_planning/unsuccessful_data/world.csv") # read in data
class(world$area)
class(world$pop)
world$pop <- as.numeric(gsub(",","",world$pop))
world$area <- as.numeric(gsub(",","",world$area))

raw <- read.csv("notes_and_planning/unsuccessful_data/raw_data.csv")
raw$pop <- as.numeric(gsub(",","", raw$pop))
raw$area <- as.numeric(gsub(",","",raw$area))

raw %>% 
  ggplot(aes(x = log(area), y = log(pop))) +
  geom_point() +
  geom_smooth(method = "lm")

europe %>% 
  ggplot(aes(x = area, y= pop)) +
  geom_point() +
  geom_smooth(se  = F)



light <- read.csv("data_visualisation/lightning/monotonic_data.csv")

light %>% 
  ggplot(aes(x = annual_temperature , y= annual_strikes)) +
  geom_point() +
  geom_smooth(se  = F)

cor.test(light$annual_temperature, light$annual_strikes, method = "spearman", exact = FALSE)

# fire ----
fire$area <- as.numeric(gsub(",","", fire$area))

fire <-read.csv("data/forest.csv")
cor.test(fire$area, fire$forest_loss, method = "spearman", exact = FALSE)

fire %>% 
  ggplot(aes(x = area , y = log(forest_loss))) +
  geom_point() +
  geom_smooth()

fire %>% 
  ggplot(aes(x = area , y = log(forest_loss))) +
  geom_point() +
  geom_smooth()

fire %>% 
  ggplot(aes(x = area , y = forest_loss)) +
  geom_point() + 
  geom_smooth() +
  theme_classic()

