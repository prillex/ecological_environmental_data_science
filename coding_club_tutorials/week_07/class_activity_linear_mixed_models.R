# Matt Prill
# 03/11/22
# Week 7 in class activty


toolik_plants <- read.csv("C:/Users/prill/Documents/R/Coding Club and Data Science/Repositories/DataScienceHub2022/weekly_materials/week_06-08/data/toolik_plants.csv")

# Libraries ----
library(tidyverse)
library(lme4)
library(brms)
library(broom)
library(broom.mixed)
library(ggeffects)

# Inspect data
head(toolik_plants)
str(toolik_plants)


# Data manipulation ---- 

toolik_plants$Plot <- as.factor(as.character(toolik_plants$Plot))

length(unique(toolik_plants$Site))

unique(toolik_plants$Year)

# Remove non-species
toolik_plants <- toolik_plants %>%
  filter(!Species %in% c("Woody cover", "Tube",
                         "Hole", "Vole trail",
                         "removed", "vole turds",
                         "Mushrooms", "Water",
                         "Caribou poop", "Rocks",
                         "mushroom", "caribou poop",
                         "animal litter", "vole poop",
                         "Vole poop", "Unk?"))

# Calculate species richness
toolik_plants <- toolik_plants %>%
  group_by(Year, Site, Block, Plot) %>%
  summarise(Richness = length(unique(Species))) %>% 
  ungroup()

# Explore the distribution of the data
(hist2 <- ggplot(toolik_plants, aes(x = Richness)) +
    geom_histogram() +
    theme_classic())

#Make a new column with a simplified year variable for use in models (2008 becomes year 1)
toolik_plants$Year_simple <- toolik_plants$Year-2007


# Post manipulation modelling ----

# Create a linear mixed effect model with Richness over time with Site as a random effect
summary(lmer(Richness ~ Year_simple + (1 | Site), data = toolik_plants))

# What does the model output say?
# It gives the intercepts if the random effects (site) and fixed effects (year) 
# It also gives the slope of the line for each effect


# What is the variance for the random effect, site? How do you calculate it? 
# The variance is found by doing 'summary()' on the model
# The variance explained by site is 54.799. The unexplained variance (not site variance) is 4.681 

# Does site explain a lot of variance or not?
# Yes the site explains the majority of the variance 92%

# Does the model output change if you run the model again?
# No there is no change

# What values should you report? 
# The p value, standard deviation +-, the degrees pf freedom, t value and r squared