# Matt Prill
# prill.mattfb@gmail.com
# 10/11/22
# Final Model and Data Visualisation for Report


# Libraries----
library(tidyverse)
library(brms)
library(tidybayes)
library(beepr)

# Load Data---- 
load("data/LPI_data.Rdata")

# Data Manipulation----
ox <- data %>% 
  gather("year", "pop", 25:69) %>%  # Reshape data to long form
  filter(Common.Name == "Musk ox",  # Filter for species of interest: Musk ox 
         Region ==  "Europe",  # Filter for the European populations (filter out Canada; not geographically or geo-politically European and only has 2 samples of very different values: would create unbalanced model)
         !is.na(as.numeric(pop))) %>%  # Remove non numeric population counts ('NA's)
  mutate(year = parse_number(year),  # Remove characters from 'year' column to allow model to treat as integer variable.
         pop = as.integer(pop),   # Poisson requires response variable to be integer 
         year2 = I(year-1969)) # To stop repeating this function in the model 



# Hierarchical Bayesian Statistical Analysis----
ox_mbrms <- brms::brm(pop ~ year2 + Country.list + (1|year),  # Population = response variable, year2 = explanatory variable, Country = fixed effect (3 levels), year = random effect 
                      data = ox, family = poisson(), chains = 3,  # Data shows a poisson distribution so we use this prior 
                      iter = 5000, warmup = 3000)  # Run model 5000 times and omit the first 3000 results.
# Would not be a crossed model as the ox will not cross between location or experience different sampling methods
# Year is random effect rather than year2 because year2 begins at 1 to prevent the model running all years before the first sample.

summary(ox_mbrms)  # Summaries model outputs
plot(ox_mbrms)  # Plot the model
pp_check(ox_mbrms) # Showing posterior distribution (y) and 10 random 10 random distributions created by the model (yrep) 


# Hooray!
beep(8)