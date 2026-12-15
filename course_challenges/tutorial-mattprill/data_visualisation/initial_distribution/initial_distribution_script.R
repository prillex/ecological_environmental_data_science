# Matt Prill
# Initial Distribution

# Library
library(tidyverse)

# Import Data
fire <-read.csv("data/forest.csv")

# Visual
fire %>% 
  ggplot(aes(x = area , y = forest_loss)) +  # Axis
  geom_point() +  # Raw data
  geom_smooth(se = F)  # Trend line and error
