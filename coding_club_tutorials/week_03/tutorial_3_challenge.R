# Matt Prill
# prill.mattfb@gmail.com
# Basic Data Manipulation Challenge
# 11/10/22


# The task is to improve the following file
dragons <- read.csv("C:/Users/prill/Documents/R/Coding Club and Data Science/Repositories/tutorial_data sets/Week 3 tutorial 1/dragons.csv")

library(dplyr)

# Changing 'paprika' to 'tumeric'
dragon1 <- rename(dragons, tumeric = paprika)

# Adding 30 to tabasco values that are hungarian horntail 
dragon_vector <- dragon1$tabasco[dragon1$species == 'hungarian_horntail'] -30  # Creates vector with the values we want 
dragon1[dragon1$species == 'hungarian_horntail', 'tabasco'] <- dragon_vector  # Overwrites the values I've specified with vector

library(tidyr)

# Wide to long format
dragon2 <- gather(dragon1, key = 'substance', value = 'plume_size_cm',
                  c('tabasco', 'jalapeno', 'wasabi', 'tumeric'))

# Converting to m
dragon3 <- mutate(dragon2, plume_size_m = plume_size_cm / 100)

#Plotting
library(tidyverse)
ggplot(dragon3, aes(x = species, y = plume_size_m, fill = substance)) +
  geom_boxplot()


# Alternatively, use subsetting i.e.
horntail <- filter(dragon3, species == 'hungarian_horntail')           
green <- filter(dragon3, species == 'welsh_green')
shortsnout <- filter(dragon3, species == 'swedish_shortsnout')
# Other method
horn_tail <- subset(dragon3, species == "welsh_green")

# Plotting plots side by side
horn <- ggplot(horntail, aes(x = substance, y = plume_size_m, fill = substance)) +  # ggplot
  stat_boxplot(geom ='errorbar') +  # Whiskers on boxplots
  geom_boxplot(show.legend = FALSE) +  # Create boxplot with no filter
  theme_classic() +  # Blank background (removes gridlines)
  labs(x ="Substance", y = "Plume Size (m)")  # Labels axis

welsh <- ggplot(green, aes(x = substance, y = plume_size_m, fill = substance)) +
  stat_boxplot(geom ='errorbar') +
  geom_boxplot(show.legend = FALSE) +
  theme_classic() +
  labs(x ="Substance", y = "Plume Size (m)")

snout <- ggplot(shortsnout, aes(x = substance, y = plume_size_m, fill = substance)) +
  stat_boxplot(geom ='errorbar') +
  geom_boxplot(show.legend = FALSE) +
  theme_classic() +
  labs(x ="Substance", y = "Plume Size (m)")
 
install.packages("cowplot")  # Package facilitates multiple adjacent plots
library(cowplot)
plot_grid(horn, welsh, snout, labels = "AUTO")

