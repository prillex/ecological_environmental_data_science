# Mikael Minten
# Mikael Ridza Minten
# Challenge 2
# Global Map
# 10/20/2022

#Libraries----
library(tidyverse)
library(rvest)
library(magrittr)
library(ggmap)
library(stringr)
library(dplyr)

# Loading data sets ----
forest <- read.csv("data/forest_coverage.csv")
forest_absolute <- read.csv("data/forest_coverage_absolute.csv")
country_codes <- read.csv("data/country-codes.csv")
map_world <- map_data("world")
# Felix's previous work manipulating the data ----


# renaming column names:
names(forest) <- c("Series.Name", "Series.Code", "Country.Name", "Country.Code", "y.1990",
                   "y.2000", "y.2012", "y.2013", "y.2014", "y.2015", "y.2016", "y.2017", 
                   "y.2018", "y.2019", "y.2020", "y.2021")

#replacing empty strings with NA values
forest[forest==""]<-NA

# data set with percentage cover 
forest_d1 <- forest %>% 
  filter(!is.na(y.2020) & !is.na(y.2000) &   # only keeping rows with values for 2000 & 2020
           y.2020 != ".." & y.2000 != ".." & y.2000 != "0") %>% 
  dplyr::select(Country.Name, y.2000, y.2020, Country.Code) %>%   # only keeping relevant columns
  mutate(across(starts_with("y."), parse_number)) %>%   # making forest cover numbers
  left_join(country_codes, by = c("Country.Code" = "ISO3166.1.Alpha.3")) %>%   # adding independent country info
  filter(is_independent == "Yes") %>%   # only keeping independent countries
  mutate(forest_dif = y.2020 - y.2000) %>%   # calculating change from 2000-2020
  mutate(forest_perc_dif = (y.2020 - y.2000) / y.2000) %>%   # calculating percentage change
  filter(y.2000 > 1) %>% 
  dplyr::select(Country.Name, forest_dif, forest_perc_dif) #only keeping relevant collums
  
# Now to place it in a map----

# Joining two datasets
map_world_joined <- left_join(map_world, forest_d1, by = c('region' = 'Country.Name'))
# Checking the dataset
head(map_world_joined)
# Visualization----
(map <- ggplot() +
  geom_polygon(data = map_world_joined, aes(x = long, y = lat, group = group, fill = forest_perc_dif)) +
# Creating the lables
   labs(title = 'Change In Percent Forest Cover',
       subtitle = "Source: Food and Agriculture Organization") +
# Map theme  
  theme(text = element_text(color = "#FFFFFF"),  # Text Color
        panel.background = element_rect(fill = "#444444"),  # Background color
        legend.background = element_rect(fill = "#444444"),  # Legend color
        plot.background = element_rect(fill = "#444444"),  # Plot Background 
        panel.grid = element_blank(),  # Removing Gridlines
        plot.title = element_text(size = 30),  # Title
        plot.subtitle = element_text(size = 10),  # Subtitle
        axis.text = element_blank(),  # Removing axis
        axis.title = element_blank(),  # Removing axis title
        axis.ticks = element_blank(),  # Removing axis ticks
        legend.title = element_blank()  # Removing legend title
  ))

# Saving the plot

ggsave("Change in Percent Forest Cover Map.pdf", map,width = 9, height = 6, path = "output")

