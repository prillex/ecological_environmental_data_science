# Matt Prill
# prill.mattfb@gmail.com
# Challenge 2
# Brainstorming graphs
# 25/10/22

# Libraires
library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(ggalt)
library(extrafont)
library(countrycode)
library(ggimage)


# LOADING DATA SETS ----
forest <- read.csv("data/forest_coverage.csv")
forest_absolute <- read.csv("data/forest_coverage_absolute.csv")
country_codes <- read.csv("data/country-codes.csv")



# Felix's previous work manipulating the data ----


# renaming column names:
names(forest) <- c("Series.Name", "Series.Code", "Country.Name", "Country.Code", "y.1990",
                   "y.2000", "y.2012", "y.2013", "y.2014", "y.2015", "y.2016", "y.2017", 
                   "y.2018", "y.2019", "y.2020", "y.2021")

#replacing empty strings with NA values
forest[forest==""]<-NA

# data set with percentage cover:
forest_mod <- forest %>% 
  filter(!is.na(y.2020) & !is.na(y.2000) &   # only keeping rows with values for 2000 & 2020
           y.2020 != ".." & y.2000 != ".." & y.2000 != "0") %>% 
  dplyr::select(Country.Name, y.2000, y.2020, Country.Code) %>%   # only keeping relevant columns
  mutate(across(starts_with("y."), parse_number)) %>%   # making forest cover numbers
  left_join(country_codes, by = c("Country.Code" = "ISO3166.1.Alpha.3")) %>%   # adding independent country info
  filter(is_independent == "Yes") %>%   # only keeping independent countries
  mutate(forest_dif = y.2020 - y.2000) %>%   # calculating change from 2000-2020
  mutate(forest_perc_dif = (y.2020 - y.2000) / y.2000) %>%   # calculating percentage change
  filter(y.2000 > 1) %>% 
  arrange(forest_perc_dif) %>%   # sorting by change
  slice(0:5,(n()-4):n())   # keeping top 5 and bottom 5 countries




# My data modification and visualisation ----

my_forest <- forest_mod %>% 
  select(forest_perc_dif, Country.Name, Country.Code) %>%  # Selecting important columns
  mutate(colour = case_when(forest_perc_dif < 0  ~ "red",
                            forest_perc_dif > 0 ~ "green")) # To colour code net forest loss and increase
  


my_forest$iso2 <- countrycode(my_forest$Country.Name, "country.name", "iso2c") # Assigning standarised codes to country names using the 'countrycode' fucntion


my_forest %>% 
  ggplot(aes(x = reorder(Country.Name, forest_perc_dif),   # Order bars in descending order for forest net change
             y = forest_perc_dif, fill = colour)) +  # This is where out colour coding is used
  scale_fill_manual(values = c("green",  # Net increase
                               "red")) +  # Net decrease
  ggtitle("The 5 biggest increases and decreases in forest coverage
          between 2000 - 2020 (%)") +
  xlab("Country")+
  ylab("Change in forest coverage between\n 2000 - 2020 (%)") +
  geom_flag(y = 0, aes(image = iso2)) +  # Adds flag to corresponding country 
  geom_bar(alpha = 0.3,stat = "identity") +  # Bar chart 
  theme_classic() +
  theme(panel.border = element_rect(colour = "black", fill=NA, size = 1.5),
        legend.position = "none") + # Border
  coord_flip()  # Flips axis like dumbbell plot

  
  
