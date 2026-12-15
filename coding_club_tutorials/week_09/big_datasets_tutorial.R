# Matt Prill
# prill.mattfb@gmail.com
# Working With Big Datasets
# 17/11/22

library(tidyverse)
library(broom)

bird_pops <- read.csv("coding_club_tutorials/week_09/tutorial_data/bird_pops.csv")
bird_traits <- read.csv("coding_club_tutorials/week_09/tutorial_data/elton_birds.csv")

View(bird_pops)  # view data

# Data formatting ----
# Rename variable names for consistency
names(bird_pops) <- tolower(names(bird_pops))

bird_pops_long <- gather(data = bird_pops, key = "year", value = "pop", 27:71)  # long form

bird_pops_long$year <- parse_number(bird_pops_long$year)  # Remove characters from year

bird_pops_long$species.name <- paste(bird_pops_long$genus, bird_pops_long$species, sep = " ")  # New column with latin names

bird_pops_long <- bird_pops_long %>%
  distinct() %>%  # Remove duplicate rows
  filter(is.finite(pop)) %>%  #Remove NAs in the population column
  group_by(id) %>%  # Group by population
  mutate(maxyear = max(year), minyear = min(year),
         duration = maxyear - minyear,
         scalepop = (pop - min(pop))/(max(pop) - min(pop))) %>%  # Scaling data (makes it relative)
  filter(is.finite(scalepop),  # Remove NA values
         length(unique(year)) > 5) %>%  # Keep ids with more than 5 years of data
  ungroup() # Remove groupings 


country_sum <- bird_pops %>% 
  group_by(country.list) %>%  # group by country
  tally() %>%  # calculate number of of pops in each country
  arrange(desc(n))  # descending order

country_sum[1:15,]  # See the first 15 highest

# Data extraction ----
aus_pops <- bird_pops_long %>%
  filter(country.list == "Australia")  # Filter for Australian populations

# Giving the object a new name so that you can compare
# and see that in this case they are the same
# It shows these lines of code have the same effect
aus_pops2 <- bird_pops_long %>%
  filter(str_detect(country.list, pattern = "Australia")) 

# Multiple Linear models ----
aus_models <- aus_pops %>%
  group_by(decimal.latitude, decimal.longitude, class,  # Group key variables
           species.name, id, duration, minyear, maxyear,
           system, common.name) %>%
  do(broom::tidy(lm(scalepop ~ year, .))) %>%  # linear model for each and extract coeff
  filter(term == "year") %>%  # remove column
  dplyr::select(-term) %>%
  ungroup()

head(aus_models)
# Can view whether each lm was significant not in pvalue column.