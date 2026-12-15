# Matt Prill
# Unsuccessful Models


# Libraries----
library(tidyverse)
library(brms)
library(tidybayes)

# Load Data---- 
load("data/LPI_data.Rdata")

# Data Manipulation----
ox <- data %>% 
  gather("year", "pop", 25:69) %>%  # Reshape data to long form
  filter(Common.Name == "Musk ox",  # Filter for species of interest: Musk ox 
         Region ==  "Europe",  # Filter for the European populations (filter out Canada; not geographically or geo-politically European and only has 2 samples of very different values: would create unbalanced model)
         !is.na(as.numeric(pop))) %>%  # Remove non numeric population counts ('NA's)
  mutate(year = parse_number(year),  # Remove characters from 'year' column to allow model to treat as integer variable.
         pop = as.integer(pop))  # Poisson requires response variable to be integer

# Model for Country as Fixed Effect
ox_mbrms_country <- brms::brm(pop ~ I(year - 1969) + Country.list,  # Population = response variable, year = explanatory variable, Country = fixed effect (3 levels)
                           data = ox, family = poisson(), chains = 3,  # Data shows a poisson distribution so we use this prior 
                           iter = 5000, warmup = 3000)
# Summary Table
summary(ox_mbrms_country)

# Plot for Country as Fixed Effect 
(location_fit_ox <- ox %>%
    group_by(Country.list) %>%  # Group by Country so: Key = Country
    add_predicted_draws(ox_mbrms_country) %>%  # Adding the posterior distribution
    ggplot(aes(x = year, y = pop, color = ordered(Country.list),  # Splitting distributions between Country 
               fill = ordered(Country.list)))) +
  stat_lineribbon(aes(y = .prediction), .width = c(.95, .80, .50), alpha = 1/4) +  # Regression lines and Credibility Intervals 
  geom_point(data = ox) +  # Add raw data
  scale_fill_manual(values = c("#5E3813", "red", "#D4B346")) +  # Colours
  scale_color_manual(values = c("#5E3813", "red", "#D4B346")) +  # Colours
  theme_bw() +
  ylab("European Muskox abundance\n") +  # Y-axis label
  xlab("\nYear") +  # X-axis label
  theme_bw() +
  theme(legend.title = element_blank())


# Model for Year as Random Effect----
ox_mbrms_year <- brms::brm(pop ~ I(year - 1969) + (1|year),  # Population = response variable, year = explanatory variable, Country = fixed effect (3 levels), Year = Random Effect
                      data = ox, family = poisson(), chains = 3,  # Data shows a poisson distribution so we use this prior 
                      iter = 5000, warmup = 3000)
summary(ox_mrbs_year)

(year_fit_ox <- ox %>%
    group_by(year) %>%  # Group by Country so: Key = Country
    add_predicted_draws(ox_mbrms_year) %>%  # Adding the posterior distribution
    ggplot(aes(x = year, y = pop, color = ordered(Country.list),  # Splitting distributions between Country 
               fill = ordered(Country.list)))) +
  stat_lineribbon(aes(y = .prediction), .width = c(.95, .80, .50), alpha = 1/4) +  # Regression lines and Credibility Intervals 
  geom_point(data = ox) +  # Add raw data
  scale_fill_manual(values = c("#5E3813", "red", "#D4B346")) +  # Colours
  scale_color_manual(values = c("#5E3813", "red", "#D4B346")) +  # Colours
  theme_bw() +
  ylab("European Muskox abundance\n") +  # Y-axis label
  xlab("\nYear") +  # X-axis label
  theme_bw() +
  theme(legend.title = element_blank())


# Model Incorporating Country, Year and Sampling Method (WARNING - TAKES TIME TO RUN AND DOES NOT CONVERGE)
ox_mbrms_sampling <- brms::brm(pop ~ I(year - 1969) + (1|year) + Country.list + Sampling.method,  # 2 previous models combined + Sampling.Method
                           data = ox, family = poisson(), chains = 3,  # Data shows a poisson distribution so we use this prior 
                           iter = 5000, warmup = 3000)
summary(ox_mbrms_sampling) # This model does not converge (Rhat ≠ 1)

# This prompted the removal of 'Sampling Method' as an effect.
# I opted to remove it rather than year as the sampling method was already unique to country which is already accounted for
