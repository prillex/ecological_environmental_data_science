# Challenge 3 Statistical Modelling
# Data Science in EES 2021
# Starter script written by Isla Myers-Smith
# 3rd November 2022

# Starter code ----

# Libraries
library(tidyverse)
library(lme4)
library(brms)
library(tidybayes)

# Load Living Planet Data
load("data/LPI_data.Rdata")

# Choose your species from this list - don't forget to register your species
# on the issue for the challenge and check that no other student has chosen 
# the species already. Every student must choose a different species!
unique(data$Common.Name)

# Filter your species here

ox <- data %>% 
  gather("year", "pop", 25:69) %>%  # Reshape data to longform
  filter(Common.Name == "Musk ox",  # Filter Muskox
         Region ==  "Europe",  # Filter for the European populations (filter out canada as it only has 2 samples of very different values: would creaet unbalanced model
         !is.na(as.numeric(pop))) %>%  # Remove non numeric population counts
  mutate(year = parse_number(year)) 


# Statistical analysis ----
# linear mixed with country and sampling type as fixed effect (confounding factor)
# There are not enough levels to these variables to include as random factors
mixed.lm <- lm(pop ~ year + Country.list + Sampling.method, data = ox)
summary(mixed.lm) # Potentially overfitted script

# Hierarchical linear model ----
loo(ox_mbrms,ox2_mbrms, ox3_mbrms, compare = TRUE) # model 3 is best
# Base ----
ox$pop <- as.integer(ox$pop)  # Model wont accept 'numeric' response variable

ox_mbrms <- brms::brm(pop ~ I(year - 1969),  # Response Variable = pop. Year to start at 1 (I indicates integer)
                           data = ox, family = poisson(), chains = 3,  # Incorporating poisson distribution
                           iter = 3000, warmup = 1000)  # iter is the number of model runs (3000)

summary(ox_mbrms)  # Strictly positive credibility intervals = year has significant positive effect on population

# Complex model ----
# Adding random effects----
unique(ox$Country.list)  # observations come from 3 locations

ox2_mbrms <- brms::brm(pop ~ I(year - 1969) + (1|year),  # Response Variable = pop. Year to start at 1 (I indicates integer)
                      data = ox, family = poisson(), chains = 3,  # Incorporating poisson distribution
                      iter = 3000, warmup = 1000)  # iter is the number of model runs (3000

summary(ox2_mbrms)

# Location as fixed effect ----
ox3_mbrms <- brms::brm(pop ~ I(year - 1969) + Country.list,
                           data = ox, family = poisson(), chains = 3,  # Incorporates evidence beliefs or prior beliefs. Is my prior strong or weak (does it lean towards prior (thats a strong prior)) We usually use weak priors in ecology.
                           iter = 3000, warmup = 1000)
summary(ox3_mbrms)
plot(ox3_mbrms)
pp_check(ox3_mbrms) 

# Estimate for Norway is significantly more positive than other locations

# Adding Location and Sampling method as fixed effects and year as random (Too complex of a model - does not converge) ----
ox4_mbrms <- brms::brm(pop ~ I(year - 1969) + Country.list + Sampling.Method + (1|year),  # Did not converge
                       data = ox, family = poisson(), chains = 3,
                       iter = 3000, warmup = 1000)

summary(ox4_mbrms) # Sample size becomes too small an all effects become insignificant 
plot(ox4_mbrms)
pp_check(ox4_mbrms)

# Removing sampling method from model
ox5_mbrms <- brms::brm(pop ~ I(year - 1969) + Country.list  + (1|year),  # Did not converge
                       data = ox, family = poisson(), chains = 3,
                       iter = 3000, warmup = 1000)

summary(ox5_mbrms)  
plot(ox5_mbrms)
pp_check(ox5_mbrms)


 





# Model and data visualisation ----

ox %>% 
  ggplot(aes(x = year, y = pop)) +
  geom_point() +
  scale_y_continuous(trans='log2') +
  theme_classic() +
  geom_smooth(method='lm')


# Histogram to show distribution of data
# Shows poisson distribution
(muskox_dist <- ggplot(ox, aes(x = pop)) +
    geom_histogram(colour = "#8B5A00", fill = "#CD8500") +
    theme_bw() +
    ylab("Count\n") +
    xlab("\nMusox abundance") +  # latin name for red knot
    theme(axis.text = element_text(size = 12),
          axis.title = element_text(size = 14, face = "plain")))

# Location boxplot shows need for Country as fixed effect (confounding factor) 
# Fixed rather than random as only 3 levels 
(boxplot_location <- ggplot(ox, aes(Country.list, pop)) +
    geom_boxplot() +  # could be a significant effect between locations so should look at that
    theme_bw() +
    xlab("Location\n") +
    ylab("\nMuskox population") +
    theme(axis.text = element_text(size = 12),
          axis.title = element_text(size = 14, face = "plain"))) 

  
# Bayesian plot----
plot(ox_mbrms)

# posterior predictive checks
pp_check(ox_mbrms)
# yrep = 10 random distributions of the model


# Complex plot----
plot(ox2_mbrms)

pp_check(ox_mbrms)

# ox 3 plot
plot(ox3_mbrms)
pp_check(ox3_mbrms)



# Plotting the chosen model ----

# Without separate lines for location
(model_fit_ox <- ox %>%
    add_predicted_draws(ox3_mbrms) %>%  # adding the posterior distribution
    ggplot(aes(x = year, y = pop)) +  
    stat_lineribbon(aes(y = .prediction), .width = c(.95, .80, .50),  # regression line and credibility interval
                    alpha = 0.5, colour = "black") +
    geom_point(data = ox, colour = "#E0C25E", size = 3) +   # adding raw data
    scale_fill_brewer(palette = "Greys") +
    ylab("Calidris canutus abundance\n") +  # latin name for red knot
    xlab("\nYear") +
    theme_bw() +
    theme(legend.title = element_blank(),
          legend.position = c(0.15, 0.85)))

# With seperate lines for location
(location_fit_ox <- ox %>%
    group_by(Country.list) %>%
    add_predicted_draws(ox3_mbrms) %>%
    ggplot(aes(x = year, y = pop, color = ordered(Country.list), fill = ordered(Country.list))) +
    stat_lineribbon(aes(y = .prediction), .width = c(.95, .80, .50), alpha = 1/4) +
    geom_point(data = ox) +
    scale_fill_brewer(palette = "Set2") +
    scale_color_brewer(palette = "Dark2") +
    theme_bw() +
    ylab("European Muskox abundance\n") +
    xlab("\nYear") +
    theme_bw() +
    theme(legend.title = element_blank()))

# How to report the result
# We need to here because the model log-transformed the data because of the poisson distribution.
2.39 + 0.06 
# = 2.45
# Exponential of that value to undo the log-transformation
exp(2.45)
# 11.58835
# This means on average, the muskox population increased by 11.58835 individuals each year: positive directional change.
# Fig 1: The abundance Muskox in Europe significantly increased between 1970 and 2010 (β=0.06, 95% CI=0.05-0.06)).
