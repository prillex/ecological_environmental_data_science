# Matt Prill
# Model Credibility Interval Plot

# Libraries----
library(tidyverse)
library(brms)
library(tidybayes)


# Load Data---- 
load("data/LPI_data.Rdata")

# Data Manipulation----
ox <- data %>% 
  gather("year", "pop", 25:69) %>%  
  filter(Common.Name == "Musk ox",   
         Region ==  "Europe",  
         !is.na(as.numeric(pop))) %>%  
  mutate(year = parse_number(year), 
         pop = as.integer(pop),
         year2 = I(year-1969))  


# Hierarchical Bayesian Statistical Analysis----
ox_mbrms <- brms::brm(pop ~ year2 + Country.list + (1|year),  
                      data = ox, family = poisson(), chains = 3, 
                      iter = 5000, warmup = 3000) 


# Plots ----
# With separate lines for location

(model_fit_ox <- ox %>%
   group_by(Country.list) %>%  # Group by Country so: Key = Country
   add_predicted_draws(ox_mbrms) %>%  # Adding the posterior distribution
   ggplot(aes(x = year, y = pop, color = ordered(Country.list),  # Splitting distributions between Country 
              fill = ordered(Country.list)))) +
  stat_lineribbon(aes(y = .prediction), .width = c(.95, .80, .50), alpha = 1/4) +  # Regression lines and Credibility Intervals 
  geom_point(data = ox) +  # Add raw data
  scale_fill_manual(values = c("#5E3813", "red", "#D4B346")) +  # Colours
  scale_color_manual(values = c("#5E3813", "red", "#D4B346")) +  # Colours
  ggtitle("Modelled European Muskox Population Trajectory and Credibility Intervals\n (1970 - 2010)") +  # Title
  theme_bw() +
  ylab("European Muskox Abundance\n") +  # Y-axis label
  xlab("\nYear") +  # X-axis label
  theme_bw() +
  theme(legend.title = element_blank(),
        axis.text = element_text(size = 16),
        axis.title = element_text(size = 20),
        plot.title = element_text(hjust = 0.5, vjust = -15, size = 16),  # Title formatting
        panel.border = element_rect(color = "black",
                                    fill = NA, size = 2))
