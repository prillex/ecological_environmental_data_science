# Matt Prill
# Model Summary Table

# Libraries----
library(tidyverse)
library(brms)
library(tidybayes)
library(sjPlot)
library(insight)
library(httr)
library(webshot)


# Load Data---- 
load("data/LPI_data.Rdata")

# Data Manipulation----
ox <- data %>% 
  gather("year", "pop", 25:69) %>%  
  filter(Common.Name == "Musk ox",   
         Region ==  "Europe",  
         !is.na(as.numeric(pop))) %>%  
  mutate(year = parse_number(year), 
         pop = as.integer(pop))  


# Hierarchical Bayesian Statistical Analysis----
ox_mbrms <- brms::brm(pop ~ I(year - 1969) + Country.list + (1|year),  
                      data = ox, family = poisson(), chains = 3, 
                      iter = 5000, warmup = 3000)  

# Generating and Saving Table----
tab_model(ox_mbrms, transform = NULL, file = "plot.html")  # Table of results
webshot("plot.html", "table.png")  # Saving as png
