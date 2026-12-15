# Matt Prill
# Population trends by Country 
# Using code from 'TRANSFORMING AND SCALING DATA' tutorial (coding club)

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
         pop = as.integer(pop))  


# Hierarchical Bayesian Statistical Analysis----
ox_mbrms <- brms::brm(pop ~ I(year - 1969) + Country.list + (1|year),  
                      data = ox, family = poisson(), chains = 3, 
                      iter = 5000, warmup = 3000) 

plot_theme <- function(...){  # Function code taken from 'TRANSFORMING AND SCALING DATA' tutorial (coding club)
  theme_bw() +
    theme(
      # adjust axes
      axis.line = element_blank(),
      axis.text = element_text(size = 14,
                               color = "black"),
      axis.text.x = element_text(margin = margin(5, b = 10)),
      axis.title = element_text(size = 14,
                                color = 'black'),
      axis.ticks = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#dbdbd9", size = 0.2),
      plot.background = element_rect(fill = "white",
                                     color = NA),
      panel.background = element_rect(fill = "white",
                                      color = NA),
      legend.background = element_rect(fill = NA,
                                       color = NA),
      legend.title = element_text(size = 14),
      legend.text = element_text(size = 14, hjust = 0,
                                 color = "black"),
      plot.title = element_text(size = 20,
                                color = 'black',
                                margin = margin(10, 10, 10, 10),
                                hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5,
                                   color = "black",
                                   margin = margin(0, 0, 30, 0))
    )
  
}
# Distributions of abundance for the 3 seperate populations based on code from 'TRANSFORMING AND SCALING DATA' tutorial (coding club)
(all_distributions <- ox %>%                            
    ggplot(aes(x = pop)) +
    geom_density() +  # we use geom_density() instead of geom_histogram in this case but they are interchangeable
    facet_wrap(~ id, scale = 'free') +  # create the grid based on the id, scale = 'free' allows different x and y scale for each population
    labs(y = 'Frequency',
         x = '\nAbundance\n',
         title = 'Distributions of European Muskox populations',
         caption = 'Data Source: Living Planet Index') +
    plot_theme() +  # function used from coding club tutorial
    theme(axis.text.x = element_blank(),  # we remove the axis labels
          axis.text.y = element_blank()))

norway <- subset(ox, Country.list == "Greenland")
(all_distributions <- norway %>%                            
    ggplot(aes(x = pop)) +
    geom_density() +  # we use geom_density() instead of geom_histogram in this case but they are interchangeable
    facet_wrap(~ id, scale = 'free') +  # create the grid based on the id, scale = 'free' allows different x and y scale for each population
    labs(y = 'Frequency',
         x = '\nAbundance\n',
         title = 'Distributions of European Muskox populations',
         caption = 'Data Source: Living Planet Index') +
    plot_theme() +  # function used from coding club tutorial
    theme(axis.text.x = element_blank(),  # we remove the axis labels
          axis.text.y = element_blank()))
