# Matt Prill
# Box and Dot Plot for Muskox Abundance by Country

# Libraries----
library(tidyverse)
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



# Box and dot plot showing need for Country as fixed effect ----
ox %>%
  ggplot(aes(x = Country.list,
             y = pop,
             fill = Country.list)) +
  stat_boxplot(geom = "errorbar", width = 0.2, size = 0.5, coef = Inf) +  # Whiskers
  geom_boxplot(width = 0.5, outlier.shape = NA) +  # Do not ignore outliers
  geom_jitter(color = "black", width = 0.12, height= 0, size = 1.2, alpha = 0.9) +
  ylab(bquote("Muskox Abundance\n")) +
  xlab("\nCountry") +
  ggtitle("European Muskox Population Abundances (1970 - 2010)") +  # Title
  theme_classic() + # theme_bw() to add 
  scale_y_continuous(expand = c(0,0), limits = c(0,250)) +
  scale_fill_manual(values = c("#5E3813", "red", "#D4B346")) + # Choosing colours
  theme(axis.text=element_text(size = 16),
        axis.title=element_text(size = 16),
        legend.position = "none", 
        plot.title = element_text(hjust = 0.5, vjust = -15),  # Title formatting
        panel.border = element_rect(color = "black",
                                    fill = NA, size = 2))