# Matt Prill
# European Muskox Population Histogram

# Libraries----
library(tidyverse)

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

# Histogram Showing Raw Collective Distribution
(ox_distribution<- ggplot(ox, aes(x = pop)) +
   geom_histogram(colour = "black", fill = "#F2D816", bins =  35) +  # Histogram
   scale_x_continuous(expand = c(0,0), limits = c(3.2,240)) +  # X-axis formatting
   scale_y_continuous(expand = c(0,0), limits = c(0,15)) +  # Y-axis formatting 
   ggtitle("European Muskox Abundance Histogram (1970 - 2010)") +  # Title
   ylab("Frequency\n") +  # Y-axis title
   xlab("\nMuskox Abundance") +  # X-axis title
   theme(axis.text = element_text(size = 12),  # Axis formatting
         axis.title = element_text(size = 30, face = "plain")) +
   theme_classic()) +  # Theme (clear background)
   theme(plot.title = element_text(hjust = 0.5, vjust = -15, size = 16), 
        axis.text = element_text(size = 16),
        axis.title = element_text(size = 20), 
        panel.border = element_rect(color = "black",
                                    fill = NA,
                                    size = 2))
