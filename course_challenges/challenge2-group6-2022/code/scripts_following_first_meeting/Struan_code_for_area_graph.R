# Struan Kirk
# Challenge 2, Group 6
# Line graph showing forest cover change over time

#Import Dataset ----
forest_coverage <- read.csv("data/forest_coverage.csv")

# Libraries ----
library(tidyverse)
install.packages("hrbrthemes")
library(hrbrthemes)
install.packages("kableExtra")
library(kableExtra)
options(knitr.table.format = "html")
install.packages("viridis")
library(viridis)
install.packages("DT")
library(DT)
# Data Manipulation ----

coverage_long <- forest_coverage %>% # Making a long Dataset
  gather(Year, Coverage, c(5:15))

str(coverage_long)

coverage_long$Year <- parse_number(coverage_long$Year) # Making 'Year' Column numerical
coverage_long$Year <- as.numeric(coverage_long$Year)

coverage_long$Coverage <- parse_number(coverage_long$Coverage) # Making 'Coverage' column numerical
coverage_long$Coverage <- as.numeric(coverage_long$Coverage)


coverage_long <- coverage_long %>%
  mutate(Country.Name = case_when(Country.Name == "Russian Federation" ~ "Russia",
                                Country.Name == "Venezuela, RB" ~ "Venezuela",
                                Country.Name == "Congo, Dem. Rep." ~ "Congo",    # Changing names of countries
                                TRUE ~ Country.Name)) %>%
  filter(Country.Name %in% c("China", "India", "United States", "Russia",
                           "Vietnam", "Spain", "Peru", "Mexico", "Cote d'Ivoire",
                           "Venezuala", "Columbia", "Mozambique", "Argentina",    # Filtering out specific countries from the data set
                           "Bolivia", "Paraguay", "Myanmar", "Tanzania", "Sudan",
                           "Angola", "Indonesia", "Congo", "Brazil")) # Filtering out specific countries from the data set



# Data Visualization ----
(area_plots <- coverage_long %>%
  ggplot( aes(x=Year, y=Coverage, group=Country.Name, fill=Country.Name)) +
  geom_area() +
  scale_fill_viridis(discrete = TRUE) +
  theme(legend.position="none") +
  ggtitle("Forest Cover Change in Countries around the World") +
  theme_ipsum() +
  theme(
    panel.grid = element_blank(),
    legend.position="none",
    panel.spacing = unit(0.5, "lines"),
    strip.text.x = element_text(size = 10), 
    plot.title = element_text(size=16), 
    axis.text.x = element_text(size=8), 
    axis.text.y = element_text(size=8), 
    plot.subtitle = element_text(size=8) 
  ) +
  labs(subtitle= "How Forest Cover has changed over the last 30 years in countries with the highest deforesation/ afforestation rates", x= "\n Year",y= "\n Forest Coverage (% of land area)") +
  facet_wrap(~Country.Name))

# Save the graph ----
png("Forest_cover_area_graph.png", width = 1000, height = 600) # Saves the figure as a .png file
plot(area_plots) 
dev.off() #Shuts down the specified device
