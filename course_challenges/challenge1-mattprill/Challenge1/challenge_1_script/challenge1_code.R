# Matt Prill
# prill.mattfb@gmail.com
# Data Science Challenge 1
# 13/10/22
# Rewriting the code to improve efficiency


# Libraries----
library(tidyverse)  # Contains a multitude of packages such as dplyr, ggplot, readr, ect. 
library(beepr)      # For making a noise to notify once code has finished running
library(ggthemes)   # To provide additional themes to the ggplot package
library(gridExtra)  # Provides functions to work with grid graphics


# Load Living Planet Data and explore data ----
LPI_data <- read.csv("LPI_birds.csv")
head(LPI_data)
summary(LPI_data)
summary(LPI_data$Class)
str(LPI_data)


# Manipulating the data----
LPI_long <- LPI_data %>%                                            # Using pipes for more efficient, readable code
  gather("year", "pop", 25:69) %>%                                  # Reshape data into long form (creates a 'year' column)
  mutate(year = parse_number(year),                                 # Remove characters from 'year' column
         Latin_Name_ID = paste(Genus, Species, id, sep = "_")) %>%  # Create new column combining Genus, species and ID called 'Latin_Name_ID'
  filter(!is.na(as.numeric(pop))) %>%                               # Omit row that do not have a numeric value in 'pop' column
  group_by(Latin_Name_ID) %>%                                       # Group by individual sample
  mutate(max_year = max(year),                                      # Creates column of max year
         min_year = min(year),                                      # Creates column of min year
         duration = max_year - min_year,                            # Creates column of duration of observation
         scale_pop = (pop-min(pop))/(max(pop)-min(pop))) %>%        # Creates column of population scale
  filter(!is.na(as.numeric(scale_pop)),                             # Remove non-numeric values
         duration > 5) %>%                                          # Retain observations whose duration lasted over 5 years
  ungroup() %>%                                                     # Ungroup any internal grouping structure
  select(-Data.source.citation, -Authority)                         # Remove named columns



Curlew_UK <- LPI_long %>%                                             # Assigns pipe workflow to object
  filter(Genus == "Numenius", Country.list == "United Kingdom") %>%   # Keeps samples of quoted Genus (Numenius) in quoted country (UK)
  select(Country.list, year, scale_pop, id, duration) %>%             # Retains the named columns
  filter(duration > 15)                                               # Retains durations longer than  15 years 



# Plotting the data (UK Curlew population trend)----
UK_curlew_trend <- ggplot(Curlew_UK, aes(x = year, y = scale_pop)) +                        # Specify the axis
  geom_line(colour = "navy", size = 1) +                                                    # Line graph and its colour and thickness
  geom_point(shape = 18, size = 3) +                                                        # Point graph and its shape and size
  labs(title = "UK Curlew Population Trend", x = "Year", y = "Scaled Curlew Population") +  # Title and axis labels
  theme(plot.title = element_text(size=15, hjust=0.5),                                      # Title placement
        panel.grid.major = element_blank(),                                                 # Theme edits (grid)
        panel.grid.minor = element_blank(),                                                 # Theme edits (grid)
        panel.background = element_blank(),                                                 # Theme edits (background)
        axis.line = element_line(colour = "black"))                                         # Theme edits (axis bars)

ggsave("UK_curlew_trend.jpeg")  # Save plot

# Load Site Coordinate Data
site_coords <- read.csv("site_coords.csv")
head(site_coords)



# Merge Curlew data with site coordinates----
Curlew_sites <- Curlew_UK %>%   # Assigns pipe workflow to new object
  left_join(site_coords)        # Combines the data frames (by id)



# Make map of where the Curlew populations are located----
UK_curlew_site <- ggplot(Curlew_sites,                      # Data, and assigning workflow to object
                         aes(x = Decimal.Longitude,         # X axis
                         y = Decimal.Latitude,              # Y axis
                         colour = Country.list)) +          # Change colour by country
  borders("world",                                          # Map selection
          colour = "gray40",                                # Border colour
          size = 0.3) +                                     # Border widths
  coord_cartesian(xlim = c(-10, 35),                        # X axis limits (Europe longitude)
                  ylim = c(30, 70)) +                       # Y axis limits (Europe latitude)
  theme_map() +                                             # Blank theme
  geom_point(size = 4) +                                    # Mark location
  theme(legend.position="none") +                           # Remove legend
  labs(title = "Curlew Population Map") +                   # Add title
  theme(plot.title = element_text(size = 15, hjust = 0.5))  # Center title and change size 

ggsave("UK_curlew_popualtion_map.jpeg")  # Save plot

# Make a panel of the two graphs----
curlew_trend_and_site <- grid.arrange(UK_curlew_trend, UK_curlew_site, ncol = 2)

ggsave("UK_curlew_trend_and_site.jpeg")  # Save plot


beep(8)  # To mark the end of the code (volume up)


