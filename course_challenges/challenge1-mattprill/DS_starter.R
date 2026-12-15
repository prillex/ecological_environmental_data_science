# Starter code for data wrangling challenge
# Please rewrite this code to make it as efficient as possible using pipes (dplyr)

# Librarys
library(dplyr)
library(tidyverse)
library(beepr)
library(ggthemes)
library(gridExtra)
library(magrittr)

# Load Living Planet Data
LPI_data <- read.csv("LPI_birds.csv")

# Explore data
head(LPI_data)
summary(LPI_data)
summary(LPI_data$Class)
str(LPI_data)

# Reshape data into long form

LPI_longs <- LPI_data %>% 
  gather("year", "pop", 25:69) %>% 
  mutate(year = parse_number(year)) %>%
  mutate(Latin_Name = paste(Genus, Species, sep = "_")) %>%
  mutate(Latin_Name_ID = paste(Latin_Name, id, sep = "_")) %>% 
  filter(!is.na(as.numeric(pop))) %>%
  group_by(Latin_Name_ID) %>% 
  mutate(max_year = max(year), min_year = min(year)) %>% 
  mutate(duration = max_year - min_year) %>% 
  mutate(scale_pop = (pop-min(pop))/(max(pop)-min(pop))) %>% 
  filter(!is.na(as.numeric(scale_pop))) %>% 
  filter(duration > 5) %>% 
  ungroup() %>% 
  select(-Data.source.citation, -Authority)


C <- LPI_longs %>% 
  filter(Genus == "Numenius" ) %>%  # Keep relevant criteria  
  distinct(Country.list)  # List of unique countries that observed the genus  
  filter(Country.list == "United Kingdom")

 

# Pick the countries of interest
CurlewUnitedKingdom <- Curlew2 %>% filter(Country.list=="United Kingdom")

CurlewPops <- rbind(CurlewUnitedKingdom)
                      
library(ggplot2)

# Data for plotting
plotCurlewData <- CurlewPops %>% select(Country.list,year,scalepop,id,lengthyear)

# Get only the populations with more than 15 years of data from those locations
plotCurlewData <-plotCurlewData %>% group_by(id) %>% filter(lengthyear>15)

# Plot Curlew populations over time
# You can beautify this graph if you want, but don't change the graph code so much that you produce a totally different graph
(f1 <- ggplot(plotCurlewData, aes(x=year, y=scalepop, group = id, colour=Country.list))+geom_line()+geom_point()+theme(legend.position = "bottom")+labs(title="Curlew trends")+theme(plot.title=element_text(size=15, hjust=0.5)))

# Load Site Coordinate Data
site_coords <- read.csv("site_coords.csv")
head(site_coords)

# Merge Curlew data with site coordinates
Curlew_sites <- left_join(plotCurlewData, site_coords, by = "id")
                        
# Make map of where the Curlew populations are located
# You can beautify this map if you want, but don't change the map code so much that you produce a totally different graph
(f2 <- ggplot(Curlew_sites, aes(x=Decimal.Longitude, y=Decimal.Latitude, colour=Country.list))+borders("world", colour = "gray40", fill = "gray75", size = 0.3) +coord_cartesian(xlim = c(-10, 35), ylim = c(30, 70)) +theme_map() +geom_point(size=4) +theme(legend.position="none") +theme(plot.title=element_text(size=15, hjust=0.5)) +labs(title="Population map"))

# Make a panel of the two graphs
grid.arrange(f1, f2, ncol = 2)

# Remember to save your graphs with code and insert the code in your script
