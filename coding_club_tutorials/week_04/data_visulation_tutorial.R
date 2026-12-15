# Matt Prill
# prill.mattfb@gmail.com
# 'BEAUTIFUL AND INFORMATIVE DATA VISUALISATION'
# 19/10/22


# Note: this tutorial covered a lot of information I'd previously learnt in other ecology courses such as POE
# Therefore, notes for this tutorial are limited to information that is new to me as well as some practice of previous knowledge

setwd("C:/Users/prill/Documents/R/Coding Club and Data Science/Repositories/course-repository-mattprill/coding_club_tutorials/week_04")

# ggplot2 or (grammar of graphics) is a package included in the tidyverse
# It is used for data visualtion

# Graphs are created by layering code which focus on different aspects of each graph (axis, data ect.)

# https://r-graph-gallery.com/ is a useful source of ggplot graph inspiration

library(tidyverse)

lpi <- read.csv("LPIdata_CC.csv")

# Data from wide to long form
lpi2 <- gather(lpi, "year", "abundance", 9:53) %>% 
lpi2$year <- parse_number(lpi2$year) %>%   # Remove characters from year column
lpi2$abundance <- as.numeric(lpi2$abundance)  # Set abundance to numeric

unique(lpi2$Common.Name)  # Count of unique species names

vulture <- filter(lpi2, Common.Name == "Griffon vulture / Eurasian griffon") %>%   # creates object with only this vulture species
na.omit(vulture)


# Base r visualisation
base_hist <- hist(vulture$abundance)  # plot histogram

# using ggplot
vulture_hist <- ggplot(vulture, aes(x = abundance))  +
  geom_histogram()


(vulture_hist <- ggplot(vulture, aes(x = abundance))  +  # Put code in brackets to simultaneously assign and print graph
    geom_histogram())


# geom_vline() can be used to plot a vertical line

# " bindwidth = " can be used to change width of histogram binwidth

# geom: is a geometric object that defines the graph type

# aes: is aesthetics and is usally places after a geom

# stat: a stat layer applies some statistical transformation to the underlying data

# theme: a theme is made of a set of visual parameters

install.packages("colourpicker")
# This package gives access to a wide range of colours
# Addins > colour picker

ylabs(expression(paste('Grain yield',' ','(ton.', ha^-1, ')', sep=''))) 
# gives output "Grain yield (ton. ha-1)"
# \n creates line break


# boxplot ----

vultureITCR <- filter(vulture, Country.list %in% c("Croatia", "Italy"))  # data for visualtions (crotain and italian vulture populations)

(vulture_boxplot <- ggplot(vultureITCR, aes(Country.list, abundance)) + geom_boxplot())  # base graph

(vulture_boxplot <- ggplot(vultureITCR, aes(Country.list, abundance)) + 
    geom_boxplot(aes(fill = Country.list)) +
    theme_bw() +
    scale_fill_manual(values = c("#EE7600", "#00868B")) +               # Adding custom colours
    scale_colour_manual(values = c("#EE7600", "#00868B")) +             # Adding custom colours
    ylab("Griffon vulture abundance\n") +                               # y axis label               
    xlab("\nCountry")  +                                                # x axis label
    theme(axis.text = element_text(size = 12),
          axis.title = element_text(size = 14, face = "plain"),         # Axis font size                     
          panel.grid = element_blank(),                                 # Removing the background grid lines               
          plot.margin = unit(c(1,1,1,1), units = , "cm"),               # Adding a margin
          legend.position = "none"))                                    # Remove legend


# barplot ----

# Calculating species richness using pipes %>% from the dplyr package
richness <- lpi2 %>% filter (Country.list %in% c("United Kingdom", "Germany", "France", "Netherlands", "Italy")) %>%
  group_by(Country.list) %>%
  mutate(richness = (length(unique(Common.Name))))

(richness_barplot <- ggplot(richness, aes(x = Country.list, y = richness)) +
   geom_bar(position = position_dodge(), stat = "identity", colour = "black", fill = "#00868B") +
   theme_bw() +
   ylab("Species richness\n") +                             
   xlab("Country")  +
   theme(axis.text.x = element_text(size = 12, angle = 45, vjust = 1, hjust = 1),  # Angled labels, so text doesn't overlap
         axis.text.y = element_text(size = 12),
         axis.title = element_text(size = 14, face = "plain"),                      
         panel.grid = element_blank(),                                          
         plot.margin = unit(c(1,1,1,1), units = , "cm")))


# panel graph ----
# Plot the population change for all countries
(vulture_scatter_all <- ggplot(vulture, aes (x = year, y = abundance, colour = Country.list)) +
   geom_point(size = 2) +                                               # Changing point size
   geom_smooth(method = "lm", aes(fill = Country.list)) +               # Adding linear model fit, colour-code by country
   theme_bw() +
   ylab("Griffon vulture abundance\n") +                             
   xlab("\nYear")  +
   theme(axis.text.x = element_text(size = 12, angle = 45, vjust = 1, hjust = 1),     # making the years at a bit of an angle
         axis.text.y = element_text(size = 12),
         axis.title = element_text(size = 14, face = "plain"),                        
         panel.grid = element_blank(),                                   # Removing the background grid lines               
         plot.margin = unit(c(1,1,1,1), units = , "cm"),                 # Adding a 1cm margin around the plot
         legend.text = element_text(size = 12, face = "italic"),         # Setting the font for the legend text
         legend.title = element_blank(),                                 # Removing the legend title
         legend.position = "right")) 



(vulture_scatter_facets <- ggplot(vulture, aes (x = year, y = abundance, colour = Country.list)) +
    geom_point(size = 2) +                                               # Changing point size
    geom_smooth(method = "lm", aes(fill = Country.list)) +               # Adding linear model fit, colour-code by country
    facet_wrap(~ Country.list, scales = "free_y") +                      # THIS LINE CREATES THE FACETTING
    theme_bw() +
    ylab("Griffon vulture abundance\n") +                             
    xlab("\nYear")  +
    theme(axis.text.x = element_text(size = 12, angle = 45, vjust = 1, hjust = 1),     # making the years at a bit of an angle
          axis.text.y = element_text(size = 12),
          axis.title = element_text(size = 14, face = "plain"),                        
          panel.grid = element_blank(),                                   # Removing the background grid lines               
          plot.margin = unit(c(1,1,1,1), units = , "cm"),                 # Adding a 1cm margin around the plot
          legend.text = element_text(size = 12, face = "italic"),         # Setting the font for the legend text
          legend.title = element_blank(),                                 # Removing the legend title
          legend.position = "right"))   


# grid arrange ----
library(gridExtra)

grid.arrange(vulture_hist, vulture_scatter, vulture_boxplot, ncol = 1)

# This doesn't look right - the graphs are too stretched, the legend and text are all messed up, the white margins are too big

# Fixing the problems - adding ylab() again overrides the previous settings

(panel <- grid.arrange(
  vulture_hist + ggtitle("(a)") + ylab("Count") + xlab("Abundance") +   # adding labels to the different plots
    theme(plot.margin = unit(c(0.2, 0.2, 0.2, 0.2), units = , "cm")),
  
  vulture_boxplot + ggtitle("(b)") + ylab("Abundance") + xlab("Country") +
    theme(plot.margin = unit(c(0.2, 0.2, 0.2, 0.2), units = , "cm")),
  
  vulture_scatter + ggtitle("(c)") + ylab("Abundance") + xlab("Year") +
    theme(plot.margin = unit(c(0.2, 0.2, 0.2, 0.2), units = , "cm")) +
    theme(legend.text = element_text(size = 12, face = "italic"),     
          legend.title = element_blank(),                                   
          legend.position = c(0.85, 0.85)), # changing the legend position so that it fits within the panel
  
  ncol = 1)) # ncol determines how many columns you have

