# Matt Prill
# prill.mattfb@gmail.com
# Efficient Data Manipulation
# 12/10/22

library(dplyr)


trees <- read.csv("~/R/Coding Club and Data Science/Repositories/tutorial_data sets/Week 3 tutorial 1/week_3_tutorial_2/trees.csv")  # Data#
head(trees)


# How to find number of trees per species ----
trees.grouped <- group_by(trees, CommonName) # Next function acts on group

trees.summary <- summarise(trees.grouped, count = length(CommonName))  # Length counts number of trees 
#or
trees.summary <- tally(trees.grouped)

names(trees.summary)[2] <- "Number of trees"  # Naming new column


# This is a long method which requires multiple objects to be assigned.
# Using the piping function ( %>% ) allows us to complete this without creating intermediate objects

# This is how to complete the objective with the piping function
tree.summary.piping <- trees %>%  # Creates objects and call data frame
  group_by(CommonName) %>%  # Groups by tree species
  tally() %>%  # Counts the number of each species
  rename("Tree count" = "n")  # Rename the new column



# Pipes only work on data frame objects


# Table with number of select species in each maturity group ----
trees.subset <- trees %>%
  filter(CommonName %in% c('Common Ash', 'Rowan', 'Scots Pine')) %>%
  group_by(CommonName, AgeGroup) %>%
  tally()


# "Summarise all" and other functions ----
summ.all <- summarise_all(trees, mean)

# ifelse()
vector <- c(4, 13, 15, 6)      # create a vector to evaluate
ifelse(vector < 10, "A", "B")  # give conditions: if less to 10, print A, if more, print B

# case_when() is a generalisation of ifelse()
vector2 <- c("What am I?", "A", "B", "C", "D")
case_when(vector2 == "What am I?" ~ "I am the walrus",  # Translates to if "What am I?" is in vector2, print "I am the walrus"
          vector2 %in% c("A", "B") ~ "goo",  # The ~ means print the following (if the conditions are met)
          vector2 == "C" ~ "ga",
          vector2 == "D" ~ "joob")






  
  





# Changing factor levels or create categorical variables ----
unique(trees$LatinName)  # Shows all the species names

# Create a new column with the tree genera

trees.genus <- trees %>%
  mutate(Genus = case_when(               # creates the genus column and specifies conditions
    grepl("Acer", LatinName) ~ "Acer",
    grepl("Fraxinus", LatinName) ~ "Fraxinus",
    grepl("Sorbus", LatinName) ~ "Sorbus",
    grepl("Betula", LatinName) ~ "Betula",
    grepl("Populus", LatinName) ~ "Populus",
    grepl("Laburnum", LatinName) ~ "Laburnum",
    grepl("Aesculus", LatinName) ~ "Aesculus",
    grepl("Fagus", LatinName) ~ "Fagus",
    grepl("Prunus", LatinName) ~ "Prunus",
    grepl("Pinus", LatinName) ~ "Pinus",
    grepl("Sambucus", LatinName) ~ "Sambucus",
    grepl("Crataegus", LatinName) ~ "Crataegus",
    grepl("Ilex", LatinName) ~ "Ilex",
    grepl("Quercus", LatinName) ~ "Quercus",
    grepl("Larix", LatinName) ~ "Larix",
    grepl("Salix", LatinName) ~ "Salix",
    grepl("Alnus", LatinName) ~ "Alnus")
  )


# Pascompri ----
trees.genus <- trees.genus %>%   # overwriting our data frame
  mutate(Height.cat =   # creating our new column
           case_when(Height %in% c("Up to 5 meters", "5 to 10 meters") ~ "Short",
                     Height %in% c("10 to 15 meters", "15 to 20 meters") ~ "Medium",
                     Height == "20 to 25 meters" ~ "Tall"))

levels(trees.genus$Height.cat)  # shows the different factor levels in their default order

trees.genus$Height.cat <- factor(trees.genus$Height.cat,
                                 levels = c('Short', 'Medium', 'Tall'),   # whichever order you choose will be reflected in plots etc
                                 labels = c('SHORT', 'MEDIUM', 'TALL')    # Make sure you match the new names to the original levels!
)   

levels(trees.genus$Height.cat)  # a new order and new names for the levels



# Advanced Piping ----
trees.five <- trees.genus %>%
  filter(Genus %in% c("Acer", "Fraxinus", "Salix", "Aesculus", "Pinus"))

library(tidyverse)

(map.all <- ggplot(trees.five) +
    geom_point(aes(x = Easting, y = Northing, size = Height.cat, colour = Genus), alpha = 0.5) +
    theme_bw() +
    theme(panel.grid = element_blank(),
          axis.text = element_text(size = 12),
          legend.text = element_text(size = 12)))
