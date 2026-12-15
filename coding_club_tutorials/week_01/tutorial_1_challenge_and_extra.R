# Matt Prill
# prill.mattfb@gmail.com
# Building on the barplot from tutorial 1 with ggplot
# 20/09/22


library(tidyverse)    # Load in tidyverse to allow for ggplot


ggplot(data = biodata, aes(x = taxa_f, y = richness, fill = taxa_f)) +
  geom_bar(stat = "identity", width = 0.7)+
  coord_flip()+                                                     # By flipping the axis, it fits in taxa labels without pivoting them
  ylab("Species Richness")+ 
  xlab("Edinurgh Taxa")+
  theme_classic()+                                                  # Removes grid lines
  scale_y_continuous(expand = c(0,0), limits = c(0,600))+           # Removes blank space between axis and bars and sets axis limits
  labs(fill ='Taxa')                                                 # Changes the legend title       
  



# Completing the tutorial 1 challenge
library(dplyr)                                          # Loading in dplyr

class(birds$bird_sp)
class(birds$wingspan)
birds$bird_sp <- as.factor(birds$bird_sp)               # Checking and making data correct class
birds$wingspan <- as.integer(birds$wingspan)            # Not necessary but useful to remember

sparrow <- filter(birds, bird_sp == "sparrow")          # Creating objects for each species
kingfisher <- filter(birds, bird_sp == "kingfisher")
eagle <- filter(birds, bird_sp == "eagle")
hummingbird <- filter(birds, bird_sp == "hummingbird")
      
Sparrow <- mean(sparrow$wingspan)                       # Objects for mean wingspan for each species
Kingfisher <- mean(kingfisher$wingspan)
Eagle <- mean(eagle$wingspan)
Hummingbird <- mean(hummingbird$wingspan)

means <- c(Sparrow, Kingfisher,
           Eagle, Hummingbird)                      # Collating means in a vector

species <- c("Sparrow", "Kingfisher",
             "Eagle", "Hummingbird")                # Object of corresponding names (RESPECTIVE ORDER)

species <- as.factor(species)                   

birddata <- data.frame(species, means)              # Creating dataframe


ggplot(data = birddata, aes(x = species, y = means, fill = species)) +
  geom_bar(stat="identity", width=0.7) +
  coord_flip() +                                                     # By flipping the axis, it fits in taxa labels without pivoting them
  ylab("Wingspan (cm)") + 
  xlab("Bird Species") +
  theme_classic() +                                                  # Removes grid lines
  scale_y_continuous(expand = c(0,0), limits = c(0,200)) +           # Removes blank space between axis and bars and sets axis limits
  labs(fill='Species') +                                            # Changes legend title
  scale_fill_manual(values=c("chocolate2",                          # Manually changing bar colours
                             "aquamarine",
                             "darkolivegreen",
                             "darkblue"))
