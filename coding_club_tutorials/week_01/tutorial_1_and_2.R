# Matt Prill
# prill.mattfb@gmail.com
# Tutorial 1 and 2, the basics
# 20/09/22

install.packages("tidyverse")  # Install tidyverse
library(tidyverse)  # Read in tidyverse


install.packages(dplyr)     # To avoid issues with conflicting packages, dplyr:: can be utilised at the beginning of line - Isla
library(dplyr)

class(edidiv$taxonGroup)    # Displays the class of the data in the column
head(edidiv$taxonGroup)     # Displays first few lines of data
head(edidiv)                # Displays the first few rows of this column
tail(edidiv)                # Displays the last rows
str(edidiv)                 # Tells you whether the variables are continuous, integers, categorical or characters
dim(edidiv)                 # Displays the number of rows and columns.
summary(edidiv)             # Gives summary of data
summary(edidiv$taxonName)   # Gives summary of particular column of data

edidiv$taxonGroup <- as.factor(edidiv$taxonGroup)     #   Converting this column to a factor (categorical variable) 
class(edidiv$taxonGroup)

class(edidiv$taxonName)
as.factor(edidiv$taxonName)                         # This does not make lasting modifications to the data frame 
edidiv$taxonName <- as.factor(edidiv$taxonName)     # This makes lasting changes to the class of the column

length(unique(edidiv$taxonGroup))                   # Displays the number of taxon groups  

Beetle <- filter(edidiv, taxonGroup == "Beetle" )
length(Beetle)                # Number of columns
length(Beetle$taxonGroup)     # Number of rows in particular column


# Creates objects containing data for each individual taxa
Bird <- filter(edidiv, taxonGroup=="Bird")
Butterfly <- filter(edidiv, taxonGroup=="Butterfly")
Dragonfly <- filter(edidiv, taxonGroup=="Dragonfly")
Flowering.Plants <- filter(edidiv, taxonGroup=="Flowering.Plants")
Fungus <- filter(edidiv, taxonGroup=="Fungus")
Hymenopteran <- filter(edidiv, taxonGroup=="Hymenopteran")
Lichen <- filter(edidiv, taxonGroup=="Lichen")
Liverwort <- filter(edidiv, taxonGroup=="Liverwort")
Mammal <- filter(edidiv, taxonGroup=="Mammal")
Mollusc <- filter(edidiv, taxonGroup=="Mollusc")

# Creates objects containing the species richness of each taxa
a <- length(unique(Beetle$taxonName))         # Start line with dplyr:: if package                                                 conflict occur
b <- length(unique(Bird$taxonName))
c <- length(unique(Butterfly$taxonName))
d <- length(unique(Dragonfly$taxonName))
e <- length(unique(Flowering.Plants$taxonName))
f <- length(unique(Fungus$taxonName))
g <- length(unique(Hymenopteran$taxonName))
h <- length(unique(Lichen$taxonName))            
i <- length(unique(Liverwort$taxonName))
j <- length(unique(Mammal$taxonName))
k <- length(unique(Mollusc$taxonName))

biodiv <- c(a, b, c, d, e, f, g, h, i, j, k)        # Collating the data to create a vector
                                        
summary(biodiv)                                     # Summary of species richness data (all taxa combined)

names(biodiv) <- c("Beetle",                        # Assigns a taxonomic name to each object in biodiv (in order of a-k)
                    "Bird",                         # Spaces and line indentations to increase readability 
                    "Butterfly",
                    "Dragonfly",
                    "Flowering.Plants",
                    "Fungus",
                    "Hymenopteran",
                    "Lichen",
                    "Liverwort",
                    "Mammal",
                    "Mollusc") 


barplot(biodiv)                           # Creates simple barplot lacking axis labels, colour ect.

barplot(biodiv, xlab="Taxa", 
        ylab="Number of species", 
        ylim=c(0, 600), cex.names= 0.6, 
        cex.axis=0.9, cex.lab=0.9)        # Alter axis labels, axis length and titles and font size

# Converting from vector to dataframe

taxa <- c("Beetle",                     # Object with all taxa 
          "Bird",
          "Butterfly",
          "Dragonfly",
          "Flowering.Plants",
          "Fungus",
          "Hymenopteran",
          "Lichen",
          "Liverwort",
          "Mammal",
          "Mollusc")

taxa_f <- factor(taxa)                  # Converts object class to factor

richness <- c(a,b,c,d,e,f,g,h,i,j,k)    # Object of taxa species richness (remains                                            "integer" class)

biodata <- data.frame(taxa_f, richness) # Creates a data frame consisting of the two vectors

biodata                                 # Species richness by taxa data frame 

write.csv(biodata, file="biodata.csv")  # Save dataframe to working directory

png("barplot2.png", width=1600, height=600)
barplot(biodata$richness, names.arg=c("Beetle",
                                      "Bird",
                                      "Butterfly",
                                      "Dragonfly",
                                      "Flowering.Plants",
                                      "Fungus",
                                      "Hymenopteran",
                                      "Lichen",
                                      "Liverwort",
                                      "Mammal",
                                      "Mollusc"),
        xlab="Taxa", ylab="Number of species", ylim=c(0,600))
dev.off()                                                     # Closes the plot


