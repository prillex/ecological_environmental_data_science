# Matt Prill
# prill.mattfb@gmail.com
# Basic Data Manipulation incuding base R, tidyr and dplyr
# 10/10/22

setwd("C:/Users/prill/Documents/R/Coding Club and Data Science/Repositories/repository.mattprill/coding_club_tutorials")  # Set Working directory

elongation <- read.csv("~/R/Coding Club and Data Science/Repositories/tutorial_data sets/Week 3 tutorial 1/EmpetrumElongation.csv")  # Read in data and assign to object

head(elongation) # Check import and view 6 rows of data
str(elongation)  # Classes of variables

elongation$Indiv  # View all IDs
length(unique(elongation$Indiv)) # Calls number of distinct shrubs

elongation[2,5]  # Data in second row, fifth column
elongation[6, ]  # All data in the sixth row
elongation[6, ]$Indiv  # Calls the ID of the sixth sample

# Using logical operations are more efficient ways of finding specific data points

elongation[elongation$Indiv == 603, ]  # All values for where the ID is 603
                                       # If the access data is character, quotation marks are needed
                                       # e.g. "603"
# Operators for logical functions ----
# == : equals exactly
# <, < : is smaller than, is smaller than or equal to
# >, >= : is greater than, is greater than or equal to
# != : not equal to
# %in% : belongs to one of the following (usually followed by a vector of possible values)
# & : AND operator, allows you to chain two conditions which must both be met
# | : OR operator, to chains two conditions when at least one should be met
# ! : NOT operator, to specify things that should be omitted

# subsetting ----
# elongation[elongation$Zone < 4, ]  # Return data for zones smaller than 4
# elongation[elongation$Zone <= 4, ]  # Return data for zones 4 or those smaller
# elongation[!elongation$Zone >= 5, ]  # Omit data zones 5 and above (same as above)
# elongation[elongation$Zone == 2 | elongation$Zone == 7, ]    # returns only data for zones 2 and 7
# elongation[elongation$Zone == 2 & elongation$Indiv %in% c(300:400), ]    # returns data for shrubs in zone 2 whose ID numbers are between 300 and 400

seq(300, 400, 10)  # Create a sequence from 300 to 400 increasing in increments of 10
rep(c(1,2), 3)  # Create pattern of 1, 2 three times

# Changing values in dataframe ----
elong2 <- elongation  # Working copy of the data
names(elong2)  # Gives names of the columns
names(elong2)[1] <- "zone"  # Changes the name of the first column
names(elong2)[2] <- "ID"  # Changes the name of second column
# To change a single data point
elong2[1,4] <- 5.7
# or
elong2[elong2$ID == 373,]$X2008 <- 5.7



# Creating a factor and changing its factors ----
str(elong2)  # Tells you class and how many levels
elong2$zone <- as.factor(elong2$zone)  # Converting zone column to factor
# changing its levels
levels(elong2$zone)  # Lists the levels
levels(elong2$zone) <- c("A", "B", "C", "D", "E", "F")  # Changing the level names from numbers to letters



# Tidying datasets ----
# Each row represents an obervation and each column a variable
# This is long format
# The gather function from tidyr will allow conversion from wide format
# To create a single column with just years and one with length:
library(tidyverse)

elongation_long <- gather(elongation, Year, Length,   # in this order: data frame, key, value
c(X2007, X2008, X2009, X2010, X2011, X2012))           # we need to specify which columns to gather
# Lengths are gathered by year

# or 
elongation_long2 <- gather(elongation, Year, Length, c(3:8))
#to undo
elongation_wide <- spread(elongation_long, Year, Length)  # Inverse function creating wide format

# Using dplyr ----
library(dplyr)

# Changing Column Names
elongation_long <- rename(elongation_long, zone = Zone, indiv = Indiv, year = Year, length = Length)  # Renames column (each first name is the new one)
names(elongation_long) <- c("zone", "indiv", "year", "length")  # Base R equivalent 

# Filter and subsetting rows ----
# Use dplyr::select() to prevent clashes with other packages
# Filter observations
elong_subset <- filter(elongation_long, zone %in% c(2, 3), year %in% c("X2009", "X2010", "X2011"))  # Zones 2 and 3 and years 2009 to 2011
elongation_long[elongation_long$zone %in% c(2,3) & elongation_long$year %in% c("X2009", "X2010", "X2011"), ]  # Base R equivalent 
between(length, 4, 6.5) # finds values between 4 and 6.5
# factors don't require "" but characters do


# Subsetting columns ----

# Removing 'zone' column
elong_no.zone <- dplyr::select(elongation_long, indiv, year, length)
# or
elong_no.zon <- dplyr::select(elongation_long, - zone)

# Reorder and rename columns in one line
elong_no.zone <- dplyr::select(elongation_long, Year = year, Shrub.ID = indiv, Growth = length)

# Creating new column with mutate()
elong_total <- mutate(elongation, total.growth = X2007 + X2008 + X2009 + X2010 + X2011 + X2012)

# Using group_by() and summarise() ----

#Grouping dataset by individual
elong_grouped <- group_by(elongation_long, indiv)  # No visible change but creates internal grouping structure

summary1 <- summarise(elongation_long, total.growth = sum(length))  # Give the sum of the length and call it total.growth

summary2 <- summarise(elong_grouped, total.growth = sum(length))  # Gives the sum of the length for each individual and call it total.length

summary3 <- summarise(elong_grouped, total.growth = sum(length),
                      mean.growth = mean(length),
                      sd.growth = sd(length))  # Gives total growth, mean and standard deviation for each individual



# join() function ----


# This function can merge separate data sets
# Full join keeps everything

# Load treatments associated w/ each individual
treatments <- read.csv("~/R/Coding Club and Data Science/Repositories/tutorial_data sets/Week 3 tutorial 1/EmpetrumTreatments.csv", header = TRUE, sep = ";")

# Join the two data through the shared ID codes and which column names should be paired
experiment <- left_join(elongation_long, treatments, by = c("indiv" = "Indiv", "zone" = "Zone"))
head(treatments)  # Displays new column



# Summary / Key points

# mutate() creates new column
# names(dataframe) [column number] <- "x" : creates new column name
# levels() shows each catagory of a column of categorical variables
# dplyr includes filter() and select() which subsets data
# dplyr::select prevents package conflict 
# group_by() internal grouping structure
 