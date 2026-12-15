# Coding Club Workshop - Coding Etiquette 
# Learning coding etiquette
# Written by Matt Prill 28/09/22 University of Edinburgh
# prill.mattfb@gmail.com

# Coding Etiquette

# Adding: ---- 
# can be used to make comments (top right button of script
                              # or ctrl + shift + O to access)
# Similar to ctrl + F 


# Informative script start will include: title,
# date, where the data is available (url) and the list of libraries
# and their individual purposes. Example:

# Libraries ----
library(tidyverse)   # Piping function
library(ggplot2)     # Data visualisation
library(dplyr)       # Data manipulation
                     # The arrow next to line 3 or 13 of code allows that section of code to be collapsed 
                     # Edit > Folding > Collapse/Expand: to collapse/expand all sections

# Set the working directory on Windows ----
setwd("D:/Work/coding_club/CC-etiquette-master")

# Import data ----
LPI <- read.csv("LPIdata_CC.csv")


# Naming files ----
# Keep the order of data analysis consistent 
# Separate function words with '.' and object/ script file words with '_'

# Spacing ----
# Spaces should be used either side of infix operators such as "<-, -, +"
# Colons do not need spaces
# Only use a space before brackets if it is followed by a function call
# Spaces are only used within brackets/ parentheses following a comma e.g [1, ]
# When doing inline commenting, do so 2 spaces after the end of the line before the #
# A '{' should be followed by a brand new line 
# A '}' should always go on its own line (unless followed by "else")

# Line length ----
# The official convention is to limit your code to 80 characters per line but 100 should be readable.
# When using piping function (%>%), end line after '%>%'
# Adding + at end of line in ggplot allows layers to be added in proceeding lines

# Line indentation ----
# When using + to make ggplots, indent the line after each +

# Tidying scripts ----
# Rename object and variables with find (magnifying glass icon) > replace



# Tidying scripts and data frames ----



