library(dplyr)     # Importing dplyr to subset data by row with 'slice()'
library(tidyverse) # Importing tidyverse for the piping funtion


forest <- read.csv('C:/Users/prill/Documents/a_uni/BEE/BEEfourth.csv')  # Import data frame and assign it to an object


forest_min <- forest %>%                      # Assigning piping workflow to object
  group_by(Country) %>%                       # Selecting the column which to group by
  arrange(Tree.cover.in.year.2000)  %>%       # Orders all countries in ascending order of tree cover in 2000
  ungroup() %>%                               # Ungrouping previously grouped column
  select(Tree.cover.in.year.2000) %>%         # Filters out all other columns
  slice_head(n = 3)                           # Calls the top 3 rows of the data 


forest_min_2 <- forest %>%                    # Assigning piping workflow to object
  group_by(Country) %>%                       # Selecting the column which to group by
  arrange(desc(Tree.cover.in.year.2000)) %>%  # Orders all countries in descending order of tree cover in 2000
  ungroup() %>%                               # Ungrouping previously grouped column
  select(Tree.cover.in.year.2000) %>%         # Filters out all other columns
  slice_tail(n = 3) %>%                       # Calls the bottom 3 rows of data
  arrange(forest_min_2)                       # Reorders them into ascending order