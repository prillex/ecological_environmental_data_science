# Matt Prill
# Wrangling the Data to make it ready for the tutorial

read.csv()

fire <- read.csv("notes_and_planning/wrangling_data/forest_pre_edit.csv")


class(fire$area)  # It is currently character

fire$area <- as.numeric(gsub(",","",fire$area))  # Remove commas and replaces with nothing

class(fire$area)  # Now numeric 

write.csv(fire,"C:/Users/prill/Documents/R/coding_club_and_data_science/Repositories/tutorial-mattprill/data/forest.csv", row.names = FALSE)
# This line of code saves the new dataframe which is now ready to be pushed to my repository