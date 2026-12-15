# Matt Prill
# Tutorial Reproducibilty

# Read Data
forest <- read.csv("data/forest.csv")

# Library
library(tidyverse)

#Plot distribution
forest %>% 
  ggplot(aes(x = area, y = forest_loss)) +
  geom_point() +
  geom_smooth(se  = F)

# New ranked data frame
ranked_data <- data.frame(cbind(forest$country,
  rank(forest$area, ties.method = "average"),
  rank(forest$forest_loss, ties.method = "average")))

# Add column names
colnames(ranked_data) <- c('Country','Area_Rank','Forest_Loss_Rank')

# View the equal ranks
view(ranked_data)

# Set ranked data as numeric
ranked_data$Area_Rank <- as.numeric(ranked_data$Area_Rank)
ranked_data$Forest_Loss_Rank <- as.numeric(ranked_data$Forest_Loss_Rank)

# Add differences column
ranked_data['Differences'] = ranked_data['Area_Rank'] - ranked_data['Forest_Loss_Rank']

# Add square of differences column
ranked_data['Squared_Differences'] = ranked_data['Differences']^2 

# Calculate sum of the squares
sum_of_sqaured_diffs <- sum(ranked_data$Squared_Differences)

# Save sample size as n
n <- length(ranked_data$Country)

# Calculate the rs value
1-((6 * sum_of_sqaured_diffs) / (n*(n^2 - 1)))

cor(forest$forest_loss, forest$area, method = c("spearman"))


