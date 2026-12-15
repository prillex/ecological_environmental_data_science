# Matt Prill, Duty Manager
# prill.mattfb@gmail.com
# Creating a Bar Plot for weekly voids
# 16/10/2022

library(tidyverse)

slug <- read.csv("C:/Users/prill/Documents/R/Coding Club and Data Science/Repositories/course-repository-mattprill/other_projects/slug_code/weekly_clears_data/clears_16.10.22.csv")

slug$name <- as.factor(slug$name)
slug$category <- as.factor(slug$category)

ggplot(slug, aes(x =name, y = clears, fill = category)) + 
  geom_bar(stat = "identity") +
  scale_fill_manual(values=c("darkgreen",
                             "darkorange1",
                             "red")) +
  scale_x_discrete(guide = guide_axis(angle = 90)) +  # Changes the angle of the x-axis labels
  scale_y_continuous(expand = c(0,0), limits = c(0,25)) +  # Removes space between bar and axis 
  ylab("Clears (%)") +
  labs(title="Weekly Clear Report (16/10/22)  #ClearAsDay") +  # Punny caption
  geom_hline(yintercept = 4, linetype = "dashed", color = "black") +  # Dotted line
  geom_hline(yintercept = 6, linetype = "solid", colour = "black" ) + # Solid line
  theme_classic() +  # Blank background
  theme(legend.position = "none")  # Remove legend

ggsave("Weekly Clears (16.10.22).jpeg")  # Save plot




