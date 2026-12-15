# Matt Prill, Duty Manager
# prill.mattfb@gmail.com
# Creating a Bar Plot for weekly voids
# 10/10/2022

library(tidyverse)

slug <- read.csv("C:/Users/prill/Documents/Slug and Lettuce/Voids/voids-10.10.22.csv")

slug$Name <- as.factor(slug$Name)

ggplot(slug, aes(x = Name, y = Voids, fill = Name)) + 
  geom_bar(stat = "identity") +
  scale_x_discrete(guide = guide_axis(angle = 90)) +  # Changes the angle of the x-axis labels
  scale_y_continuous(expand = c(0,0), limits = c(0,25)) +  # Removes apce between bar and axis 
  ylab("Clears (%)") +
  labs(title="Weekly Clear Report  #ClearAsDay") +  # Punny caption
  geom_hline(yintercept=4, linetype="dashed", color = "black") +  # Dotted line
  theme_classic() +
  theme(legend.position = "none")



