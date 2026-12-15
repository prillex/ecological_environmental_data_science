# Matt Prill, Duty Manager
# prill.mattfb@gmail.com
# Creating a Bar Plot for weekly voids
# 30/10/2022

setwd("C:/Users/prill/Documents/R/Coding Club and Data Science/Repositories/course-repository-mattprill/other_projects/slug_code/weekly_clears_graphs")

library(tidyverse)

slug <- read.csv("C:/Users/prill/Documents/R/Coding Club and Data Science/Repositories/course-repository-mattprill/other_projects/slug_code/weekly_clears_data/clears_30.10.22.csv")

slug$name <- as.factor(slug$name)

slug <- slug %>% 
  mutate(colour = case_when(clears <= 4  ~ "green",
                          clears > 4 & clears <= 6 ~ "orange",
                          clears >6 ~ "red"))

ggplot(slug, aes(x =name, y = clears, fill = colour)) + 
  geom_bar(stat = "identity") +
  scale_fill_manual(values=c("darkgreen",
                             "darkorange1",
                             "red")) +
  scale_x_discrete(guide = guide_axis(angle = 90)) +  # Changes the angle of the x-axis labels
  scale_y_continuous(expand = c(0,0), limits = c(0,15)) +  # Removes space between bar and axis 
  ylab("Clears (%)") +
  labs(title="Weekly Clear Report (16/10/22)") +  # Caption
  labs(x = "Name") +
  geom_hline(yintercept = 4, linetype = "dashed", color = "black") +  # Dotted line
  theme_classic() +  # Blank background
  theme(legend.position = "none") +  # Remove legend
  geom_hline(yintercept = 6, color = "black", size = 1)  # This weeks average 

ggsave("Weekly Clears (30.10.22).jpeg")  # Save plot

         