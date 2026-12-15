# Matt Prill
# Tutorial Monotonic Distributions
# 14/11/22


# libraries
library(ggplot2)
library(dplyr)

lightning <- read.csv("data/monotonic_data.csv")

lightning %>% 
  ggplot(aes(y = annual_strikes, x = annual_temperature)) +
         geom_point(size = 7, colour = c("grey"), pch = 8) +
  geom_smooth(se=FALSE, span = 0.3, colour = "#FFFF00", size = 1.5) +
  theme_classic() +
  labs(x = "\nAverage Annual Temperature (°C)",
       y = "Annual Number of Lightning Strikes\n") +
  ggtitle("The Mean Anuual Temperature and \nNumber of Lightning Strikes") +
  theme(axis.text=element_text(size = 16),
        axis.title=element_text(size = 16),
        legend.position = "none", 
        plot.title = element_text(hjust = 0.5, vjust = -15, colour = "grey", size = 25),  # Title formatting
        panel.border = element_rect(color = "black",
                                    fill = NA, size = 2),
        panel.background = element_rect(fill = c("#242424"),
                                        colour = "grey",
                                        size = 0.5, linetype = "solid"))
