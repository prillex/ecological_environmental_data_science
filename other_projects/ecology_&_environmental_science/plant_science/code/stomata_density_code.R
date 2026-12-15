# Matt Prill
# prill.mattfb@gmail.com
# Plotting and statistically analysing data on leaf centrality and stomatal density
# 24/10/22


stomata <- read.csv("C:/Users/prill/Documents/a_uni/Plant Physiology and Ecology/carbon_stomata_density/stomata.csv")


library(tidyverse)



# Data Visualisation ----
stomata %>%
  ggplot(aes(x = leaf_type,
             y = mean_stomata_density,
             fill = leaf_type)) +
  stat_boxplot(geom = "errorbar", width = 0.14, size= 0.5, coef = Inf) +  # Whiskers
  geom_boxplot(width = 0.3, outlier.shape = NA) +  # Do not ignore outliers
  geom_jitter(color = "black", width = 0.12, height= 0, size = 1.2, alpha=0.9) +
  scale_y_continuous(expand = c(0,0), limits = c(100, 225)) +
  ylab(bquote("Mean stomatal density " ("mm" ^2))) +
  xlab("Leaf type") +
  theme_classic() + # theme_bw() to add 
  scale_fill_manual(values = c("#ADFF2F", "#006400")) + # Choosing colours
  theme(axis.text=element_text(size = 16),
        axis.title=element_text(size = 16, face = "bold"))
  




Central <- filter(stomata, leaf_type == "Central")  # Centre data
Peripheral <- filter(stomata, leaf_type == "Peripheral")  # Periphery data

sd(Central$mean_stomata_density)  # Standard deviation for centre
sd(Peripheral$mean_stomata_density)  # Standard deviation for peripherals

mean(Central$mean_stomata_density)  # Mean centre
mean(Peripheral$mean_stomata_density)  # Mean periphery

mean(Central$sample_sd)
mean(Peripheral$sample_sd)

# anova
class(stomata$leaf_type)
stomata$leaf_type <- as.factor(stomata$leaf_type)

leaf_aov <- aov(mean_stomata_density ~ leaf_type, data = stomata)
leaf_aov
anova(leaf_aov)

t.test(mean_stomata_density ~ leaf_type, data = stomata)
