# Matt Prill
# Plant Biomass Allocation

library(tidyverse)

plants <- read.csv("C:/Users/prill/Documents/a_uni/Plant Physiology and Ecology/plant_biomass_allocation/root_biomass.csv")

# ANOVA for daily leaf growth rate
leaf_growth_rate <- aov(leaf_growth_per_day ~ treatment, plants)
anova(leaf_growth_rate)

# Root to shoot ratio ANOVA
root_to_shoot <- aov(root_to_shoot_ratio_cm ~ treatment, plants)
anova(root_to_shoot)


# Root to leaf ratio ANOVA
root_to_leaf <- aov(root_to_leaf_ratio_mg ~ treatment, plants)
anova(root_to_leaf)


# Means for each test
aggregate(plants$leaf_growth_per_day, list(plants$treatment), FUN=mean)
aggregate(plants$root_to_shoot_ratio_cm, list(plants$treatment), FUN=mean)
aggregate(plants$root_to_leaf_ratio_mg, list(plants$treatment), FUN=mean)



# Standard deviations
control <- filter(plants, treatment == "Control")  # Control samples
treatment <- filter(plants, treatment == "Treatment")  # Treatment data

sd(control$leaf_growth_per_day)  
sd(treatment$leaf_growth_per_day)

sd(control$root_to_shoot_ratio_cm)  
sd(treatment$root_to_shoot_ratio_cm)

sd(control$root_to_leaf_ratio_mg)  
sd(treatment$root_to_leaf_ratio_mg)

# Data Visualisation

# Growth rates boxplot
plants %>%
  ggplot(aes(x = treatment,
             y = leaf_growth_per_day,
             fill = treatment)) +
  stat_boxplot(geom = "errorbar", width = 0.2, size = 0.5, coef = Inf) +  # Whiskers
  geom_boxplot(width = 0.5, outlier.shape = NA) +  # Do not ignore outliers
  geom_jitter(color = "black", width = 0.12, height= 0, size = 1.2, alpha = 0.9) +  # dot plot
  scale_y_continuous(expand = c(0,0), limits = c(0, 50)) +  # y axis scale
  ylab(bquote("Daily leaf growth " ("cm" ^2))) +  # y axis label
  xlab("Experimental Group") +  # x axis label
  theme_classic() +  # theme (clear background)
  scale_fill_manual(values = c("#5E3813", "#D4B346")) + # Choosing colours
  theme(axis.text=element_text(size = 16),  # axis text size 
        axis.title=element_text(size = 16, face = "bold"))


# Root to shoot ratio
plants %>%
  ggplot(aes(x = treatment,
             y = root_to_shoot_ratio_cm,
             fill = treatment)) +
  stat_boxplot(geom = "errorbar", width = 0.2, size = 0.5, coef = Inf) +  # Whiskers
  geom_boxplot(width = 0.5, outlier.shape = NA) +  # Do not ignore outliers
  geom_jitter(color = "black", width = 0.12, height= 0, size = 1.2, alpha = 0.9) +
  scale_y_continuous(expand = c(0,0), limits = c(0, 1.5)) +
  ylab(bquote("Root:Shoot Ratio (cm)")) +
  xlab("Experimental Group") +
  theme_classic() + # theme_bw() to add 
  scale_fill_manual(values = c("#5E3813", "#D4B346")) + # Choosing colours
  theme(axis.text=element_text(size = 16),
        axis.title=element_text(size = 16))

# Root:Leaf Ratio
plants %>%
  ggplot(aes(x = treatment,
             y = root_to_leaf_ratio_mg,
             fill = treatment)) +
  stat_boxplot(geom = "errorbar", width = 0.2, size = 0.5, coef = Inf) +  # Whiskers
  geom_boxplot(width = 0.5, outlier.shape = NA) +  # Do not ignore outliers
  geom_jitter(color = "black", width = 0.12, height= 0, size = 1.2, alpha = 0.9) +
  ylab(bquote("Root:Leaf Ratio (mg)")) +
  xlab("Experimental Group") +
  theme_classic() + # theme_bw() to add 
  scale_fill_manual(values = c("#5E3813", "#D4B346")) + # Choosing colours
  theme(axis.text=element_text(size = 16),
        axis.title=element_text(size = 16))
