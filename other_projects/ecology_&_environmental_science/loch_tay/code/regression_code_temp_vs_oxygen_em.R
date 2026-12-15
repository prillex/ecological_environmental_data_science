# Matt Prill
# Creating linear models for EM
# 15/10/22

setwd("C:/Users/prill/Documents/R/EM graphs")

loch <- read.csv("C:/Users/prill/Documents/a_uni/Ecological Measurement/Loch Tay Summary/lochtayoutlier.csv")

library(tidyverse)

#linear model unique 
ggplot(loch, aes(x = temperature, y = oxygen_concentration, colour = habitat_type)) +
  geom_point() +
  scale_y_continuous(expand = c(0,0), limits = c(9.8,9.95000001)) +
  scale_x_continuous(expand = c(0,0), limits = c(16.29,16.71)) +
  geom_smooth(method = lm, se = F, fullrange = TRUE) +
  ylab(bquote("Dissolved O"[2] ["   "] ("mg/l"))) +
  xlab("Water Temperature (°C)") +
  labs(colour="Adjacent Habitat") +
  theme_classic() +
  scale_color_manual(values=c("#006400", "#66CDAA", "#8B3A62")) +
  theme(axis.text=element_text(size = 14),
        axis.title=element_text(size = 14)) +
  theme(panel.border = element_rect(color = "black",
                                    fill = NA,
                                    size = 1)) +
  theme(legend.position= c(0.89,0.85))

# all habitats linear model


(all <- ggplot(loch, aes(x = temperature, y = oxygen_concentration, colour = habitat_type)) +
  geom_point(size = 5, pch = 18, position = position_jitter(h = 0,w = 0.01), alpha = 0.5) +  # size of points and preventing overlap
  scale_y_continuous(expand = c(0,0), limits = c(9.8,9.95000001)) +
  scale_x_continuous(expand = c(0,0), limits = c(16.29,16.71)) +
  ylab(bquote("Dissolved O"[2] ["   "] ("mg/L"))) +  # bquote for subscript
  xlab("Water Temperature (°C)") +
  labs(colour="Adjacent Habitat:") +  # legend title
  theme_classic() +
  scale_color_manual(values=c("#006400", "#66CDAA", "#8B3A62")) +  # colours
  guides(color = guide_legend(override.aes = list(size = 13))) + # size of legend
  theme(legend.position= c(0.9375,0.85)) +   # legend position
  geom_smooth(data = loch, colour = 'black', # black line 
                          method = lm, se = F, fullrange = T,
                          size = 0.5, linetype = "dashed") +
  theme(legend.spacing.y = unit(0, "mm"), 
        panel.border = element_rect(colour = "black", fill=NA, size = 1.5),
        legend.background = element_blank(),
        legend.box.background = element_rect(colour = "black"),
        axis.text=element_text(size = 18),  # axis label sizes
        axis.title=element_text(size = 18)))

# Creating subset for each habitat and performing a linear model

#all habitats

all_linear_mod <- lm(oxygen_concentration ~ temperature, data = loch)
summary(all_linear_mod)$r.squared  # R sqaured = 0.16
anova(all_linear_mod)

# extra confounding
extra_linear_mod <- lm(oxygen_concentration ~ temperature + habitat_type, data = loch)
summary(extra_linear_mod)$r.squared
anova(extra_linear_mod)

# Grassland----
grassland <- loch %>% 
  filter(habitat_type == "Grassland")

grassland_mod <- lm(oxygen_concentration ~ temperature, data = grassland)

summary(grassland_mod)$r.squared  # R squared value (0.304878)

# Deciduous----
deciduous <- loch %>% 
  filter(habitat_type == "Deciduous")

deciduous_mod <- lm(oxygen_concentration ~ temperature, data = deciduous)
coef(deciduous_mod)
summary(deciduous_mod)$r.squared  # R squared value (0.8621252)

# Coniferous----
coniferous <- loch %>% 
  filter(habitat_type == "Coniferous")

coniferous_mod <- lm(oxygen_concentration ~ temperature, data = coniferous)

summary(coniferous_mod)$r.squared  # R squared value (0.1020408)

# Putting them on a graph




plot(oxygen_concentration ~ temperature, data = loch, colour = habitat_type) +
  abline(grassland_mod, col = "navy") +
  abline(deciduous_mod, col = "red") +
  abline(coniferous_mod, col = "green")




# Trying without base r----
loch_full <- read.csv("C:/Users/prill/Documents/a_uni/Ecological Measurement/Loch Tay Summary/lochtay_csv.csv")


# No grouping
ggplot(loch_full, aes(x = temperature, y = oxygen_concentration)) +
  geom_point() +
  geom_smooth(method = lm, se = T, fullrange = TRUE) +
  theme_classic()


# Grouping by habitat
ggplot(loch_full, aes(x = temperature, y = oxygen_concentration, colour = habitat_type)) +
  geom_point() +
  geom_smooth(method = lm, se = T, fullrange = TRUE) +
  theme_classic()