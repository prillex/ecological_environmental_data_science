# p is plotted with the lochtay data minus the my outlier. The other outlier (deciduous is used 
# but coef = Inf has been used to include it)

library(tidyverse)


lochtayoutlier <- read.csv("C:/Users/prill/Documents/a_uni/Ecological Measurement/Loch Tay csvs/lochtayoutlier.csv")
lochtay <- read.csv("C:/Users/prill/Documents/a_uni/Ecological Measurement/Loch Tay csvs/lochtay.csv")
lochtayoutlier <- read.csv("C:/Users/prill/Documents/a_uni/Ecological Measurement/Loch Tay csvs/lochtayoutlier.csv")
onelochtayoutlier <- read.csv("C:/Users/prill/Documents/a_uni/Ecological Measurement/Loch Tay csvs/onelochtayoutlier.csv")

onelochtayoutlier <- slice_head(onelochtayoutlier, n = 1)

p <- lochtayoutlier %>%
  ggplot(aes(x = habitat_type,
             y = oxygen_concentration,
             fill = habitat_type)) +
  geom_violin(alpha = 0.4, trim = T, size = 0.1) +
  scale_y_continuous(expand = c(0,0), limits = c(9.8,9.95000001)) +  # Y-axis parameters
  stat_boxplot(geom = "errorbar", width = 0.2, size= 0.5, coef = Inf) +  # Whiskers
  geom_boxplot(width = 0.3, outlier.shape = NA) +  # Do not ignore outliers
  geom_jitter(color = "black", width = 0.12, height=0, size = 1.2, alpha=0.9) +
  xlab("Habitat Type") +
  ylab(bquote("Dissolved O"[2] ["   "] ("mg/L"))) +  # Allows for subscript. Second brackets are to add spaces
  theme(legend.position = "none") +
  theme_classic() +
  scale_fill_manual(values = c("#006400", "#66CDAA", "#8B3A62")) +  # colours 
  theme(axis.text=element_text(size = 16),
        axis.title=element_text(size = 16))

p <- p + geom_jitter(data = onelochtayoutlier, color = "black", width = 0.01, height = 0, size = 2, alpha = 0.9, shape = 4)   # Add one data point
p



# Without violin
b <- lochtayoutlier %>%
  ggplot(aes(x = habitat_type,
             y = oxygen_concentration,
             fill = habitat_type)) +
  scale_y_continuous(expand = c(0,0), limits = c(9.8,9.95000001)) +  # Y-axis parameters
  stat_boxplot(geom = "errorbar", width = 0.26, size = 0.5, coef = Inf) +  # Whiskers
  geom_boxplot(width = 0.35, outlier.shape = NA) +  # Do not ignore outliers
  geom_jitter(color = "black", width = 0.12, height = 0, size = 1.2, alpha=0.9) +
  xlab("Habitat Type") +
  ylab(bquote("Dissolved O "[2] ["   "] ("mg/l"))) +  # Allows for subscript. Second brackets are to add spaces
  theme(legend.position = "none") +
  theme_classic()  # theme_bw() to add

b <- b + geom_jitter(data = onelochtayoutlier, color = "black", width = 0.01, height = 0, size = 1.2, alpha = 0.9, shape = 4)
b


# other way
(b <- b + geom_dotplot(data = onelochtayoutlier, binaxis = 'y', binwidth = 0.0016,
                      color = NA, fill = "black"))  # Adding one data point



# Temperature
temp <- lochtay %>%
  ggplot(aes(x = habitat_type,
             y = temperature,
             shape = habitat_type, colour = habitat_type)) +
  scale_y_continuous(expand = c(0,0), limits = c(15,18)) +
  geom_jitter(width = 0.3, height = 0) +
  labs(x = "Habitat Type", y = "Temperature °C") +
  theme_classic() +
  theme(legend.position = "none")
temp <- temp + geom_jitter(data = lochtaytempmeans, colour ="black" , width = 0.01, height = 0 ) +
  labs(color = 'Mean Temperature ') +
  theme()
temp


class(con_mean)
coniferous <- filter(lochtay, habitat_type == "Coniferous")
deciduous <- filter(lochtay, habitat_type == "Deciduous")
grassland <- filter(lochtay, habitat_type == "Grassland")

con_mean <- mean(coniferous$temperature)
dec_mean <- mean(deciduous$temperature)
grass_mean <- mean(grassland$temperature)

temp_means <- c(con_mean, dec_mean, grass_mean)
temp_names <- c("Coniferous, 
                Deciduous,
                Grassland")
temp_names <- factor(temp_names)
temp_data_mean <- data.frame(temp_names, temp_means)
temp_data_mean


# Standard deviation for temp
sd(coniferous$oxygen_concentration)
sd(deciduous$oxygen_concentration)
sd(grassland$oxygen_concentration)