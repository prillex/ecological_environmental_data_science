library(tidyverse)
# x-axis= habitat, y-axis= dissolved oxygen fill=habitat

# North vs South Shore
lochtay%>%
  ggplot(aes(x=habitat_type,
             y=oxygen_concentration,
             fill=shore))+
  geom_boxplot(outlier.shape = NA)+
  coord_flip()+
  geom_jitter(color="black", size=0.4, alpha=0.9)+
  xlab("Habitat Type")+
  ylab(bquote("Dissolved O"[2]))+
theme(legend.position="none")+
  theme_bw()

plot(habitat_type, oxygen_concentration)

mean(lochtay$oxygen_concentration)
mean(lochtay$temperature)

# Regular 
lochtay %>%
  ggplot(aes(x = habitat_type,
             y = oxygen_concentration,
             fill = habitat_type)) +
  scale_y_continuous(expand = c(0,0), limits = c(9.8,9.95000001)) +  # Y-axis parameters
  stat_boxplot(geom = "errorbar", width = 0.5, coef = Inf) +  # Whiskers
  geom_boxplot(coef = Inf) +  # Do not ignore outliers
  geom_jitter(color = "black", width = 0.2, height=0, size = 1.5, alpha=0.9) +
  xlab("Habitat Type") +
  ylab(bquote("Dissolved O "[2] ["   "] ("mg/l"))) +  # Allows for subscript. Second brackets are to add spaces
  theme(legend.position = "none") +
  theme_classic()  # theme_bw() to add 




# Regular, ignore outlier

lochtay %>%
  ggplot(aes(x = habitat_type,
             y = oxygen_concentration,
             fill = habitat_type, coef = Inf)) +
  scale_y_continuous(expand = c(0,0), limits = c(9.8,9.95000001)) +  # Y-axis parameters
  stat_boxplot(geom = "errorbar", width = 0.5) +  # Whiskers
  geom_boxplot(outlier.shape = NA) +  
  geom_jitter(color = "black", width = 0.2, height=0, size = 1.5, alpha=0.9) +
  xlab("Habitat Type") +
  ylab(bquote("Dissolved O "[2] ["   "] ("mg/l"))) +  # Allows for subscript. Second brackets are to add spaces
  theme(legend.position = "none") +
  theme_classic()  # theme_bw() to add 





# Violin, ignore outliers

lochtay %>%
  ggplot(aes(x = habitat_type,
             y = oxygen_concentration,
             fill = habitat_type)) +
  geom_violin(alpha = 0.4, outlier.shape = NA, trim = F) +
  scale_y_continuous(expand = c(0,0), limits = c(9.8,9.95000001)) +  # Y-axis parameters
  stat_boxplot(geom = "errorbar", width = 0.2, outlier.shape = NA) +  # Whiskers
  geom_boxplot(width = 0.2, outlier.shape = NA) +  
  geom_jitter(color = "black", width = 0.2, height=0, size = 1.5, alpha=0.9, outlier.shape = NA) +
  xlab("Habitat Type") +
  ylab(bquote("Dissolved O "[2] ["   "] ("mg/l"))) +  # Allows for subscript. Second brackets are to add spaces
  theme(legend.position = "none") +
  theme_classic()  # theme_bw() to add

 



# Violin, outliers
lochtay %>%
  ggplot(aes(x = habitat_type,
             y = oxygen_concentration,
             fill = habitat_type)) +
  geom_violin(alpha = 0.4, trim = T, coef = Inf, size = 0.1) +
  scale_y_continuous(expand = c(0,0), limits = c(9.8,9.95000001)) +  # Y-axis parameters
  stat_boxplot(geom = "errorbar", width = 0.2, size= 0.5, coef = Inf) +  # Whiskers
  geom_boxplot(width = 0.3, coef = Inf) +  # Do not ignore outliers
  geom_jitter(color = "black", width = 0.15, height=0, size = 1.5, alpha=0.9, coef = Inf) +
  xlab("Habitat Type") +
  ylab(bquote("Dissolved O "[2] ["   "] ("mg/l"))) +  # Allows for subscript. Second brackets are to add spaces
  theme(legend.position = "none") +
  theme_classic()  # theme_bw() to add









# North vs South data points

lochtay%>%
  ggplot(aes(x=habitat_type,
             y=oxygen_concentration,
             ))+
  geom_boxplot(outlier.shape = NA, coef = Inf)+
  coord_flip() +
  geom_point(position=position_jitterdodge(jitter.width=0.5, dodge.width = 0), 
             pch=21, aes(fill=factor(shore)))+
  labs(fill='Species')+
  xlab("Habitat Type")+
  ylab(bquote("Dissolved O"[2]))+
  theme(legend.position="none")+
  theme_bw()

summary(lochtay$habitat_type == "Deciduous")
decid <- filter(lochtay, habitat_type == "Deciduous")
decid
summary(decid)
