# Matt Prill
# Rank abundance plots
library(tidyverse)
other_projects/ecology_&_environmental_science/population_ecology/data/
s <- read.csv("other_projects/ecology_&_environmental_science/population_ecology/data/relative_abundance_sphagnum.csv")

ranked_s <- data.frame(cbind(s,
                             rank(s$Water),
                             rank(s$Sphagnum),
                             rank(s$Sediment)))
colnames(ranked_s) <- c('Species', 'Water', 'Foliage','Sediment', 'All', 'Water Rank', 'Foliage Rank','Sediment Rank')


long <- ranked_s %>% 
  gather("microhabitat", "rank", 6:8)

longer <- long %>% 
  gather("microhabitat2", "ra", 2:4)

class(longer$rank)

longer %>% 
  ggplot(aes(x = rank, y = log(ra), fill = microhabitat2, colour = microhabitat2)) +
  geom_point() +
  geom_line() +
  scale_x_reverse()

water <- subset(longer, microhabitat2 == "Water")
water %>% 
  ggplot(aes(x = rank, y = ra)) +
  geom_point() +
  geom_line() +
  scale_x_reverse()

## WORKING CODE----
## Water----
w <- read.csv("other_projects/ecology_&_environmental_science/population_ecology/data/water.csv")

w <- w %>% 
  mutate(rank = rank(-w$ra))

## Foliage ----
f <- read.csv("other_projects/ecology_&_environmental_science/population_ecology/data/foliage.csv")

f <- f %>% 
  mutate(rank = rank(-f$ra))

## Sediment ----
sed <- read.csv("other_projects/ecology_&_environmental_science/population_ecology/data/sediment.csv")

sed <- sed %>% 
  mutate(rank = rank(-sed$ra))

## Graph
w %>% 
  ggplot(aes(x = rank, y = ra)) +
  geom_point(colour = "#1961E6", size = 4) +
  geom_line(colour = "#1961E6", size = 2, alpha = 0.8) +
  geom_point(data = f, colour = "#6FF55D", size = 4, alpha = 0.7) +
  geom_line(data = f, colour = "#6FF55D", size = 2, alpha = 0.5) +
  geom_point(data = sed, colour = "#3D2B11", size = 4) +
  geom_line(data = sed, colour = "#3D2B11", size = 2, alpha = 0.7) +
  coord_trans(y = "log10") +
  scale_x_continuous(expand = c(0,0), limits = c(0,40.00001)) +
  theme_classic() +
  xlab("Abundance Rank") +
  ylab("Relative Abundance") +
  theme(axis.text=element_text(size = 12),
        axis.title=element_text(size = 20))



## Individual ones (lollipoplots) ----
# water
w1 <- w %>% 
  mutate(Species = c(1:34))

w1 %>% 
  ggplot(aes(x = Species, y = ra)) +
  geom_segment(aes(x= Species, xend = Species, y=0, yend=ra), 
               colour = "#2E2D2D", size = 4) +
  theme_classic() +
  scale_x_continuous(expand = c(0,0), limits = c(0,35), breaks = seq(0, 34, by = 1)) +
  scale_y_continuous(expand = c(0,0), limits = c(0,0.4000001)) +
  geom_point(colour = "#1961E6", size = 15, shape = "\u2BCA")

# foliage
f1 <- f %>% 
  mutate(Species = c(1:37))


f1 %>% 
  ggplot(aes(x = Species, y = ra)) +
  geom_segment(aes(x=Species, xend = Species, y=0, yend=ra), 
               colour = "#2E2D2D", size = 4) +
  theme_classic() +
  scale_x_continuous(expand = c(0,0), limits = c(0,38), breaks = seq(0, 37, by = 1)) +
  scale_y_continuous(expand = c(0,0), limits = c(0,0.4000001)) +
  geom_point(colour = "#6FF55D", size = 14, shape = "\u2BCA")

# sediment
sed1 <- sed %>% 
  mutate(Species = c(1:38))
  
sed1 %>% 
  ggplot(aes(x = Species, y= ra)) +
  geom_segment(aes(x=Species, xend = Species, y=0, yend=ra), 
               colour = "#2E2D2D", size = 4) +
  theme_classic() +
  scale_x_continuous(expand = c(0,0), limits = c(0,39), breaks = seq(0, 38, by = 1)) +
  scale_y_continuous(expand = c(0,0), limits = c(0,0.4000001)) +
  geom_point(colour = "#3D2B11", size = 14, shape = "\u2BCA")



## Just Bar ----


sed1 %>% 
  ggplot(aes(x = Species, y= ra)) +
  geom_bar(stat = "identity", fill = "#3D2B11", colour = "black", size = 0.1) +
  theme_classic() +
  scale_x_continuous(expand = c(0,0), limits = c(0,39), breaks = seq(0, 38, by = 1)) +
  scale_y_continuous(expand = c(0,0), limits = c(0,0.4000001)) +
  ylab("Relative Abundance")

w1 %>% 
  ggplot(aes(x = Species, y= ra)) +
  geom_bar(stat = "identity", fill = "#1961E6",  colour = "black", size = 0.1) +
  theme_classic() +
  scale_x_continuous(expand = c(0,0), limits = c(0,39), breaks = seq(0, 38, by = 1)) +
  scale_y_continuous(expand = c(0,0), limits = c(0,0.4000001)) +
  ylab("Relative Abundance")

f1 %>% 
  ggplot(aes(x = Species, y= ra)) +
  geom_bar(stat = "identity", fill = "#6FF55D", colour = "black", size = 0.1) +
  theme_classic() +
  scale_x_continuous(expand = c(0,0), limits = c(0,39), breaks = seq(0, 38, by = 1)) +
  scale_y_continuous(expand = c(0,0), limits = c(0,0.4000001)) +
  ylab("Relative Abundance")


# X has names ----
new_water <- read.csv("other_projects/ecology_&_environmental_science/population_ecology/data/new_water.csv")
new_foliage <- read.csv("other_projects/ecology_&_environmental_science/population_ecology/data/new_foliage.csv")
new_sediment <- read.csv("other_projects/ecology_&_environmental_science/population_ecology/data/new_sediment.csv")
new_water$Microorganism <- as.factor(new_water$Microorganism)
new_foliage$Microorganism <- as.factor(new_foliage$Microorganism)
new_sediment$Microorganism <- as.factor(new_sediment$Microorganism)

new_water %>% 
  ggplot(aes(x = fct_rev(fct_reorder(Microorganism, ra)), y= ra)) +
  geom_bar(stat = "identity", fill = "#1961E6", colour = "black", size = 0.1) +
  theme_classic() +
  scale_y_continuous(expand = c(0,0), limits = c(0,0.4000001)) +
  ylab("Relative Abundance\n") +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 14)) +
  xlab("Microorganism Species") +
  theme(axis.text=element_text(size = 12),
        axis.title=element_text(size = 20))

new_foliage %>% 
  ggplot(aes(x = fct_rev(fct_reorder(Microorganism, ra)), y= ra)) +
  geom_bar(stat = "identity", fill = "#6FF55D", colour = "black", size = 0.1) +
  theme_classic() +
  scale_y_continuous(expand = c(0,0), limits = c(0,0.4000001)) +
  ylab("Relative Abundance\n") +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 14)) +
  xlab("Microorganism Species") +
  theme(axis.text=element_text(size = 12),
        axis.title=element_text(size = 20))


new_sediment %>% 
  ggplot(aes(x = fct_rev(fct_reorder(Microorganism, ra)), y= ra)) +
  geom_bar(stat = "identity", fill = "#3D2B11", colour = "black", size = 0.1) +
  theme_classic() +
  scale_y_continuous(expand = c(0,0), limits = c(0,0.4000001)) +
  ylab("Relative Abundance\n") +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 14)) +
    xlab("Microorganism Species") +
  theme(axis.text=element_text(size = 12),
        axis.title=element_text(size = 20))
  

length(new_water$Microorganism)
length(new_foliage$Microorganism)
length(new_sediment$Microorganism)

