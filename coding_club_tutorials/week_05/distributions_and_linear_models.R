# Matt Prill
# prill.mattfb@gmail.com
# FROM DISTRIBUTIONS TO LINEAR MODELS
# 26/10/22

# Linear model
lm(y ~ x, data= data_frame)  # Linear model formula (modelling the effect on y (indendent) on x)

# Types of data distributions ----


# Gaussian
# Continuous data (normal distribution and homoscedasticity assumed)
# Tests include lm and mixed effects model



# Poisson
# Count abundance data (integer values, zero-inflated data, left-skewed data)
# Includes whole numbers (e.g. population counts or species richness) and tests include glm 


# Binomial
# Binary variables (TRUE/FALSE, 0/1, presence/absence data)
# Proportion data. Test if binomial (e.g. survival/death or success/failure : glm, glmm
# If mutliple outcomes, chi-sqaured


# To include confounding factors into the linear model ----
lm(y ~ x + confounding_factor, data = data_frame)  # Only use this is the confounding factor has a strong effect

# Practise ----
# Package with practise data
install.packages("agridat")
library(agridat)

apples <- agridat::archbold.apple  # loading in our data

# Creating a ggplot theme function
theme.clean <- function(){
  theme_bw()+
    theme(axis.text.x = element_text(size = 12, angle = 45, vjust = 1, hjust = 1),
          axis.text.y = element_text(size = 12),
          axis.title.x = element_text(size = 14, face = "plain"),             
          axis.title.y = element_text(size = 14, face = "plain"),             
          panel.grid.major.x = element_blank(),                                          
          panel.grid.minor.x = element_blank(),
          panel.grid.minor.y = element_blank(),
          panel.grid.major.y = element_blank(),  
          plot.margin = unit(c(0.5, 0.5, 0.5, 0.5), units = , "cm"),
          plot.title = element_text(size = 20, vjust = 1, hjust = 0.5),
          legend.text = element_text(size = 12, face = "italic"),          
          legend.position = "right")
}


apples$spacing2 <- as.factor(apples$spacing)  # Treating as facotr since only 3 levels 

library(ggplot2)

(apples.p <- ggplot(apples, aes(spacing2, yield)) +  # x and y axis
    geom_boxplot(fill = "#CD3333", alpha = 0.8, colour = "#8B2323") +  # Boxplot 
    theme.clean() +  # Previously made plot
    theme(axis.text.x = element_text(size = 12, angle = 0)) +
    labs(x = "Spacing (m)", y = "Yield (kg)"))

apples.m <- lm(yield ~ spacing2, data = apples) # linear model and summary
summary(apples.m)

# I would also do (since 3 catgeorical variables)
apples.aov <- aov(yield ~ spacing2, data = apples)
anova(apples.aov)  # But you can do anova on the 'apples.m' and it will output the same

anova(apples.m)
summary(apples.m)

# Second data
sheep <- agridat::ilri.sheep   # load the data

library(dplyr)
sheep <- filter(sheep, ewegen == "R")   #  Select only the breed "R".

head(sheep)  # overview of the data; we'll focus on weanwt (wean weight) and weanage

sheep.m1 <- lm(weanwt ~ weanage, data = sheep)   # run the model
summary(sheep.m1)                                # study the output

# The intercept from summary is the value of Y when X is 0.
# The intercept is the slope of the relationship (change between each increase in x)

sheep.m2 <- lm(weanwt ~ weanage*sex, data = sheep)
summary(sheep.m2)

# Visulaising the realtionship
(sheep.p <- ggplot(sheep, aes(x = weanage, y = weanwt)) +
    geom_point(aes(colour = sex)) +                                # scatter plot, coloured by sex
    labs(x = "Age at weaning (days)", y = "Wean weight (kg)") +
    stat_smooth(method = "lm", aes(fill = sex, colour = sex)) +    # adding regression lines for each sex
    scale_colour_manual(values = c("#FFC125", "#36648B")) +
    scale_fill_manual(values = c("#FFC125", "#36648B")) +
    theme.clean() )


# Checking distribution ----
# Checking that the residuals are normally distributed
apples.resid <- resid(apples.m)              # Extracting the residuals
shapiro.test(apples.resid)                   # Using the Shapiro-Wilk test
# The null hypothesis of normal distribution is accepted: there is no significant difference (p > 0.05) from a normal distribution

# Checking for homoscedasticity ----
bartlett.test(yield ~ spacing2, data = apples)  # Note that these two ways of writing the code give the same results
# The null hypothesis of homoscedasticity is accepted
# Note: this word means similar variances between groups

plot(apples.m) # Hit enter in command an it will shwo 4 different graphs 


# Poisson ----

shag <- shagLPI


shag$year <- as.numeric(shag$year)  # transform year from character into numeric variable

# Making a histogram to assess data distribution
(shag.hist <- ggplot(shag, aes(pop)) + geom_histogram() + theme.clean())

(shag.p <- ggplot(shag, aes(x = year, y = pop)) +
    geom_point(colour = "#483D8B") +
    geom_smooth(method = glm, colour = "#483D8B", fill = "#483D8B", alpha = 0.6) +
    scale_x_continuous(breaks = c(1975, 1980, 1985, 1990, 1995, 2000, 2005)) +
    theme.clean() +
    labs(x = " ", y = "European Shag abundance"))

anova(lm(pop ~ year, family = poisson, data = shag))
