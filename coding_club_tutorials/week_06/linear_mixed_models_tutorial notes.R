# Matt Prill
# prill.mattfb@gmail.com
# INTRODUCTION TO LINEAR MIXED MODELS
# 02/11/22

# First note is how to get R.data files into rstudio
# Initially the R.data file from the tutorial was opening in R rather than Rstudio
# This was how to fix it (Windows 10)

# Open Settings
# Select Apps
# Select Default apps
# Select 'Choose default apps by file type link'.
# Change rdata files to open with Rstudio rather than R

# Now i can:
load("C:/Users/prill/Documents/R/Coding Club and Data Science/Repositories/course-repository-mattprill/coding_club_tutorials/week_06/week_06_data/dragons.RData")


# Linear mixed models----
# Linear mixed models introduce hierarchy in linear models
# For example, plots in a study site has hierarchy due to spatial variation
# Other hierarchical variations include temporal variation
# They reduce the risk of psuedoreplication
# Random effect should have at least five levels
# If you wanted to control for a 2 level variable, then you should include it as a fixed effect
# Random effects are categorical not numerical(e.g site)
# Fixed effects can be categorical or numerical (explanatory variable)

# Example:
lmer(stemgrowth ~ julytemp + (1|site), data = x)
# this is lmer(yaxis ~ xaxis + (1|random effect), data = x)

# To start populations at different y intercepts
lmer(stemgrowth ~ julytemp + (julytemp|site), data = x)

# Interaction effects are where two variables influence each other
# Confounding factors 
# Statistical inference
# Methodological differences

# This is the library needed to run the mixed linear models
library(lme4)

# To reiterate:
# Fixed effects = explanatory variables
# Random effects = grouping factors (always categorical)
# One generally wants their random effect to have at least five levels (in this case 5 sites)
# If the confounding factor has fewer level, it should be fitted as a fixed effect rather than random

# Random effects are incorporated into the model with:
'(1|random effect)'

# In the summary output of the model:
# The residuals are the variance that is not explained by the random effect

# You can plot the mixed linear model with:
plot(mixed.lmer)


# Crossed random effects vs nested random effects----

# Crossed: all the subjects have experienced all the levels of that effect
leafLength ~ treatment + (1|Season)

# Nested: hierarchical models prevent pseudoreplication and accounts for non-independence 
leafLength ~ treatment + (1|Bed/Plant/Leaf)

# Model incuding both:
leafLength ~ treatment + (1|Bed/Plant/Leaf) + (1|Season)
