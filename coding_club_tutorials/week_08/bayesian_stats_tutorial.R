# Matt Prill
# prill.mattfb@gmail.com
# Intro to Bayesian Stats
# 08/11/22

# Bayesian stats used prior probability and beliefs i.e. how well the hypothesis fits existing model
# Reverend Thomas Bayes came up with the approach

# Posterior probability (Parameter / data = (P(data / parameter) x P (parameter))/ data
# Credibility intervals are reported from output 
# If they span 0, they are too big for the relationship to be significant

# Bayesian modelling uses the brms package.
# It can calculate conditional probabilities.

library(tidyverse)
France <- read.csv("C:/Users/prill/Documents/R/Coding Club and Data Science/Repositories/course-repository-mattprill/coding_club_tutorials/week_08/data/Data/red_knot.csv")


head(France)
str(France)

# Histogram to show data distribution
# It shows a poission distribution
(hist_france <- ggplot(France, aes(x = pop)) +
    geom_histogram(colour = "#8B5A00", fill = "#CD8500") +
    theme_bw() +
    ylab("Count\n") +
    xlab("\nCalidris canutus abundance") +  # latin name for red knot
    theme(axis.text = element_text(size = 12),
          axis.title = element_text(size = 14, face = "plain"))) 


library(brms)
# use 'brms::brm'as it can be hidden by 'stats' package


france1_mbrms <- brms::brm(pop ~ I(year - 1975),  # response and year to start at 1 (I indicates integer)
                           data = France, family = poisson(), chains = 3,  # incorporate distribution
                           iter = 3000, warmup = 1000)  # iter is the number of model runs. warmup = number of first iterations to disregard

class(France$pop)
# summary of the model----
summary(france1_mbrms)
# The summary will be different each time the model is run due to stochasticity 
# Under 'population-level effects' the 'Estimate' gives the mean of the posterior distribution for each variable 
# They can be used as the intercept and slope for the relationship between our two variables.
# Est.Error is the error associated with those means (the standard error).
# Credibility Interval (CI) = The interval where 95% of posterior distribution values fall
# KEY! if the Interval encompasses 0, the the effect is not significant, if it is strictly positive or negative, it is significant 
# Bulk_EES and Tail_EES are the sample size measures for each parameter and should be > 1000
# Rhat should be 1 for each effect if the model has converged well

# If it doesn't converge, simplify model.
# Model selection is philosophy that choses whether to remove a effect if it shows no variance.

#Assessing model fit
plot(france1_mbrms)
# Right graph: x-axis= iterations , y-axis = all the values of the mean of the posterior distribution

# Left graph: x-axis =  Density distribution of mean values 4

# Left graph: x-axis =  Density distribution of mean values 


# posterior predictive checks
pp_check(france1_mbrms)
# thin light blue lines represent 10 random  distributions created by the model (yrep)


# Building Complexity----
# Adding year as a random effects, has no effect

france2_mbrms <- brms::brm(pop ~ I(year - 1975) + (1|year),
                           data = France, family = poisson(), chains = 3,
                           iter = 3000, warmup = 1000)

summary(france2_mbrms)
plot(france2_mbrms)

# Location as fixed effect ----

# Differnce between locations shows need for location as fixed effect
(boxplot_location <- ggplot(France, aes(Location.of.population, pop)) +
    geom_boxplot() +  # could be a significant effect between locations so should look at that
    theme_bw() +
    xlab("Location\n") +
    ylab("\nCalidris canutus abundance") +
    theme(axis.text = element_text(size = 12),
          axis.title = element_text(size = 14, face = "plain"))) 

# So complex model with location as fixed effect
france3_mbrms <- brms::brm(pop ~ I(year - 1975) + Location.of.population,
                           data = France, family = poisson(), chains = 3,
                           iter = 3000, warmup = 1000)
summary(france3_mbrms)
# shows the location has significant effect.

# estimate of -0.66 for channel coast means that it has a significantly lower population than Atlantic ocean


plot(france3_mbrms)
pp_check(france3_mbrms)

# The LOO method to assess fit----
# leave-one-out cross validation (LOO) method
# It assesses the predictive ability of posterior distributions (like the pp_check function).
# Assess fit of the model
# The elpd estimate is the key value (the highest elpd_diff is the best fit)

loo(france1_mbrms,france2_mbrms, france3_mbrms, compare = TRUE) # third model is best


# Plotting the thrid model ----

library(tidybayes)

(model_fit <- France %>%
    add_predicted_draws(france3_mbrms) %>%  # adding the posterior distribution
    ggplot(aes(x = year, y = pop)) +  
    stat_lineribbon(aes(y = .prediction), .width = c(.95, .80, .50),  # regression line and CI
                    alpha = 0.5, colour = "black") +
    geom_point(data = France, colour = "darkseagreen4", size = 3) +   # raw data
    scale_fill_brewer(palette = "Greys") +
    ylab("Calidris canutus abundance\n") +  # latin name for red knot
    xlab("\nYear") +
    theme_bw() +
    theme(legend.title = element_blank(),
          legend.position = c(0.15, 0.85)))


# THIS IS HOW TO PRESENT RESULTS
# Fig 1: The abundance of red knot birds in France significantly increased between 1976 and 2012 (β=0.04, 95% CI=0.04-0.04)). Add sample size too n = 
# The beta is the slope (gradient).


# Model with line for each location

(location_fit <- France %>%
    group_by(Location.of.population) %>%
    add_predicted_draws(france3_mbrms) %>%
    ggplot(aes(x = year, y = pop, color = ordered(Location.of.population), fill = ordered(Location.of.population))) +
    stat_lineribbon(aes(y = .prediction), .width = c(.95, .80, .50), alpha = 1/4) +
    geom_point(data = France) +
    scale_fill_brewer(palette = "Set2") +
    scale_color_brewer(palette = "Dark2") +
    theme_bw() +
    ylab("Calidris canutus abundance\n") +
    xlab("\nYear") +
    theme_bw() +
    theme(legend.title = element_blank()))


# Reporting the results----

# Often have to transform the estimate a little to report results in original units (abundance of birds)
# We need to here because the model log-transformed the data because of the poisson distribution.
# Add the mean to the intercept output = actual value of increase
# 0.04 + 8.70 = 8.74
# Get the exponential of that value to undo the log-transformation
# exp(8.74)
# 6247.896


