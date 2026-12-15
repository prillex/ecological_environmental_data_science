#loading libraries ----
install.packages("pacman")  # installing pacman package for loading libraries
# p_load installs packages not yet installed and then loads all
pacman::p_load(ggplot2,  # for plotting graphs
               bbplot,  # bbc style plots
               dplyr,  # for efficient data manipulation
               readr,  # variable manipulation
               ggalt,  # adds more ggplot plot types e.g. dumbbell plot
               ggimage  # adds some more element functionality to ggplot incl. flags
               )


# LOADING DATA SETS ----
forest_absolute <- read.csv("data/forest_coverage_absolute.csv")  # the forest coverage data  
country_codes <- read.csv("data/country-codes.csv")    # data on which countries are independent


# MODIFYING DATA SET ----

#all:
forest_absolute_all_mod <- forest_absolute %>% 
  filter(!is.na(X1992) & !is.na(X2020) &  # only keeping rows with values for 2000 & 2020
           X1992 != "0") %>% 
  left_join(country_codes, by = c("Country.Code" = "ISO3166.1.Alpha.3")) %>%  # adding independent country info
  filter(is_independent == "Yes") %>%  # only keeping independent countries
  dplyr::select(Country.Name, X1992, X2020, Country.Code, ISO3166.1.Alpha.2) %>%  # only keeping relevant columns 
  mutate(forest_dif = X2020 - X1992) %>%  # calculate change in forest area
  filter(abs(forest_dif) > 50000 ) %>%  # only countries with changes > 50,000 km^2
  arrange(desc(forest_dif))

#renaming some country names:
forest_absolute_all_mod <- forest_absolute_all_mod %>% 
  mutate(Country.Name = case_when(Country.Name == "Russian Federation" ~ "Russia",
                                  Country.Name == "Venezuela, RB" ~ "Venezuela",
                                  Country.Name == "Congo, Dem. Rep." ~ "Congo",
                                  TRUE ~ Country.Name))

# PLOT ----

gg_forest_all_abs <- ggplot(forest_absolute_all_mod, aes(x = 0, xend = forest_dif, 
                                              y = reorder(Country.Name, forest_dif))) +
  #  geom_segment(x = 0, xend = 0, y = 1, yend = 10, color = "#FAAB18", size = 1) + # vertical 0 line
    geom_linerange(xmin = -900000, xmax = 650000, color = "#e6e6e6") +
    geom_dumbbell(colour = ifelse(forest_absolute_all_mod$forest_dif > 0, "springgreen3", "red"),  # creating the dumbbell plot
                  size_x = 4,
                  size_xend = 3.5,
                  size = 3,
                  colour_x = "#FAAB18",
                 #colour_xend = "lightblue") +
               # colour_x = "black",
                 colour_xend = "black") +
    scale_x_continuous(labels = function(x) ifelse(x == 0, expression(atop("0", "(* 1,000 km"^"2" * ")")), x / 1000),  # changing x-axis values to be easier to read
                       breaks = c(-750000, -500000, -250000, 0, 250000, 500000)) +
    labs(title = "Where Forests are Changing",
         subtitle = expression("Countries where forest area changed by at least"~"50,000 km"^"2")) +
    annotate("text", x = 590000, y = nrow(forest_absolute_all_mod) + 0.5, 
             label = "2020", size = 6, color = "black") +
    annotate("text", x = 0, y = nrow(forest_absolute_all_mod) + 0.5, 
             label = "1992", size = 6, color = "#FAAB18") +
    geom_curve(  # arrow pointing at China
      aes(x = 350000, y = nrow(forest_absolute_all_mod) - 2.9, 
          xend = forest_dif[1] - 23000, 
          yend = nrow(forest_absolute_all_mod) - 0.3),
      arrow = arrow(
        length = unit(0.10, "inch"), 
        type = "closed"), # Describes arrow head (open or closed) 
        colour = "#EC7014", size = 1.2, curvature = -0.2
    ) +
    annotate("text", x = 350000, y = nrow(forest_absolute_all_mod) - 3.6, 
             label = expression(bold(atop("China afforested over","588,000 km"^"2" ~ "since 1992"))),
             size = 5) +
    geom_curve(  # arrow pointing at Brazil
      aes(x = -600000, y = 4, xend = forest_dif[length(forest_dif)] + 20000, yend = 1.3),
      arrow = arrow(
        length = unit(0.10, "inch"), 
        type="closed"), # Describes arrow head (open or closed) 
      colour = "#EC7014", size = 1.2, curvature = -0.2
    ) +
    annotate("text", x = -600000, y = 4.7, 
             label = expression(bold(atop("Brazil deforested over ","847,000 km"^"2" ~ "since 1992"))),
             size = 5) +
    geom_flag(aes(image = ISO3166.1.Alpha.2, y = Country.Name, x =  -980000)) +  # flags for each country
    bbc_style() +  # bbc style
    expand_limits(y = 17.68) +  # expanding y limit so year numbers are not cut off
    theme(plot.title = element_text(hjust = 0),
          plot.subtitle = element_text(hjust = 0),
          panel.grid.major.y = element_blank(),
          axis.text.y = element_text(margin = margin(r = -5)))



finalise_plot(plot_name = gg_forest_all_abs,   # saving plot
              source = "Source: Food and Agriculture Organization",
              save_filepath = "output/forest_change_all_dumbbell_flags.png",
              width_pixels = 640,
              height_pixels = 750)

