# Matt Prill
# prill.mattfb@gmail.com
# 'DATA VISUALISATION 2'
# 19/10/22

library(tidyverse)

magic_veg <- read.csv("C:/Users/prill/Documents/R/Coding Club and Data Science/Repositories/course-repository-mattprill/coding_club_tutorials/week_04/Tutorial_data/magic_veg.csv")

# Species richness histogram plots ----

species_counts <- magic_veg %>%  # Assign workflow in pip to object
  group_by(land, plot) %>%  # Group by land and plot
  summarise(Species_number = length(unique(species))) # for each land and plot, give the speice richness

(hist <- ggplot(species_counts, aes(x = plot, y = Species_number, fill = land)) +  #assign and print output (stakced bar plot)
    geom_histogram(stat = "identity"))  # Stacks bars by land with different colours

(hist <- ggplot(species_counts, aes(x = plot, y = Species_number, fill = land)) +
    geom_histogram(stat = "identity", position = "dodge"))  # Position = dodge puts bar adjacent to each other rather than stacked


(hist <- ggplot(species_counts, aes(x = plot, y = Species_number, fill = land)) +
    geom_histogram(stat = "identity", position = "dodge") +
    scale_x_continuous(breaks = c(1,2,3,4,5,6)) +  # Changes x-axis points
    scale_y_continuous(limits = c(0, 50)) +  # And the Y-axis parameters
    labs(title = "Species richness by plot", 
         x = "\n Plot number", y = "Number of species \n") +  # Title and axis labels
    theme(axis.text = element_text(size = 12),  # Title text size
          axis.title = element_text(size = 12, face = "italic"),  # Italic 
          plot.title = element_text(size = 14, hjust = 0.5, face = "bold")))  #  Bold 



(hist <- ggplot(species_counts, aes(x = plot, y = Species_number, fill = land)) +
    geom_histogram(stat = "identity", position = "dodge") + 
    scale_x_continuous(breaks = c(1,2,3,4,5,6)) +  # scale interval
    scale_y_continuous(limits = c(0, 50)) +  # 
    scale_fill_manual(values = c("rosybrown1", "#deebf7"),  # Specifying the colours
                      labels = c("HOGSMEADE", "NARNIA"),   # Changing the site labels
                      name = "Land of Magic") + # Defining legend title
    labs(title = "Species richness by plot", 
         x = "\n Plot number", y = "Number of species \n") + 
    theme_bw() +
    theme(panel.grid = element_blank(),  # Alters them and changes the location and parameters of the legend
          axis.text = element_text(size = 12), 
          axis.title = element_text(size = 12), 
          plot.title = element_text(size = 14, hjust = 0.5, face = "bold"), 
          plot.margin = unit(c(0.5,0.5,0.5,0.5), units = , "cm"), 
          legend.title = element_text(face = "bold"),
          legend.position = "bottom", 
          legend.box.background = element_rect(color = "grey", size = 0.3)))



yearly_counts <- magic_veg %>%  # Assigning pipe workflow to object
  group_by(land, plot, year) %>%  # We've added in year here
  summarise(Species_number = length(unique(species))) %>%  # Summarise 
  ungroup() %>%
  mutate(plot = as.factor(plot))


(boxplot <- ggplot(yearly_counts, aes(plot, Species_number, fill = land)) +  # Colour grouped by land
    geom_boxplot(coef = Inf))                                                # Ignore r's outlier determination


#Beautifying the plot
(boxplot <- ggplot(yearly_counts, aes(x = plot, y = Species_number, fill = land)) +
    geom_boxplot() +
    scale_x_discrete(breaks = 1:6) +  # x axis breakes
    scale_fill_manual(values = c("rosybrown1", "#deebf7"),  # Colours 
                      breaks = c("Hogsmeade","Narnia"),  # Grouping by land
                      name="Land of magic",  # legend name
                      labels=c("Hogsmeade", "Narnia")) +  # Axis labels
    labs(title = "Species richness by plot", 
         x = "\n Plot number", y = "Number of species \n") + 
    theme_bw() + 
    theme() +  # Removes gridlines
    theme(panel.grid = element_blank(), 
          axis.text = element_text(size = 12),  # X axis text size
          axis.title = element_text(size = 12),  # Y axis text size  
          plot.title = element_text(size = 14, hjust = 0.5, face = "bold"),  # Text size of title
          plot.margin = unit(c(0.5,0.5,0.5,0.5), units = , "cm"), 
          legend.position = "bottom",  # Legend placement
          legend.box.background = element_rect(color = "grey", size = 0.3)))



# Making and using a palette ---- 

# Create vectors with land names and species richness
land <- factor(c("Narnia", "Hogsmeade", "Westeros", "The Shire", "Mordor", "Forbidden Forest", "Oz"))
counts <- as.numeric(c(55, 48, 37, 62, 11, 39, 51))

# Create the new data frame from the vectors
more_magic <- data.frame(land, counts)

# We'll need as many colours as there are factor levels
length(levels(more_magic$land))  # Number of levels

# CREATE THE COLOUR PALETTE
magic.palette <- c("#698B69", "#5D478B", "#5C5C5C", "#CD6090", "#EEC900", "#5F9EA0", "#6CA6CD")    # Assing 7 colour codes to an object to make palette.
names(magic.palette) <- levels(more_magic$land)  # Colours given name of corresponding land name

# Bar plot with all the factors and colours
(hist <- ggplot(more_magic, aes(x = land, y = counts, fill = land)) +  
    geom_histogram(stat = "identity", position = "dodge") + 
    scale_y_continuous(limits = c(0, 65)) +
    scale_fill_manual(values = magic.palette, # Using palette 
                      name = "Land of Magic") +  # Colour key title            
    labs(title = "Species richness in magical lands", 
         x = "", y = "Number of species \n") + 
    theme_bw() +
    theme(panel.grid = element_blank(), 
          axis.text = element_text(size = 12), 
          axis.text.x = element_text(angle = 45, hjust = 1), 
          axis.title = element_text(size = 12), 
          plot.title = element_text(size = 14, hjust = 0.5, face = "bold"), 
          plot.margin = unit(c(0.5,0.5,0.5,0.5), units = , "cm"), 
          legend.title = element_text(face = "bold"),
          legend.position = "bottom", 
          legend.box.background = element_rect(color = "grey", size = 0.3)))


# If you drop some factors, it is still consitent but the legend is the same so displays irrelevant colours

(hist <- ggplot(filter(more_magic, land %in% c("Hogsmeade", "Oz", "The Shire")), aes(x = land, y = counts, fill = land)) +  # Only 3 factors
    geom_histogram(stat = "identity", position = "dodge") + 
    scale_y_continuous(limits = c(0, 65)) +
    scale_fill_manual(values = magic.palette,  # using our palette ensures that colours with no corresponding factors are dropped
                      name = "Land of Magic") +                
    labs(title = "Species richness in magical lands", 
         x = "", y = "Number of species \n") + 
    theme_bw() +
    theme(panel.grid = element_blank(), 
          axis.text = element_text(size = 12), 
          axis.text.x = element_text(angle = 45, hjust = 1), 
          axis.title = element_text(size = 12), 
          plot.title = element_text(size = 14, hjust = 0.5, face = "bold"), 
          plot.margin = unit(c(0.5,0.5,0.5,0.5), units = , "cm"), 
          legend.title = element_text(face = "bold"),
          legend.position = "bottom", 
          legend.box.background = element_rect(color = "grey", size = 0.3)))





  