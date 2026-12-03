# ---------------------------------------------------------------
# script.R
# Description: Reads in a pumpkins competition dataset, adds weight
#   in kg and a weight class column, summarises pumpkin weights for
#   three countries, and saves three plots and a filtered dataset.
# Author: Amr Seliman
# Date: 3/12/2026
# ---------------------------------------------------------------

# Load packages
library(tidyverse)

# Path to the input dataset.
input_file <- "pumpkins_datasets/pumpkins_09.csv"

# Q1: Read in the data 

# Read the CSV file named in input_file into a data frame called pumpkins
pumpkins <- read.csv(input_file)

# Data check make sure the weight columns are usable numbers. Any entry that is not a number becomes NA
#  with a warning, instead of crushing the code later. This to make sure it works with other data sets.
#  because I do not know if they are all numeric.

pumpkins$weight_lbs <- as.numeric(pumpkins$weight_lbs)
pumpkins$est_weight <- as.numeric(pumpkins$est_weight)

print("Number of missing weight_lbs values:")
print(sum(is.na(pumpkins$weight_lbs)))

pumpkins <- pumpkins |> 
  #filter(is.na(weight_lbs), weight_lbs > 0) MY MISTAKE: i wrote without ! which was wrong because it would only keep the missing rows
  filter(!is.na(weight_lbs), weight_lbs > 0)


# Q2: Identify the heaviest pumpkin

heaviest <- pumpkins |> 
  filter(weight_lbs == max(weight_lbs))

heaviest <- heaviest |> 
  select(weight_lbs, variety, city, state_prov, country, id)


print("Heaviest pumpkin:")
print(heaviest)

# Q3: function that converts lbs to kg

lbs_to_kg <- function(lbs){
  kg <- lbs * 0.45359237
  return(kg)
}

# Use function to make a new column named weight_kg
pumpkins$weight_kg <- lbs_to_kg(pumpkins$weight_lbs)


#Q4: Create a weight_class column

# Thresholds in (lbs)
light_max <- 500
heavy_min <- 1000

# If weight less than 500 is light, if between 500 and 1000 is medium, if above 1000 is heavy.
pumpkins$weight_class <- ifelse(pumpkins$weight_lbs < light_max, "light",
                                ifelse(pumpkins$weight_lbs <= heavy_min, "medium", "heavy"))

# Searched what factor() does exactly.
# help("factor")
# Convert weight_class to a factor with levels in the order light, medium, heavy
pumpkins$weight_class <- factor(pumpkins$weight_class,
                    #MY MISTAKE levels = ("light", "mediam", "heavy")) wrote without c, corrected it.
                                levels = c("light", "medium", "heavy"))


# Q5: Plot estimated weight against actual weight

# Make a separate table for this plot with only usable estimated weights, so no missing or "0"
# MY MISTAKE: I did the graph first without making the table whcih caused the data to be inaccurate.

pumpkins_est <- pumpkins |> 
  filter(!is.na(est_weight), est_weight > 0)

# Scatter plot of actual weight (x) against estimated weight (y) in lbs,
# with points coloured by weight_class.
est_plot <- ggplot(data = pumpkins_est,
                   aes(x = weight_lbs, y = est_weight, colour = weight_class)) +
  geom_point() +
  labs(x = "Actual weight (lbs)",
       y = "Estimated Weight(lbs)",
       colour = "Weight class")

#Show the plot
print(est_plot)

# Save the plot as a PNG file 
ggsave("weight_scatter.png", plot = est_plot, 
       width = 8,
       height = 6, 
       dpi = 300)

# Q6: Filter to three countries and save as csv

# The three countries I chose
country_1 <- "Italy"
country_2 <- "United States"
country_3 <- "Canada"

# Keep only the rows of the countries I chose
pumpkins_filtered <- pumpkins |> 
  filter(country == country_1 | country == country_2 | country == country_3)
  #MY MISTAKE: i used commas filter(country == country_1, country == country_2, country == country_3)

# Print how many pumpkins each chosen country has.
print(pumpkins_filtered |> count(country))

# Save the filtered data as a CSV file in the Pumpkins folder. Learned "row.names = FALSE" from translation task.
write.csv(pumpkins_filtered, "pumpkins_filtered.csv",
          row.names = FALSE)

 


