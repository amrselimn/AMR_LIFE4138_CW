#############

# Description of code function:

# Suggested improvements:

#############

library(dplyr)
library(tidyr)

#Input file name
INPUT_CSV <- "insect_growth.csv"

# Output file names for the six CSV files the script saves
OUTPUT_LONG <- "insect_growth_long.csv"
OUTPUT_SUMMARY <- "growth_summary.csv"
OUTPUT_GROWTH <- "percentage_growth.csv"
OUTPUT_GROWTH_SUMMARY <- "percentage_growth_summary.csv"
OUTPUT_WIDE <- "growth_summary_wide.csv"
OUTPUT_TRANSPOSED <- "growth_summary_transposed.csv"

# The valid treatment groups and measurement days, anything else is removed during cleaning
TREATMENTS <- c("Low", "Moderate", "High")
MEASUREMENT_DAYS <- c(0, 7, 14, 21)


load_data <- function(filename) {

  # Read the CSV file into a data frame
  df <- read.csv(filename)

# columns the rest of the script needs
  required_columns <- c(
    "individual",
    "treatment",
    "mass_day0",
    "mass_day7",
    "mass_day14",
    "mass_day21"
  )

# setdiff() returns required columns that are not in the data's column names
  missing <- setdiff(required_columns, names(df))

# If any columns are missing, stop the script with a message listing them
  if (length(missing) > 0) {
    stop(
      paste(
        "Missing required columns:",
        paste(missing, collapse = ", ")
      )
    )
  }

# Each insect ID should appear only once; stop if any ID is repeated
  if (any(duplicated(df$individual))) {
    stop("Duplicate individual identifiers found")
  }
  
# The four body mass columns
  mass_columns <- c(
    "mass_day0",
    "mass_day7",
    "mass_day14",
    "mass_day21"
  )

# sapply() runs is.numeric() on each mass column and it stop if any column is not numbers
  if (!all(sapply(df[mass_columns], is.numeric))) {
    stop("Body mass columns must contain numeric values")
  }
# Return the checked data
  return(df)
}

# reshape_data() converts wide data into long data
reshape_data <- function(df) {

# pivot_longer() stacks the four mass_day columns into two columns
  long_data <- df %>%
    pivot_longer(
      cols = starts_with("mass_day"),
      names_to = "day",
      values_to = "mass_mg" #ERROR (loud): was values_to = "mass" but every function later uses the column name mass_mg. Renamed it to match.
    )

# Remove the text "mass_day" so "mass_day7" becomes "7", then convert it from text to a number
  long_data$day <- as.numeric(
    sub("mass_day", "", long_data$day)
  )

 # Return the long format data
  return(long_data)
}

# clean_data() removes invalid or unusable rows and sorts the data
clean_data <- function(df) {

# Keep only rows whose treatment is one of the three valid treatments
  df <- df %>%
    filter(treatment %in% TREATMENTS)

#ERROR (silent): this filter removed every "High" treatment insect with no error message. It was only cought later when reshape_sumary() looked for "High" column.
# commented out so all three treatment are kept.
#  df <- df %>%
#    filter(treatment !="High") 

 # Keep only the expected measurement days (0, 7, 14, 21)
  df <- df %>%
    filter(day %in% MEASUREMENT_DAYS)

# Remove rows where the mass is missing (NA)
  df <- df %>%
    filter(!is.na(mass_mg))

# Remove impossible masses (zero or negative)
  df <- df %>%
    filter(mass_mg > 0)

# Sort by treatment, then insect, then day
  df <- df %>%
    arrange(treatment, individual, day)

# Return the cleaned data
  return(df)
}

# calculate_summary() summary statistics of body mass for each treatment on each day
calculate_summary <- function(df) {

# Group by treatment and day, then calculate the mean mass, standard deviation and number of insects (n) per group.
# .groups = "drop" removes the grouping afterwards
  summary <- df %>%
    group_by(treatment, day) %>%
    summarise(
      mean_mass = mean(mass_mg),
      sd_mass = sd(mass_mg),
      n = n(),
      .groups = "drop"
    )
  
  summary$sem <- summary$sd_mass / sqrt(summary$n)

# Sort by treatment, then day
  summary <- summary %>%
    arrange(treatment, day)

# Return the summary table
  return(summary)
}

# calculate_growth() calculates the percentage growth of each insect from day 0 to day 21
calculate_growth <- function(df) {

# Keep only day 0 and day 21 measurements
    growth_data <- df %>%
    filter(day %in% c(0, 21))

# pivot_wider() turns the two days into two columns, day0 and day21, so each insect is one row again
  growth_data <- growth_data %>%
    pivot_wider(
      id_cols = c(individual, treatment),
      names_from = day,
      values_from = mass_mg,
      names_prefix = "day"
    )

# Remove insects missing either measurement
  growth_data <- growth_data %>%
    filter(!is.na(day0) & !is.na(day21))

# Add a new column: percentage growth = (final mass - start mass) / start mass x 100
  growth_data <- growth_data %>%
    mutate(
      percentage_growth = ((day21 - day0) / day0) * 100 #ERROR (silent): it was *1000 which made evry growth value 10 times too big. Fixed it to * 100.
    )

# Sort by treatment, then insect
  growth_data <- growth_data %>%
    arrange(treatment, individual)

# Return the growth table
  return(growth_data)
}

# summarise_growth() summarises statistics of percentage growth for each treatment
summarise_growth <- function(df) {

# Group by treatment and calculate the mean growth, standard deviation and number of insects (n)
  growth_summary <- df %>%
    group_by(treatment) %>%
    summarise(
      mean_growth = mean(percentage_growth),
      sd_growth = sd(percentage_growth),
      n = n(), #ERROR (loud): was nn (), a typo. no function called nn exists. fixed it to n(). 
      .groups = "drop"
    )
 
  growth_summary$sem <- growth_summary$sd_growth /
    sqrt(growth_summary$n)

# Return the growth summary table
  return(growth_summary)
}


# reshape_summary() reshapes the mean mass table into two layouts, wide and transposed
reshape_summary <- function(summary) {

# Keep only the treatment, day and mean mass columns
  mean_data <- summary %>%
    select(treatment, day, mean_mass)

# pivot_wider() gives one row per day and one column per treatment, filled with mean mass
  wide_summary <- mean_data %>%
    pivot_wider(
      names_from = treatment,
      values_from = mean_mass
    )

# Sort the rows by day
  wide_summary <- wide_summary %>%
    arrange(day)

# Take treatment columns and turn them into a matrix
  mass_matrix <- as.matrix(
    wide_summary[, TREATMENTS]
  )
  
  transposed <- t(mass_matrix)

# Convert the matrix back into a data frame
  transposed <- as.data.frame(transposed)

# Name the columns day0, day7, day14, day21. paste0 joins "day" and the day number with no space
  names(transposed) <- paste0(
    "day",
    wide_summary$day
  )
  
  transposed$treatment <- rownames(transposed)

# Move the treatment column to the front
  transposed <- transposed %>%
    select(treatment, everything())

# Tables are returned together in a named list
  return(
    list(
      wide = wide_summary,
      transposed = transposed
    )
  )
}

# export_results() saves all six results as CSV files in the working directory
export_results <- function(long_data,
                           summary,
                           growth_data,
                           growth_summary,
                           reshaped) {

# Cleaned long format data
  write.csv(
    long_data,
    OUTPUT_LONG,
    row.names = FALSE
  )

# Body mass summary per treatment per day
  write.csv(
    summary,
    OUTPUT_SUMMARY,
    row.names = FALSE #ERROR (silent): was TRUE, which added an unnamed column of row numbers (1 to 12) to growth_summary.csv. Changed to FALSE to match the other five exports.
  )

# Percentage growth per insect
  write.csv(
    growth_data,
    OUTPUT_GROWTH,
    row.names = FALSE
  )

# Percentage growth summary per treatment
  write.csv(
    growth_summary,
    OUTPUT_GROWTH_SUMMARY,
    row.names = FALSE
  )

# Wide mean mass table
  write.csv(
    reshaped$wide,
    OUTPUT_WIDE,
    row.names = FALSE
  )

# Transposed mean mass table
  write.csv(
    reshaped$transposed,
    OUTPUT_TRANSPOSED,
    row.names = FALSE
  )

# Print a confirmation message 
  cat("All results exported successfully.\n")
}


# Load and check the raw data
df <- load_data(INPUT_CSV)

# Reshape from wide to long format
long_data <- reshape_data(df)

# Clean the long data
long_data <- clean_data(long_data)

# Body mass summary per treatment per day
summary <- calculate_summary(long_data)

# Percentage growth per insect
growth_data <- calculate_growth(long_data)

# Percentage growth summary per treatment
growth_summary <- summarise_growth(growth_data)

# Wide and transposed mean mass tables
reshaped <- reshape_summary(summary)

# Save all results as CSV files
# ERROR (silent): export_results() was defined but never called, so no output CSV files were saved
# and no error appeared. Added the call here.
export_results(long_data, summary, growth_data, growth_summary, reshaped)

# Print the two summary tables
cat("\nBody mass summary:\n")
print(summary)

cat("\nPercentage growth summary:\n")
print(growth_summary)


