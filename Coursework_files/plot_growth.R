#############

# Description of code function:

# Suggested improvements:

#############

# Load the libraries.
library(dplyr)
library(ggplot2)

# Settings: input and output file names, group order, colours and plot appearance.
INPUT_CSV <- "growth_data.csv"
OUTPUT_PNG <- "growth_plot_R.png"

GROUP_ORDER <- c("Control", "Pesticide")

COLOURS <- c(Control = "#1f77b4", Pesticide = "#ff7f0e")

FIGURE_SIZE <- c(11, 7)
DPI <- 300

SHOW_INDIVIDUALS <- TRUE
INDIVIDUAL_ALPHA <- 0.15

ERROR_BAR_CAPSIZE <- 5

# Read the CSV, checks the required columns exist, makes time and lenght numeric, stops with an error if they are not, and sorts the rows
load_data <- function(filename) {
    df <- read.csv(filename)
    
    required_columns <- c(
    "group",
    "individual",
    "time",
    "length"
    )
    
    missing <- setdiff(required_columns, names(df))
    
    if (length(missing) > 0) {
    stop(
      paste(
        "Missing required columns:",
        paste(missing, collapse = ", ")
      )
    )
  }

    df$time <- as.numeric(df$time)
    df$length <- as.numeric(df$length)

     df <- df %>% arrange(group, individual, time)

    return(df)
}

# Groups data by group and time,calculates the mean length, sd and n, and adds SEM column.

calculate_summary <- function(df) {
    
    summary <- df %>%
    group_by(group, time) %>%
    summarise(
      mean = mean(length),
      sd = sd(length),
      n = n(),
      .groups = "drop"
    )
  
  summary$sem <- summary$sd / sqrt(summary$n)

  return(summary)
}

# DRaws the growth plot, one faint line per individual, then the group mean with SEM error bars, then lables, gridlines and legend, and saves the figure.
plot_growth <- function(df, summary) {
    p <- ggplot()

# Plot each individual's growth as a faint line in the group colour
    if (SHOW_INDIVIDUALS) {
        p <- p + geom_line(data = df, 
                           aes(x= time, y = length, colour = group, group = interaction(group, individual)), 
                           alpha = INDIVIDUAL_ALPHA)
    }
    
    p <- p + geom_line(data = summary, 
                       aes(x = time, y = mean, colour = group))

    p <- p + geom_point(data = summary, 
                        aes(x = time, y = mean, colour = group), size = 2)

# Plot the group mean at each time point with SEM error bars
    p <- p + geom_errorbar(data = summary, 
                           aes(x = time, ymin = mean - sem, ymax = mean + sem, colour = group), 
                           width = 0.3)

    p <- p + scale_colour_manual(values = COLOURS, 
                                 breaks = GROUP_ORDER, 
                                 labels = paste(GROUP_ORDER, "(mean ± SEM)"))

# Add the title, axis labels, gridlines and legend
    p <- p + labs(title = "Growth: Control vs Pesticide", x = "Time (days)", 
                  y = "Length (mm)", 
                  colour = NULL)

    p <- p + theme_bw()
    
# Save the figure as a PNG and show it
    ggsave(OUTPUT_PNG, 
           plot = p, 
           width = FIGURE_SIZE[1], 
           height = FIGURE_SIZE[2], 
           dpi = DPI)
    
    print(p)
}

# Runs the whole analysis in order. Load the data, print the counts per group, calculate and print the summary, then make the plot
main <- function() { 
    df <- load_data(INPUT_CSV)
    
    print(paste("Loaded", 
                nrow(df), 
                "measurements"))
    
    print("Groups:")
    print(table(df$group))
   
    summary <- calculate_summary(df)
    print("Summary statistics:")
    print(summary)

    plot_growth(df, summary)
    print(paste("Figure saved to:", OUTPUT_PNG))
    
    }

main()
