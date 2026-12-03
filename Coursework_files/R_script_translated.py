#!/usr/bin/env python3

"""
Description of code function:

Suggested Improvements:

"""
import pandas as pd
import numpy as np

#Input file name
INPUT_CSV = "insect_growth.csv"

# Output file names for the six CSV files the script saves
OUTPUT_LONG = "insect_growth_long_py.csv"
OUTPUT_SUMMARY = "growth_summary_py.csv"
OUTPUT_GROWTH = "percentage_growth_py.csv"
OUTPUT_GROWTH_SUMMARY = "percentage_growth_summary_py.csv"
OUTPUT_WIDE = "growth_summary_wide_py.csv"
OUTPUT_TRANSPOSED = "growth_summary_transposed_py.csv"

# The valid treatment groups and measurement days, anything else is removed during cleaning
TREATMENTS = ["Low", "Moderate", "High"]
MEASUREMENT_DAYS = (0, 7, 14, 21)

def load_data(filename):
# Read the CSV file into a data frame
    df = pd.read_csv(filename)

# columns the rest of the script needs
    required_columns = {
    "individual",
    "treatment",
    "mass_day0",
    "mass_day7",
    "mass_day14",
    "mass_day21"
    }

# returns required columns that are not in the data's column names
    missing = required_columns - set(df.columns)

# Each insect ID should appear only once, stop if any ID is repeated
# raise stops the script with an error message, like R's stop(). Learned from: https://docs.python.org/3/tutorial/errors.html#raising-exceptions
    if missing:
        raise ValueError(
            f"Missing required columns: {missing}"
        )

# If any columns are missing, stop the script with a message listing them
# .duplicated() marks each repeated value as True, and .sum() counts the Trues. Learned from: https://pandas.pydata.org/docs/reference/api/pandas.Series.duplicated.html
    if df["individual"].duplicated().sum() > 0:
        raise ValueError("Duplicate individual identifiers found")

# The four body mass columns
    mass_columns = {
    "mass_day0",
    "mass_day7",
    "mass_day14",
    "mass_day21"
    }

# is_numeric_dtype() checks whether a column holds numbers, like R's is.numeric(). 
# Learned from: https://pandas.pydata.org/docs/reference/api/pandas.api.types.is_numeric_dtype.html
    for column in mass_columns:
        if not pd.api.types.is_numeric_dtype(df[column]):
            raise ValueError("Body mass columns must contain numeric values")

# Return the checked data        
    return df

# reshape_data() converst wide data into long data
def reshape_data(df):

# melt() stacks the four mass_day columns into two columns, like R's pivot_longer(). Learned from: https://pandas.pydata.org/docs/reference/api/pandas.DataFrame.melt.html
    long_data = df.melt(
        id_vars = ["individual", "treatment"],
        value_vars = ["mass_day0", "mass_day7", "mass_day14", "mass_day21"],
        var_name = "day",
        value_name = "mass_mg"   
    )

# Remove the text "mass_day" so "mass_day7" becomes "7", then convert it from text to a number
# .str.replace() swaps text in every value of a column, like R's sub(). Learned from: https://pandas.pydata.org/docs/reference/api/pandas.Series.str.replace.html
    long_data["day"] = pd.to_numeric(long_data["day"].str.replace("mass_day", ""), errors = "raise")

    return long_data

# Keep only rows whose treatment is one of the three valid treatments
def clean_data(df):

    df = df[df["treatment"].isin(TREATMENTS)]

    # Keep only the expected measurement days (0, 7, 14, 21)
    df = df[df["day"].isin(MEASUREMENT_DAYS)]

    # Remove rows where the mass is missing (NA)
    df = df.dropna(subset=["mass_mg"])

    # Remove impossible masses (zero or negative)
    df = df[df["mass_mg"] > 0]
    
    # Sort by treatment, then insect, then day
    df = df.sort_values(["treatment", "individual", "day"])

    return df

# calculate_summary() summary statistics of body mass for each treatment on each day
def calculate_summary(df):
    
    # Group by treatment and day, then calculate the mean mass, standard deviation and number of insects (n) per group.
    summary = (
        df.groupby(["treatment", "day"])
        .agg(
            mean_mass = ("mass_mg", "mean"),
            sd_mass = ("mass_mg", "std"),
            n = ("mass_mg", "count") 
        )
        .reset_index()
    )

    summary["sem"] = (
        summary["sd_mass"] / np.sqrt(summary["n"])
    )
    
    # Sort by treatment, then day
    summary = summary.sort_values(["treatment", "day"])

    # Return the summary table
    return summary


def calculate_growth(df):
    day0 = df[df["day"] == 0]. groupby(["individual","treatment"])["mass_mg"].mean()

    day21 = df[df["day"] == 21]. groupby(["individual","treatment"])["mass_mg"].mean()

    growth_data = pd.DataFrame({"day0" : day0, "day21" : day21})

    growth_data = growth_data.reset_index()

    growth_data = growth_data.dropna(subset = ["day0", "day21"])

    growth_data["percentage_growth"] = (growth_data["day21"] - growth_data["day0"]) / (growth_data["day0"]) * 100

    growth_data = growth_data.sort_values(["treatment", "individual"])

    return growth_data

def summarise_growth(df):

    growth_summary = (
        df.groupby(["treatment"])
        .agg(
            mean_growth = ("percentage_growth", "mean"),
            sd_growth = ("percentage_growth", "std"),
            n = ("percentage_growth", "count") 
        )
        .reset_index()
    )

    growth_summary["sem"] = (
        growth_summary["sd_growth"] / np.sqrt(growth_summary["n"])
    )

    return growth_summary

def reshape_summary(summary):

    mean_data = summary[["treatment", "day", "mean_mass"]]

    high = mean_data[mean_data["treatment"] == "High"].groupby("day")["mean_mass"].mean()
    low = mean_data[mean_data["treatment"] == "Low"].groupby("day")["mean_mass"].mean()
    moderate = mean_data[mean_data["treatment"] == "Moderate"].groupby("day")["mean_mass"].mean()

    wide_summary = pd.DataFrame({"High" : high, "Low" : low, "Moderate" : moderate})

    wide_summary = wide_summary.reset_index()

    wide_summary = wide_summary.sort_values("day")

# Take the treatment columns in the TREATMENTS order (Low, Moderate, High), leaving out day
# .T swaps rows and columns, like R's t(). Learned from: https://pandas.pydata.org/docs/reference/api/pandas.DataFrame.T.html
    transposed = wide_summary[TREATMENTS].T

    # Name the columns day0, day7, day14, day21 (like R's paste0("day", day))
    day_names = []
    for day in wide_summary["day"]:
        day_names.append(f"day{day}")
    transposed.columns = day_names

    # Add the treatment names as a column; the rows are already in the TREATMENTS order
    transposed["treatment"] = TREATMENTS

    # Move the treatment column to the front
    transposed = transposed[["treatment"] + day_names]

    # Both tables are returned together in a dictionary (like R's named list)
    return {"wide": wide_summary, "transposed": transposed}

# export_results() saves all six results as CSV files in the working directory
# Beyond the lectures: to_csv() saves a table as a CSV file, like R's write.csv(); index=False leaves out the row labels, like row.names = FALSE. Learned from: https://pandas.pydata.org/docs/reference/api/pandas.DataFrame.to_csv.html
def export_results(long_data, summary, growth_data, growth_summary, reshaped):

    # Cleaned long format data
    long_data.to_csv(OUTPUT_LONG, index=False)

    # Body mass summary per treatment per day
    summary.to_csv(OUTPUT_SUMMARY, index=False)

    # Percentage growth per insect
    growth_data.to_csv(OUTPUT_GROWTH, index=False)

    # Percentage growth summary per treatment
    growth_summary.to_csv(OUTPUT_WIDE, index=False)

    # Wide mean mass table
    reshaped["wide"].to_csv(OUTPUT_WIDE, index=False)
        
    # Transposed mean mass table
    reshaped["transposed"].to_csv(OUTPUT_TRANSPOSED, index=False)

    # Print a confirmation message
    print("All results exported successfully.")

# Load and check the raw data
df = load_data(INPUT_CSV)

# Reshape from wide to long format
long_data = reshape_data(df)

# Clean the long data
long_data = clean_data(long_data)

# Body mass summary per treatment per day
summary = calculate_summary(long_data)

# Percentage growth per insect
growth_data = calculate_growth(long_data)

# Percentage growth summary per treatment
growth_summary = summarise_growth(growth_data)

# Wide and transposed mean mass tables
reshaped = reshape_summary(summary)

# Save all results as CSV files
export_results(long_data, summary, growth_data, growth_summary, reshaped)

# Print the two summary tables
print("\nBody mass summary:")
print(summary)

print("\nPercentage growth summary:")
print(growth_summary)

