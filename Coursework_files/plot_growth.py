#!/usr/bin/env python3

"""
Description of code function:

Suggested Improvements:

"""
# Load the libraries. numpy for maths, pandas for tables, matplotlib for plotting.
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt


# Settings: input and output file names, group order, colours and plot appearance.
INPUT_CSV = "growth_data.csv"
OUTPUT_PNG = "growth_plot.png"

GROUP_ORDER = ["Control", "Pesticide"]

COLOURS = {
    "Control": "tab:blue",
    "Pesticide": "tab:orange"
}

FIGURE_SIZE = (11, 7)
DPI = 300

SHOW_INDIVIDUALS = True
INDIVIDUAL_ALPHA = 0.15

ERROR_BAR_CAPSIZE = 5

# Read the CSV, checks the required columns exist, makes time and lenght numeric, stops with an error if they are not, and sorts the rows
def load_data(filename):
    df = pd.read_csv(filename)

    required_columns = {
        "group",
        "individual",
        "time",
        "length"
    }

    missing = required_columns - set(df.columns)

    if missing:
        raise ValueError(
            f"Missing required columns: {missing}"
        )

    df["time"] = pd.to_numeric(df["time"], errors="raise")
    df["length"] = pd.to_numeric(df["length"], errors="raise")

    df = df.sort_values(
        ["group", "individual", "time"]
    )

    return df

# Groups data by group and time,calculates the mean length, sd and n, and adds SEM column.
#ERROR (loud): "growth" is not a column in the data, which caused a KeyError. Fixed by changing it to "length".
#ERROR (silent): "median" was used but the result is labelled mean, so it gave
# medians instead of means without any error. Fixed it by changing it to "mean".
def calculate_summary(df):
    summary = (
        df.groupby(["group", "time"])
        .agg(
            mean=("length", "mean"),
            sd=("length", "std"),
            n=("length", "count")
        )
        .reset_index()
    )
#ERROR (silent): SEM was calculated as sd / n, but the formula is sd / square root of n.
# This made the error bars far too small without any error. Fixed by using np.sqrt(summary["n"]).
    summary["sem"] = (
        summary["sd"] / np.sqrt(summary["n"])
    )

    return summary

# DRaws the growth plot, one faint line per individual, then the group mean with SEM error bars, then lables, gridlines and legend, and saves the figure.
def plot_growth(df, summary):
    fig, ax = plt.subplots(figsize=FIGURE_SIZE)

    for group in GROUP_ORDER:

        group_df = df[df["group"] == group]

        group_summary = summary[
            summary["group"] == group
        ].sort_values("time")
        
# Skip a group with a warning if it has no data
        if group_df.empty:
            print(f"Warning: No data for group '{group}'")
            continue

        colour = COLOURS.get(group, "grey")

# Plot each individual's growth as a faint line in the group colour
        if SHOW_INDIVIDUALS:

            for individual, individual_df in group_df.groupby(
                "individual"
            ):

                ax.plot(
                    individual_df["time"],
                    individual_df["length"],
                    color=colour,
                    alpha=INDIVIDUAL_ALPHA,
                    linewidth=1
                )

# Plot the group mean at each time point with SEM error bars
        ax.errorbar(
            group_summary["time"],
            group_summary["mean"],
            
#ERROR (loud): "error" caused an AttributeError. Fixed it by changing it to "yerr".
            yerr=group_summary["sem"],
            fmt="o-",
            color=colour,
            linewidth=2.5,
            markersize=5,
            capsize=ERROR_BAR_CAPSIZE,
            capthick=1.5,
            elinewidth=1.5,
            label=f"{group} (mean ± SEM)",
            zorder=10
        )

# Add the title, axis labels, gridlines and legend
    ax.set_title(
        "Growth: Control vs Pesticide",
        fontsize=16
    )

    ax.set_xlabel("Time (days)", fontsize=13)
    ax.set_ylabel("Length (mm)", fontsize=13)

    ax.grid(True, alpha=0.25)

    ax.legend(fontsize=12)

    plt.tight_layout()

# Save the figure as a PNG and show it
    plt.savefig(
        OUTPUT_PNG,
        dpi=DPI,
        bbox_inches="tight"
    )

    plt.show()

# Runs the whole analysis in order. Load the data, print the counts per group, calculate and print the summary, then make the plot
def main(): 
    df = load_data(INPUT_CSV)

    print(f"Loaded {len(df)} measurements")

    print("\nGroups:")
    print(df["group"].value_counts())

    summary = calculate_summary(df)

    print("\nSummary statistics:")
    print(summary)

    plot_growth(df, summary)

    print(f"\nFigure saved to: {OUTPUT_PNG}")

#ERROR (silent): main() was defined but never called, so the script ran without error
# but did nothing. i fixed it by adding the main() call here.
main()