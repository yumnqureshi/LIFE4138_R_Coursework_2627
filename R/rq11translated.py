#!/usr/bin/env python
# coding: utf-8

# In[4]:


#import libraries needed for data analysis and calculations
import pandas as pd
import numpy as np

#Define input and output files
INPUT_CSV = "insect_growth.csv"

OUTPUT_LONG = "insect_growth_long.csv"
OUTPUT_SUMMARY = "growth_summary.csv"
OUTPUT_GROWTH = "percentage_growth.csv"
OUTPUT_GROWTH_SUMMARY = "percentage_growth_summary.csv"
OUTPUT_WIDE = "growth_summary_wide.csv"
OUTPUT_TRANSPOSED = "growth_summary_transposed.csv"

#define treatment groups included in the analysis and the measuremnt days.
TREATMENTS = ["Low", "Moderate", "High"]
MEASUREMENT_DAYS = [0, 7, 14, 21]

#making a fucntion to read in the csv file
def load_data(filename):
    df = pd.read_csv(filename)

    #the columns needed for the analysis
    required_columns = [
        "individual",
        "treatment",
        "mass_day0",
        "mass_day7",
        "mass_day14",
        "mass_day21"
    ]

    #chekcs for missing columns
    missing = [col for col in required_columns if col not in df.columns]

    #raises error if columns are missing
    if len(missing) > 0:
        raise ValueError("Missing required columns: " + ", ".join(missing))

    if df["individual"].duplicated().any():
        raise ValueError("Duplicate individual identifiers found")

    #defines the columns containing the mass measurements
    mass_columns = [
    "mass_day0",
    "mass_day7",
    "mass_day14",
    "mass_day21"
    ]

    #makes sure that the columns data type is numeric and contains numeirc values.
    if not all(pd.api.types.is_numeric_dtype(df[col]) for col in mass_columns):
        raise ValueError("Body mass columns must contain numeric values")

    return(df)

#defining a fuction to reshape the data from wide to long data
def reshape_data(df):

    mass_columns = [col for col in df.columns if col.startswith("mass_day")]
    long_data = pd.melt(
        df,
        id_vars=["individual", "treatment"],
        value_vars=mass_columns,
        var_name="day",
        value_name="mass_mg"
    )

    #changing "mass_day" to have it as just "day" and convert it to an integer
    long_data["day"] = long_data["day"].str.replace("mass_day", "", regex=False).astype(int)

    return long_data

#defining a fuction to clean the dataset and keep only specific values
def clean_data(df):
    df = df[df["treatment"].isin(TREATMENTS)]
    df = df[df["day"].isin(MEASUREMENT_DAYS)]
    df = df.dropna(subset=["mass_mg"])
    df = df[df["mass_mg"] > 0]
    df = df.sort_values(by=["treatment", "individual", "day"])

    return df

#function to calculate summary statistics for insect body mass.
def calculate_summary(df):
    summary = df.groupby(["treatment", "day"]).agg(
        mean_mass=("mass_mg", "mean"),
        sd_mass=("mass_mg", "std"),
        n=("mass_mg", "size")).reset_index()
    summary["sem"] = summary["sd_mass"] / np.sqrt(summary["n"])
    summary = summary.sort_values(by=["treatment", "day"])

    return summary

#function to calculate percentage growth and slecting measurement only from day 0 and day 21
def calculate_growth(df):
    growth_data = df[df["day"].isin([0, 21])]
    growth_data = growth_data.pivot(
        index=["individual", "treatment"],
        columns="day",
        values="mass_mg").rename(columns={0: "day0", 21: "day21"}).reset_index()
    growth_data = growth_data.dropna(subset=["day0", "day21"])
    growth_data["percentage_growth"] = (
        (growth_data["day21"] - growth_data["day0"]) / growth_data["day0"]) * 100
    growth_data = growth_data.sort_values(by=["treatment", "individual"])

    return growth_data 

#summarising percentage growth and group data by treatment
def summarise_growth(df):
    #summary stats
    growth_summary = df.groupby("treatment").agg(
        mean_growth=("percentage_growth", "mean"),
        sd_growth=("percentage_growth", "std"),
        n=("percentage_growth", "size")).reset_index()

    #standard error of mean
    growth_summary["sem"] = growth_summary["sd_growth"] / np.sqrt(growth_summary["n"])

    return growth_summary

#function to reshape the body mass summary and selcting the treatment, day and mean_mass data  
def reshape_summary(summary):
    mean_data = summary[["treatment", "day", "mean_mass"]]
    #reshape to wide data with each treatment as a separate column
    wide_summary = mean_data.pivot(
        index="day",
        columns="treatment",
        values="mean_mass").reset_index()
    wide_summary = wide_summary.sort_values(by="day")
    #mean mass value to numpy array and traspose to dataframe
    mass_matrix = wide_summary[TREATMENTS].to_numpy()
    transposed = pd.DataFrame(mass_matrix.T)
    transposed.columns = ["day" + str(day) for day in wide_summary["day"]]
    transposed.insert(0, "treatment", TREATMENTS)

    return {
        "wide": wide_summary,
        "transposed": transposed}

#function to save all datasets generated as csv files
def export_results(long_data, summary, growth_data, growth_summary, reshaped):
    long_data.to_csv(OUTPUT_LONG, index=False)
    summary.to_csv(OUTPUT_SUMMARY, index=False)
    growth_data.to_csv(OUTPUT_GROWTH, index=False)
    growth_summary.to_csv(OUTPUT_GROWTH_SUMMARY, index=False)
    reshaped["wide"].to_csv(OUTPUT_WIDE, index=False)
    reshaped["transposed"].to_csv(OUTPUT_TRANSPOSED, index=False)
    print("All results exported successfully.\n")

#call all functions to run the script
df = load_data(INPUT_CSV)

long_data = reshape_data(df)

long_data = clean_data(long_data)

summary = calculate_summary(long_data)

growth_data = calculate_growth(long_data)

growth_summary = summarise_growth(growth_data)

reshaped = reshape_summary(summary)

print("\nBody mass summary:\n")
print(summary)

print("\nPercentage growth summary:\n")
print(growth_summary)

export_results(long_data,
    summary,
    growth_data,
    growth_summary,
    reshaped)

