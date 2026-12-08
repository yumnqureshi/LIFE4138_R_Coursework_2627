#corrected script below and translated script saved separetly as "LIFE4138_script_translated.ipynb"

#############

# Description of code function:
#analyses and compares growth of insects within three defined treatment groups
#the input dataset will be read in, reshaped and cleaned
#each treatment group at each time point will have a calculated mean mass, sd, sample size, sem.
#percentage growth of each individual between day 0 and day 21 for each group is calculates
#all results are to be exported to csv files

# Suggested improvements:
#generate plots using the analysed csv files to better visualize and compare growth.

#############

#load libraries needed for data analysis and shaping and defining the input and output files

library(dplyr)
library(tidyr)

INPUT_CSV <- "insect_growth.csv"

OUTPUT_LONG <- "insect_growth_long.csv"
OUTPUT_SUMMARY <- "growth_summary.csv"
OUTPUT_GROWTH <- "percentage_growth.csv"
OUTPUT_GROWTH_SUMMARY <- "percentage_growth_summary.csv"
OUTPUT_WIDE <- "growth_summary_wide.csv"
OUTPUT_TRANSPOSED <- "growth_summary_transposed.csv"

#defining treatment groups and measurement days.
TREATMENTS <- c("Low", "Moderate", "High")
MEASUREMENT_DAYS <- c(0, 7, 14, 21)

load_data <- function(filename) {

  #reading in the csv file as a dataframe  
  df <- read.csv(filename)

  #define the required columns for the analysis  
  required_columns <- c(
    "individual",
    "treatment",
    "mass_day0",
    "mass_day7",
    "mass_day14",
    "mass_day21"
  )

  #idetify if any of the required columns are missing  
  missing <- setdiff(required_columns, names(df))

  #to stop the analysis if there are any important columns missing  
  if (length(missing) > 0) {
    stop(
      paste(
        "Missing required columns:",
        paste(missing, collapse = ", ")
      )
    )
  }

  #checking for duplicate individual identifiers  
  if (any(duplicated(df$individual))) {
    stop("Duplicate individual identifiers found")
  }

  #define the mass columns  
  mass_columns <- c(
    "mass_day0",
    "mass_day7",
    "mass_day14",
    "mass_day21"
  )

  #to check if all data in the columns is numeric and to stop the analysis if there is a non-numeric column  
  if (!all(sapply(df[mass_columns], is.numeric))) {
    stop("Body mass columns must contain numeric values")
  }
  
  return(df)
}

#reshaping the dataset to long data
reshape_data <- function(df) {
  
  long_data <- df %>%
    pivot_longer(
      cols = starts_with("mass_day"),
      names_to = "day",
      #correction: change "mass" to "mass_mg" to match the rest of the upcoming fuctions.
      values_to = "mass_mg"
    )
  #extract the day from the column name and convert it to numbers
  long_data$day <- as.numeric(
    sub("mass_day", "", long_data$day)
  )
  
  return(long_data)
}

clean_data <- function(df) {

  #fiter to keep only the treatment groups specified in the begining of the script  
  df <- df %>%
    filter(treatment %in% TREATMENTS)
  
  #correction: removed df <- df %>% filter(treatment !="High") as it would exclude all 
  #of the "High" treatment group from the analysis.

  #filtering to retain only specific days measurements 
  df <- df %>%
    filter(day %in% MEASUREMENT_DAYS)

  #removing NA mass values  
  df <- df %>%
    filter(!is.na(mass_mg))

  #removing rows with mass less than zero 
  df <- df %>%
    filter(mass_mg > 0)

  #arranging data by treatment, individual and day  
  df <- df %>%
    arrange(treatment, individual, day)
  
  return(df)
}

#function to calculate summary statistics for insect body mass 
calculate_summary <- function(df) {

  #grouping data by treatment and day  
  summary <- df %>%
    group_by(treatment, day) %>%
    summarise(
      mean_mass = mean(mass_mg),
      sd_mass = sd(mass_mg),
      n = n(),
      .groups = "drop"
    )

  #calculating standard error  
  summary$sem <- summary$sd_mass / sqrt(summary$n)

  #arranging results by treatment and day  
  summary <- summary %>%
    arrange(treatment, day)
  
  return(summary)
}


#function to calculate growth in body mass
calculate_growth <- function(df) {

    #selecting only data from day 0 and day 21
    growth_data <- df %>%
    filter(day %in% c(0, 21))

  #change dataset to wide format  
  growth_data <- growth_data %>%
    pivot_wider(
      id_cols = c(individual, treatment),
      names_from = day,
      values_from = mass_mg,
      names_prefix = "day"
    )

  #remove NA data  
  growth_data <- growth_data %>%
    filter(!is.na(day0) & !is.na(day21))

  #calculate percentage growth between the selected range of days  
  growth_data <- growth_data %>%
    mutate(
      #correction: changed * 1000 to * 100 to correctly claculate the percentage  
      percentage_growth = ((day21 - day0) / day0) * 100
    )

  #arrange results by treatment and individual  
  growth_data <- growth_data %>%
    arrange(treatment, individual)
  
  return(growth_data)
}


#function to calculate summary statistics for percentage growth
summarise_growth <- function(df) {

  #group data by treatment and calculate summary statistics  
  growth_summary <- df %>%
    group_by(treatment) %>%
    summarise(
      mean_growth = mean(percentage_growth),
      sd_growth = sd(percentage_growth),
      #correction: changed nn() to n() as nn() is not a standard dplyr function.
      n = n(),
      .groups = "drop"
    )

  #calculate standard error of the mean  
  growth_summary$sem <- growth_summary$sd_growth /
    sqrt(growth_summary$n)
  
  return(growth_summary)
}


#fucntion to reshape the body mass summary
reshape_summary <- function(summary) {

  #seelcting the treatment, day and mean_mass data  
  mean_data <- summary %>%
    select(treatment, day, mean_mass)

  #converting the dataset to a wide format  
  wide_summary <- mean_data %>%
    pivot_wider(
      names_from = treatment,
      values_from = mean_mass
    )

  #arranging the data by day  
  wide_summary <- wide_summary %>%
    arrange(day)

  #converting the columns into a matrix   
  mass_matrix <- as.matrix(
    wide_summary[, TREATMENTS]
  )

  #transposing the matrix by swapping rows and columns and converting it into a dataframe  
  transposed <- t(mass_matrix)
  
  transposed <- as.data.frame(transposed)

  #renaming the columns according to the day  
  names(transposed) <- paste0(
    "day",
    wide_summary$day
  )
  
  transposed$treatment <- rownames(transposed)

  #moving the treatment column to the beginning  
  transposed <- transposed %>%
    select(treatment, everything())
  
  return(
    list(
      wide = wide_summary,
      transposed = transposed
    )
  )
}

#function to export the processed datasets and summary tables 
export_results <- function(long_data,
                           summary,
                           growth_data,
                           growth_summary,
                           reshaped) {

#export the cleaned long dataset    
  write.csv(
    long_data,
    OUTPUT_LONG,
    row.names = FALSE
  )

#export the summary statistics
#correction: changed row.names = TRUE to FALSE to maintain consistency with the other exported files
  write.csv(
    summary,
    OUTPUT_SUMMARY,
    row.names = FALSE
  )

#export the percentage growth data    
  write.csv(
    growth_data,
    OUTPUT_GROWTH,
    row.names = FALSE
  )
  
#export the percetange groeth summary statistics
    write.csv(
    growth_summary,
    OUTPUT_GROWTH_SUMMARY,
    row.names = FALSE
  )
  
#export the wide version of body mass summary
    write.csv(
    reshaped$wide,
    OUTPUT_WIDE,
    row.names = FALSE
  )
  
#export the transposed version of body mass summary
    write.csv(
    reshaped$transposed,
    OUTPUT_TRANSPOSED,
    row.names = FALSE
  )
  
  cat("All results exported successfully.\n")
}



df <- load_data(INPUT_CSV)

long_data <- reshape_data(df)

long_data <- clean_data(long_data)

summary <- calculate_summary(long_data)

growth_data <- calculate_growth(long_data)

growth_summary <- summarise_growth(growth_data)

reshaped <- reshape_summary(summary)

cat("\nBody mass summary:\n")
print(summary)

cat("\nPercentage growth summary:\n")
print(growth_summary)

#correction: added a fuction to call to export all csv files.
export_results(
    long_data,
    summary,
    growth_data,
    growth_summary,
    reshaped)