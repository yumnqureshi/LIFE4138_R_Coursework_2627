#load packages for data analysis and plotting
library(tidyverse)
library(dplyr)
library(ggplot2)

#define input and output csv filenames
args <- commandArgs(trailingOnly = TRUE)
args <- args[!grepl("\\.json$", args)]

#uses a speciifed dataset if no other one is provided
if (length(args) > 0) {
    INPUT_CSV <- args[1]} else {
    INPUT_CSV <- "pumpkins_05.csv"}
OUTPUT_CSV <- "pumpkins_filtered.csv"

#countries selected
COUNTRIES <- c("Austria", "Japan", "Italy")

#weight_kg classes
LIGHT <- 100
MEDIUM <- 500

#read in input
pumpkins <- read.csv(INPUT_CSV)

#convert the weight columns to numeric values
pumpkins$weight_lbs <- as.numeric(pumpkins$weight_lbs)
pumpkins$est_weight <- as.numeric(pumpkins$est_weight)

#remove missng and invalid weight_lbs
pumpkins <- pumpkins %>% 
filter(is.finite(weight_lbs), weight_lbs > 0)

#identify heaviest pumpkin and view its details
heaviest_pumpkin <- pumpkins %>% 
filter(weight_lbs == max(weight_lbs, na.rm = TRUE)) %>%
select(id, weight_lbs, variety, city, country)

heaviest_pumpkin

#to convert weight from lbs to kgs
lbs_to_kg <- function(lbs) {
    kg <- lbs * 0.453592
    return(kg)}

#create a new column containing the converted weights
pumpkins <- pumpkins %>% 
mutate(weight_kg = lbs_to_kg(weight_lbs))

summary(pumpkins$weight_kg)

#classify pumpkins based on their weight in kg
pumpkins <- pumpkins %>%
mutate(weight_class = case_when(
    weight_kg <= LIGHT ~ "light",
    weight_kg <= MEDIUM ~ "medium",
    weight_kg > MEDIUM ~ "heavy"))

#convert weight_class into a factor with three levels to ensure they are retained even if any of the weight classes are absent in an unseen dataset
pumpkins$weight_class <- factor(pumpkins$weight_class, levels = c("light", "medium", "heavy"))

is.factor(pumpkins$weight_class)

#remove missing and ivalid est weights for scatterplot
scatterplot_data <- pumpkins %>%
filter(is.finite(est_weight), est_weight > 0)

#create plot comparing est and real weight
scatterplot <- ggplot(scatterplot_data, aes(x = est_weight, 
        y = weight_lbs, colour = weight_class)) +
geom_point(size = 1, alpha = 0.5) +
#labeling plot
labs(title = "Estimated VS Actual Weight of Pumpkins",
     x = "Estimated Weight (lbs)", y = "Actual Weight (lbs)",
     colour = "Weight class")

scatterplot

#save plot
ggsave("pumpkin_scatterplot.png", 
       plot = scatterplot, dpi = 300)

#check whethwer the selected conutries are present in the dataset to help generalize the code
missing_countries <- setdiff(COUNTRIES, pumpkins$country)

if (length(missing_countries) > 0) {
    warning("Missing countries: ", paste(missing_countries, collapse = ", "))}

#filter dataset to include selected countries defined in the beginnign of the script
filtered_pumpkins <- pumpkins %>% 
filter(country %in% COUNTRIES)

#save filtered data as csv, as defined in the beginning of the script
write.csv(filtered_pumpkins, OUTPUT_CSV, row.names = FALSE)

#display number of pumpkins from each country
table(filtered_pumpkins$country)

#mean pumpkin weight in kg for each country previously defined
mean_country <- filtered_pumpkins %>%
group_by(country) %>%
summarise(mean_weight = mean(weight_kg, na.rm = TRUE))

mean_country

#identify country with highest mean weight
highest_mean <- mean_country %>% 
filter(mean_weight == max(mean_weight, na.rm = TRUE))

highest_mean

#calculate mean weight in kg for each variety and country
mean_variety <- filtered_pumpkins %>%
group_by(country, variety) %>%
summarise(mean_weight = mean(weight_kg, na.rm = TRUE),
          .groups = "drop")

mean_variety

#identify varietyu and country with the lowest mean
lowest_mean <- mean_variety %>%
filter(mean_weight ==min(mean_weight, na.rm = TRUE))

lowest_mean

#save mean variety and country pumpkin weights as csv
write.csv(mean_country, "mean_country.csv", row.names = FALSE)

write.csv(mean_variety, "mean_variety.csv", row.names = FALSE)

#create boxplot comparing pumpkin weight distributions across selected countries
boxplot <- ggplot(filtered_pumpkins,
                          aes(x = country,
                              y = weight_kg,
                              fill = country)) + geom_boxplot() +
labs(title = "Pumpkins Weight by Country",
     x = "Country",
     y = "Weight KG",
     fill = "Country")


boxplot

#save boxplot
ggsave("pumpkins_boxplot.png", 
       plot = boxplot, dpi = 300)

#faceted boxplot comparing weight by country for each variety
facet_boxplot <- ggplot(filtered_pumpkins,
                          aes(x = country,
                              y = weight_kg,
                              fill = country)) + geom_boxplot() + 
facet_wrap(~variety, ncol = 3) + 
labs(title = "Pumpkins Weight by Country and Variety", x = "Country", y = "Weight KG", fill = "Country") + 
theme(axis.text.x = element_text(angle = 45, hjust = 1))

facet_boxplot

#save facet plot
ggsave("pumpkins_facetboxplot.png", 
       plot = facet_boxplot,
       width = 12, height = 14, dpi = 300)
