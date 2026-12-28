
# Title: Weeks 5 & 6 Assignment - Kia Thefts
# Author: Praful Ovhal
# Date: 29 July 2026
# Modified By: Praful Ovhal
# Description: the problem with Kias & Hyundais being stolen and you are being provided 4 datasets 
# below that tracked where and when these thefts occurred and how many Kias and Hyundais were stolen.


# Import libraries --------------------------------------------------------

library(ggplot2)
library(dplyr)
library(treemap)
library(tidyr)
library(tidyverse)
library(glue)
library(scales)

# Read file ---------------------------------------------------------------

# Read file into data-frame
df <- read.csv("kiaHyundaiThefts.csv")

# Display first few rows
head(df)


# Stacked Area Chart ------------------------------------------------------

# Convert month names into numbers 1–12
df$month <- match(df$month, c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))

# Create an area chart showing Kia/Hyundai thefts by month and year
ggplot(df, aes(x=month, y=countKiaHyundaiThefts, fill=year, group=year)) +
  geom_area() +
  labs(x = "Month", y = "Count of Kia/Hyunda Thefts", title = "Kia/Hyundai Theft per month and year") +
  theme_minimal()


# Treemap Chart --------------------------------------------------------------

# Load the car theft dataset
theft_data <- read.csv("carTheftsMap.csv")

# Convert theft columns to numbers
theft_data <- theft_data %>%
  mutate(
    countCarThefts2019 = as.numeric(countCarThefts2019),
    countCarThefts2020 = as.numeric(countCarThefts2020),
    countCarThefts2021 = as.numeric(countCarThefts2021),
    countCarThefts2022 = as.numeric(countCarThefts2022)
  )

# Add a new column that sums all four years of thefts
theft_tree <- theft_data %>%
  mutate(
    Total_Thefts = countCarThefts2019 +
      countCarThefts2020 +
      countCarThefts2021 +
      countCarThefts2022
  )

# Draw a treemap showing total thefts for each location
treemap(
  theft_tree,
  index = "geo_name",                 
  vSize = "Total_Thefts",
  type = "value",
  title = "Car Theft Totals (2019–2022)"
)


# Area Chart ------------------------------------------------------

# Load the Milwaukee Kia/Hyundai theft dataset
df <- read.csv("KiaHyundaiMilwaukeeData.csv")

# Convert all columns except month into text
df_clean <- df %>%
  mutate(across(-month, as.character))

# Convert theft counts to numbers and build a proper date column
df <- df %>%
  mutate(
    countKiaHyundaiThefts = as.numeric(countKiaHyundaiThefts),
    countOtherThefts = as.numeric(countOtherThefts),
    Date = as.Date(paste(year, month, "1", sep = "-"), format = "%Y-%b-%d")
  )

# Reshape data- turn two theft columns into one long column
theft_long <- df %>%
  pivot_longer(
    cols = c(countKiaHyundaiThefts, countOtherThefts),
    names_to = "TheftType",
    values_to = "Count"
  )

# Plot area chart comparing Kia/Hyundai vs Other thefts over time
ggplot(theft_long, aes(x = Date, y = Count, fill = TheftType)) +
  geom_area(alpha = 0.85) +
  labs(
    title = "Milwaukee State Kia/Hyundai vs Other Vehicle Thefts Over Time",
    x = "Month",
    y = "Number of Thefts",
    fill = "Theft Type"
  ) +
  theme_minimal()

# Bar Chart --------------------------------------------------------------

# Load the VICE motherboard Kia/Hyundai theft dataset
df <- read.csv("Motherboard VICE News Kia Hyundai Theft Data.csv")

# Convert all columns except Month into text
df_clean <- df %>%
  mutate(across(-Month, as.character))

# Reshape the data
df_long <- df_clean %>%
  pivot_longer(
    cols = -Month,
    names_to = c("City", "Metric"),
    names_pattern = "^(.*)_(KiaHyundais|All|Percent)$",
    values_to = "Value"
  ) %>%
  pivot_wider(
    names_from = Metric,
    values_from = Value
  )

# Add Year column and convert numeric fields
df_long <- df_long %>%
  mutate(
    Year = as.numeric(paste0("20", stringr::str_sub(Month, -2))),
    KiaHyundais = as.numeric(KiaHyundais),
    All = as.numeric(All),
    Percent = as.numeric(str_replace(Percent, "%", "")) / 100
  )

# Choose the year that want to plot
input_year <- 2023   # or any year you pass in

# Filter for that year and plot Kia/Hyundai counts by city
df_long %>%
  filter(Year == input_year) %>%
  ggplot(aes(x = reorder(City, KiaHyundais), y = KiaHyundais)) +
  geom_col(fill = "steelblue") +
  ggtitle(glue("Kia/Hyundai Incidents by City in {input_year}")) +
  coord_flip() +
  theme_minimal() +
  labs(x = "City", y = "Kia/Hyundai Count") +
  theme(
    axis.text.y = element_text(
      size = 9,
      lineheight = 1.5,        
      margin = margin(r = 15)  
    )
  )


# Pie Chart ----------------------------------------------------

# Load the vehicle theft dataset
df <- read.csv("carTheftsMap.csv")

# Convert all theft count columns to numbers
df <- df %>%
  mutate(across(starts_with("countCarThefts"),
                ~ as.numeric(gsub(",", "", .))))

# Calculate total thefts for each year across all locations
df_yearly <- df %>%
  summarise(
    `2019` = sum(countCarThefts2019, na.rm = TRUE),
    `2020` = sum(countCarThefts2020, na.rm = TRUE),
    `2021` = sum(countCarThefts2021, na.rm = TRUE),
    `2022` = sum(countCarThefts2022, na.rm = TRUE)
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Year",
    values_to = "Thefts"
  ) %>%
  mutate(
    Year = as.factor(Year),
    Percent = Thefts / sum(Thefts)
  )

# Create a pie chart using polar coordinates
ggplot(df_yearly, aes(x = "", y = Thefts, fill = Year)) +
  geom_col(width = 1, color = "white") +
  coord_polar(theta = "y") +
  scale_fill_manual(values = c(
    "2019" = "#CFE2F3",
    "2020" = "#D9EAD3",
    "2021" = "#FCE5CD",
    "2022" = "#F4CCCC"
  )) +
  geom_text(
    aes(label = percent(Percent)),
    position = position_stack(vjust = 0.5),
    size = 5
  ) +
  labs(
    title = "Vehicle Theft Distribution by Year (2019–2022)",
    fill = "Year"
  ) +
  theme_void()

# Stacked Bar Chart ----------------------------------------------------

# Load the Kia/Hyundai theft dataset
df <- read.csv("kiaHyundaiThefts.csv")

# Change the two theft columns into long format
df_long <- df %>%
  pivot_longer(
    cols = c(countKiaHyundaiThefts, countOtherThefts),
    names_to = "TheftType",
    values_to = "Count"
  )

# Make a stacked bar chart showing thefts by city
ggplot(df_long, aes(x = city, y = Count, fill = TheftType)) +
  geom_col(position = "stack") +
  labs(
    title = "Kia/Hyundai vs Other Vehicle Thefts by City",
    x = "City",
    y = "Number of Thefts",
    fill = "Theft Type"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
