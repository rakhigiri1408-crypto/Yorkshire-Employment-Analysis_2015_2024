# =========================================================
# ICJ437 – Introduction to Data Science
# Module: Regional Industry Trends and Employability
# Analysis: Transport & Storage Employment (Yorkshire)
# Period: 2015–2024
# =========================================================

# 1. INSTALLATION & LOADING OF PACKAGES
# ---------------------------------------------------------
# Required packages for data manipulation and visualization
install.packages("tidyverse")
install.packages("janitor")

library(tidyverse)
library(janitor)
library(ggplot2)
library(dplyr)
library(stringr)
library(readr)


# SET WORKING DIRECTORY

## 1. DATA IMPORT AND PRE-PROCESSING
# ---------------------------------------------------------
# Importing CSV and skipping metadata headers (Rows 1-8)
# Ensure "Data.csv" is in your working directory
raw_data <- read_csv("Data.csv", skip = 8)


# ---------------------------------------------------------
# 2. DATA CLEANING & RESHAPING
# ---------------------------------------------------------

step1_data <- raw_data %>% 
  clean_names() %>%
  rename(area_name = x1) %>%
  mutate(across(everything(), as.character))

long_data <- step1_data %>%
  pivot_longer(
    cols = -area_name,
    names_to = "year_index",
    values_to = "employment_count"
  )

# ---------------------------------------------------------
# 3. YEAR EXTRACTION & NUMERIC CLEANING
# x2 = 2015  →  2 + 2013 = 2015
# ---------------------------------------------------------

final_data <- long_data %>%
  mutate(
    year_num = as.numeric(str_extract(year_index, "[0-9]+")),
    year = year_num + 2013,
    employment_count = suppressWarnings(parse_number(employment_count))
  ) %>%
  filter(
    !is.na(employment_count),
    year >= 2015,
    year <= 2024
  )

# ---------------------------------------------------------
# 4. SUMMARY BY DISTRICT & YEAR
# ---------------------------------------------------------

final_summary <- final_data %>%
  group_by(area_name, year) %>%
  summarise(
    total_employment = sum(employment_count, na.rm = TRUE),
    .groups = "drop"
  )

# ---------------------------------------------------------
# 5. REMOVE NON-DISTRICT / AGGREGATE AREAS
# (THIS FIXES 17 → 15 GRAPHS ISSUE)
# ---------------------------------------------------------

final_summary <- final_summary %>%
  filter(
    !area_name %in% c(
      "Yorkshire and The Humber",
      "Total",
      "All areas",
      "Great Britain",
      "England"
    )
  )

--------------------------------------------------------
  # 5. REMOVE METADATA / NON-DISTRICT ROWS
  # ---------------------------------------------------------
clean_long_data <- long_data %>%
  filter(
    !is.na(area_name),
    !area_name %in% c(
      "North Yorkshire",
      "Business Register and Employment Survey : open access",
      "ONS Crown Copyright Reserved [from Nomis on 6 January 2026]",
      "Analysis   :",
      "Industry   :",
      "Employment status:",
      "measure    :",
      "local authority: county / unitary (as of April 2023)"
    )
  )

# ---------------------------------------------------------
# 6. EXTRACT YEAR & CLEAN NUMERIC VALUES
#    x1 = 2015 → so offset = +2014
# ---------------------------------------------------------
final_data <- clean_long_data %>%
  mutate(
    year_num = as.numeric(str_extract(year_index, "[0-9]+")),
    year = year_num + 2014,
    employment_count = suppressWarnings(readr::parse_number(employment_count))
  ) %>%
  filter(
    !is.na(employment_count),
    year >= 2015,
    year <= 2024
  )

# ---------------------------------------------------------
# 7. SUMMARY: TOTAL EMPLOYMENT PER DISTRICT PER YEAR
# ---------------------------------------------------------
final_summary <- final_data %>%
  group_by(area_name, year) %>%
  summarise(
    total_employment = sum(employment_count, na.rm = TRUE),
    .groups = "drop"
  )

# ---------------------------------------------------------
# 8. FINAL DATA CHECK (SHOULD BE 15 DISTRICTS)
# ---------------------------------------------------------
print("Number of districts:")
print(length(unique(final_summary$area_name)))

print("District names:")
print(sort(unique(final_summary$area_name)))

print("Year range:")
print(range(final_summary$year))

# ---------------------------------------------------------
# 9. FIGURE 1: FACETED LINE CHART (2015–2024)
# ---------------------------------------------------------
ggplot(final_summary,
       aes(x = year, y = total_employment, group = area_name)) +
  geom_line(color = "steelblue", linewidth = 1, na.rm = TRUE) +
  geom_point(color = "darkblue", size = 1, na.rm = TRUE) +
  facet_wrap(~area_name, scales = "free_y", drop = FALSE) +
  theme_minimal()

# ---------------------------------------------------------
# 10. FIGURE 2: BAR CHART (LATEST YEAR = 2024)
# ---------------------------------------------------------
latest_data <- final_summary %>% filter(year == 2024)

ggplot(latest_data,
       aes(x = reorder(area_name, total_employment),
           y = total_employment)) +
  geom_bar(stat = "identity", fill = "maroon") +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Figure 2: Total Employment by District in 2024",
    subtitle = "Comparative size of the Transport and Storage workforce",
    x = "District",
    y = "Number of Employees"
  )

# ---------------------------------------------------------
# 11. FIGURE 3: BOXPLOT (EMPLOYMENT STABILITY)
# ---------------------------------------------------------
ggplot(final_summary,
       aes(
         x = reorder(area_name, total_employment),
         y = total_employment,
         fill = area_name
       )) +
  geom_boxplot(
    alpha = 0.8,
    outlier.colour = "red",
    outlier.shape = 16,
    outlier.size = 1.8
  ) +
  coord_flip() +
  scale_fill_brewer(palette = "Set3") +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.y = element_text(size = 9),
    axis.text.x = element_text(size = 9)
  ) +
  labs(
    title = "Figure 3: Employment Stability and Distribution (2015–2024)",
    subtitle = "Boxplot showing variability in Transport and Storage employment across districts",
    x = "District",
    y = "Employment Count"
  )


# ---------------------------------------------------------
# 12. FIGURE 4: K-MEANS CLUSTERING (2033)
# ---------------------------------------------------------
# [1] Prepare data for clustering using 2033 predictions
# Instead of filtering 2024, we use the predictions_2033 data frame we created earlier
clustering_input_2033 <- predictions_2033 %>%
  rename(total_employment = predicted_employment_2033)

# [2] Perform K-means clustering on predicted values
set.seed(123)
km_result_2033 <- kmeans(clustering_input_2033$total_employment, centers = 3)

# [3] Assign cluster labels based on predicted sizes
# Note: Ensure labels match the output sizes
clustering_input_2033$cluster <- factor(
  km_result_2033$cluster,
  labels = c("Emerging Markets", "Primary Hubs", "Growth Zones")
)

# [4] Plot Figure 4 for the 2033 Horizon
ggplot(clustering_input_2033, 
       aes(x = reorder(area_name, total_employment), 
           y = total_employment, 
           fill = cluster)) +
  geom_bar(stat = "identity", color = "black", alpha = 0.85) +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Figure 4: Predicted Regional Market Segmentation (2033)",
    subtitle = "Future district clustering based on predicted employment size",
    x = "Local Authority",
    y = "Predicted Total Employment",
    fill = "Cluster Type"
  )


# ---------------------------------------------------------
# 13. TOP 5 DISTRICTS TABLE (2033)
# ---------------------------------------------------------

#  Create 2033 predictions and include the Year column
top5_2033_final <- predictions_2033 %>%
  
# Adding the Year column explicitly
  mutate(year = 2033) %>%
  
# Selecting and renaming columns to match your 2024 table format
  select(area_name, year, total_employment = predicted_employment_2033) %>%
  
# Sorting to get the top leaders
  arrange(desc(total_employment)) %>%
  slice(1:5)

# Print the 5x3 table
print("Table: Predicted Top 5 Districts for 2033 (5x3 Format)")
print(top5_2033_final)










