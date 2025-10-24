# ============================================================================
# Script 02: Download County-Level Census Data
# Purpose: Acquire ACS 5-year estimates for all US counties
# ============================================================================

library(tidycensus)
library(tidyverse)
library(sf)

# Set working directory
setwd("D:/PhD coursework/biostat_using_census_data")

# Reload API key if needed
readRenviron("~/.Renviron")

# ============================================================================
# Define variables of interest
# ============================================================================

census_vars <- c(
  total_pop = "B01003_001",        # Total population
  median_age = "B01002_001",       # Median age
  median_income = "B19013_001",    # Median household income
  per_capita_income = "B19301_001", # Per capita income
  median_home_value = "B25077_001", # Median home value
  
  # Education (25 years and over)
  total_25plus = "B15003_001",     # Total population 25+
  bachelors = "B15003_022",        # Bachelor's degree
  masters = "B15003_023",          # Master's degree
  doctorate = "B15003_025",        # Doctorate degree
  
  # Employment
  labor_force = "B23025_002",      # In labor force
  employed = "B23025_004",         # Employed
  unemployed = "B23025_005",       # Unemployed
  
  # Race/Ethnicity
  white = "B02001_002",            # White alone
  black = "B02001_003",            # Black/African American alone
  asian = "B02001_005",            # Asian alone
  hispanic = "B03003_003",         # Hispanic or Latino
  
  # Poverty
  poverty_status_determined = "B17001_001", # Total for poverty determination
  below_poverty = "B17001_002",    # Income below poverty level
  
  # Housing
  total_housing = "B25001_001",    # Total housing units
  owner_occupied = "B25003_002",   # Owner-occupied units
  renter_occupied = "B25003_003"   # Renter-occupied units
)

cat("Downloading census data for all US counties...\n")
cat("This may take 2-3 minutes...\n\n")

# ============================================================================
# Download data from ACS 5-year estimates (2018-2022)
# ============================================================================

# Download with geometry for mapping capabilities
census_data_raw <- get_acs(
  geography = "county",
  variables = census_vars,
  year = 2022,
  survey = "acs5",
  geometry = TRUE,
  output = "wide"
)

cat("Downloaded data for", nrow(census_data_raw), "counties\n")

# Save raw data
saveRDS(census_data_raw, "data/raw/census_county_data_2022_raw.rds")
cat("Saved raw data to: data/raw/census_county_data_2022_raw.rds\n\n")

# Also save a CSV version (without geometry) for easier inspection
census_data_csv <- census_data_raw %>%
  st_drop_geometry() %>%
  select(GEOID, NAME, ends_with("E"))  # E = estimates, M = margins of error

write_csv(census_data_csv, "data/raw/census_county_data_2022.csv")
cat("Saved CSV version to: data/raw/census_county_data_2022.csv\n\n")

# ============================================================================
# Quick data inspection
# ============================================================================

cat("=== Data Structure ===\n")
cat("Dimensions:", nrow(census_data_raw), "rows x", ncol(census_data_raw), "columns\n\n")

cat("=== Variables (Estimates) ===\n")
estimate_cols <- names(census_data_raw)[grepl("E$", names(census_data_raw))]
print(estimate_cols)

cat("\n=== Summary Statistics (Key Variables) ===\n")
summary_stats <- census_data_raw %>%
  st_drop_geometry() %>%
  select(median_incomeE, median_ageE, total_popE) %>%
  summary()

print(summary_stats)

cat("\n=== Missing Data Check ===\n")
missing_counts <- census_data_raw %>%
  st_drop_geometry() %>%
  select(ends_with("E")) %>%
  summarise(across(everything(), ~sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "missing_count") %>%
  arrange(desc(missing_count))

print(head(missing_counts, 10))

cat("\n✓ Data download complete!\n")
cat("\nNext steps:\n")
cat("1. Inspect the CSV file in Excel: data/raw/census_county_data_2022.csv\n")
cat("2. Run script 03 for data cleaning and processing\n")

