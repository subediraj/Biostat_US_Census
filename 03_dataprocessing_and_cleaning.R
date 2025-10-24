# ============================================================================
# Script 03: Data Cleaning and Processing
# Purpose: Clean raw data and create derived variables for analysis
# ============================================================================

library(tidyverse)
library(sf)

setwd("D:/PhD coursework/biostat_using_census_data")

cat("Loading raw census data...\n")
census_data_raw <- readRDS("data/raw/census_county_data_2022_raw.rds")

# ============================================================================
# Step 1: Extract state and county information
# ============================================================================

census_clean <- census_data_raw %>%
  st_drop_geometry() %>%  # Drop geometry for easier processing
  mutate(
    # Extract state and county names
    state = str_extract(NAME, ", (.+)$") %>% str_remove(", "),
    county = str_extract(NAME, "^(.+),") %>% str_remove(","),
    
    # Get state FIPS code (first 2 digits of GEOID)
    state_fips = substr(GEOID, 1, 2),
    county_fips = substr(GEOID, 3, 5)
  )

# ============================================================================
# Step 2: Calculate derived variables (rates, percentages)
# ============================================================================

census_clean <- census_clean %>%
  mutate(
    # Education rates (among 25+ population)
    pct_bachelors = (bachelorsE / total_25plusE) * 100,
    pct_masters = (mastersE / total_25plusE) * 100,
    pct_doctorate = (doctorateE / total_25plusE) * 100,
    pct_graduate = ((mastersE + doctorateE) / total_25plusE) * 100,
    
    # Employment rates
    unemployment_rate = (unemployedE / labor_forceE) * 100,
    employment_rate = (employedE / labor_forceE) * 100,
    labor_force_participation = (labor_forceE / total_popE) * 100,
    
    # Poverty rate
    poverty_rate = (below_povertyE / poverty_status_determinedE) * 100,
    
    # Housing
    pct_owner_occupied = (owner_occupiedE / total_housingE) * 100,
    pct_renter_occupied = (renter_occupiedE / total_housingE) * 100,
    
    # Race/ethnicity percentages
    pct_white = (whiteE / total_popE) * 100,
    pct_black = (blackE / total_popE) * 100,
    pct_asian = (asianE / total_popE) * 100,
    pct_hispanic = (hispanicE / total_popE) * 100,
    
    # Population density proxy (need to calculate actual density with area later)
    log_population = log10(total_popE + 1)
  )

# ============================================================================
# Step 3: Add US Census Bureau Regions and Divisions
# ============================================================================

# Northeast Region
northeast_states <- c("Connecticut", "Maine", "Massachusetts", "New Hampshire", 
                      "Rhode Island", "Vermont", "New Jersey", "New York", "Pennsylvania")

# Midwest Region  
midwest_states <- c("Illinois", "Indiana", "Michigan", "Ohio", "Wisconsin",
                    "Iowa", "Kansas", "Minnesota", "Missouri", "Nebraska", 
                    "North Dakota", "South Dakota")

# South Region
south_states <- c("Delaware", "Florida", "Georgia", "Maryland", "North Carolina",
                  "South Carolina", "Virginia", "West Virginia", 
                  "District of Columbia", "Alabama", "Kentucky", "Mississippi",
                  "Tennessee", "Arkansas", "Louisiana", "Oklahoma", "Texas")

# West Region
west_states <- c("Arizona", "Colorado", "Idaho", "Montana", "Nevada", "New Mexico",
                 "Utah", "Wyoming", "Alaska", "California", "Hawaii", "Oregon", "Washington")

census_clean <- census_clean %>%
  mutate(
    region = case_when(
      state %in% northeast_states ~ "Northeast",
      state %in% midwest_states ~ "Midwest",
      state %in% south_states ~ "South",
      state %in% west_states ~ "West",
      TRUE ~ "Other"
    )
  )

# ============================================================================
# Step 4: Create categorical variables for analysis
# ============================================================================

census_clean <- census_clean %>%
  mutate(
    # Population size categories
    pop_category = case_when(
      total_popE < 10000 ~ "Small (<10K)",
      total_popE < 50000 ~ "Medium (10K-50K)",
      total_popE < 100000 ~ "Large (50K-100K)",
      TRUE ~ "Very Large (>100K)"
    ),
    
    # Income categories (based on national median)
    income_category = case_when(
      median_incomeE < 50000 ~ "Low (<$50K)",
      median_incomeE < 70000 ~ "Middle ($50K-$70K)",
      TRUE ~ "High (>$70K)"
    ),
    
    # Urban/Rural classification (using population as proxy)
    urban_rural = case_when(
      total_popE >= 50000 ~ "Urban",
      total_popE >= 10000 ~ "Suburban",
      TRUE ~ "Rural"
    )
  )

# ============================================================================
# Step 5: Handle missing values
# ============================================================================

cat("\n=== Missing Values Before Cleaning ===\n")
missing_summary <- census_clean %>%
  select(median_incomeE, median_home_valueE, unemployment_rate, poverty_rate) %>%
  summarise(across(everything(), ~sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "missing")
print(missing_summary)

# For now, we'll keep rows with missing median_income but flag them
census_clean <- census_clean %>%
  mutate(
    has_missing_income = is.na(median_incomeE),
    has_missing_home_value = is.na(median_home_valueE)
  )

# ============================================================================
# Step 6: Create final clean dataset
# ============================================================================

# Select key variables for analysis
census_final <- census_clean %>%
  select(
    # Identifiers
    GEOID, state, county, region,
    
    # Raw counts
    total_popE, median_ageE, median_incomeE, per_capita_incomeE, 
    median_home_valueE,
    
    # Education
    pct_bachelors, pct_masters, pct_doctorate, pct_graduate,
    
    # Employment
    unemployment_rate, employment_rate, labor_force_participation,
    
    # Economic
    poverty_rate,
    
    # Housing
    pct_owner_occupied, pct_renter_occupied,
    
    # Demographics
    pct_white, pct_black, pct_asian, pct_hispanic,
    
    # Derived
    log_population, pop_category, income_category, urban_rural,
    
    # Flags
    has_missing_income, has_missing_home_value
  )

# Save processed data
saveRDS(census_final, "data/processed/census_county_clean.rds")
write_csv(census_final, "data/processed/census_county_clean.csv")

cat("\n✓ Data cleaning complete!\n")
cat("Saved to: data/processed/census_county_clean.rds\n")
cat("        : data/processed/census_county_clean.csv\n\n")

# ============================================================================
# Step 7: Generate data summary report
# ============================================================================

cat("=== FINAL DATASET SUMMARY ===\n\n")
cat("Total counties:", nrow(census_final), "\n")
cat("Total variables:", ncol(census_final), "\n\n")

cat("=== Counties by Region ===\n")
print(table(census_final$region))

cat("\n=== Counties by Population Category ===\n")
print(table(census_final$pop_category))

cat("\n=== Summary Statistics ===\n")
summary_table <- census_final %>%
  select(median_incomeE, unemployment_rate, poverty_rate, pct_doctorate) %>%
  summary()
print(summary_table)

cat("\n✓ Ready for analysis!\n")
cat("Next: Run script 04 for Central Limit Theorem demonstration\n")
