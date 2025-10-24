# ============================================================================
# MASTER SETUP SCRIPT
# Run this FIRST to set up the entire project
# ============================================================================

# Step 1: Create project structure
cat("========================================\n")
cat("STEP 1: Creating project structure\n")
cat("========================================\n")

setwd("D:/PhD coursework/biostat_using_census_data")

folders <- c(
  "data/raw",
  "data/processed",
  "scripts",
  "outputs/figures",
  "outputs/tables",
  "outputs/reports",
  "documentation"
)

for (folder in folders) {
  if (!dir.exists(folder)) {
    dir.create(folder, recursive = TRUE)
    cat("✓ Created:", folder, "\n")
  } else {
    cat("✓ Already exists:", folder, "\n")
  }
}

# Create README
readme_content <- "# Biostatistical Concepts Using US Census Data

## Project Overview
Teaching biostatistical concepts empirically using US Census data

## Author
Raj Kumar Subedi, PhD Student (Public Health)
"

writeLines(readme_content, "README.md")
cat("\n✓ Project structure created!\n\n")

# Step 2: Check required packages
required_packages <- c("tidycensus", "tidyverse", "sf", "knitr", "kableExtra", "patchwork", "viridis")
missing <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(missing) > 0) install.packages(missing)
cat("✓ All packages ready!\n")
