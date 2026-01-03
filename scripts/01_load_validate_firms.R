# ==============================================================================
# Script: Load and Validate Firm List
# Purpose: Load and validate the firm list for publicly listed German firms
# Author: Research Team
# Date: 2026-01-03
# ==============================================================================

# Load required libraries -------------------------------------------------------
library(tidyverse)    # For data manipulation and cleaning
library(janitor)      # For cleaning column names
library(here)         # For reproducible file paths
library(readxl)       # For reading Excel files

# Function to detect and read firm data file -----------------------------------
read_firm_data <- function() {
  # Look for CSV or Excel files in data/raw directory
  raw_dir <- here::here("data", "raw")
  
  # Check for potential firm list files
  csv_files <- list.files(raw_dir, pattern = "\\.csv$", full.names = TRUE, ignore.case = TRUE)
  excel_files <- list.files(raw_dir, pattern = "\\.(xlsx|xls)$", full.names = TRUE, ignore.case = TRUE)
  
  # Prioritize CSV files, then Excel
  if (length(csv_files) > 0) {
    file_path <- csv_files[1]
    message("Reading CSV file: ", basename(file_path))
    data <- read_csv(file_path, show_col_types = FALSE)
  } else if (length(excel_files) > 0) {
    file_path <- excel_files[1]
    message("Reading Excel file: ", basename(file_path))
    data <- read_excel(file_path)
  } else {
    stop("No CSV or Excel files found in data/raw directory")
  }
  
  return(data)
}

# Read firm list from data/raw --------------------------------------------------
message("\n=== Step 1: Reading firm list ===")
firms_raw <- read_firm_data()
message("Rows read: ", nrow(firms_raw))
message("Columns read: ", ncol(firms_raw))

# Clean column names using janitor ----------------------------------------------
message("\n=== Step 2: Cleaning column names ===")
firms_clean <- firms_raw %>%
  janitor::clean_names()

message("Original column names: ", paste(names(firms_raw), collapse = ", "))
message("Cleaned column names: ", paste(names(firms_clean), collapse = ", "))

# Ensure required columns exist -------------------------------------------------
message("\n=== Step 3: Validating required columns ===")
required_cols <- c("company_name", "ticker", "isin")

# Check which required columns are present
cols_present <- required_cols %in% names(firms_clean)

if (!all(cols_present)) {
  missing_cols <- required_cols[!cols_present]
  warning("Missing required columns: ", paste(missing_cols, collapse = ", "))
  message("Available columns: ", paste(names(firms_clean), collapse = ", "))
  message("\nPlease ensure the source file contains columns that map to: company_name, ticker, isin")
  message("You may need to rename columns in the source file or adjust column mapping.")
  stop("Required columns missing")
} else {
  message("All required columns present: ", paste(required_cols, collapse = ", "))
}

# Remove duplicate firms --------------------------------------------------------
message("\n=== Step 4: Removing duplicates ===")
n_before <- nrow(firms_clean)

# Remove duplicates based on ISIN (primary identifier for securities)
firms_clean <- firms_clean %>%
  distinct(isin, .keep_all = TRUE)

n_after <- nrow(firms_clean)
n_duplicates <- n_before - n_after

message("Rows before removing duplicates: ", n_before)
message("Rows after removing duplicates: ", n_after)
message("Duplicates removed: ", n_duplicates)

# Log missing or invalid identifiers --------------------------------------------
message("\n=== Step 5: Logging missing or invalid identifiers ===")

# Check for missing values in required columns
missing_company_name <- sum(is.na(firms_clean$company_name) | firms_clean$company_name == "")
missing_ticker <- sum(is.na(firms_clean$ticker) | firms_clean$ticker == "")
missing_isin <- sum(is.na(firms_clean$isin) | firms_clean$isin == "")

message("Firms with missing company_name: ", missing_company_name)
message("Firms with missing ticker: ", missing_ticker)
message("Firms with missing isin: ", missing_isin)

# Validate ISIN format (should be 12 characters: 2 letters + 10 alphanumeric)
isin_pattern <- "^[A-Z]{2}[A-Z0-9]{10}$"
invalid_isin <- firms_clean %>%
  filter(!is.na(isin) & !str_detect(isin, isin_pattern))

if (nrow(invalid_isin) > 0) {
  message("Firms with invalid ISIN format: ", nrow(invalid_isin))
  message("Examples of invalid ISINs:")
  print(invalid_isin %>% 
          select(company_name, isin) %>% 
          head(5))
} else {
  message("All ISINs have valid format")
}

# Create a validation summary
validation_summary <- tibble(
  check = c("Total firms", 
            "Missing company_name", 
            "Missing ticker", 
            "Missing isin",
            "Invalid ISIN format"),
  count = c(nrow(firms_clean),
            missing_company_name,
            missing_ticker,
            missing_isin,
            nrow(invalid_isin))
)

print(validation_summary)

# Optionally, remove rows with critical missing data
# Uncomment the following lines if you want to filter out incomplete records:
# firms_clean <- firms_clean %>%
#   filter(!is.na(company_name) & company_name != "",
#          !is.na(ticker) & ticker != "",
#          !is.na(isin) & isin != "")

# Save cleaned firm list to data/processed --------------------------------------
message("\n=== Step 6: Saving cleaned firm list ===")
output_path <- here::here("data", "processed", "firms_clean.csv")

firms_clean %>%
  write_csv(output_path)

message("Cleaned firm list saved to: ", output_path)
message("Final number of firms: ", nrow(firms_clean))

# Display summary statistics ----------------------------------------------------
message("\n=== Summary ===")
message("Total firms in cleaned dataset: ", nrow(firms_clean))
message("Total columns: ", ncol(firms_clean))
message("Duplicates removed: ", n_duplicates)
message("Data quality issues logged above")

# Preview the first few rows
message("\nFirst 5 rows of cleaned data:")
print(head(firms_clean, 5))

message("\n=== Script completed successfully ===")
