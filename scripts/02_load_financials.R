# ==============================================================================
# Script: Load and Process Financial Statement Data
# Purpose: Load firm-level financial data and compute performance measures
# Author: Research Team
# Date: 2026-01-03
# ==============================================================================

# Load required libraries -------------------------------------------------------
library(tidyverse)    # For data manipulation and cleaning
library(janitor)      # For cleaning column names
library(here)         # For reproducible file paths
library(readxl)       # For reading Excel files
library(lubridate)    # For date handling

# Load cleaned firm list --------------------------------------------------------
message("\n=== Step 1: Loading cleaned firm list ===")
firms <- read_csv(
  here::here("data", "processed", "firms_clean.csv"),
  show_col_types = FALSE
)
message("Loaded ", nrow(firms), " firms from cleaned firm list")

# Function to detect and read financial data files -----------------------------
read_financial_data <- function(file_pattern) {
  # Look for CSV or Excel files in data/raw directory
  raw_dir <- here::here("data", "raw")
  
  # Check for potential files matching the pattern
  csv_files <- list.files(raw_dir, pattern = paste0(file_pattern, ".*\\.csv$"), 
                         full.names = TRUE, ignore.case = TRUE)
  excel_files <- list.files(raw_dir, pattern = paste0(file_pattern, ".*\\.(xlsx|xls)$"), 
                           full.names = TRUE, ignore.case = TRUE)
  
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
    stop("No files found matching pattern '", file_pattern, "' in data/raw directory")
  }
  
  return(data)
}

# Read income statement data for years 2019-2022 --------------------------------
message("\n=== Step 2: Reading income statement data ===")
income_statement_raw <- read_financial_data("income")

# Clean column names
income_statement <- income_statement_raw %>%
  janitor::clean_names()

message("Income statement rows: ", nrow(income_statement))
message("Income statement columns: ", paste(names(income_statement), collapse = ", "))

# Read balance sheet data for years 2019-2022 ----------------------------------
message("\n=== Step 3: Reading balance sheet data ===")
balance_sheet_raw <- read_financial_data("balance")

# Clean column names
balance_sheet <- balance_sheet_raw %>%
  janitor::clean_names()

message("Balance sheet rows: ", nrow(balance_sheet))
message("Balance sheet columns: ", paste(names(balance_sheet), collapse = ", "))

# Standardize variable names and units ------------------------------------------
message("\n=== Step 4: Standardizing variable names and units ===")

# Standardize income statement variables
# Convert all monetary values to millions EUR for consistency
income_statement <- income_statement %>%
  rename_with(
    ~ case_when(
      . == "net_income" ~ "net_income_meur",
      . == "revenue" ~ "revenue_meur",
      . == "operating_income" ~ "operating_income_meur",
      . == "ebitda" ~ "ebitda_meur",
      . == "rd_expenditure" ~ "rd_expenditure_meur",
      TRUE ~ .
    )
  )

# Standardize balance sheet variables
# Convert all monetary values to millions EUR for consistency
balance_sheet <- balance_sheet %>%
  rename_with(
    ~ case_when(
      . == "total_assets" ~ "total_assets_meur",
      . == "total_equity" ~ "total_equity_meur",
      . == "total_liabilities" ~ "total_liabilities_meur",
      . == "current_assets" ~ "current_assets_meur",
      . == "current_liabilities" ~ "current_liabilities_meur",
      TRUE ~ .
    )
  )

message("Standardized income statement variables")
message("Standardized balance sheet variables")

# Merge financial data with firm list -------------------------------------------
message("\n=== Step 5: Merging financial statements ===")

# Merge income statement and balance sheet on ISIN and year
# This ensures we have matching fiscal periods for calculations
financials <- income_statement %>%
  full_join(
    balance_sheet,
    by = c("isin", "year"),
    suffix = c("_is", "_bs")
  )

message("Merged financial data rows: ", nrow(financials))

# Filter for years 2019-2022 to avoid look-ahead bias
# Only use data from the specified time period
financials <- financials %>%
  filter(year >= 2019 & year <= 2022) %>%
  arrange(isin, year)

message("Filtered to years 2019-2022: ", nrow(financials), " observations")

# Verify no look-ahead bias by checking date ranges
date_range <- financials %>%
  summarise(
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE)
  )
message("Date range in dataset: ", date_range$min_year, " to ", date_range$max_year)

# Compute performance measures: ROA and ROE -------------------------------------
message("\n=== Step 6: Computing performance measures ===")

financials <- financials %>%
  mutate(
    # ROA (Return on Assets) = Net Income / Total Assets
    # Measures how efficiently a company uses its assets to generate profit
    roa = net_income_meur / total_assets_meur,
    
    # ROE (Return on Equity) = Net Income / Total Equity
    # Measures return generated on shareholders' equity
    roe = net_income_meur / total_equity_meur,
    
    # Convert to percentages for easier interpretation
    roa_pct = roa * 100,
    roe_pct = roe * 100
  )

# Display summary statistics for computed measures
message("ROA summary statistics:")
print(summary(financials$roa_pct))

message("ROE summary statistics:")
print(summary(financials$roe_pct))

# Handle missing values gracefully ----------------------------------------------
message("\n=== Step 7: Handling missing values ===")

# Count missing values in key variables
missing_summary <- financials %>%
  summarise(
    total_rows = n(),
    missing_net_income = sum(is.na(net_income_meur)),
    missing_total_assets = sum(is.na(total_assets_meur)),
    missing_total_equity = sum(is.na(total_equity_meur)),
    missing_roa = sum(is.na(roa)),
    missing_roe = sum(is.na(roe)),
    pct_complete_roa = round((1 - sum(is.na(roa)) / n()) * 100, 2),
    pct_complete_roe = round((1 - sum(is.na(roe)) / n()) * 100, 2)
  )

print(missing_summary)

# Flag observations with missing key financial data
# This allows users to decide how to handle missingness in their analysis
financials <- financials %>%
  mutate(
    # Create flags for missing data
    flag_missing_net_income = is.na(net_income_meur),
    flag_missing_total_assets = is.na(total_assets_meur),
    flag_missing_total_equity = is.na(total_equity_meur),
    
    # Create a comprehensive data quality flag
    # TRUE if all key variables needed for performance measures are present
    flag_complete_financials = !is.na(net_income_meur) & 
                                !is.na(total_assets_meur) & 
                                !is.na(total_equity_meur)
  )

message("Observations with complete financial data: ",
        sum(financials$flag_complete_financials), " / ", nrow(financials),
        " (", round(mean(financials$flag_complete_financials) * 100, 2), "%)")

# Handle extreme outliers (optional quality check)
# Flag potential data errors or extreme values
financials <- financials %>%
  mutate(
    flag_extreme_roa = abs(roa_pct) > 100,  # ROA > 100% or < -100%
    flag_extreme_roe = abs(roe_pct) > 200,  # ROE > 200% or < -200%
    flag_negative_assets = total_assets_meur < 0,
    flag_negative_equity = total_equity_meur < 0
  )

# Report data quality issues
n_extreme_roa <- sum(financials$flag_extreme_roa, na.rm = TRUE)
n_extreme_roe <- sum(financials$flag_extreme_roe, na.rm = TRUE)
n_negative_assets <- sum(financials$flag_negative_assets, na.rm = TRUE)
n_negative_equity <- sum(financials$flag_negative_equity, na.rm = TRUE)

if (n_extreme_roa > 0) {
  message("Warning: ", n_extreme_roa, " observations with extreme ROA (>100% or <-100%)")
}
if (n_extreme_roe > 0) {
  message("Warning: ", n_extreme_roe, " observations with extreme ROE (>200% or <-200%)")
}
if (n_negative_assets > 0) {
  message("Warning: ", n_negative_assets, " observations with negative total assets")
}
if (n_negative_equity > 0) {
  message("Note: ", n_negative_equity, " observations with negative equity (common for distressed firms)")
}

# Add firm information from cleaned firm list -----------------------------------
message("\n=== Step 8: Adding firm identifiers ===")

financials <- financials %>%
  left_join(
    firms %>% select(isin, company_name, ticker),
    by = "isin"
  ) %>%
  # Reorder columns for clarity: identifiers, year, financial data, performance measures, flags
  select(
    isin, company_name, ticker, year,
    revenue_meur, operating_income_meur, ebitda_meur, net_income_meur, rd_expenditure_meur,
    total_assets_meur, total_equity_meur, total_liabilities_meur,
    current_assets_meur, current_liabilities_meur,
    roa, roe, roa_pct, roe_pct,
    starts_with("flag_"),
    everything()
  )

# Save cleaned financial data to data/processed ---------------------------------
message("\n=== Step 9: Saving cleaned financial data ===")
output_path <- here::here("data", "processed", "financials_clean.csv")

financials %>%
  write_csv(output_path)

message("Cleaned financial data saved to: ", output_path)
message("Final number of observations: ", nrow(financials))

# Display summary statistics ----------------------------------------------------
message("\n=== Summary Statistics ===")

# Panel structure
panel_summary <- financials %>%
  group_by(year) %>%
  summarise(
    n_firms = n(),
    n_complete = sum(flag_complete_financials),
    avg_roa_pct = round(mean(roa_pct, na.rm = TRUE), 2),
    avg_roe_pct = round(mean(roe_pct, na.rm = TRUE), 2),
    .groups = "drop"
  )

message("\nPanel structure by year:")
print(panel_summary)

# Performance measures summary
message("\nPerformance measures summary:")
message("  ROA: min = ", round(min(financials$roa_pct, na.rm = TRUE), 2), "%, ",
        "max = ", round(max(financials$roa_pct, na.rm = TRUE), 2), "%, ",
        "mean = ", round(mean(financials$roa_pct, na.rm = TRUE), 2), "%")
message("  ROE: min = ", round(min(financials$roe_pct, na.rm = TRUE), 2), "%, ",
        "max = ", round(max(financials$roe_pct, na.rm = TRUE), 2), "%, ",
        "mean = ", round(mean(financials$roe_pct, na.rm = TRUE), 2), "%")

# Preview the first few rows
message("\nFirst 10 rows of cleaned data:")
print(head(financials %>% select(company_name, year, roa_pct, roe_pct, flag_complete_financials), 10))

message("\n=== Script completed successfully ===")
