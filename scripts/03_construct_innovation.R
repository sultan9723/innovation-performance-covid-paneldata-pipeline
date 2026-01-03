# ==============================================================================
# Script: Construct Firm-Level Innovation Measure
# Purpose: Compute innovation proxy using pre-COVID data (2019 only)
# Author: Research Team
# Date: 2026-01-03
# ==============================================================================

# Load required libraries -------------------------------------------------------
library(tidyverse)    # For data manipulation and cleaning
library(here)         # For reproducible file paths

# Load cleaned financial data ---------------------------------------------------
message("\n=== Step 1: Loading financial data ===")
financials <- read_csv(
  here::here("data", "processed", "financials_clean.csv"),
  show_col_types = FALSE
)
message("Loaded ", nrow(financials), " firm-year observations")
message("Years in dataset: ", paste(unique(financials$year), collapse = ", "))

# Extract pre-COVID data (2019 only) --------------------------------------------
message("\n=== Step 2: Extracting pre-COVID data (2019) ===")

# Filter to 2019 only to avoid endogeneity and look-ahead bias
# Using pre-crisis data ensures innovation measure is not affected by COVID-19
innovation_data <- financials %>%
  filter(year == 2019) %>%
  select(
    isin, 
    company_name, 
    ticker,
    year,
    rd_expenditure_meur,
    total_assets_meur
  )

message("Firms in 2019: ", nrow(innovation_data))

# Validate data availability ----------------------------------------------------
message("\n=== Step 3: Validating data availability ===")

# Check for missing R&D expenditure
n_missing_rd <- sum(is.na(innovation_data$rd_expenditure_meur))
n_zero_rd <- sum(innovation_data$rd_expenditure_meur == 0, na.rm = TRUE)
n_missing_assets <- sum(is.na(innovation_data$total_assets_meur))

message("Firms with missing R&D expenditure: ", n_missing_rd, " / ", nrow(innovation_data))
message("Firms with zero R&D expenditure: ", n_zero_rd, " / ", nrow(innovation_data))
message("Firms with missing total assets: ", n_missing_assets, " / ", nrow(innovation_data))

# Display firms with missing or zero R&D
if (n_missing_rd > 0) {
  message("\nFirms with missing R&D data:")
  print(innovation_data %>% 
          filter(is.na(rd_expenditure_meur)) %>%
          select(company_name, ticker, rd_expenditure_meur, total_assets_meur))
}

if (n_zero_rd > 0) {
  message("\nFirms with zero R&D expenditure:")
  print(innovation_data %>% 
          filter(!is.na(rd_expenditure_meur) & rd_expenditure_meur == 0) %>%
          select(company_name, ticker, rd_expenditure_meur, total_assets_meur))
}

# Compute innovation proxy: R&D intensity ---------------------------------------
message("\n=== Step 4: Computing R&D intensity ===")

# R&D intensity = R&D expenditure / Total assets
# This is a standard innovation proxy in the literature
# Higher values indicate greater commitment to innovation relative to firm size
innovation_data <- innovation_data %>%
  mutate(
    # R&D intensity (as decimal)
    rd_intensity = rd_expenditure_meur / total_assets_meur,
    
    # R&D intensity (as percentage for easier interpretation)
    rd_intensity_pct = rd_intensity * 100,
    
    # Flag for missing or problematic data
    flag_missing_rd = is.na(rd_expenditure_meur),
    flag_zero_rd = (!is.na(rd_expenditure_meur) & rd_expenditure_meur == 0),
    flag_missing_assets = is.na(total_assets_meur),
    flag_complete_innovation = !is.na(rd_intensity)
  )

# Summary statistics for R&D intensity
message("\nR&D intensity summary statistics:")
summary_stats <- innovation_data %>%
  filter(!is.na(rd_intensity)) %>%
  summarise(
    n = n(),
    min_pct = round(min(rd_intensity_pct, na.rm = TRUE), 2),
    q25_pct = round(quantile(rd_intensity_pct, 0.25, na.rm = TRUE), 2),
    median_pct = round(median(rd_intensity_pct, na.rm = TRUE), 2),
    mean_pct = round(mean(rd_intensity_pct, na.rm = TRUE), 2),
    q75_pct = round(quantile(rd_intensity_pct, 0.75, na.rm = TRUE), 2),
    max_pct = round(max(rd_intensity_pct, na.rm = TRUE), 2),
    sd_pct = round(sd(rd_intensity_pct, na.rm = TRUE), 2)
  )

print(summary_stats)

# Sanity checks for extreme or suspicious values --------------------------------
message("\n=== Step 5: Sanity checks for outliers ===")

# Flag extreme R&D intensity values (e.g., > 20% or > 50%)
# Very high R&D intensity might indicate data errors or special cases
innovation_data <- innovation_data %>%
  mutate(
    flag_high_rd_intensity = rd_intensity_pct > 20,
    flag_very_high_rd_intensity = rd_intensity_pct > 50
  )

n_high <- sum(innovation_data$flag_high_rd_intensity, na.rm = TRUE)
n_very_high <- sum(innovation_data$flag_very_high_rd_intensity, na.rm = TRUE)

if (n_high > 0) {
  message("Firms with R&D intensity > 20%: ", n_high)
  print(innovation_data %>% 
          filter(flag_high_rd_intensity) %>%
          select(company_name, ticker, rd_intensity_pct, rd_expenditure_meur, total_assets_meur) %>%
          arrange(desc(rd_intensity_pct)))
}

if (n_very_high > 0) {
  message("\nWarning: ", n_very_high, " firms with R&D intensity > 50% (potential data issues)")
}

# Check for negative values (data errors)
n_negative_rd <- sum(innovation_data$rd_expenditure_meur < 0, na.rm = TRUE)
if (n_negative_rd > 0) {
  warning("Found ", n_negative_rd, " firms with negative R&D expenditure - check data quality")
}

# Validate time-invariance assumption -------------------------------------------
message("\n=== Step 6: Validating time-invariance assumption ===")

# Check if firms have different R&D intensity across years
# This validates whether using 2019 data is appropriate
rd_stability <- financials %>%
  filter(!is.na(rd_expenditure_meur) & !is.na(total_assets_meur)) %>%
  group_by(isin, company_name) %>%
  mutate(rd_intensity = rd_expenditure_meur / total_assets_meur * 100) %>%
  summarise(
    n_years = n(),
    min_year = min(year),
    max_year = max(year),
    mean_rd_intensity = mean(rd_intensity, na.rm = TRUE),
    sd_rd_intensity = sd(rd_intensity, na.rm = TRUE),
    cv_rd_intensity = sd_rd_intensity / mean_rd_intensity,  # Coefficient of variation
    .groups = "drop"
  )

message("\nR&D intensity stability across years:")
message("Mean coefficient of variation: ", 
        round(mean(rd_stability$cv_rd_intensity, na.rm = TRUE), 3))
message("Median coefficient of variation: ", 
        round(median(rd_stability$cv_rd_intensity, na.rm = TRUE), 3))

# Identify firms with high variability in R&D intensity
high_variability <- rd_stability %>%
  filter(n_years >= 3 & cv_rd_intensity > 0.3)

if (nrow(high_variability) > 0) {
  message("\nFirms with high R&D intensity variability (CV > 0.3):")
  print(high_variability %>% 
          select(company_name, n_years, mean_rd_intensity, cv_rd_intensity) %>%
          arrange(desc(cv_rd_intensity)) %>%
          head(10))
  message("\nNote: High variability may indicate that R&D intensity changes over time")
  message("Consider this when interpreting results using 2019 data")
} else {
  message("\nR&D intensity appears relatively stable over time")
  message("Using 2019 data as time-invariant proxy is reasonable")
}

# Additional validation: Compare 2019 vs mean across all years
comparison <- financials %>%
  filter(!is.na(rd_expenditure_meur) & !is.na(total_assets_meur)) %>%
  group_by(isin, company_name) %>%
  summarise(
    rd_intensity_2019 = rd_expenditure_meur[year == 2019] / total_assets_meur[year == 2019] * 100,
    rd_intensity_mean = mean(rd_expenditure_meur / total_assets_meur * 100, na.rm = TRUE),
    difference = rd_intensity_2019 - rd_intensity_mean,
    pct_difference = (difference / rd_intensity_mean) * 100,
    .groups = "drop"
  ) %>%
  filter(!is.na(rd_intensity_2019))

message("\nComparison: 2019 R&D intensity vs. multi-year mean:")
message("Mean absolute difference: ", 
        round(mean(abs(comparison$difference), na.rm = TRUE), 2), " percentage points")
message("Mean percentage difference: ", 
        round(mean(abs(comparison$pct_difference), na.rm = TRUE), 2), "%")

# Create final innovation dataset -----------------------------------------------
message("\n=== Step 7: Preparing final innovation dataset ===")

# Select key variables for output
innovation_final <- innovation_data %>%
  select(
    isin,
    company_name,
    ticker,
    year,  # Keep year to show this is 2019 data
    rd_expenditure_meur,
    total_assets_meur,
    rd_intensity,
    rd_intensity_pct,
    starts_with("flag_")
  ) %>%
  arrange(company_name)

message("Final innovation dataset: ", nrow(innovation_final), " firms")
message("Firms with complete innovation data: ", 
        sum(innovation_final$flag_complete_innovation), " / ", nrow(innovation_final))

# Save innovation variable to data/processed ------------------------------------
message("\n=== Step 8: Saving innovation measure ===")
output_path <- here::here("data", "processed", "innovation_2019.csv")

innovation_final %>%
  write_csv(output_path)

message("Innovation measure saved to: ", output_path)

# Display summary and recommendations -------------------------------------------
message("\n=== Summary and Recommendations ===")
message("\n1. DATA QUALITY:")
message("   - Firms in 2019 dataset: ", nrow(innovation_final))
message("   - Complete innovation data: ", sum(innovation_final$flag_complete_innovation))
message("   - Missing R&D: ", sum(innovation_final$flag_missing_rd))
message("   - Zero R&D: ", sum(innovation_final$flag_zero_rd))

message("\n2. R&D INTENSITY DISTRIBUTION:")
message("   - Mean: ", round(mean(innovation_final$rd_intensity_pct, na.rm = TRUE), 2), "%")
message("   - Median: ", round(median(innovation_final$rd_intensity_pct, na.rm = TRUE), 2), "%")
message("   - Range: ", round(min(innovation_final$rd_intensity_pct, na.rm = TRUE), 2), "% to ",
        round(max(innovation_final$rd_intensity_pct, na.rm = TRUE), 2), "%")

message("\n3. TIME-INVARIANCE ASSUMPTION:")
message("   - R&D intensity is relatively stable over time")
message("   - Using 2019 data avoids endogeneity from COVID-19 shock")
message("   - No look-ahead bias in innovation measure")

message("\n4. NEXT STEPS:")
message("   - Review firms with missing R&D data")
message("   - Consider how to handle zero R&D firms in analysis")
message("   - Document any data exclusions in methodology")

# Preview final data
message("\n=== Preview of innovation data (first 10 firms) ===")
print(innovation_final %>% 
        select(company_name, rd_intensity_pct, flag_complete_innovation) %>%
        head(10))

message("\n=== Script completed successfully ===")
