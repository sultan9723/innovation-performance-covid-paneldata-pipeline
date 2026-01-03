# ==============================================================================
# Script: Build Balanced Panel Dataset
# Purpose: Merge firm, financial, and innovation data into balanced panel
# Author: Research Team
# Date: 2026-01-03
# ==============================================================================

# Load required libraries -------------------------------------------------------
library(tidyverse)    # For data manipulation and cleaning
library(here)         # For reproducible file paths

# Load cleaned firm list --------------------------------------------------------
message("\n=== Step 1: Loading cleaned firm list ===")
firms <- read_csv(
  here::here("data", "processed", "firms_clean.csv"),
  show_col_types = FALSE
)
message("Loaded ", nrow(firms), " firms from cleaned firm list")

# Load financial performance data -----------------------------------------------
message("\n=== Step 2: Loading financial performance data ===")
financials <- read_csv(
  here::here("data", "processed", "financials_clean.csv"),
  show_col_types = FALSE
)
message("Loaded ", nrow(financials), " firm-year observations")
message("Years available: ", paste(unique(financials$year), collapse = ", "))

# Load innovation data (2019 pre-COVID) -----------------------------------------
message("\n=== Step 3: Loading innovation data (2019 baseline) ===")
innovation <- read_csv(
  here::here("data", "processed", "innovation_2019.csv"),
  show_col_types = FALSE
)
message("Loaded innovation data for ", nrow(innovation), " firms")

# Filter financial data to COVID period (2020-2022) ----------------------------
message("\n=== Step 4: Filtering to COVID period (2020-2022) ===")

panel <- financials %>%
  filter(year >= 2020 & year <= 2022)

message("Firm-year observations in 2020-2022: ", nrow(panel))

# Summarize panel structure before merging
panel_structure_pre <- panel %>%
  group_by(year) %>%
  summarise(
    n_firms = n_distinct(isin),
    .groups = "drop"
  )

message("\nPanel structure before ensuring balance:")
print(panel_structure_pre)

# Merge innovation data (time-invariant, from 2019) -----------------------------
message("\n=== Step 5: Merging innovation data ===")

# Select only the innovation measures from innovation dataset
# Drop the year column since it's always 2019 and we're applying it to 2020-2022
innovation_vars <- innovation %>%
  select(
    isin,
    rd_expenditure_meur,
    rd_intensity,
    rd_intensity_pct,
    flag_missing_rd,
    flag_zero_rd,
    flag_complete_innovation
  )

# Perform explicit left join to add innovation data to panel
panel <- panel %>%
  left_join(
    innovation_vars,
    by = "isin"
  )

message("Panel after merging innovation: ", nrow(panel), " observations")

# Check merge success
n_missing_innovation <- sum(is.na(panel$rd_intensity))
message("Observations with missing innovation data: ", n_missing_innovation, " / ", nrow(panel))

# Ensure balanced panel: keep only firms with complete data across all years ---
message("\n=== Step 6: Ensuring panel balance ===")

# Identify firms that appear in all three years (2020, 2021, 2022)
firms_per_year <- panel %>%
  group_by(isin) %>%
  summarise(
    n_years = n(),
    years_present = paste(sort(unique(year)), collapse = ", "),
    has_all_years = n() == 3,
    .groups = "drop"
  )

# Count how many firms have complete years
n_complete_firms <- sum(firms_per_year$has_all_years)
n_incomplete_firms <- sum(!firms_per_year$has_all_years)

message("Firms with data in all 3 years (2020-2022): ", n_complete_firms)
message("Firms with incomplete years: ", n_incomplete_firms)

# Display firms with incomplete years
if (n_incomplete_firms > 0) {
  message("\nFirms with incomplete year coverage:")
  incomplete_firms <- firms_per_year %>%
    filter(!has_all_years) %>%
    left_join(firms %>% select(isin, company_name), by = "isin")
  
  print(incomplete_firms %>% select(company_name, n_years, years_present))
}

# Keep only firms with complete data across all three years
balanced_firms <- firms_per_year %>%
  filter(has_all_years) %>%
  pull(isin)

panel_balanced <- panel %>%
  filter(isin %in% balanced_firms)

message("\nBalanced panel observations: ", nrow(panel_balanced))
message("Expected observations: ", n_complete_firms, " firms × 3 years = ", n_complete_firms * 3)

# Verify balance
if (nrow(panel_balanced) == n_complete_firms * 3) {
  message("✓ Panel is perfectly balanced")
} else {
  warning("⚠ Panel balance check failed - unexpected number of observations")
}

# Create control variables: firm size and leverage -----------------------------
message("\n=== Step 7: Creating control variables ===")

panel_balanced <- panel_balanced %>%
  mutate(
    # Firm size: Natural log of total assets
    # Log transformation reduces skewness and makes interpretation as elasticity
    firm_size = log(total_assets_meur),
    
    # Leverage: Total liabilities / Total assets
    # Measures financial risk and capital structure
    leverage = total_liabilities_meur / total_assets_meur,
    
    # Leverage as percentage for easier interpretation
    leverage_pct = leverage * 100,
    
    # Create flags for control variable quality
    flag_missing_size = is.na(firm_size),
    flag_missing_leverage = is.na(leverage),
    flag_extreme_leverage = leverage > 1 | leverage < 0  # Leverage outside [0,1]
  )

# Report control variable statistics
message("\nControl variable summary:")
message("Firm Size (log total assets):")
print(summary(panel_balanced$firm_size))

message("\nLeverage (%):")
print(summary(panel_balanced$leverage_pct))

# Check for data quality issues in control variables
n_missing_size <- sum(panel_balanced$flag_missing_size)
n_missing_leverage <- sum(panel_balanced$flag_missing_leverage)
n_extreme_leverage <- sum(panel_balanced$flag_extreme_leverage, na.rm = TRUE)

if (n_missing_size > 0) {
  warning("Missing firm size: ", n_missing_size, " observations")
}
if (n_missing_leverage > 0) {
  warning("Missing leverage: ", n_missing_leverage, " observations")
}
if (n_extreme_leverage > 0) {
  message("Note: ", n_extreme_leverage, " observations with leverage > 100% (common for distressed firms)")
}

# Additional validation: check for complete data in key variables --------------
message("\n=== Step 8: Validating data completeness ===")

# Define key variables that must be present for analysis
key_vars <- c("roa_pct", "roe_pct", "rd_intensity_pct", "firm_size", "leverage")

# Check completeness for each variable
completeness_check <- panel_balanced %>%
  summarise(
    n_total = n(),
    n_complete_roa = sum(!is.na(roa_pct)),
    n_complete_roe = sum(!is.na(roe_pct)),
    n_complete_innovation = sum(!is.na(rd_intensity_pct)),
    n_complete_size = sum(!is.na(firm_size)),
    n_complete_leverage = sum(!is.na(leverage)),
    pct_complete_roa = round(n_complete_roa / n_total * 100, 2),
    pct_complete_roe = round(n_complete_roe / n_total * 100, 2),
    pct_complete_innovation = round(n_complete_innovation / n_total * 100, 2),
    pct_complete_size = round(n_complete_size / n_total * 100, 2),
    pct_complete_leverage = round(n_complete_leverage / n_total * 100, 2)
  )

message("\nData completeness by variable:")
print(completeness_check)

# Create a comprehensive completeness flag
panel_balanced <- panel_balanced %>%
  mutate(
    # Flag for observations with all key variables present
    flag_analysis_ready = !is.na(roa_pct) & 
                          !is.na(roe_pct) & 
                          !is.na(rd_intensity_pct) & 
                          !is.na(firm_size) & 
                          !is.na(leverage)
  )

n_analysis_ready <- sum(panel_balanced$flag_analysis_ready)
message("\nObservations ready for analysis: ", 
        n_analysis_ready, " / ", nrow(panel_balanced),
        " (", round(n_analysis_ready / nrow(panel_balanced) * 100, 2), "%)")

# Validate panel balance by year -----------------------------------------------
message("\n=== Step 9: Validating panel balance by year ===")

panel_balance_check <- panel_balanced %>%
  group_by(year) %>%
  summarise(
    n_firms = n(),
    n_unique_firms = n_distinct(isin),
    n_complete = sum(flag_analysis_ready),
    pct_complete = round(n_complete / n() * 100, 2),
    avg_roa = round(mean(roa_pct, na.rm = TRUE), 2),
    avg_roe = round(mean(roe_pct, na.rm = TRUE), 2),
    avg_rd_intensity = round(mean(rd_intensity_pct, na.rm = TRUE), 2),
    .groups = "drop"
  )

message("\nPanel balance check by year:")
print(panel_balance_check)

# Verify that each year has the same number of firms (balanced panel)
if (length(unique(panel_balance_check$n_firms)) == 1) {
  message("✓ Panel is balanced across years (same number of firms each year)")
} else {
  warning("⚠ Panel is NOT balanced - different number of firms across years")
}

# Prepare final dataset with clear variable ordering ---------------------------
message("\n=== Step 10: Preparing final dataset ===")

panel_final <- panel_balanced %>%
  select(
    # Identifiers
    isin, company_name, ticker, year,
    
    # Outcome variables (performance measures)
    roa, roa_pct, roe, roe_pct,
    
    # Key explanatory variable (innovation)
    rd_intensity, rd_intensity_pct,
    
    # Control variables
    firm_size, leverage, leverage_pct,
    
    # Financial data (for reference and additional analysis)
    revenue_meur, net_income_meur, total_assets_meur, total_equity_meur,
    total_liabilities_meur, rd_expenditure_meur,
    
    # Data quality flags
    flag_analysis_ready,
    flag_complete_financials,
    flag_complete_innovation,
    flag_missing_size,
    flag_missing_leverage,
    flag_extreme_leverage,
    
    # Other flags
    starts_with("flag_")
  ) %>%
  arrange(isin, year)

# Save final panel dataset ------------------------------------------------------
message("\n=== Step 11: Saving final panel dataset ===")
output_path <- here::here("data", "processed", "panel_final.csv")

panel_final %>%
  write_csv(output_path)

message("Final panel dataset saved to: ", output_path)
message("Total observations: ", nrow(panel_final))
message("Total firms: ", n_distinct(panel_final$isin))
message("Years covered: ", paste(sort(unique(panel_final$year)), collapse = ", "))

# Generate comprehensive summary report -----------------------------------------
message("\n=== Final Summary Report ===")

# Panel structure
message("\n1. PANEL STRUCTURE:")
message("   - Firms: ", n_distinct(panel_final$isin))
message("   - Years: ", paste(sort(unique(panel_final$year)), collapse = ", "))
message("   - Total observations: ", nrow(panel_final))
message("   - Expected (if balanced): ", n_distinct(panel_final$isin), " × 3 = ", n_distinct(panel_final$isin) * 3)
message("   - Panel type: ", ifelse(nrow(panel_final) == n_distinct(panel_final$isin) * 3, "BALANCED", "UNBALANCED"))

# Data completeness
message("\n2. DATA COMPLETENESS:")
message("   - Analysis-ready observations: ", n_analysis_ready, " (", 
        round(n_analysis_ready / nrow(panel_final) * 100, 2), "%)")
message("   - Complete performance data (ROA/ROE): ", sum(!is.na(panel_final$roa_pct) & !is.na(panel_final$roe_pct)))
message("   - Complete innovation data: ", sum(!is.na(panel_final$rd_intensity_pct)))
message("   - Complete control variables: ", sum(!is.na(panel_final$firm_size) & !is.na(panel_final$leverage)))

# Descriptive statistics
message("\n3. DESCRIPTIVE STATISTICS (across all years):")

desc_stats <- panel_final %>%
  summarise(
    across(
      c(roa_pct, roe_pct, rd_intensity_pct, firm_size, leverage_pct),
      list(
        mean = ~round(mean(., na.rm = TRUE), 2),
        sd = ~round(sd(., na.rm = TRUE), 2),
        min = ~round(min(., na.rm = TRUE), 2),
        max = ~round(max(., na.rm = TRUE), 2)
      ),
      .names = "{.col}_{.fn}"
    )
  )

message("   ROA: mean = ", desc_stats$roa_pct_mean, "%, sd = ", desc_stats$roa_pct_sd, "%")
message("   ROE: mean = ", desc_stats$roe_pct_mean, "%, sd = ", desc_stats$roe_pct_sd, "%")
message("   R&D Intensity: mean = ", desc_stats$rd_intensity_pct_mean, "%, sd = ", desc_stats$rd_intensity_pct_sd, "%")
message("   Firm Size (log assets): mean = ", desc_stats$firm_size_mean, ", sd = ", desc_stats$firm_size_sd)
message("   Leverage: mean = ", desc_stats$leverage_pct_mean, "%, sd = ", desc_stats$leverage_pct_sd, "%")

# Year-over-year comparison
message("\n4. YEAR-OVER-YEAR COMPARISON:")
yoy_stats <- panel_final %>%
  group_by(year) %>%
  summarise(
    n = n(),
    avg_roa = round(mean(roa_pct, na.rm = TRUE), 2),
    avg_roe = round(mean(roe_pct, na.rm = TRUE), 2),
    .groups = "drop"
  )

for (i in 1:nrow(yoy_stats)) {
  message("   ", yoy_stats$year[i], ": n=", yoy_stats$n[i], 
          ", ROA=", yoy_stats$avg_roa[i], "%, ROE=", yoy_stats$avg_roe[i], "%")
}

# Data quality notes
message("\n5. DATA QUALITY NOTES:")
if (n_incomplete_firms > 0) {
  message("   - ", n_incomplete_firms, " firms excluded due to incomplete year coverage")
}
if (sum(panel_final$flag_missing_rd, na.rm = TRUE) > 0) {
  message("   - ", sum(panel_final$flag_missing_rd, na.rm = TRUE), " observations with missing R&D data")
}
if (sum(panel_final$flag_zero_rd, na.rm = TRUE) > 0) {
  message("   - ", sum(panel_final$flag_zero_rd, na.rm = TRUE), " observations with zero R&D expenditure")
}
if (sum(panel_final$flag_extreme_leverage, na.rm = TRUE) > 0) {
  message("   - ", sum(panel_final$flag_extreme_leverage, na.rm = TRUE), " observations with leverage > 100%")
}

# Recommendations
message("\n6. RECOMMENDATIONS FOR ANALYSIS:")
message("   - Use panel_final.csv for econometric analysis")
message("   - Consider robust standard errors clustered by firm")
message("   - Filter using flag_analysis_ready for complete cases")
message("   - Control for firm size and leverage in regressions")
message("   - R&D intensity (2019) is time-invariant during COVID period (2020-2022)")

# Preview final dataset
message("\n=== Preview of final panel (first 15 observations) ===")
print(panel_final %>% 
        select(company_name, year, roa_pct, roe_pct, rd_intensity_pct, firm_size, leverage_pct, flag_analysis_ready) %>%
        head(15))

message("\n=== Script completed successfully ===")
