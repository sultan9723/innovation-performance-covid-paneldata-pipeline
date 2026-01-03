# ==============================================================================
# Script: Econometric Analysis - Innovation and Firm Performance During COVID-19
# Purpose: Estimate relationship between innovation and performance during pandemic
# Author: Research Team
# Date: 2026-01-03
# ==============================================================================

# Load required libraries -------------------------------------------------------
library(tidyverse)    # For data manipulation
library(here)         # For reproducible file paths
library(fixest)       # For fast fixed effects estimation with clustered SE
library(modelsummary) # For publication-quality regression tables
library(kableExtra)   # For enhanced table formatting

# Load final panel dataset ------------------------------------------------------
message("\n=== Step 1: Loading panel dataset ===")
panel <- read_csv(
  here::here("data", "processed", "panel_final.csv"),
  show_col_types = FALSE
)

message("Panel structure:")
message("  - Total observations: ", nrow(panel))
message("  - Unique firms: ", n_distinct(panel$isin))
message("  - Years: ", paste(sort(unique(panel$year)), collapse = ", "))
message("  - Analysis-ready observations: ", sum(panel$flag_analysis_ready))

# Filter to analysis-ready observations -----------------------------------------
message("\n=== Step 2: Preparing analysis sample ===")

# Use only observations with complete data for all key variables
analysis_data <- panel %>%
  filter(flag_analysis_ready == TRUE)

message("Analysis sample size: ", nrow(analysis_data), " observations")
message("  - Firms: ", n_distinct(analysis_data$isin))
message("  - Firm-years: ", nrow(analysis_data))

# Check panel balance in analysis sample
balance_check <- analysis_data %>%
  group_by(isin) %>%
  summarise(n_years = n(), .groups = "drop")

message("  - Balanced panel: ", 
        ifelse(all(balance_check$n_years == 3), "YES", "NO"))

# Descriptive statistics for key variables --------------------------------------
message("\n=== Step 3: Descriptive statistics ===")

desc_stats <- analysis_data %>%
  summarise(
    n = n(),
    across(
      c(roa_pct, roe_pct, rd_intensity_pct, firm_size, leverage_pct),
      list(
        mean = ~round(mean(., na.rm = TRUE), 2),
        sd = ~round(sd(., na.rm = TRUE), 2),
        min = ~round(min(., na.rm = TRUE), 2),
        median = ~round(median(., na.rm = TRUE), 2),
        max = ~round(max(., na.rm = TRUE), 2)
      ),
      .names = "{.col}_{.fn}"
    )
  )

message("\nDescriptive Statistics:")
message("ROA (%):")
message("  Mean = ", desc_stats$roa_pct_mean, ", SD = ", desc_stats$roa_pct_sd,
        ", Range = [", desc_stats$roa_pct_min, ", ", desc_stats$roa_pct_max, "]")
message("ROE (%):")
message("  Mean = ", desc_stats$roe_pct_mean, ", SD = ", desc_stats$roe_pct_sd,
        ", Range = [", desc_stats$roe_pct_min, ", ", desc_stats$roe_pct_max, "]")
message("R&D Intensity (%):")
message("  Mean = ", desc_stats$rd_intensity_pct_mean, ", SD = ", desc_stats$rd_intensity_pct_sd,
        ", Range = [", desc_stats$rd_intensity_pct_min, ", ", desc_stats$rd_intensity_pct_max, "]")
message("Firm Size (log assets):")
message("  Mean = ", desc_stats$firm_size_mean, ", SD = ", desc_stats$firm_size_sd,
        ", Range = [", desc_stats$firm_size_min, ", ", desc_stats$firm_size_max, "]")
message("Leverage (%):")
message("  Mean = ", desc_stats$leverage_pct_mean, ", SD = ", desc_stats$leverage_pct_sd,
        ", Range = [", desc_stats$leverage_pct_min, ", ", desc_stats$leverage_pct_max, "]")

# Estimate regressions ----------------------------------------------------------
message("\n=== Step 4: Estimating regression models ===")

# Model 1: OLS - ROA on R&D Intensity (no controls, no FE)
# Basic relationship between innovation and performance
model1_roa <- feols(
  roa_pct ~ rd_intensity_pct,
  data = analysis_data,
  cluster = ~isin  # Cluster standard errors at firm level
)

# Model 2: OLS - ROA on R&D Intensity with controls (no FE)
# Add firm size and leverage controls
model2_roa <- feols(
  roa_pct ~ rd_intensity_pct + firm_size + leverage_pct,
  data = analysis_data,
  cluster = ~isin
)

# Model 3: Fixed Effects - ROA on R&D Intensity with year FE
# Control for time-invariant firm heterogeneity and year effects
# Note: R&D intensity is time-invariant (from 2019), so coefficient identifies
# cross-sectional variation, not within-firm variation
model3_roa <- feols(
  roa_pct ~ rd_intensity_pct + firm_size + leverage_pct | factor(year),
  data = analysis_data,
  cluster = ~isin
)

# Model 4: Firm Fixed Effects - ROA with year FE
# Control for all time-invariant firm characteristics
# R&D intensity drops out due to being time-invariant within firms
model4_roa <- feols(
  roa_pct ~ firm_size + leverage_pct | isin + factor(year),
  data = analysis_data,
  cluster = ~isin
)

message("ROA models estimated:")
message("  Model 1: OLS (no controls)")
message("  Model 2: OLS (with controls)")
message("  Model 3: Year FE (with controls)")
message("  Model 4: Firm + Year FE (with controls)")

# Model 5-8: Same specifications for ROE ----------------------------------------
message("\n=== Step 5: Estimating ROE models ===")

# Model 5: OLS - ROE on R&D Intensity (no controls, no FE)
model5_roe <- feols(
  roe_pct ~ rd_intensity_pct,
  data = analysis_data,
  cluster = ~isin
)

# Model 6: OLS - ROE on R&D Intensity with controls (no FE)
model6_roe <- feols(
  roe_pct ~ rd_intensity_pct + firm_size + leverage_pct,
  data = analysis_data,
  cluster = ~isin
)

# Model 7: Fixed Effects - ROE on R&D Intensity with year FE
model7_roe <- feols(
  roe_pct ~ rd_intensity_pct + firm_size + leverage_pct | factor(year),
  data = analysis_data,
  cluster = ~isin
)

# Model 8: Firm Fixed Effects - ROE with year FE
model8_roe <- feols(
  roe_pct ~ firm_size + leverage_pct | isin + factor(year),
  data = analysis_data,
  cluster = ~isin
)

message("ROE models estimated:")
message("  Model 5: OLS (no controls)")
message("  Model 6: OLS (with controls)")
message("  Model 7: Year FE (with controls)")
message("  Model 8: Firm + Year FE (with controls)")

# Display regression results ----------------------------------------------------
message("\n=== Step 6: Displaying regression results ===")

message("\n--- ROA MODELS ---")
etable(model1_roa, model2_roa, model3_roa, model4_roa,
       title = "Innovation and ROA During COVID-19",
       headers = c("(1) OLS", "(2) OLS", "(3) Year FE", "(4) Firm+Year FE"))

message("\n--- ROE MODELS ---")
etable(model5_roe, model6_roe, model7_roe, model8_roe,
       title = "Innovation and ROE During COVID-19",
       headers = c("(5) OLS", "(6) OLS", "(7) Year FE", "(8) Firm+Year FE"))

# Export regression tables ------------------------------------------------------
message("\n=== Step 7: Exporting regression tables ===")

# Create output directory
output_dir <- here::here("output", "tables")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
message("Output directory: ", output_dir)

# Create model lists for export
models_roa <- list(
  "(1) OLS" = model1_roa,
  "(2) OLS + Controls" = model2_roa,
  "(3) Year FE" = model3_roa,
  "(4) Firm + Year FE" = model4_roa
)

models_roe <- list(
  "(5) OLS" = model5_roe,
  "(6) OLS + Controls" = model6_roe,
  "(7) Year FE" = model7_roe,
  "(8) Firm + Year FE" = model8_roe
)

# Export ROA table in LaTeX format (for thesis)
message("\nExporting ROA table (LaTeX)...")
etable(
  model1_roa, model2_roa, model3_roa, model4_roa,
  title = "Innovation and Return on Assets (ROA) During COVID-19",
  headers = c("(1) OLS", "(2) OLS + Controls", "(3) Year FE", "(4) Firm + Year FE"),
  dict = c(
    rd_intensity_pct = "R\\&D Intensity (\\%)",
    firm_size = "Firm Size (log assets)",
    leverage_pct = "Leverage (\\%)"
  ),
  file = file.path(output_dir, "table_roa_models.tex"),
  replace = TRUE,
  notes = c(
    "Dependent variable: Return on Assets (ROA) in percent.",
    "R\\&D Intensity measured as R\\&D expenditure/total assets in 2019 (pre-COVID).",
    "Robust standard errors clustered at firm level in parentheses.",
    "*** p<0.01, ** p<0.05, * p<0.1"
  )
)
message("Saved: table_roa_models.tex")

# Export ROE table in LaTeX format
message("\nExporting ROE table (LaTeX)...")
etable(
  model5_roe, model6_roe, model7_roe, model8_roe,
  title = "Innovation and Return on Equity (ROE) During COVID-19",
  headers = c("(5) OLS", "(6) OLS + Controls", "(7) Year FE", "(8) Firm + Year FE"),
  dict = c(
    rd_intensity_pct = "R\\&D Intensity (\\%)",
    firm_size = "Firm Size (log assets)",
    leverage_pct = "Leverage (\\%)"
  ),
  file = file.path(output_dir, "table_roe_models.tex"),
  replace = TRUE,
  notes = c(
    "Dependent variable: Return on Equity (ROE) in percent.",
    "R\\&D Intensity measured as R\\&D expenditure/total assets in 2019 (pre-COVID).",
    "Robust standard errors clustered at firm level in parentheses.",
    "*** p<0.01, ** p<0.05, * p<0.1"
  )
)
message("Saved: table_roe_models.tex")

# Export combined table using modelsummary (alternative format)
message("\nExporting combined table (modelsummary format)...")

# ROA models with modelsummary
modelsummary(
  models_roa,
  output = file.path(output_dir, "table_roa_modelsummary.tex"),
  stars = c('*' = .1, '**' = .05, '***' = .01),
  coef_rename = c(
    "rd_intensity_pct" = "R\\&D Intensity (\\%)",
    "firm_size" = "Firm Size (log assets)",
    "leverage_pct" = "Leverage (\\%)"
  ),
  gof_map = c("nobs", "r.squared", "adj.r.squared", "FE: isin", "FE: factor(year)"),
  title = "Innovation and ROA During COVID-19 (2020-2022)",
  notes = c(
    "Dependent variable: Return on Assets (ROA) in percent.",
    "Robust standard errors clustered at firm level in parentheses.",
    "R\\&D Intensity measured in 2019 (pre-COVID baseline)."
  )
)
message("Saved: table_roa_modelsummary.tex")

# ROE models with modelsummary
modelsummary(
  models_roe,
  output = file.path(output_dir, "table_roe_modelsummary.tex"),
  stars = c('*' = .1, '**' = .05, '***' = .01),
  coef_rename = c(
    "rd_intensity_pct" = "R\\&D Intensity (\\%)",
    "firm_size" = "Firm Size (log assets)",
    "leverage_pct" = "Leverage (\\%)"
  ),
  gof_map = c("nobs", "r.squared", "adj.r.squared", "FE: isin", "FE: factor(year)"),
  title = "Innovation and ROE During COVID-19 (2020-2022)",
  notes = c(
    "Dependent variable: Return on Equity (ROE) in percent.",
    "Robust standard errors clustered at firm level in parentheses.",
    "R\\&D Intensity measured in 2019 (pre-COVID baseline)."
  )
)
message("Saved: table_roe_modelsummary.tex")

# Export tables in HTML format (for preview/presentation)
message("\nExporting HTML tables...")

modelsummary(
  models_roa,
  output = file.path(output_dir, "table_roa_models.html"),
  stars = c('*' = .1, '**' = .05, '***' = .01),
  coef_rename = c(
    "rd_intensity_pct" = "R&D Intensity (%)",
    "firm_size" = "Firm Size (log assets)",
    "leverage_pct" = "Leverage (%)"
  ),
  title = "Innovation and ROA During COVID-19 (2020-2022)"
)
message("Saved: table_roa_models.html")

modelsummary(
  models_roe,
  output = file.path(output_dir, "table_roe_models.html"),
  stars = c('*' = .1, '**' = .05, '***' = .01),
  coef_rename = c(
    "rd_intensity_pct" = "R&D Intensity (%)",
    "firm_size" = "Firm Size (log assets)",
    "leverage_pct" = "Leverage (%)"
  ),
  title = "Innovation and ROE During COVID-19 (2020-2022)"
)
message("Saved: table_roe_models.html")

# Export coefficient estimates to CSV (for additional analysis)
message("\nExporting coefficient estimates to CSV...")

# Extract coefficients and standard errors
coef_roa <- tibble(
  variable = names(coef(model2_roa)),
  model1_coef = c(coef(model1_roa), NA, NA)[1:length(coef(model2_roa))],
  model1_se = c(se(model1_roa), NA, NA)[1:length(coef(model2_roa))],
  model2_coef = coef(model2_roa),
  model2_se = se(model2_roa),
  model3_coef = coef(model3_roa),
  model3_se = se(model3_roa)
)

write_csv(
  coef_roa,
  file.path(output_dir, "coefficients_roa.csv")
)
message("Saved: coefficients_roa.csv")

coef_roe <- tibble(
  variable = names(coef(model6_roe)),
  model5_coef = c(coef(model5_roe), NA, NA)[1:length(coef(model6_roe))],
  model5_se = c(se(model5_roe), NA, NA)[1:length(coef(model6_roe))],
  model6_coef = coef(model6_roe),
  model6_se = se(model6_roe),
  model7_coef = coef(model7_roe),
  model7_se = se(model7_roe)
)

write_csv(
  coef_roe,
  file.path(output_dir, "coefficients_roe.csv")
)
message("Saved: coefficients_roe.csv")

# Generate summary statistics table for thesis ---------------------------------
message("\n=== Step 8: Generating summary statistics table ===")

# Create comprehensive summary statistics table
summary_stats <- analysis_data %>%
  select(roa_pct, roe_pct, rd_intensity_pct, firm_size, leverage_pct,
         revenue_meur, total_assets_meur, net_income_meur) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "value"
  ) %>%
  group_by(variable) %>%
  summarise(
    N = sum(!is.na(value)),
    Mean = round(mean(value, na.rm = TRUE), 2),
    SD = round(sd(value, na.rm = TRUE), 2),
    Min = round(min(value, na.rm = TRUE), 2),
    Median = round(median(value, na.rm = TRUE), 2),
    Max = round(max(value, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  mutate(
    variable = case_when(
      variable == "roa_pct" ~ "ROA (%)",
      variable == "roe_pct" ~ "ROE (%)",
      variable == "rd_intensity_pct" ~ "R&D Intensity (%)",
      variable == "firm_size" ~ "Firm Size (log assets)",
      variable == "leverage_pct" ~ "Leverage (%)",
      variable == "revenue_meur" ~ "Revenue (million EUR)",
      variable == "total_assets_meur" ~ "Total Assets (million EUR)",
      variable == "net_income_meur" ~ "Net Income (million EUR)",
      TRUE ~ variable
    )
  )

# Export summary statistics table
write_csv(
  summary_stats,
  file.path(output_dir, "summary_statistics.csv")
)
message("Saved: summary_statistics.csv")

# Export as LaTeX table
kbl(summary_stats,
    format = "latex",
    booktabs = TRUE,
    caption = "Summary Statistics: German Firms During COVID-19 (2020-2022)",
    label = "tab:summary_stats") %>%
  kable_styling(latex_options = c("hold_position")) %>%
  save_kable(file.path(output_dir, "summary_statistics.tex"))
message("Saved: summary_statistics.tex")

# Save model objects for later use ---------------------------------------------
message("\n=== Step 9: Saving model objects ===")

model_list <- list(
  model1_roa = model1_roa,
  model2_roa = model2_roa,
  model3_roa = model3_roa,
  model4_roa = model4_roa,
  model5_roe = model5_roe,
  model6_roe = model6_roe,
  model7_roe = model7_roe,
  model8_roe = model8_roe
)

saveRDS(
  model_list,
  file.path(output_dir, "regression_models.rds")
)
message("Saved: regression_models.rds")

# Generate interpretation notes -------------------------------------------------
message("\n=== Final Summary and Interpretation ===")

message("\n1. MODELS ESTIMATED:")
message("   ROA Models (1-4): Outcome = Return on Assets (%)")
message("   ROE Models (5-8): Outcome = Return on Equity (%)")

message("\n2. SPECIFICATIONS:")
message("   - Models 1 & 5: Simple OLS (innovation only)")
message("   - Models 2 & 6: OLS with controls (size, leverage)")
message("   - Models 3 & 7: Year fixed effects + controls")
message("   - Models 4 & 8: Firm + Year fixed effects + controls")

message("\n3. STANDARD ERRORS:")
message("   - Clustered at firm level (accounts for within-firm correlation)")
message("   - Robust to heteroskedasticity")

message("\n4. KEY NOTES:")
message("   - R&D Intensity is time-invariant (measured in 2019)")
message("   - Models 4 & 8 (firm FE) absorb R&D intensity")
message("   - Year FE control for common time shocks (COVID waves, policy changes)")
message("   - Sample period: 2020-2022 (COVID-19 pandemic)")

message("\n5. OUTPUT FILES (in output/tables/):")
message("   LaTeX tables (for thesis):")
message("     - table_roa_models.tex")
message("     - table_roe_models.tex")
message("     - table_roa_modelsummary.tex")
message("     - table_roe_modelsummary.tex")
message("     - summary_statistics.tex")
message("   HTML tables (for preview):")
message("     - table_roa_models.html")
message("     - table_roe_models.html")
message("   CSV files (for analysis):")
message("     - coefficients_roa.csv")
message("     - coefficients_roe.csv")
message("     - summary_statistics.csv")
message("   Model objects:")
message("     - regression_models.rds")

message("\n6. NEXT STEPS:")
message("   - Review HTML tables for initial interpretation")
message("   - Include LaTeX tables in thesis manuscript")
message("   - Consider robustness checks (e.g., winsorizing outliers)")
message("   - Test for industry effects if industry data available")
message("   - Examine heterogeneous effects by firm size or sector")

message("\n=== Script completed successfully ===")
