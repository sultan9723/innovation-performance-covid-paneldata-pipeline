# ==============================================================================
# Script: Generate Publication-Quality Figures
# Purpose: Create figures illustrating innovation and performance during COVID-19
# Author: Research Team
# Date: 2026-01-03
# ==============================================================================

# Load required libraries -------------------------------------------------------
library(tidyverse)    # For data manipulation and ggplot2
library(here)         # For reproducible file paths
library(scales)       # For better axis formatting
library(patchwork)    # For combining multiple plots

# Load final panel dataset ------------------------------------------------------
message("\n=== Step 1: Loading panel dataset ===")
panel <- read_csv(
  here::here("data", "processed", "panel_final.csv"),
  show_col_types = FALSE
)

message("Panel loaded: ", nrow(panel), " observations")

# Filter to analysis-ready observations
panel <- panel %>%
  filter(flag_analysis_ready == TRUE)

message("Analysis-ready observations: ", nrow(panel))

# Define publication-quality theme ----------------------------------------------
message("\n=== Step 2: Setting up publication theme ===")

# Create consistent theme for all plots
# Black-and-white friendly, suitable for thesis publication
theme_publication <- function() {
  theme_minimal() +
    theme(
      # Text elements
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray30"),
      axis.title = element_text(size = 12, face = "bold"),
      axis.text = element_text(size = 10, color = "black"),
      
      # Legend
      legend.title = element_text(size = 11, face = "bold"),
      legend.text = element_text(size = 10),
      legend.position = "bottom",
      
      # Grid and background
      panel.grid.major = element_line(color = "gray85", linewidth = 0.3),
      panel.grid.minor = element_blank(),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      
      # Margins
      plot.margin = margin(10, 10, 10, 10)
    )
}

# Set theme globally
theme_set(theme_publication())

# Create output directory -------------------------------------------------------
message("\n=== Step 3: Creating output directory ===")
output_dir <- here::here("output", "figures")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
message("Output directory: ", output_dir)

# Create innovation quartiles ---------------------------------------------------
message("\n=== Step 4: Creating innovation quartiles ===")

# Calculate quartiles based on R&D intensity (using 2019 baseline)
panel <- panel %>%
  mutate(
    innovation_quartile = ntile(rd_intensity_pct, 4),
    innovation_quartile_label = case_when(
      innovation_quartile == 1 ~ "Q1 (Low)",
      innovation_quartile == 2 ~ "Q2 (Medium-Low)",
      innovation_quartile == 3 ~ "Q3 (Medium-High)",
      innovation_quartile == 4 ~ "Q4 (High)",
      TRUE ~ NA_character_
    )
  )

# Report quartile breakpoints
quartile_breaks <- panel %>%
  group_by(innovation_quartile) %>%
  summarise(
    min_rd = round(min(rd_intensity_pct), 2),
    max_rd = round(max(rd_intensity_pct), 2),
    .groups = "drop"
  )

message("Innovation quartile breakpoints (R&D intensity %):")
print(quartile_breaks)

# Figure 1: Average ROA by Innovation Quartiles --------------------------------
message("\n=== Step 5: Creating Figure 1 - ROA by Innovation Quartiles ===")

# Calculate average ROA by innovation quartile and year
roa_by_quartile <- panel %>%
  group_by(innovation_quartile_label, year) %>%
  summarise(
    mean_roa = mean(roa_pct, na.rm = TRUE),
    se_roa = sd(roa_pct, na.rm = TRUE) / sqrt(n()),
    n = n(),
    .groups = "drop"
  )

fig1 <- ggplot(roa_by_quartile, 
               aes(x = factor(year), y = mean_roa, 
                   group = innovation_quartile_label, 
                   linetype = innovation_quartile_label)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3, shape = 21, fill = "white", stroke = 1.5) +
  geom_errorbar(aes(ymin = mean_roa - 1.96*se_roa, 
                    ymax = mean_roa + 1.96*se_roa),
                width = 0.2, linewidth = 0.5) +
  scale_linetype_manual(
    values = c("solid", "dashed", "dotted", "dotdash"),
    name = "Innovation Quartile"
  ) +
  labs(
    title = "Firm Performance by Innovation Intensity During COVID-19",
    subtitle = "Average ROA across innovation quartiles (2020-2022)",
    x = "Year",
    y = "Return on Assets (%)",
    caption = "Note: Error bars show 95% confidence intervals. Innovation quartiles based on 2019 R&D intensity."
  ) +
  theme_publication() +
  theme(legend.position = "bottom")

# Save Figure 1
ggsave(
  filename = file.path(output_dir, "fig1_roa_by_innovation_quartile.pdf"),
  plot = fig1,
  width = 8, height = 6, units = "in"
)
ggsave(
  filename = file.path(output_dir, "fig1_roa_by_innovation_quartile.png"),
  plot = fig1,
  width = 8, height = 6, units = "in", dpi = 300
)
message("Saved: fig1_roa_by_innovation_quartile.pdf/.png")

# Figure 2: ROE by Innovation Quartiles ----------------------------------------
message("\n=== Step 6: Creating Figure 2 - ROE by Innovation Quartiles ===")

# Calculate average ROE by innovation quartile and year
roe_by_quartile <- panel %>%
  group_by(innovation_quartile_label, year) %>%
  summarise(
    mean_roe = mean(roe_pct, na.rm = TRUE),
    se_roe = sd(roe_pct, na.rm = TRUE) / sqrt(n()),
    n = n(),
    .groups = "drop"
  )

fig2 <- ggplot(roe_by_quartile, 
               aes(x = factor(year), y = mean_roe, 
                   group = innovation_quartile_label, 
                   linetype = innovation_quartile_label)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3, shape = 21, fill = "white", stroke = 1.5) +
  geom_errorbar(aes(ymin = mean_roe - 1.96*se_roe, 
                    ymax = mean_roe + 1.96*se_roe),
                width = 0.2, linewidth = 0.5) +
  scale_linetype_manual(
    values = c("solid", "dashed", "dotted", "dotdash"),
    name = "Innovation Quartile"
  ) +
  labs(
    title = "Firm Performance by Innovation Intensity During COVID-19",
    subtitle = "Average ROE across innovation quartiles (2020-2022)",
    x = "Year",
    y = "Return on Equity (%)",
    caption = "Note: Error bars show 95% confidence intervals. Innovation quartiles based on 2019 R&D intensity."
  ) +
  theme_publication() +
  theme(legend.position = "bottom")

# Save Figure 2
ggsave(
  filename = file.path(output_dir, "fig2_roe_by_innovation_quartile.pdf"),
  plot = fig2,
  width = 8, height = 6, units = "in"
)
ggsave(
  filename = file.path(output_dir, "fig2_roe_by_innovation_quartile.png"),
  plot = fig2,
  width = 8, height = 6, units = "in", dpi = 300
)
message("Saved: fig2_roe_by_innovation_quartile.pdf/.png")

# Figure 3: Firm Performance Trends (Overall) ----------------------------------
message("\n=== Step 7: Creating Figure 3 - Performance Trends ===")

# Calculate overall trends
performance_trends <- panel %>%
  group_by(year) %>%
  summarise(
    mean_roa = mean(roa_pct, na.rm = TRUE),
    se_roa = sd(roa_pct, na.rm = TRUE) / sqrt(n()),
    mean_roe = mean(roe_pct, na.rm = TRUE),
    se_roe = sd(roe_pct, na.rm = TRUE) / sqrt(n()),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = c(mean_roa, mean_roe),
    names_to = "metric",
    values_to = "value"
  ) %>%
  mutate(
    se = ifelse(metric == "mean_roa", se_roa, se_roe),
    metric_label = ifelse(metric == "mean_roa", "ROA", "ROE")
  )

fig3 <- ggplot(performance_trends, 
               aes(x = factor(year), y = value, 
                   group = metric_label, 
                   linetype = metric_label)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 4, shape = 21, fill = "white", stroke = 1.5) +
  geom_errorbar(aes(ymin = value - 1.96*se, 
                    ymax = value + 1.96*se),
                width = 0.15, linewidth = 0.6) +
  scale_linetype_manual(
    values = c("solid", "dashed"),
    name = "Performance Metric"
  ) +
  labs(
    title = "Average Firm Performance During COVID-19",
    subtitle = "German publicly listed firms (2020-2022)",
    x = "Year",
    y = "Performance (%)",
    caption = "Note: Error bars show 95% confidence intervals."
  ) +
  theme_publication() +
  theme(legend.position = "bottom")

# Save Figure 3
ggsave(
  filename = file.path(output_dir, "fig3_performance_trends.pdf"),
  plot = fig3,
  width = 8, height = 6, units = "in"
)
ggsave(
  filename = file.path(output_dir, "fig3_performance_trends.png"),
  plot = fig3,
  width = 8, height = 6, units = "in", dpi = 300
)
message("Saved: fig3_performance_trends.pdf/.png")

# Figure 4: Distribution of R&D Intensity --------------------------------------
message("\n=== Step 8: Creating Figure 4 - R&D Intensity Distribution ===")

# Get unique firm-level R&D intensity
rd_distribution <- panel %>%
  distinct(isin, rd_intensity_pct)

fig4 <- ggplot(rd_distribution, aes(x = rd_intensity_pct)) +
  geom_histogram(bins = 20, fill = "gray70", color = "black", linewidth = 0.5) +
  geom_vline(xintercept = median(rd_distribution$rd_intensity_pct),
             linetype = "dashed", linewidth = 1) +
  annotate("text", 
           x = median(rd_distribution$rd_intensity_pct) + 0.5,
           y = Inf,
           label = paste0("Median = ", round(median(rd_distribution$rd_intensity_pct), 2), "%"),
           vjust = 1.5, hjust = 0, size = 4) +
  labs(
    title = "Distribution of R&D Intensity",
    subtitle = "German publicly listed firms (2019 baseline)",
    x = "R&D Intensity (% of Total Assets)",
    y = "Number of Firms",
    caption = "Note: R&D intensity measured as R&D expenditure / total assets in 2019 (pre-COVID)."
  ) +
  theme_publication()

# Save Figure 4
ggsave(
  filename = file.path(output_dir, "fig4_rd_intensity_distribution.pdf"),
  plot = fig4,
  width = 8, height = 6, units = "in"
)
ggsave(
  filename = file.path(output_dir, "fig4_rd_intensity_distribution.png"),
  plot = fig4,
  width = 8, height = 6, units = "in", dpi = 300
)
message("Saved: fig4_rd_intensity_distribution.pdf/.png")

# Figure 5: Scatter plot - Innovation vs Performance ---------------------------
message("\n=== Step 9: Creating Figure 5 - Innovation vs Performance Scatter ===")

# Calculate average performance per firm across COVID period
firm_averages <- panel %>%
  group_by(isin, company_name, rd_intensity_pct) %>%
  summarise(
    avg_roa = mean(roa_pct, na.rm = TRUE),
    avg_roe = mean(roe_pct, na.rm = TRUE),
    .groups = "drop"
  )

fig5a <- ggplot(firm_averages, aes(x = rd_intensity_pct, y = avg_roa)) +
  geom_point(alpha = 0.6, size = 2) +
  geom_smooth(method = "lm", se = TRUE, color = "black", linetype = "dashed", linewidth = 1) +
  labs(
    title = "Innovation and ROA Performance",
    subtitle = "Average performance during COVID-19 period (2020-2022)",
    x = "R&D Intensity (%, 2019)",
    y = "Average ROA (%)",
    caption = "Note: Each point represents one firm. Line shows linear fit with 95% confidence band."
  ) +
  theme_publication()

fig5b <- ggplot(firm_averages, aes(x = rd_intensity_pct, y = avg_roe)) +
  geom_point(alpha = 0.6, size = 2) +
  geom_smooth(method = "lm", se = TRUE, color = "black", linetype = "dashed", linewidth = 1) +
  labs(
    title = "Innovation and ROE Performance",
    subtitle = "Average performance during COVID-19 period (2020-2022)",
    x = "R&D Intensity (%, 2019)",
    y = "Average ROE (%)",
    caption = "Note: Each point represents one firm. Line shows linear fit with 95% confidence band."
  ) +
  theme_publication()

# Save Figure 5a and 5b
ggsave(
  filename = file.path(output_dir, "fig5a_scatter_innovation_roa.pdf"),
  plot = fig5a,
  width = 8, height = 6, units = "in"
)
ggsave(
  filename = file.path(output_dir, "fig5a_scatter_innovation_roa.png"),
  plot = fig5a,
  width = 8, height = 6, units = "in", dpi = 300
)
message("Saved: fig5a_scatter_innovation_roa.pdf/.png")

ggsave(
  filename = file.path(output_dir, "fig5b_scatter_innovation_roe.pdf"),
  plot = fig5b,
  width = 8, height = 6, units = "in"
)
ggsave(
  filename = file.path(output_dir, "fig5b_scatter_innovation_roe.png"),
  plot = fig5b,
  width = 8, height = 6, units = "in", dpi = 300
)
message("Saved: fig5b_scatter_innovation_roe.pdf/.png")

# Figure 6: Combined panel plot ------------------------------------------------
message("\n=== Step 10: Creating Figure 6 - Combined Panel ===")

# Create a combined figure showing both ROA and ROE trends by quartile
fig6 <- (fig1 + fig2) + 
  plot_annotation(
    title = "Performance by Innovation Intensity During COVID-19",
    subtitle = "Comparison of ROA and ROE across innovation quartiles",
    caption = "Note: Innovation quartiles based on 2019 R&D intensity. Error bars show 95% confidence intervals.",
    theme = theme_publication()
  )

# Save Figure 6
ggsave(
  filename = file.path(output_dir, "fig6_combined_performance_quartiles.pdf"),
  plot = fig6,
  width = 14, height = 6, units = "in"
)
ggsave(
  filename = file.path(output_dir, "fig6_combined_performance_quartiles.png"),
  plot = fig6,
  width = 14, height = 6, units = "in", dpi = 300
)
message("Saved: fig6_combined_performance_quartiles.pdf/.png")

# Figure 7: Box plots by innovation quartile -----------------------------------
message("\n=== Step 11: Creating Figure 7 - Box plots ===")

fig7a <- ggplot(panel, aes(x = innovation_quartile_label, y = roa_pct)) +
  geom_boxplot(fill = "gray80", outlier.alpha = 0.3) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "black") +
  labs(
    title = "ROA Distribution by Innovation Quartile",
    subtitle = "All years combined (2020-2022)",
    x = "Innovation Quartile",
    y = "Return on Assets (%)",
    caption = "Note: Box shows IQR, diamond shows mean. Whiskers extend to 1.5×IQR."
  ) +
  theme_publication()

fig7b <- ggplot(panel, aes(x = innovation_quartile_label, y = roe_pct)) +
  geom_boxplot(fill = "gray80", outlier.alpha = 0.3) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "black") +
  labs(
    title = "ROE Distribution by Innovation Quartile",
    subtitle = "All years combined (2020-2022)",
    x = "Innovation Quartile",
    y = "Return on Equity (%)",
    caption = "Note: Box shows IQR, diamond shows mean. Whiskers extend to 1.5×IQR."
  ) +
  theme_publication()

# Save Figure 7
ggsave(
  filename = file.path(output_dir, "fig7a_boxplot_roa_quartiles.pdf"),
  plot = fig7a,
  width = 8, height = 6, units = "in"
)
ggsave(
  filename = file.path(output_dir, "fig7a_boxplot_roa_quartiles.png"),
  plot = fig7a,
  width = 8, height = 6, units = "in", dpi = 300
)
message("Saved: fig7a_boxplot_roa_quartiles.pdf/.png")

ggsave(
  filename = file.path(output_dir, "fig7b_boxplot_roe_quartiles.pdf"),
  plot = fig7b,
  width = 8, height = 6, units = "in"
)
ggsave(
  filename = file.path(output_dir, "fig7b_boxplot_roe_quartiles.png"),
  plot = fig7b,
  width = 8, height = 6, units = "in", dpi = 300
)
message("Saved: fig7b_boxplot_roe_quartiles.pdf/.png")

# Generate summary statistics for figures --------------------------------------
message("\n=== Step 12: Generating figure statistics ===")

# Statistics for quartile comparison
quartile_stats <- panel %>%
  group_by(innovation_quartile_label) %>%
  summarise(
    n_firms = n_distinct(isin),
    n_obs = n(),
    avg_rd_intensity = round(mean(rd_intensity_pct, na.rm = TRUE), 2),
    avg_roa = round(mean(roa_pct, na.rm = TRUE), 2),
    avg_roe = round(mean(roe_pct, na.rm = TRUE), 2),
    .groups = "drop"
  )

message("\nStatistics by Innovation Quartile:")
print(quartile_stats)

# Year-by-year statistics
year_stats <- panel %>%
  group_by(year) %>%
  summarise(
    n_firms = n_distinct(isin),
    avg_roa = round(mean(roa_pct, na.rm = TRUE), 2),
    sd_roa = round(sd(roa_pct, na.rm = TRUE), 2),
    avg_roe = round(mean(roe_pct, na.rm = TRUE), 2),
    sd_roe = round(sd(roe_pct, na.rm = TRUE), 2),
    .groups = "drop"
  )

message("\nStatistics by Year:")
print(year_stats)

# Save statistics to CSV
write_csv(
  quartile_stats,
  file.path(output_dir, "quartile_statistics.csv")
)
message("\nSaved: quartile_statistics.csv")

write_csv(
  year_stats,
  file.path(output_dir, "year_statistics.csv")
)
message("Saved: year_statistics.csv")

# Summary report ----------------------------------------------------------------
message("\n=== Summary of Generated Figures ===")
message("\nAll figures saved to: ", output_dir)
message("\nFigures generated (PDF and PNG formats):")
message("  1. fig1_roa_by_innovation_quartile - ROA trends by innovation quartile")
message("  2. fig2_roe_by_innovation_quartile - ROE trends by innovation quartile")
message("  3. fig3_performance_trends - Overall performance trends")
message("  4. fig4_rd_intensity_distribution - Distribution of R&D intensity")
message("  5. fig5a_scatter_innovation_roa - Scatter plot: Innovation vs ROA")
message("  6. fig5b_scatter_innovation_roe - Scatter plot: Innovation vs ROE")
message("  7. fig6_combined_performance_quartiles - Combined panel figure")
message("  8. fig7a_boxplot_roa_quartiles - Box plot: ROA by quartile")
message("  9. fig7b_boxplot_roe_quartiles - Box plot: ROE by quartile")

message("\nSupporting data:")
message("  - quartile_statistics.csv - Summary stats by innovation quartile")
message("  - year_statistics.csv - Summary stats by year")

message("\nFigure properties:")
message("  - Format: PDF (vector) and PNG (300 DPI raster)")
message("  - Theme: Publication-quality, black-and-white friendly")
message("  - Size: 8×6 inches (standard) or 14×6 inches (combined)")
message("  - All figures include clear titles, labels, and captions")

message("\nRecommended figures for thesis:")
message("  - Main text: fig1, fig3, fig5a (or fig5b)")
message("  - Appendix: fig2, fig4, fig6, fig7a, fig7b")

message("\n=== Script completed successfully ===")

source(here::here("scripts", "06_generate_figures.R"))
