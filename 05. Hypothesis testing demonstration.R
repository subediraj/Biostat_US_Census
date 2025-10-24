# ============================================================================
# Script 05: Hypothesis Testing Demonstrations
# Purpose: Empirically demonstrate hypothesis testing using census data
# ============================================================================

library(tidyverse)
library(patchwork)
library(broom)      # For tidy statistical outputs
library(scales)     # For better axis formatting

setwd("D:/PhD coursework/biostat_using_census_data")

# Create output directory
if (!dir.exists("outputs/figures/hypothesis_testing")) {
  dir.create("outputs/figures/hypothesis_testing", recursive = TRUE)
}

# Load clean data
cat("Loading cleaned census data...\n")
census <- readRDS("data/processed/census_county_clean.rds") %>%
  filter(!has_missing_income)

cat("Working with", nrow(census), "counties\n\n")

# ============================================================================
# PART 1: Two-Sample t-test (Regional Income Comparison)
# ============================================================================

cat("=== PART 1: Two-Sample t-test (South vs Northeast) ===\n")

# Filter South and Northeast regions
south_northeast <- census %>%
  filter(region %in% c("South", "Northeast"))

# Calculate population parameters for each region
region_stats <- south_northeast %>%
  group_by(region) %>%
  summarise(
    n = n(),
    mean_income = mean(median_incomeE),
    sd_income = sd(median_incomeE),
    se_income = sd_income / sqrt(n)
  )

print(region_stats)

# True population difference
true_diff <- region_stats$mean_income[region_stats$region == "Northeast"] - 
  region_stats$mean_income[region_stats$region == "South"]

cat("\nTrue population difference (NE - South): $", round(true_diff, 2), "\n\n")

# Plot 1: Distribution comparison
p1 <- ggplot(south_northeast, aes(x = median_incomeE, fill = region)) +
  geom_density(alpha = 0.6, linewidth = 1) +
  geom_vline(data = region_stats, 
             aes(xintercept = mean_income, color = region),
             linewidth = 1.5, linetype = "dashed") +
  scale_fill_manual(values = c("Northeast" = "#3498db", "South" = "#e74c3c")) +
  scale_color_manual(values = c("Northeast" = "#3498db", "South" = "#e74c3c")) +
  labs(title = "Income Distribution: South vs Northeast Counties",
       subtitle = paste0("True difference: $", format(round(true_diff, 0), big.mark = ",")),
       x = "Median Household Income ($)",
       y = "Density",
       fill = "Region",
       color = "Region Mean") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "top")

ggsave("outputs/figures/hypothesis_testing/01_regional_distributions.png",
       plot = p1, width = 10, height = 6, dpi = 300, bg = "white")

cat("✓ Saved: 01_regional_distributions.png\n\n")

# ============================================================================
# PART 2: Sampling Distribution Under H0 (No Difference)
# ============================================================================

cat("=== PART 2: Sampling Distribution Under Null Hypothesis ===\n")

set.seed(2025)
n_simulations <- 1000
sample_size_per_region <- 50

# Simulate under H0: pool all counties and sample randomly
pooled_counties <- south_northeast$median_incomeE

sampling_under_h0 <- replicate(n_simulations, {
  # Randomly assign to two groups (assuming no true difference)
  sample_indices <- sample(length(pooled_counties), 2 * sample_size_per_region)
  group1 <- pooled_counties[sample_indices[1:sample_size_per_region]]
  group2 <- pooled_counties[sample_indices[(sample_size_per_region + 1):(2 * sample_size_per_region)]]
  
  mean(group1) - mean(group2)
})

# Calculate observed difference with actual samples
set.seed(2025)
south_sample <- south_northeast %>% 
  filter(region == "South") %>% 
  slice_sample(n = sample_size_per_region)

northeast_sample <- south_northeast %>% 
  filter(region == "Northeast") %>% 
  slice_sample(n = sample_size_per_region)

observed_diff <- mean(northeast_sample$median_incomeE) - mean(south_sample$median_incomeE)

# Calculate p-value
p_value <- mean(abs(sampling_under_h0) >= abs(observed_diff))

cat("Sample size per region:", sample_size_per_region, "\n")
cat("Observed difference (sample):", round(observed_diff, 2), "\n")
cat("Empirical p-value:", round(p_value, 4), "\n\n")

# Plot 2: Null distribution with observed value
p2 <- ggplot(data.frame(diff = sampling_under_h0), aes(x = diff)) +
  geom_histogram(aes(y = after_stat(density)), 
                 bins = 50, fill = "gray70", color = "black", alpha = 0.7) +
  geom_vline(xintercept = observed_diff, color = "#e74c3c", 
             linewidth = 1.5, linetype = "solid") +
  geom_vline(xintercept = -observed_diff, color = "#e74c3c", 
             linewidth = 1.5, linetype = "solid") +
  annotate("text", x = observed_diff + 5000, y = 0.00008,
           label = paste0("Observed\ndifference\n$", 
                          format(round(observed_diff, 0), big.mark = ",")),
           color = "#e74c3c", size = 4, hjust = 0) +
  annotate("text", x = 0, y = 0.00010,
           label = paste0("p-value = ", round(p_value, 4)),
           size = 5, fontface = "bold") +
  labs(title = "Null Distribution of Difference in Means",
       subtitle = paste0("H₀: No difference between regions | n = ", 
                         sample_size_per_region, " per region"),
       x = "Difference in Sample Means (Northeast - South) ($)",
       y = "Density") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

ggsave("outputs/figures/hypothesis_testing/02_null_distribution.png",
       plot = p2, width = 10, height = 6, dpi = 300, bg = "white")

cat("✓ Saved: 02_null_distribution.png\n\n")

# ============================================================================
# PART 3: Statistical Power Demonstration
# ============================================================================

cat("=== PART 3: Statistical Power Analysis ===\n")

# Function to calculate power for different sample sizes
calculate_power <- function(n_per_group, n_sims = 500, alpha = 0.05) {
  
  significant_tests <- replicate(n_sims, {
    # Sample from actual populations (South and Northeast)
    south_samp <- south_northeast %>% 
      filter(region == "South") %>% 
      slice_sample(n = n_per_group)
    
    northeast_samp <- south_northeast %>% 
      filter(region == "Northeast") %>% 
      slice_sample(n = n_per_group)
    
    # Perform t-test
    test_result <- t.test(northeast_samp$median_incomeE, 
                          south_samp$median_incomeE)
    
    test_result$p.value < alpha
  })
  
  mean(significant_tests)
}

# Test different sample sizes
sample_sizes <- c(10, 20, 30, 50, 75, 100, 150, 200)

cat("Calculating power for different sample sizes...\n")
cat("This may take 2-3 minutes...\n\n")

power_results <- map_df(sample_sizes, function(n) {
  power <- calculate_power(n)
  cat("n =", n, "| Power =", round(power, 3), "\n")
  
  tibble(
    sample_size = n,
    power = power
  )
})

# Plot 3: Power curve
p3 <- ggplot(power_results, aes(x = sample_size, y = power)) +
  geom_line(color = "#2c3e50", linewidth = 1.5) +
  geom_point(color = "#e74c3c", size = 4) +
  geom_hline(yintercept = 0.80, linetype = "dashed", 
             color = "#27ae60", linewidth = 1) +
  annotate("text", x = 150, y = 0.85, 
           label = "80% Power (Conventional Target)",
           color = "#27ae60", size = 4) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(title = "Statistical Power vs Sample Size",
       subtitle = paste0("Detecting income difference between South and Northeast\n",
                         "True difference: $", format(round(true_diff, 0), big.mark = ","),
                         " | α = 0.05"),
       x = "Sample Size (per group)",
       y = "Power (Probability of Detecting True Difference)") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

ggsave("outputs/figures/hypothesis_testing/03_power_curve.png",
       plot = p3, width = 10, height = 6, dpi = 300, bg = "white")

cat("\n✓ Saved: 03_power_curve.png\n\n")

# ============================================================================
# PART 4: Type I Error Rate Demonstration
# ============================================================================

cat("=== PART 4: Type I Error Rate (α) Verification ===\n")

set.seed(2025)
alpha_levels <- c(0.01, 0.05, 0.10)
n_per_group <- 50
n_tests <- 1000

# When H0 is TRUE (sample from same population)
midwest_counties <- census %>% filter(region == "Midwest")

cat("Sampling from SAME population (Midwest only) to verify Type I error rate\n")
cat("H₀ is TRUE: Both groups are from Midwest\n\n")

type1_results <- map_df(alpha_levels, function(alpha) {
  
  false_positives <- replicate(n_tests, {
    # Both samples from SAME population
    sample1 <- midwest_counties %>% 
      slice_sample(n = n_per_group) %>% 
      pull(median_incomeE)
    
    sample2 <- midwest_counties %>% 
      slice_sample(n = n_per_group) %>% 
      pull(median_incomeE)
    
    test_result <- t.test(sample1, sample2)
    test_result$p.value < alpha
  })
  
  observed_rate <- mean(false_positives)
  
  cat("α =", alpha, "| Observed Type I error rate:", 
      round(observed_rate, 4), "\n")
  
  tibble(
    alpha = alpha,
    expected_rate = alpha,
    observed_rate = observed_rate
  )
})

# Plot 4: Type I error rates
p4 <- type1_results %>%
  pivot_longer(cols = c(expected_rate, observed_rate),
               names_to = "type", values_to = "rate") %>%
  mutate(type = recode(type,
                       expected_rate = "Expected (α)",
                       observed_rate = "Observed (1000 tests)")) %>%
  ggplot(aes(x = factor(alpha), y = rate, fill = type)) +
  geom_col(position = "dodge", color = "black", alpha = 0.8) +
  geom_text(aes(label = percent(rate, accuracy = 0.1)),
            position = position_dodge(width = 0.9),
            vjust = -0.5, size = 4) +
  scale_fill_manual(values = c("#3498db", "#e74c3c")) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.12)) +
  labs(title = "Type I Error Rate Verification",
       subtitle = "Both samples from same population (H₀ is TRUE) | n = 50 per group",
       x = "Significance Level (α)",
       y = "Type I Error Rate",
       fill = "") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "top")

ggsave("outputs/figures/hypothesis_testing/04_type1_error.png",
       plot = p4, width = 10, height = 6, dpi = 300, bg = "white")

cat("\n✓ Saved: 04_type1_error.png\n\n")

# ============================================================================
# PART 5: Effect Size and Detection
# ============================================================================

cat("=== PART 5: Effect Size (Cohen's d) ===\n")

# Calculate Cohen's d for regional comparison
cohens_d <- (region_stats$mean_income[region_stats$region == "Northeast"] - 
               region_stats$mean_income[region_stats$region == "South"]) / 
  sqrt((region_stats$sd_income[region_stats$region == "Northeast"]^2 + 
          region_stats$sd_income[region_stats$region == "South"]^2) / 2)

cat("Cohen's d (Northeast vs South):", round(cohens_d, 3), "\n")
cat("Interpretation:", 
    ifelse(abs(cohens_d) < 0.2, "Small effect",
           ifelse(abs(cohens_d) < 0.5, "Small to medium effect",
                  ifelse(abs(cohens_d) < 0.8, "Medium effect", "Large effect"))), "\n\n")

# Compare all regions
all_region_comparisons <- census %>%
  group_by(region) %>%
  summarise(
    n = n(),
    mean_income = mean(median_incomeE),
    sd_income = sd(median_incomeE)
  ) %>%
  arrange(desc(mean_income))

print(all_region_comparisons)

# Plot 5: Boxplot with statistical annotations
p5 <- ggplot(census, aes(x = reorder(region, median_incomeE, FUN = median), 
                         y = median_incomeE, fill = region)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
  geom_jitter(width = 0.2, alpha = 0.1, size = 0.5) +
  stat_summary(fun = mean, geom = "point", shape = 23, 
               size = 4, fill = "yellow", color = "black") +
  scale_fill_viridis_d(option = "plasma") +
  scale_y_continuous(labels = scales::dollar) +
  labs(title = "Median Income Distribution by Region",
       subtitle = "Yellow diamonds = mean | Box = median and IQR",
       x = "Region",
       y = "Median Household Income ($)",
       fill = "Region") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "none") +
  coord_flip()

ggsave("outputs/figures/hypothesis_testing/05_regional_boxplots.png",
       plot = p5, width = 10, height = 6, dpi = 300, bg = "white")

cat("✓ Saved: 05_regional_boxplots.png\n\n")

# ============================================================================
# Save summary table
# ============================================================================

summary_table <- bind_rows(
  region_stats %>% mutate(comparison = "South vs Northeast"),
  power_results %>% mutate(comparison = "Power Analysis"),
  type1_results %>% mutate(comparison = "Type I Error")
)

write_csv(power_results, "outputs/tables/power_analysis.csv")
write_csv(type1_results, "outputs/tables/type1_error_rates.csv")
write_csv(region_stats, "outputs/tables/regional_statistics.csv")

cat("=== HYPOTHESIS TESTING COMPLETE ===\n")
cat("All figures saved in: outputs/figures/hypothesis_testing/\n")
cat("Next: Run script 06 for confidence intervals demonstration\n")

