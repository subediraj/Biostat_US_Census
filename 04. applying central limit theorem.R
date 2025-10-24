# ============================================================================
# Script 04: Central Limit Theorem (CLT) Demonstration
# Purpose: Empirically demonstrate CLT using census data as known population
# ============================================================================

library(tidyverse)
library(patchwork)  # For combining plots
library(viridis)    # For color palettes

setwd("D:/PhD coursework/biostat_using_census_data")

# Create output directory if it doesn't exist
if (!dir.exists("outputs/figures/clt")) {
  dir.create("outputs/figures/clt", recursive = TRUE)
}

# Load clean data
cat("Loading cleaned census data...\n")
census <- readRDS("data/processed/census_county_clean.rds")

# Remove counties with missing median income for this analysis
census_complete <- census %>% 
  filter(!has_missing_income)

cat("Working with", nrow(census_complete), "counties (complete cases)\n\n")

# ============================================================================
# PART 1: Visualize the Population Distribution
# ============================================================================

cat("=== PART 1: Population Distribution ===\n")

# Calculate population parameters
pop_mean <- mean(census_complete$median_incomeE)
pop_sd <- sd(census_complete$median_incomeE)
pop_n <- nrow(census_complete)

cat("Population Parameters (Median Income):\n")
cat("  Mean (μ):", round(pop_mean, 2), "\n")
cat("  SD (σ):", round(pop_sd, 2), "\n")
cat("  N:", pop_n, "\n\n")

# Plot 1: Population distribution
p1 <- ggplot(census_complete, aes(x = median_incomeE)) +
  geom_histogram(aes(y = after_stat(density)), 
                 bins = 50, fill = "#3498db", alpha = 0.7, color = "black") +
  geom_density(color = "red", linewidth = 1.2) +
  geom_vline(xintercept = pop_mean, color = "darkgreen", 
             linewidth = 1.5, linetype = "dashed") +
  annotate("text", x = pop_mean + 15000, y = 0.000025, 
           label = paste0("Population Mean\nμ = $", 
                          format(round(pop_mean, 0), big.mark = ",")),
           color = "darkgreen", size = 4, hjust = 0) +
  labs(title = "Population Distribution of Median County Income",
       subtitle = paste0("All US Counties (N = ", pop_n, ")"),
       x = "Median Household Income ($)",
       y = "Density") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", size = 15))

ggsave("outputs/figures/clt/01_population_distribution.png", 
       plot = p1, width = 10, height = 6, dpi = 300, bg = "white")

cat("✓ Saved: 01_population_distribution.png\n\n")

# ============================================================================
# PART 2: Single Samples of Different Sizes
# ============================================================================

cat("=== PART 2: Single Samples (Different Sizes) ===\n")

set.seed(2025)  # For reproducibility

sample_sizes <- c(5, 10, 30, 100)
sample_data_list <- list()

for (n in sample_sizes) {
  sample_data <- census_complete %>%
    slice_sample(n = n) %>%
    mutate(sample_size = paste0("n = ", n))
  
  sample_data_list[[paste0("n", n)]] <- sample_data
  
  cat("Sample n =", n, "| Mean:", 
      round(mean(sample_data$median_incomeE), 2), "\n")
}

# Combine all samples
all_samples <- bind_rows(sample_data_list)

# Plot 2: Compare single samples of different sizes
p2 <- ggplot(all_samples, aes(x = median_incomeE)) +
  geom_histogram(bins = 15, fill = "#e74c3c", alpha = 0.7, color = "black") +
  geom_vline(xintercept = pop_mean, color = "darkgreen", 
             linewidth = 1, linetype = "dashed") +
  facet_wrap(~sample_size, scales = "free_y", ncol = 2) +
  labs(title = "Single Random Samples of Different Sizes",
       subtitle = "Green dashed line = True population mean",
       x = "Median Household Income ($)",
       y = "Count") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

ggsave("outputs/figures/clt/02_single_samples.png", 
       plot = p2, width = 10, height = 8, dpi = 300, bg = "white")

cat("\n✓ Saved: 02_single_samples.png\n\n")

# ============================================================================
# PART 3: CLT - Sampling Distribution of the Mean
# ============================================================================

cat("=== PART 3: Central Limit Theorem Demonstration ===\n")

set.seed(2025)

# Number of repeated samples
n_simulations <- 1000
sample_sizes_clt <- c(5, 10, 30, 100)

# Function to perform repeated sampling
perform_sampling <- function(data, n, n_sims) {
  replicate(n_sims, {
    sample_data <- data %>% slice_sample(n = n)
    mean(sample_data$median_incomeE)
  })
}

# Collect sampling distributions
sampling_distributions <- map_df(sample_sizes_clt, function(n) {
  sample_means <- perform_sampling(census_complete, n, n_simulations)
  
  # Theoretical SE = σ / sqrt(n)
  theoretical_se <- pop_sd / sqrt(n)
  empirical_se <- sd(sample_means)
  
  cat("n =", n, "\n")
  cat("  Theoretical SE:", round(theoretical_se, 2), "\n")
  cat("  Empirical SE:", round(empirical_se, 2), "\n")
  cat("  Mean of sample means:", round(mean(sample_means), 2), "\n\n")
  
  tibble(
    sample_mean = sample_means,
    sample_size = paste0("n = ", n),
    n = n,
    theoretical_se = theoretical_se
  )
})

# Plot 3: Sampling distributions
p3 <- ggplot(sampling_distributions, aes(x = sample_mean)) +
  geom_histogram(aes(y = after_stat(density)), 
                 bins = 40, fill = "#9b59b6", alpha = 0.7, color = "black") +
  geom_vline(xintercept = pop_mean, color = "darkgreen", 
             linewidth = 1, linetype = "dashed") +
  # Add theoretical normal curve
  stat_function(
    fun = dnorm,
    args = list(mean = pop_mean, 
                sd = sampling_distributions$theoretical_se[1]),
    color = "red", linewidth = 1.2, linetype = "solid"
  ) +
  facet_wrap(~sample_size, scales = "free_y", ncol = 2) +
  labs(title = "Sampling Distribution of the Mean (1,000 samples each)",
       subtitle = "Red curve = Theoretical Normal Distribution | Green line = True population mean",
       x = "Sample Mean of Median Income ($)",
       y = "Density") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

ggsave("outputs/figures/clt/03_sampling_distributions.png", 
       plot = p3, width = 12, height = 10, dpi = 300, bg = "white")

cat("✓ Saved: 03_sampling_distributions.png\n\n")

# ============================================================================
# PART 4: Standard Error Comparison (Theory vs Empirical)
# ============================================================================

cat("=== PART 4: Standard Error Verification ===\n")

se_comparison <- sampling_distributions %>%
  group_by(sample_size, n) %>%
  summarise(
    theoretical_se = first(theoretical_se),
    empirical_se = sd(sample_mean),
    mean_of_means = mean(sample_mean),
    .groups = "drop"
  )

print(se_comparison)

# Plot 4: SE comparison
p4 <- se_comparison %>%
  pivot_longer(cols = c(theoretical_se, empirical_se), 
               names_to = "type", values_to = "se") %>%
  mutate(type = recode(type, 
                       theoretical_se = "Theoretical (σ/√n)",
                       empirical_se = "Empirical (from 1000 samples)")) %>%
  ggplot(aes(x = factor(n), y = se, fill = type)) +
  geom_col(position = "dodge", color = "black", alpha = 0.8) +
  geom_text(aes(label = round(se, 1)), 
            position = position_dodge(width = 0.9), 
            vjust = -0.5, size = 4) +
  scale_fill_manual(values = c("#3498db", "#e74c3c")) +
  labs(title = "Standard Error: Theory vs. Empirical",
       subtitle = "SE decreases as √n increases",
       x = "Sample Size (n)",
       y = "Standard Error ($)",
       fill = "") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "top")

ggsave("outputs/figures/clt/04_se_comparison.png", 
       plot = p4, width = 10, height = 6, dpi = 300, bg = "white")

cat("\n✓ Saved: 04_se_comparison.png\n\n")

# ============================================================================
# PART 5: Convergence to Normality (Q-Q Plots)
# ============================================================================

cat("=== PART 5: Assessing Normality (Q-Q Plots) ===\n")

p5 <- ggplot(sampling_distributions, aes(sample = sample_mean)) +
  stat_qq(color = "#2ecc71", alpha = 0.5) +
  stat_qq_line(color = "red", linewidth = 1) +
  facet_wrap(~sample_size, scales = "free", ncol = 2) +
  labs(title = "Q-Q Plots: Testing Normality of Sampling Distributions",
       subtitle = "Points should follow red line if normally distributed",
       x = "Theoretical Quantiles",
       y = "Sample Quantiles") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

ggsave("outputs/figures/clt/05_qq_plots.png", 
       plot = p5, width = 10, height = 8, dpi = 300, bg = "white")

cat("✓ Saved: 05_qq_plots.png\n\n")

# ============================================================================
# Save results table
# ============================================================================

write_csv(se_comparison, "outputs/tables/clt_se_comparison.csv")

cat("=== CLT DEMONSTRATION COMPLETE ===\n")
cat("All figures saved in: outputs/figures/clt/\n")
cat("Next: Run script 05 for hypothesis testing demonstrations\n")

