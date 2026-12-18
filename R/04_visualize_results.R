# ==============================================================================
# 04_visualize_results.R
# Generates publication-grade ggplot2 charts for design balance, HB parameter
# recovery, individual-level preference heterogeneity, and MCMC convergence.
# ==============================================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(ggrepel) # geom_text_repel() to prevent overlapping attribute labels
library(arrow)

source("R/00_config.R")
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)

attributes_df <- read_parquet("data/raw/attributes.parquet")
design_df <- read_parquet("data/raw/experimental_design.parquet")
df_true_betas <- read_parquet("data/processed/simulated_respondents_true_betas.parquet")
hb_results_df <- read_parquet("data/processed/hb_individual_utilities.parquet")
mu_draws_df <- read_parquet("data/processed/hb_mu_draws.parquet")

k_tela <- CONFIG$k_per_task
burn_iter <- floor(CONFIG$mcmc_R * CONFIG$mcmc_burn_pct)

# Plot 1: Experimental Design Positional Balance Audit
p1 <- design_df %>%
  count(attr_code, position) %>%
  ggplot(aes(x = factor(position), y = reorder(attr_code, desc(attr_code)), fill = n)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = n), color = "white", fontface = "bold", size = 3.5) +
  scale_fill_viridis_c(option = "mako", begin = 0.25, end = 0.75) +
  labs(
    title = "MaxDiff Experimental Design: Positional Balance Audit",
    subtitle = sprintf("Appearances per screen position across %d versions (%d tasks x %d items)",
                       CONFIG$n_versions, CONFIG$n_tasks, k_tela),
    x = "Screen Position",
    y = "Attribute Code",
    fill = "Count"
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid = element_blank())

ggsave("outputs/figures/01_design_balance_audit.png", p1, width = 8, height = 6, dpi = 300)

# Plot 2: HB Aggregate Parameter Recovery vs. Ground Truth
recovery_df <- tibble(
  attr_code = attributes_df$attr_code,
  attr_label = attributes_df$attr_label,
  true_mean = colMeans(df_true_betas[, -1]),
  hb_mean = colMeans(hb_results_df[, -(1:2)])
)

p2 <- ggplot(recovery_df, aes(x = true_mean, y = hb_mean)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(color = "#1f78b4", size = 3.5) +
  geom_text_repel(aes(label = attr_code), size = 3.5, max.overlaps = 15) +
  labs(
    title = sprintf("Hierarchical Bayes Parameter Recovery (N = %s)", format(CONFIG$n_respondents, big.mark = ",")),
    subtitle = sprintf("Zero-Centered Utilities | Pearson r = %.4f", cor(recovery_df$true_mean, recovery_df$hb_mean)),
    x = "True Population Mean Utility (Zero-Centered)",
    y = "Estimated HB Mean Utility (Zero-Centered)"
  ) +
  theme_minimal(base_size = 12)

ggsave("outputs/figures/02_hb_parameter_recovery.png", p2, width = 8, height = 6, dpi = 300)

# Plot 3: Individual-Level Rescaled Scores (0-100 Scale) Distribution
hb_mat <- as.matrix(hb_results_df[, -(1:2)])
scores_100 <- exp(hb_mat) / (exp(hb_mat) + (k_tela - 1))
scores_100 <- sweep(scores_100, 1, rowSums(scores_100), "/") * 100

scores_long <- as_tibble(scores_100) %>%
  pivot_longer(everything(), names_to = "attr_code", values_to = "score") %>%
  left_join(attributes_df, by = "attr_code") %>%
  mutate(attr_display = paste(attr_code, "-", attr_label))

p3 <- ggplot(scores_long, aes(x = score, y = reorder(attr_display, score, FUN = median))) +
  geom_boxplot(fill = "#2b8cbe", alpha = 0.75, outlier.alpha = 0.2, outlier.size = 0.8) +
  labs(
    title = "MaxDiff Preference Shares (Sawtooth 0-100 Rescaled Scores)",
    subtitle = sprintf("Individual-level HB probability scores across N = %s synthetic respondents",
                       format(CONFIG$n_respondents, big.mark = ",")),
    x = "Rescaled Preference Score (Sums to 100 per Respondent)",
    y = NULL
  ) +
  theme_minimal(base_size = 12)

ggsave("outputs/figures/03_rescaled_scores_distribution.png", p3, width = 10, height = 6.5, dpi = 300)

# Plot 4: HB-MNL Convergence Traceplot (Alpha Draws)
mu_draws_long <- mu_draws_df %>%
  pivot_longer(-iteration, names_to = "attr_code", values_to = "mu_est")

p4 <- ggplot(mu_draws_long, aes(x = iteration, y = mu_est, color = attr_code)) +
  geom_line(alpha = 0.75, linewidth = 0.45) +
  geom_vline(xintercept = burn_iter, linetype = "dashed", color = "gray30") +
  annotate("text", x = burn_iter + (CONFIG$mcmc_R * 0.02), y = max(mu_draws_long$mu_est),
           label = "Burn-in end", hjust = 0, size = 3) +
  labs(
    title = "HB-MNL Convergence Diagnostic: Population Mean Draws (Traceplot)",
    subtitle = sprintf("MCMC alpha draws across %s iterations (keep = %d; first %s discarded as burn-in)",
                       format(CONFIG$mcmc_R, big.mark = ","), CONFIG$mcmc_keep, format(burn_iter, big.mark = ",")),
    x = "MCMC Iteration",
    y = "Estimated Mean Utility (Logit Scale)",
    color = "Attribute"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "right")

ggsave("outputs/figures/04_hb_convergence_traceplot.png", p4, width = 10, height = 5.5, dpi = 300)
