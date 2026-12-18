# ==============================================================================
# 02_simulate_respondent_choices.R
# Simulates heterogeneous respondents with known ground-truth utilities and
# generates Sequential Best-Worst choices under Type I Extreme Value errors.
# ==============================================================================

library(dplyr)
library(tidyr)
library(arrow)

source("R/00_config.R")
set.seed(CONFIG$seed)

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

attributes_df <- read_parquet("data/raw/attributes.parquet")
design_df <- read_parquet("data/raw/experimental_design.parquet")

N_resp <- CONFIG$n_respondents
K <- CONFIG$n_items

# 1. Ground-truth population mean utilities (last attribute anchored at 0.00)
default_mu <- c(
  1.85,  # ATT_01: Affordable monthly tuition
  1.50,  # ATT_02: Scholarships and discounts
  2.10,  # ATT_03: Graduate employability
  1.15,  # ATT_04: Academic accreditation score
  0.85,  # ATT_05: Proximity to home/work
  0.60,  # ATT_06: Schedule flexibility
  0.35,  # ATT_07: Modern infrastructure
  0.70,  # ATT_08: Industry-experienced faculty
  1.25,  # ATT_09: Internship & trainee partnerships
  -0.65,  # ATT_10: International exchange
  -0.30,  # ATT_11: Student support services
  0.15,  # ATT_12: Corporate networking events
  0.45,  # ATT_13: AI & tech-updated curriculum
  0.95,  # ATT_14: Campus safety
  0.00   # ATT_15: Institutional financing (Reference)
)

mu_true <- if (K == length(default_mu)) {
  default_mu
} else {
  c(seq(2.0, -0.5, length.out = K - 1), 0.00)
}

# 2. Construct covariance matrix with realistic attribute correlations
Sigma_true <- diag(0.55, K)
if (K >= 9) {
  Sigma_true[1, 2] <- Sigma_true[2, 1] <- 0.35 # Price sensitivity <-> Scholarships
  Sigma_true[3, 9] <- Sigma_true[9, 3] <- 0.30 # Employability <-> Internships
}

# chol() computes upper-triangular Cholesky factor to sample correlated normals
L_chol <- chol(Sigma_true)
Z_norm <- matrix(rnorm(N_resp * K), nrow = N_resp, ncol = K)
betas_true <- sweep(Z_norm %*% L_chol, 2, mu_true, "+")

# Zero-center individual utilities (standard Sawtooth zero-centered diffs)
betas_true_zc <- sweep(betas_true, 1, rowMeans(betas_true), "-")
colnames(betas_true_zc) <- sprintf("ATT_%02d", seq_len(K))

df_true_betas <- as_tibble(betas_true_zc) %>%
  mutate(resp_id = seq_len(N_resp), .before = 1)

# 3. Assign versions and simulate Sequential Best-Worst choices
n_versions <- max(design_df$version)
respondents_df <- tibble(
  resp_id = seq_len(N_resp),
  version = rep(seq_len(n_versions), length.out = N_resp)
)

# Inverse-CDF sampler for Standard Gumbel(0, 1) Extreme Value Type I error
rgumbel <- function(n) -log(-log(runif(n)))

simulated_choices <- respondents_df %>%
  inner_join(design_df, by = "version", relationship = "many-to-many") %>%
  arrange(resp_id, task, position) %>%
  mutate(
    u_true = betas_true_zc[cbind(resp_id, attr_id)],
    u_best = u_true + rgumbel(n())
  ) %>%
  group_by(resp_id, task) %>%
  mutate(is_best = as.integer(u_best == max(u_best))) %>%
  ungroup() %>%
  mutate(
    # Exclude chosen Best item from Worst choice set (Sequential Best-Worst)
    u_worst = ifelse(is_best == 1, Inf, u_true + rgumbel(n()))
  ) %>%
  group_by(resp_id, task) %>%
  mutate(is_worst = as.integer(u_worst == min(u_worst))) %>%
  ungroup() %>%
  select(resp_id, version, task, position, attr_id, attr_code, attr_label, is_best, is_worst)

# 4. Persist datasets to Parquet
write_parquet(df_true_betas, "data/processed/simulated_respondents_true_betas.parquet")
write_parquet(simulated_choices, "data/processed/simulated_choices_long.parquet")