# ==============================================================================
# 03_estimate_mnl_and_hb.R
# Estimates Aggregate MNL (survival::clogit) and Individual-Level Hierarchical
# Bayes MNL (bayesm::rhierMnlRwMixture) via Sequential Best-Worst explosion.
# Saves both individual posterior utilities and population alpha draws.
# ==============================================================================

library(dplyr)
library(tidyr)
library(survival) # clogit() for fast conditional logit estimation
library(bayesm)   # rhierMnlRwMixture() for MCMC Hierarchical Bayes estimation
library(arrow)

source("R/00_config.R")
set.seed(CONFIG$seed)

attributes_df <- read_parquet("data/raw/attributes.parquet")
df_true_betas <- read_parquet("data/processed/simulated_respondents_true_betas.parquet")
simulated_choices <- read_parquet("data/processed/simulated_choices_long.parquet")

K <- CONFIG$n_items
k_tela <- CONFIG$k_per_task
N_resp <- CONFIG$n_respondents

# 1. Explode tasks into Sequential Best (+1) and Worst (-1) choice sets
df_best <- simulated_choices %>%
  mutate(sub_task = 1L, choice_set_id = paste(resp_id, task, "B", sep = "_"), choice = is_best, sign = 1)

df_worst <- simulated_choices %>%
  filter(is_best == 0) %>%
  mutate(sub_task = 2L, choice_set_id = paste(resp_id, task, "W", sep = "_"), choice = is_worst, sign = -1)

dados_bw <- bind_rows(df_best, df_worst) %>%
  arrange(resp_id, task, sub_task, position)

# 2. Aggregate Multinomial Logit (MNL) benchmark
X_mnl <- sapply(seq_len(K - 1), function(j) ifelse(dados_bw$attr_id == j, dados_bw$sign, 0))
colnames(X_mnl) <- sprintf("ATT_%02d", seq_len(K - 1))

df_mnl <- bind_cols(dados_bw %>% select(choice_set_id, choice), as_tibble(X_mnl))
formula_mnl <- as.formula(paste("choice ~", paste(colnames(X_mnl), collapse = " + "), "+ strata(choice_set_id)"))

fit_mnl <- clogit(formula_mnl, data = df_mnl)
mnl_raw <- c(coef(fit_mnl), setNames(0, CONFIG$ref_code))
mnl_zc <- mnl_raw - mean(mnl_raw)

# 3. Hierarchical Bayes (HB-MNL) with dynamic padded k-th alternative for Worst tasks
dados_hb_pad <- dados_bw %>%
  group_by(resp_id, task, sub_task) %>%
  group_modify(~ {
    if (nrow(.x) == (k_tela - 1)) {
      bind_rows(.x, tibble(position = 99L, attr_id = 0L, choice = 0L, sign = 0))
    } else {
      .x
    }
  }) %>%
  ungroup() %>%
  mutate(is_unavail = ifelse(attr_id == 0L, 1, 0))

X_hb <- matrix(0, nrow = nrow(dados_hb_pad), ncol = K)
for (j in seq_len(K - 1)) X_hb[, j] <- ifelse(dados_hb_pad$attr_id == j, dados_hb_pad$sign, 0)
X_hb[, K] <- dados_hb_pad$is_unavail

idx_split <- split(seq_len(nrow(dados_hb_pad)), dados_hb_pad$resp_id)
lgtdata <- lapply(seq_len(N_resp), function(i) {
  rows_i <- idx_split[[i]]
  choice_mat <- matrix(dados_hb_pad$choice[rows_i], ncol = k_tela, byrow = TRUE)
  list(y = max.col(choice_mat), X = X_hb[rows_i, , drop = FALSE])
})

# Dynamic MCMC & burn-in slice
n_kept <- floor(CONFIG$mcmc_R / CONFIG$mcmc_keep)
burn_end <- floor(n_kept * CONFIG$mcmc_burn_pct)
post_draws <- (burn_end + 1):n_kept

out_hb <- rhierMnlRwMixture(
  Data  = list(p = k_tela, lgtdata = lgtdata),
  Prior = list(ncomp = 1),
  Mcmc  = list(R = CONFIG$mcmc_R, keep = CONFIG$mcmc_keep, nprint = 1000)
)

# Extract posterior mean over post-burn-in draws
betas_hb_raw <- apply(out_hb$betadraw[, seq_len(K - 1), post_draws], c(1, 2), mean)
betas_hb_full <- cbind(betas_hb_raw, 0)
betas_hb_zc <- sweep(betas_hb_full, 1, rowMeans(betas_hb_full), "-")
colnames(betas_hb_zc) <- sprintf("ATT_%02d", seq_len(K))

# Extract population mean (alpha) draws for convergence traceplot
mu_draws_mat <- t(sapply(seq_len(length(out_hb$nmix$compdraw)), function(r) {
  out_hb$nmix$compdraw[[r]][[1]]$mu[seq_len(K - 1)]
}))
colnames(mu_draws_mat) <- sprintf("ATT_%02d", seq_len(K - 1))

mu_draws_df <- as_tibble(mu_draws_mat) %>%
  mutate(iteration = seq_len(n()) * CONFIG$mcmc_keep, .before = 1)

# 4. Parameter recovery audit & Parquet export
mat_true <- as.matrix(df_true_betas[, -1])
indiv_cor <- sapply(seq_len(N_resp), function(i) cor(mat_true[i, ], betas_hb_zc[i, ]))

cat(sprintf("Aggregate Utility Correlation (MNL vs. True): %.4f\n", cor(colMeans(mat_true), mnl_zc)))
cat(sprintf("Aggregate Utility Correlation (HB vs. True):  %.4f\n", cor(colMeans(mat_true), colMeans(betas_hb_zc))))
cat(sprintf("Median Individual-Level Correlation (N=%d):   %.4f\n", N_resp, median(indiv_cor)))
cat(sprintf("Individual-Level RMSE:                        %.4f\n", sqrt(mean((mat_true - betas_hb_zc)^2))))

hb_results_df <- as_tibble(betas_hb_zc) %>%
  mutate(resp_id = seq_len(N_resp), indiv_recovery_cor = indiv_cor, .before = 1)

write_parquet(hb_results_df, "data/processed/hb_individual_utilities.parquet")
write_parquet(mu_draws_df, "data/processed/hb_mu_draws.parquet")