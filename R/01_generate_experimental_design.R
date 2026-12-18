# ==============================================================================
# 01_generate_experimental_design.R
# Generates a Near-Balanced Incomplete Block Design (BIBD) for any (n, t, k)
# MaxDiff experiment using Federov's exchange algorithm and audits D-efficiency.
# ==============================================================================

library(dplyr)
library(tidyr)
library(AlgDesign) # optBlock() for D-optimal incomplete block design generation
library(arrow)     # write_parquet() for cross-language interoperable storage

source("R/00_config.R")
set.seed(CONFIG$seed)

dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)

# 1. Experimental design parameters
K <- CONFIG$n_items
items_per_task <- CONFIG$k_per_task
n_tasks <- CONFIG$n_tasks
n_versions <- CONFIG$n_versions

# 2. Attribute dictionary (uses university enrollment labels when K == 15)
default_labels <- c(
  "Affordable monthly tuition",
  "Availability of scholarships and discounts",
  "Graduate employability in the field",
  "Top national academic accreditation score",
  "Proximity to home or workplace",
  "Schedule flexibility (evening / hybrid)",
  "Modern campus infrastructure (labs & library)",
  "Faculty with industry experience",
  "Internship and trainee corporate partnerships",
  "International exchange opportunities",
  "Responsive student support services",
  "Corporate networking and career events",
  "Curriculum updated with AI & modern tech",
  "Campus and neighborhood safety",
  "Flexible institutional student financing"
)

attributes_df <- tibble(
  attr_id = seq_len(K),
  attr_code = sprintf("ATT_%02d", seq_len(K)),
  attr_label = if (K == length(default_labels)) default_labels else sprintf("Attribute %02d", seq_len(K))
)

# Generates a single D-optimal version and randomizes task/position order
generate_maxdiff_version <- function(version_id, K, items_per_task, n_tasks) {
  candidates <- data.frame(item = factor(seq_len(K)))
  
  # optBlock maximizes the determinant of the information matrix across blocks
  design_obj <- optBlock(
    ~ item,
    withinData = candidates,
    blocksizes = rep(items_per_task, n_tasks),
    nRepeats = 5
  )
  
  blocks <- design_obj$Blocks
  task_order <- sample(seq_along(blocks))
  
  lapply(seq_along(task_order), function(t_idx) {
    current_block <- blocks[[task_order[t_idx]]]
    shuffled_items <- sample(as.integer(as.character(current_block$item)))
    
    tibble(
      version = version_id,
      task = t_idx,
      position = seq_along(shuffled_items),
      attr_id = shuffled_items
    )
  }) %>% bind_rows()
}

design_df <- lapply(seq_len(n_versions), function(v) {
  generate_maxdiff_version(v, K, items_per_task, n_tasks)
}) %>%
  bind_rows() %>%
  left_join(attributes_df, by = "attr_id")

# 3. Compute Relative D-Efficiency under within-task centered MNL information matrix
compute_mnl_d_efficiency <- function(df_design, K) {
  # contr.sum creates effects-coded matrix (K x (K-1)) with full column rank
  contrasts_mat <- contr.sum(K)
  
  tasks_list <- df_design %>%
    group_by(version, task) %>%
    summarise(items = list(attr_id), .groups = "drop")
  
  T_total <- nrow(tasks_list)
  m <- length(tasks_list$items[[1]])
  p <- K - 1
  
  info_matrix <- matrix(0, nrow = p, ncol = p)
  
  for (task_items in tasks_list$items) {
    X_t <- contrasts_mat[task_items, , drop = FALSE]
    # sweep centers each attribute vector by the task mean (MNL Fisher information)
    X_t_centered <- sweep(X_t, 2, colMeans(X_t), "-")
    info_matrix <- info_matrix + (t(X_t_centered) %*% X_t_centered) / m
  }
  
  d_criterion <- det(info_matrix / T_total)^(1 / p)
  d_ideal_bibd <- ((m - 1) / (K * (K - 1))) * (K^(1 / p))
  
  tibble(
    total_tasks = T_total,
    d_criterion_mnl = round(d_criterion, 5),
    d_ideal_bibd = round(d_ideal_bibd, 5),
    relative_d_efficiency_pct = round((d_criterion / d_ideal_bibd) * 100, 2)
  )
}

d_eff_summary <- compute_mnl_d_efficiency(design_df, K = K)
print(d_eff_summary)

# 4. Persist outputs as Parquet
write_parquet(attributes_df, "data/raw/attributes.parquet")
write_parquet(design_df, "data/raw/experimental_design.parquet")
