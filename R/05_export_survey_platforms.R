# Export multi-version MaxDiff experimental design for Qualtrics (Loop & Merge)
# and/or QuestionPro / SurveyAnalytics, plus a 1-version vs. multi-version pair audit.

library(arrow)
library(dplyr)
library(tidyr)

export_maxdiff_survey_files <- function(design_parquet_path = "data/raw/experimental_design.parquet",
                                        platform = c("all", "qualtrics", "questionpro"),
                                        out_dir = "survey_export",
                                        run_audit = TRUE) {
  platform <- match.arg(platform)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  design_df <- read_parquet(design_parquet_path)
  
  outputs <- list()
  
  # 1. Qualtrics (Loop & Merge - wide format: version, task, item_1..item_k)
  if (platform %in% c("all", "qualtrics")) {
    qualtrics_wide <- design_df %>%
      arrange(version, task, position) %>%
      mutate(field = paste0("item_", position)) %>%
      select(version, task, field, attr_label) %>%
      pivot_wider(names_from = field, values_from = attr_label)
    
    q_path <- file.path(out_dir, "maxdiff_qualtrics_loop_merge.csv")
    write.csv(qualtrics_wide, q_path, row.names = FALSE, fileEncoding = "UTF-8")
    message("Saved Qualtrics CSV: ", q_path)
    outputs$qualtrics <- qualtrics_wide
  }
  
  # 2. QuestionPro / SurveyAnalytics (long tabular design matrix)
  if (platform %in% c("all", "questionpro")) {
    questionpro_long <- design_df %>%
      arrange(version, task, position) %>%
      transmute(
        Version  = version,
        Task     = task,
        Position = position,
        ItemID   = attr_id,
        ItemCode = attr_code,
        ItemText = attr_label
      )
    
    qp_path <- file.path(out_dir, "maxdiff_questionpro_design.csv")
    write.csv(questionpro_long, qp_path, row.names = FALSE, fileEncoding = "UTF-8")
    message("Saved QuestionPro CSV: ", qp_path)
    outputs$questionpro <- questionpro_long
  }
  
  # 3. Optional Pair Co-occurrence Audit: 1 Version vs. Multi-Version
  if (run_audit) {
    pair_stats <- function(df) {
      pairs <- df %>%
        select(version, task, attr_id) %>%
        inner_join(
          df %>% select(version, task, attr_id),
          by = c("version", "task"),
          relationship = "many-to-many"
        ) %>%
        filter(attr_id.x < attr_id.y) %>%
        count(attr_id.x, attr_id.y, name = "n_pairs")
      
      all_items <- sort(unique(df$attr_id))
      total_possible <- choose(length(all_items), 2)
      tibble(
        n_versions     = n_distinct(df$version),
        pairs_observed = nrow(pairs),
        pairs_possible = total_possible,
        coverage_pct   = round(100 * nrow(pairs) / total_possible, 1),
        min_pair_count = min(pairs$n_pairs),
        max_pair_count = max(pairs$n_pairs)
      )
    }
    
    audit_df <- bind_rows(
      pair_stats(design_df %>% filter(version == 1)),
      pair_stats(design_df)
    )
    
    print(audit_df)
    outputs$audit <- audit_df
  }
  
  invisible(outputs)
}

# --- Exemplos de uso (ajuste a pasta onde está o experimental_design.parquet) ---
# export_maxdiff_survey_files("data/experimental_design.parquet", platform = "all")
# export_maxdiff_survey_files("output/experimental_design.parquet", platform = "qualtrics")
