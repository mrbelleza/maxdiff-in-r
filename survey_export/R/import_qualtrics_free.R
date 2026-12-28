# ==============================================================================
# MaxDiff Data Processing (Qualtrics Free Tier - Inverted Matrix + Loop & Merge)
# Pipeline: Qualtrics CSV -> Cleaning & QC -> Long Format -> Apache Parquet
# ==============================================================================

library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(arrow)

# 1. Study parameters (adjust paths and column names as needed)
csv_path      <- "data/raw/qualtrics_maxdiff_synthetic_500.csv"
output_path   <- "data/processed/maxdiff_clean.parquet"
version_col   <- "versao"          # Embedded Data name that randomized 1..50
q_pattern     <- "^\\d+_Q1_\\d+$"  # Qualtrics pattern: <loop>_Q1_<1=Most, 2=Least>

# 2. Read Qualtrics CSV (row 1 = column names; rows 2 & 3 = question text / ImportId)
col_names <- names(read_csv(csv_path, n_max = 0, show_col_types = FALSE))
raw_df <- read_csv(
  csv_path,
  skip = 3,
  col_names = col_names,
  show_col_types = FALSE
)

# 3. Basic filtering: remove previews/tests and incomplete responses
clean_meta <- raw_df %>%
  filter(
    Status != "Survey Preview",    # keep only live responses (e.g., "IP Address")
    Finished %in% c(TRUE, "TRUE", "1", 1)
  ) %>%
  mutate(
    resp_id = row_number(),
    version = as.integer(.data[[version_col]])
  )

# 4. Pivot Wide -> Long for Loop & Merge columns
# In the Inverted Matrix format:
#   row_type == "1" -> Most Important (value = column position 1..4)
#   row_type == "2" -> Least Important (value = column position 1..4)
long_raw <- clean_meta %>%
  select(resp_id, ResponseId, version, Duration = `Duration (in seconds)`, matches(q_pattern)) %>%
  pivot_longer(
    cols = matches(q_pattern),
    names_to = c("loop_num", "row_type"),
    names_pattern = "^(\\d+)_Q1_(\\d+)$",
    values_to = "choice_pos",
    values_drop_na = TRUE
  ) %>%
  mutate(
    loop_num   = as.integer(loop_num),
    choice_pos = as.integer(choice_pos),
    row_type   = if_else(row_type == "1", "most", "least")
  ) %>%
  pivot_wider(
    names_from = row_type,
    values_from = choice_pos
  ) %>%
  arrange(resp_id, loop_num) %>%
  group_by(resp_id) %>%
  mutate(task = row_number()) %>%
  ungroup()

# 5. Quality Control (QC):
# - Flag tasks where the respondent selected the same item as both Most and Least
# - Track survey duration to spot speeders if needed
qc_tasks <- long_raw %>%
  mutate(
    flag_same_item = (most == least)
  )

qc_summary <- qc_tasks %>%
  group_by(resp_id, ResponseId, version, Duration) %>%
  summarise(
    n_tasks      = n(),
    n_same_item  = sum(flag_same_item, na.rm = TRUE),
    invalid_resp = (n_same_item > 0),
    .groups = "drop"
  )

# Print quick collection summary before exporting
cat("Respondents after Status/Finished filter:", nrow(qc_summary), "\n")
cat("Respondents with at least 1 Most==Least error:", sum(qc_summary$invalid_resp), "\n")

# 6. Final clean dataset (ready to join with the BIBD matrix for HB-MNL estimation)
valid_ids <- qc_summary %>%
  filter(!invalid_resp) %>%
  pull(resp_id)

maxdiff_clean <- qc_tasks %>%
  filter(resp_id %in% valid_ids) %>%
  select(resp_id, ResponseId, version, task, loop_num, most, least)

# 7. Export to Apache Parquet (zstd) for seamless R / Python interoperability
write_parquet(maxdiff_clean, output_path, compression = "zstd")
cat("File saved to:", output_path, "\n")
