# End-to-End MaxDiff & Hierarchical Bayes Modeling in R

An open-source, fully parameterized **Best-Worst Scaling (MaxDiff)** pipeline built from scratch in R, covering D-optimal experimental design generation, Monte Carlo respondent simulation with correlated heterogeneity, and individual-level **Hierarchical Bayes Multinomial Logit (HB-MNL)** estimation.

## Why This Project?
Commercial platforms (such as Sawtooth Lighthouse Studio) excel at survey hosting and adaptive real-time fielding, while automating the underlying math behind proprietary interfaces. This repository rebuilds the statistical engine transparently in open-source R—and scales dynamically to **any `(n, t, k)` design** (`n` items, `t` tasks per respondent, `k` items per task).

## Pipeline Architecture
1. **Central Configuration (`R/00_config.R`)**: Single source of truth for study dimensions (`n_items`, `n_tasks`, `k_per_task`, `n_versions`, `n_respondents`) and MCMC hyperparameters (`mcmc_R`, `mcmc_keep`, `mcmc_burn_pct`).
2. **D-Optimal Incomplete Block Design (`R/01_generate_experimental_design.R`)**: Uses Federov's exchange algorithm (`AlgDesign::optBlock`) to build randomized versions and audits **within-task centered MNL Relative D-efficiency (> 99.8%)**.
3. **Heterogeneous Respondent Simulation (`R/02_simulate_respondent_choices.R`)**: Simulates correlated individual utilities $\beta_i \sim \mathcal{N}(\mu, \Sigma)$ via Cholesky decomposition and generates **Sequential Best-Worst** choices under Type I Extreme Value (Gumbel) shocks.
4. **Aggregate MNL & Hierarchical Bayes (`R/03_estimate_mnl_and_hb.R`)**: Explodes tasks into signed Best ($+1$) and Sequential Worst ($-1$) choice sets, fits an aggregate benchmark via `survival::clogit`, runs MCMC draws via `bayesm::rhierMnlRwMixture` with dynamic padding for the `k-1` Worst task, and logs population alpha draws.
5. **Diagnostics & Visuals (`R/04_visualize_results.R`)**: Generates four `ggplot2` diagnostics stored in `outputs/figures/`:
   - `01_design_balance_audit.png` — Positional balance heatmap across versions.
   - `02_hb_parameter_recovery.png` — Estimated HB means vs. ground-truth utilities.
   - `03_rescaled_scores_distribution.png` — Sawtooth-standard 0–100 probability-rescaled scores.
   - `04_hb_convergence_traceplot.png` — MCMC population mean (alpha) convergence traceplot.

## Quickstart
```r
install.packages(c("dplyr", "tidyr", "AlgDesign", "survival", "bayesm", "arrow", "ggplot2", "ggrepel"))

source("R/01_generate_experimental_design.R")
source("R/02_simulate_respondent_choices.R")
source("R/03_estimate_mnl_and_hb.R")
source("R/04_visualize_results.R")


```

## Field-Ready Export (Multi-Version Qualtrics & QuestionPro)

A common pitfall when running MaxDiff outside dedicated software like Sawtooth is fielding a **single fixed version** of the design. Showing every respondent the exact same tasks introduces context bias, weak two-way pair balance, and fixed order effects.

To support an **end-to-end workflow without paid MaxDiff platform add-ons**, `R/04_export_survey_platforms.R` takes the generated design Parquet file and exports ready-to-field assets to `survey_export/`:

* **Multi-version design CSVs:**
  * `maxdiff_qualtrics_loop_merge.csv` (wide format: `version`, `task_id`, `item_1`…`item_k`) for **Qualtrics Loop & Merge**.
  * `maxdiff_questionpro_design.csv` (long tabular matrix: `Version`, `Task`, `Position`, `ItemID`, `ItemText`) for **QuestionPro / SurveyAnalytics**.
* **Client-side validation (`qualtrics_best_worst_validation.js`):** Lightweight JavaScript snippet that prevents respondents from selecting the same item as both *Best* and *Worst* on the same task.
* **Pair co-occurrence audit:** Prints a quick comparison of **1 version vs. multi-version** pair coverage so you can verify two-way balance before launching field.

> **Interoperability:** The exported `.parquet` design and response files are directly compatible with the companion Python implementation (`maxdiff-in-python`).

See [`survey_export/README.md`](survey_export/README.md) for step-by-step platform setup instructions.
