# 02_exploratory_analysis.R
# Purpose : Load cleaned SUPPORT2 data, generate exploratory summaries,
#           create baseline plots, and save outputs for downstream analysis.

options(stringsAsFactors = FALSE)

library(here)
source(here::here("R", "00_session_info.R"))

dir.create(here::here("report"), showWarnings = FALSE, recursive = TRUE)
dir.create(here::here("report", "figures"), showWarnings = FALSE, recursive = TRUE)
dir.create(here::here("report", "tables"), showWarnings = FALSE, recursive = TRUE)

input_file <- here::here("data", "processed", "support_clean.rds")

if (!file.exists(input_file)) {
  stop("Processed dataset not found at data/processed/support_clean.rds")
}

df <- readRDS(input_file)

if (nrow(df) == 0) {
  stop("The cleaned dataset is empty.")
}

numeric_vars <- c(
  "survival_time",
  "event",
  "age",
  "comorbidities",
  "education_yrs",
  "tiss_score",
  "mean_bp",
  "heart_rate",
  "resp_rate",
  "temperature",
  "sodium",
  "creatinine",
  "wbc",
  "crude_risk_score"
)

categorical_vars <- c(
  "sex",
  "disease_group",
  "income",
  "age_group"
)

numeric_vars <- intersect(numeric_vars, names(df))
categorical_vars <- intersect(categorical_vars, names(df))

overall_summary <- tibble::tibble(
  metric = c(
    "row_count",
    "column_count",
    "death_count",
    "censored_count",
    "mortality_rate_pct",
    "median_survival_time",
    "mean_age",
    "sex_levels",
    "disease_group_levels"
  ),
  value = c(
    nrow(df),
    ncol(df),
    sum(df$event == 1, na.rm = TRUE),
    sum(df$event == 0, na.rm = TRUE),
    round(mean(df$event == 1, na.rm = TRUE) * 100, 1),
    round(median(df$survival_time, na.rm = TRUE), 1),
    round(mean(df$age, na.rm = TRUE), 1),
    if ("sex" %in% names(df)) nlevels(df$sex) else NA,
    if ("disease_group" %in% names(df)) nlevels(df$disease_group) else NA
  )
)

missingness_table <- tibble::tibble(
  variable = names(df),
  n_missing = vapply(df, function(x) sum(is.na(x)), numeric(1)),
  pct_missing = round(vapply(df, function(x) mean(is.na(x)) * 100, numeric(1)), 1)
) %>%
  dplyr::arrange(dplyr::desc(pct_missing), variable)

numeric_summary <- do.call(
  rbind,
  lapply(numeric_vars, function(v) {
    x <- df[[v]]
    tibble::tibble(
      variable = v,
      n_non_missing = sum(!is.na(x)),
      mean = round(mean(x, na.rm = TRUE), 2),
      sd = round(stats::sd(x, na.rm = TRUE), 2),
      min = round(min(x, na.rm = TRUE), 2),
      p25 = round(stats::quantile(x, 0.25, na.rm = TRUE, names = FALSE), 2),
      median = round(stats::median(x, na.rm = TRUE), 2),
      p75 = round(stats::quantile(x, 0.75, na.rm = TRUE, names = FALSE), 2),
      max = round(max(x, na.rm = TRUE), 2)
    )
  })
) %>%
  tibble::as_tibble()

categorical_summary <- do.call(
  rbind,
  lapply(categorical_vars, function(v) {
    x <- df[[v]]
    tibble::tibble(
      variable = v,
      level = as.character(names(table(x, useNA = "ifany"))),
      count = as.integer(table(x, useNA = "ifany")),
      pct = round(as.integer(table(x, useNA = "ifany")) / nrow(df) * 100, 1)
    )
  })
) %>%
  tibble::as_tibble()

event_by_group <- df %>%
  dplyr::group_by(event) %>%
  dplyr::summarise(
    count = dplyr::n(),
    pct = round(dplyr::n() / nrow(df) * 100, 1),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    event_label = dplyr::if_else(event == 1, "Died", "Censored"),
    event_label = factor(event_label, levels = c("Censored", "Died"))
  ) %>%
  dplyr::select(event, event_label, count, pct)

sex_event_summary <- NULL
if (all(c("sex", "event") %in% names(df))) {
  sex_event_summary <- df %>%
    dplyr::group_by(sex, event) %>%
    dplyr::summarise(count = dplyr::n(), .groups = "drop") %>%
    dplyr::group_by(sex) %>%
    dplyr::mutate(pct_within_sex = round(count / sum(count) * 100, 1)) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(event_label = dplyr::if_else(event == 1, "Died", "Censored"))
}

disease_event_summary <- NULL
if (all(c("disease_group", "event") %in% names(df))) {
  disease_event_summary <- df %>%
    dplyr::group_by(disease_group, event) %>%
    dplyr::summarise(count = dplyr::n(), .groups = "drop") %>%
    dplyr::group_by(disease_group) %>%
    dplyr::mutate(pct_within_group = round(count / sum(count) * 100, 1)) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(event_label = dplyr::if_else(event == 1, "Died", "Censored"))
}

readr::write_csv(overall_summary, here::here("report", "tables", "overall_summary.csv"))
readr::write_csv(missingness_table, here::here("report", "tables", "missingness_table.csv"))
readr::write_csv(numeric_summary, here::here("report", "tables", "numeric_summary.csv"))
readr::write_csv(categorical_summary, here::here("report", "tables", "categorical_summary.csv"))
readr::write_csv(event_by_group, here::here("report", "tables", "event_summary.csv"))

if (!is.null(sex_event_summary)) {
  readr::write_csv(sex_event_summary, here::here("report", "tables", "sex_event_summary.csv"))
}

if (!is.null(disease_event_summary)) {
  readr::write_csv(disease_event_summary, here::here("report", "tables", "disease_event_summary.csv"))
}

plot_age_hist <- ggplot2::ggplot(df, ggplot2::aes(x = age)) +
  ggplot2::geom_histogram(
    bins = 30,
    fill = project_palette["Primary Blue"],
    color = "white"
  ) +
  ggplot2::labs(
    title = "Age Distribution",
    x = "Age",
    y = "Count"
  ) +
  theme_project()

save_project_plot(
  plot_age_hist,
  here::here("report", "figures", "age_distribution.png")
)

plot_survival_hist <- ggplot2::ggplot(df, ggplot2::aes(x = survival_time)) +
  ggplot2::geom_histogram(
    bins = 30,
    fill = project_palette["Teal"],
    color = "white"
  ) +
  ggplot2::labs(
    title = "Survival Time Distribution",
    x = "Survival Time",
    y = "Count"
  ) +
  theme_project()

save_project_plot(
  plot_survival_hist,
  here::here("report", "figures", "survival_time_distribution.png")
)

if ("sex" %in% names(df)) {
  plot_sex_bar <- ggplot2::ggplot(df, ggplot2::aes(x = sex, fill = sex)) +
    ggplot2::geom_bar(color = "white") +
    ggplot2::scale_fill_manual(
      values = c(
        "Male" = project_palette["Primary Blue"],
        "Female" = project_palette["Orange"]
      ),
      drop = FALSE
    ) +
    ggplot2::labs(
      title = "Patient Count by Sex",
      x = "Sex",
      y = "Count",
      fill = "Sex"
    ) +
    theme_project()

  save_project_plot(
    plot_sex_bar,
    here::here("report", "figures", "sex_distribution.png")
  )
}

if ("disease_group" %in% names(df)) {
  disease_counts <- df %>%
    dplyr::count(disease_group, sort = TRUE) %>%
    dplyr::mutate(disease_group = stats::reorder(disease_group, n))

  disease_fill_values <- rep(unname(project_palette), length.out = nrow(disease_counts))
  names(disease_fill_values) <- as.character(disease_counts$disease_group)

  plot_disease_bar <- ggplot2::ggplot(
    disease_counts,
    ggplot2::aes(x = disease_group, y = n, fill = disease_group)
  ) +
    ggplot2::geom_col(color = "white", show.legend = FALSE) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(values = disease_fill_values) +
    ggplot2::labs(
      title = "Patient Count by Disease Group",
      x = "Disease Group",
      y = "Count"
    ) +
    theme_project()

  save_project_plot(
    plot_disease_bar,
    here::here("report", "figures", "disease_group_distribution.png"),
    width = 9,
    height = 6
  )
}

plot_event_bar <- ggplot2::ggplot(
  event_by_group,
  ggplot2::aes(x = event_label, y = count, fill = event_label)
) +
  ggplot2::geom_col(color = "white") +
  ggplot2::scale_fill_manual(
    values = c(
      "Censored" = project_palette["Teal"],
      "Died" = project_palette["Red"]
    ),
    drop = FALSE
  ) +
  ggplot2::labs(
    title = "Deaths vs Censored Patients",
    x = "Outcome",
    y = "Count",
    fill = "Outcome"
  ) +
  theme_project()

save_project_plot(
  plot_event_bar,
  here::here("report", "figures", "event_distribution.png")
)

if (all(c("sex", "survival_time") %in% names(df))) {
  plot_survival_by_sex <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = sex, y = survival_time, fill = sex)
  ) +
    ggplot2::geom_boxplot(alpha = 0.85) +
    ggplot2::scale_fill_manual(
      values = c(
        "Male" = project_palette["Primary Blue"],
        "Female" = project_palette["Orange"]
      ),
      drop = FALSE
    ) +
    ggplot2::labs(
      title = "Survival Time by Sex",
      x = "Sex",
      y = "Survival Time",
      fill = "Sex"
    ) +
    theme_project()

  save_project_plot(
    plot_survival_by_sex,
    here::here("report", "figures", "survival_time_by_sex.png")
  )
}

if (all(c("age", "survival_time", "event") %in% names(df))) {
  df_age_survival <- df %>%
    dplyr::mutate(
      outcome_label = dplyr::if_else(event == 1, "Died", "Censored"),
      outcome_label = factor(outcome_label, levels = c("Censored", "Died"))
    )

  plot_age_vs_survival <- ggplot2::ggplot(
    df_age_survival,
    ggplot2::aes(x = age, y = survival_time, color = outcome_label)
  ) +
    ggplot2::geom_point(alpha = 0.7, size = 2) +
    ggplot2::scale_color_manual(
      values = c(
        "Censored" = project_palette["Teal"],
        "Died" = project_palette["Red"]
      ),
      drop = FALSE
    ) +
    ggplot2::labs(
      title = "Age vs Survival Time",
      x = "Age",
      y = "Survival Time",
      color = "Outcome"
    ) +
    theme_project()

  save_project_plot(
    plot_age_vs_survival,
    here::here("report", "figures", "age_vs_survival_time.png")
  )
}

log_lines <- c(
  "Script 02 exploratory analysis completed successfully.",
  paste("Rows analyzed:", nrow(df)),
  paste("Columns analyzed:", ncol(df)),
  paste("Numeric summary rows:", nrow(numeric_summary)),
  paste("Categorical summary rows:", nrow(categorical_summary)),
  paste("Figures saved to:", here::here("report", "figures")),
  paste("Tables saved to:", here::here("report", "tables"))
)

writeLines(log_lines, con = here::here("report", "exploratory_analysis_log.txt"))

message("Exploratory analysis outputs saved to report/tables and report/figures.")
message("Script 02 complete.")