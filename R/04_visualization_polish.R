# 04_visualization_polish.R
# Purpose : Create polished survival analysis visuals and summary outputs
#           from Script 03 model results.

options(stringsAsFactors = FALSE)

user_lib <- Sys.getenv("R_LIBS_USER")
if (!nzchar(user_lib)) {
  user_lib <- file.path(
    Sys.getenv("USERPROFILE"),
    "Documents",
    "R",
    "win-library",
    paste(R.version$major, strsplit(R.version$minor, "\\.")[[1]][1], sep = ".")
  )
  Sys.setenv(R_LIBS_USER = user_lib)
}

if (!dir.exists(user_lib)) {
  dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)
}

.libPaths(c(user_lib, .libPaths()))

required_packages <- c(
  "survival",
  "survminer",
  "dplyr",
  "readr",
  "ggplot2",
  "here",
  "tibble"
)

install_if_missing <- function(packages) {
  installed <- rownames(installed.packages())
  missing_packages <- packages[!packages %in% installed]
  if (length(missing_packages) > 0) {
    install.packages(
      missing_packages,
      repos = "https://cloud.r-project.org",
      lib = user_lib
    )
  }
}

install_if_missing(required_packages)
invisible(lapply(required_packages, library, character.only = TRUE))

dir.create(here::here("report"), showWarnings = FALSE, recursive = TRUE)
dir.create(here::here("report", "figures"), showWarnings = FALSE, recursive = TRUE)
dir.create(here::here("report", "tables"), showWarnings = FALSE, recursive = TRUE)

input_file <- here::here("data", "processed", "support_clean.rds")
cox_results_file <- here::here("report", "tables", "cox_model_results.csv")

if (!file.exists(input_file)) {
  stop("Processed dataset not found at data/processed/support_clean.rds")
}

if (!file.exists(cox_results_file)) {
  stop("Cox model results not found at report/tables/cox_model_results.csv")
}

df <- readRDS(input_file)
cox_results <- readr::read_csv(cox_results_file, show_col_types = FALSE)

surv_object <- survival::Surv(
  time = df$survival_time,
  event = df$event
)

km_overall <- survival::survfit(surv_object ~ 1, data = df)

plot_km_overall <- survminer::ggsurvplot(
  fit = km_overall,
  data = df,
  risk.table = TRUE,
  conf.int = TRUE,
  censor = TRUE,
  title = "Overall Survival Probability",
  xlab = "Time",
  ylab = "Survival Probability",
  ggtheme = ggplot2::theme_minimal()
)

ggplot2::ggsave(
  filename = here::here("report", "figures", "km_overall_curve_polished.png"),
  plot = plot_km_overall$plot,
  width = 8,
  height = 6,
  dpi = 300
)

if ("sex" %in% names(df) && !all(is.na(df$sex))) {
  df_sex <- df %>%
    dplyr::filter(!is.na(sex))

  if (nrow(df_sex) > 0 && length(unique(df_sex$sex)) > 1) {
    surv_object_sex <- survival::Surv(df_sex$survival_time, df_sex$event)
    km_sex <- survival::survfit(surv_object_sex ~ sex, data = df_sex)

    plot_km_sex <- survminer::ggsurvplot(
      fit = km_sex,
      data = df_sex,
      risk.table = TRUE,
      conf.int = TRUE,
      pval = TRUE,
      censor = TRUE,
      title = "Survival Probability by Sex",
      xlab = "Time",
      ylab = "Survival Probability",
      legend.title = "Sex",
      ggtheme = ggplot2::theme_minimal()
    )

    ggplot2::ggsave(
      filename = here::here("report", "figures", "km_survival_by_sex_polished.png"),
      plot = plot_km_sex$plot,
      width = 8,
      height = 6,
      dpi = 300
    )
  }
}

cox_plot_data <- cox_results %>%
  dplyr::filter(!is.na(hazard_ratio), !is.na(lower_ci), !is.na(upper_ci)) %>%
  dplyr::mutate(
    term = factor(term, levels = rev(term))
  )

cox_hr_plot <- ggplot2::ggplot(
  cox_plot_data,
  ggplot2::aes(x = hazard_ratio, y = term)
) +
  ggplot2::geom_point() +
  ggplot2::geom_errorbarh(
    ggplot2::aes(xmin = lower_ci, xmax = upper_ci),
    height = 0.2
  ) +
  ggplot2::geom_vline(xintercept = 1, linetype = "dashed") +
  ggplot2::labs(
    title = "Cox Model Hazard Ratios",
    x = "Hazard Ratio",
    y = "Model Term"
  ) +
  ggplot2::theme_minimal()

ggplot2::ggsave(
  filename = here::here("report", "figures", "cox_hazard_ratio_plot.png"),
  plot = cox_hr_plot,
  width = 9,
  height = 6,
  dpi = 300
)

top_findings <- cox_results %>%
  dplyr::filter(!is.na(p_value)) %>%
  dplyr::arrange(p_value) %>%
  dplyr::mutate(
    interpretation = dplyr::case_when(
      hazard_ratio > 1 ~ "Higher hazard",
      hazard_ratio < 1 ~ "Lower hazard",
      TRUE ~ "Neutral"
    )
  ) %>%
  dplyr::select(
    term,
    hazard_ratio,
    lower_ci,
    upper_ci,
    p_value,
    interpretation
  )

readr::write_csv(
  top_findings,
  here::here("report", "tables", "cox_top_findings.csv")
)

visual_log <- c(
  "Script 04 visualization polish completed successfully.",
  paste("Polished overall KM figure:", here::here("report", "figures", "km_overall_curve_polished.png")),
  paste("Polished sex KM figure:", here::here("report", "figures", "km_survival_by_sex_polished.png")),
  paste("Cox hazard ratio figure:", here::here("report", "figures", "cox_hazard_ratio_plot.png")),
  paste("Top findings table:", here::here("report", "tables", "cox_top_findings.csv"))
)

writeLines(
  visual_log,
  con = here::here("report", "visualization_polish_log.txt")
)

message("Visualization polish outputs saved to report/figures and report/tables.")
message("Script 04 complete.")