# 04_visualization_polish.R
# Purpose : Create polished survival analysis visuals and summary outputs
#           from Script 03 model results.

options(stringsAsFactors = FALSE)

library(here)
source(here::here("R", "00_session_info.R"))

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
  palette = project_palette["Primary Blue"],
  ggtheme = theme_project(),
  risk.table.height = 0.22,
  title = "Overall Survival Probability",
  xlab = "Time",
  ylab = "Survival Probability"
)

ggplot2::ggsave(
  filename = here::here("report", "figures", "km_overall_curve_polished.png"),
  plot = plot_km_overall$plot,
  width = 8,
  height = 6,
  dpi = 300,
  bg = "white"
)

if ("sex" %in% names(df) && !all(is.na(df$sex))) {
  df_sex <- df %>%
    dplyr::filter(!is.na(sex))

  if (nrow(df_sex) > 0 && length(unique(df_sex$sex)) > 1) {
    surv_object_sex <- survival::Surv(
      time = df_sex$survival_time,
      event = df_sex$event
    )

    km_sex <- survival::survfit(surv_object_sex ~ sex, data = df_sex)

    sex_levels <- levels(droplevels(df_sex$sex))
    sex_palette <- c(
      "Male" = project_palette["Primary Blue"],
      "Female" = project_palette["Orange"]
    )

    sex_palette <- sex_palette[sex_levels]

    plot_km_sex <- survminer::ggsurvplot(
      fit = km_sex,
      data = df_sex,
      risk.table = TRUE,
      conf.int = TRUE,
      pval = TRUE,
      censor = TRUE,
      palette = unname(sex_palette),
      ggtheme = theme_project(),
      risk.table.height = 0.22,
      title = "Survival Probability by Sex",
      xlab = "Time",
      ylab = "Survival Probability",
      legend.title = "Sex"
    )

    ggplot2::ggsave(
      filename = here::here("report", "figures", "km_survival_by_sex_polished.png"),
      plot = plot_km_sex$plot,
      width = 8,
      height = 6,
      dpi = 300,
      bg = "white"
    )
  }
}

cox_plot_data <- cox_results %>%
  dplyr::filter(!is.na(hazard_ratio), !is.na(lower_ci), !is.na(upper_ci)) %>%
  dplyr::mutate(
    term = factor(term, levels = rev(term))
  )

term_colors <- rep(unname(project_palette), length.out = nrow(cox_plot_data))
names(term_colors) <- levels(cox_plot_data$term)

cox_hr_plot <- ggplot2::ggplot(
  cox_plot_data,
  ggplot2::aes(x = hazard_ratio, y = term, color = term)
) +
  ggplot2::geom_point(size = 3, show.legend = FALSE) +
  ggplot2::geom_errorbarh(
    ggplot2::aes(xmin = lower_ci, xmax = upper_ci),
    height = 0.2,
    linewidth = 0.8,
    show.legend = FALSE
  ) +
  ggplot2::geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = project_palette["Gray"]
  ) +
  ggplot2::scale_color_manual(values = term_colors) +
  ggplot2::labs(
    title = "Cox Model Hazard Ratios",
    x = "Hazard Ratio",
    y = "Model Term"
  ) +
  theme_project()

save_project_plot(
  cox_hr_plot,
  here::here("report", "figures", "cox_hazard_ratio_plot.png"),
  width = 9,
  height = 6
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