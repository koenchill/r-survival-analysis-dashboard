# 03_survival_models.R
# Purpose : Fit Kaplan Meier and Cox proportional hazards models
#           using the cleaned SUPPORT2 dataset and save outputs.

options(stringsAsFactors = FALSE)

library(here)
source(here::here("R", "00_session_info.R"))

dir.create(here::here("report"), showWarnings = FALSE, recursive = TRUE)
dir.create(here::here("report", "tables"), showWarnings = FALSE, recursive = TRUE)
dir.create(here::here("report", "figures"), showWarnings = FALSE, recursive = TRUE)
dir.create(here::here("report", "models"), showWarnings = FALSE, recursive = TRUE)

input_file <- here::here("data", "processed", "support_clean.rds")

if (!file.exists(input_file)) {
  stop("Processed dataset not found at data/processed/support_clean.rds")
}

df <- readRDS(input_file)

if (nrow(df) == 0) {
  stop("The cleaned dataset is empty.")
}

required_cols <- c("survival_time", "event")
missing_required <- setdiff(required_cols, names(df))

if (length(missing_required) > 0) {
  stop(
    paste(
      "Missing required columns:",
      paste(missing_required, collapse = ", ")
    )
  )
}

surv_object <- survival::Surv(
  time = df$survival_time,
  event = df$event
)

km_overall <- survival::survfit(surv_object ~ 1, data = df)

km_overall_summary <- tibble::tibble(
  time = km_overall$time,
  n_risk = km_overall$n.risk,
  n_event = km_overall$n.event,
  n_censor = km_overall$n.censor,
  survival = km_overall$surv,
  std_error = km_overall$std.err,
  lower_ci = km_overall$lower,
  upper_ci = km_overall$upper
)

readr::write_csv(
  km_overall_summary,
  here::here("report", "tables", "km_overall_summary.csv")
)

plot_km_overall <- survminer::ggsurvplot(
  fit = km_overall,
  data = df,
  risk.table = TRUE,
  conf.int = TRUE,
  pval = FALSE,
  palette = project_palette["Primary Blue"],
  ggtheme = theme_project(),
  risk.table.height = 0.22,
  title = "Kaplan Meier Overall Survival Curve",
  xlab = "Time",
  ylab = "Survival Probability"
)

ggplot2::ggsave(
  filename = here::here("report", "figures", "km_overall_curve.png"),
  plot = plot_km_overall$plot,
  width = 8,
  height = 6,
  dpi = 300,
  bg = "white"
)

sex_logrank <- NULL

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
      palette = unname(sex_palette),
      ggtheme = theme_project(),
      risk.table.height = 0.22,
      title = "Kaplan Meier Survival Curve by Sex",
      xlab = "Time",
      ylab = "Survival Probability",
      legend.title = "Sex"
    )

    ggplot2::ggsave(
      filename = here::here("report", "figures", "km_survival_by_sex.png"),
      plot = plot_km_sex$plot,
      width = 8,
      height = 6,
      dpi = 300,
      bg = "white"
    )

    sex_logrank_fit <- survival::survdiff(surv_object_sex ~ sex, data = df_sex)

    sex_logrank <- tibble::tibble(
      comparison = "sex",
      chisq = unname(sex_logrank_fit$chisq),
      df = length(sex_logrank_fit$n) - 1,
      p_value = stats::pchisq(
        unname(sex_logrank_fit$chisq),
        df = length(sex_logrank_fit$n) - 1,
        lower.tail = FALSE
      )
    )

    readr::write_csv(
      sex_logrank,
      here::here("report", "tables", "logrank_by_sex.csv")
    )
  }
}

cox_vars <- c(
  "age",
  "sex",
  "disease_group",
  "comorbidities",
  "mean_bp",
  "heart_rate",
  "resp_rate",
  "temperature",
  "sodium",
  "creatinine",
  "wbc"
)

cox_vars <- intersect(cox_vars, names(df))

cox_df <- df %>%
  dplyr::select(dplyr::all_of(c("survival_time", "event", cox_vars))) %>%
  stats::na.omit()

if (nrow(cox_df) == 0) {
  stop("No complete cases available for Cox model.")
}

cox_formula <- stats::as.formula(
  paste(
    "survival::Surv(survival_time, event) ~",
    paste(cox_vars, collapse = " + ")
  )
)

cox_model <- survival::coxph(cox_formula, data = cox_df)
cox_summary <- summary(cox_model)

cox_results <- broom::tidy(cox_model, exponentiate = TRUE, conf.int = TRUE) %>%
  dplyr::mutate(model = "multivariable_cox") %>%
  dplyr::select(
    model,
    term,
    estimate,
    conf.low,
    conf.high,
    p.value
  ) %>%
  dplyr::rename(
    hazard_ratio = estimate,
    lower_ci = conf.low,
    upper_ci = conf.high,
    p_value = p.value
  )

readr::write_csv(
  cox_results,
  here::here("report", "tables", "cox_model_results.csv")
)

capture.output(
  cox_summary,
  file = here::here("report", "models", "cox_model_summary.txt")
)

cox_ph_test <- survival::cox.zph(cox_model)

cox_ph_results <- tibble::as_tibble(
  as.data.frame(cox_ph_test$table),
  rownames = "term"
)

readr::write_csv(
  cox_ph_results,
  here::here("report", "tables", "cox_ph_assumption_test.csv")
)

log_lines <- c(
  "Script 03 survival modeling completed successfully.",
  paste("Rows analyzed for KM overall:", nrow(df)),
  paste("Rows analyzed for Cox model:", nrow(cox_df)),
  paste("Covariates used in Cox model:", paste(cox_vars, collapse = ", ")),
  paste("Overall KM output saved to:", here::here("report", "tables", "km_overall_summary.csv")),
  paste("Cox model results saved to:", here::here("report", "tables", "cox_model_results.csv")),
  paste("Cox PH test saved to:", here::here("report", "tables", "cox_ph_assumption_test.csv"))
)

writeLines(
  log_lines,
  con = here::here("report", "models", "survival_models_log.txt")
)

message("Survival modeling outputs saved to report/tables, report/figures, and report/models.")
message("Script 03 complete.")