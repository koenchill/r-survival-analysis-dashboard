# 05_report_build.R
# Purpose : Validate required analysis outputs and render the final Quarto report.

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
  "here",
  "quarto",
  "readr"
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
dir.create(here::here("report", "rendered"), showWarnings = FALSE, recursive = TRUE)

required_files <- c(
  here::here("data", "processed", "support_clean.rds"),
  here::here("data", "processed", "data_dictionary.csv"),
  here::here("report", "support_missingness_summary.csv"),
  here::here("report", "tables", "overall_summary.csv"),
  here::here("report", "tables", "numeric_summary.csv"),
  here::here("report", "tables", "categorical_summary.csv"),
  here::here("report", "tables", "event_summary.csv"),
  here::here("report", "tables", "km_overall_summary.csv"),
  here::here("report", "tables", "cox_model_results.csv"),
  here::here("report", "tables", "cox_ph_assumption_test.csv"),
  here::here("report", "tables", "cox_top_findings.csv"),
  here::here("report", "figures", "age_distribution.png"),
  here::here("report", "figures", "survival_time_distribution.png"),
  here::here("report", "figures", "event_distribution.png"),
  here::here("report", "figures", "km_overall_curve_polished.png"),
  here::here("report", "figures", "cox_hazard_ratio_plot.png"),
  here::here("report", "final_report.qmd")
)

missing_files <- required_files[!file.exists(required_files)]

if (length(missing_files) > 0) {
  stop(
    paste(
      "The following required files are missing:",
      paste(missing_files, collapse = "\n")
    )
  )
}

report_qmd <- here::here("report", "final_report.qmd")
output_dir <- here::here("report", "rendered")

render_result <- quarto::quarto_render(
  input = report_qmd,
  output_dir = output_dir,
  execute_dir = here::here(),
  quiet = FALSE
)

rendered_files <- list.files(
  output_dir,
  full.names = TRUE
)

render_log <- c(
  "Script 05 report build completed successfully.",
  paste("Report source:", report_qmd),
  paste("Output directory:", output_dir),
  paste("Rendered files:", paste(basename(rendered_files), collapse = ", "))
)

writeLines(
  render_log,
  con = here::here("report", "report_build_log.txt")
)

message("Final report rendered successfully.")
message("Rendered files saved to report/rendered")
message("Script 05 complete.")