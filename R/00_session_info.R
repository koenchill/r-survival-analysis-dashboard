options(stringsAsFactors = FALSE)

user_lib <- Sys.getenv("R_LIBS_USER")
if (!nzchar(user_lib)) {
  user_lib <- file.path(
    Sys.getenv("USERPROFILE"),
    "Documents",
    "R",
    "win-library",
    paste(
      R.version$major,
      strsplit(R.version$minor, "\\.")[[1]][1],
      sep = "."
    )
  )
  Sys.setenv(R_LIBS_USER = user_lib)
}

if (!dir.exists(user_lib)) {
  dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)
}

.libPaths(c(user_lib, .libPaths()))

required_packages <- c(
  "dplyr",
  "readr",
  "ggplot2",
  "here",
  "tibble",
  "tidyr",
  "scales",
  "survival",
  "survminer",
  "broom"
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

project_palette <- c(
  "Primary Blue" = "#1F77B4",
  "Teal" = "#17A2B8",
  "Orange" = "#FF7F0E",
  "Red" = "#D62728",
  "Purple" = "#9467BD",
  "Green" = "#2CA02C",
  "Gray" = "#6C757D"
)

theme_project <- function() {
  ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 14),
      plot.subtitle = ggplot2::element_text(size = 11),
      axis.title = ggplot2::element_text(face = "bold"),
      axis.text = ggplot2::element_text(color = "#2B2B2B"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(color = "#D9D9D9"),
      legend.position = "bottom",
      legend.title = ggplot2::element_text(face = "bold"),
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA)
    )
}

scale_color_project <- function(...) {
  ggplot2::scale_color_manual(values = unname(project_palette), ...)
}

scale_fill_project <- function(...) {
  ggplot2::scale_fill_manual(values = unname(project_palette), ...)
}

save_project_plot <- function(plot_object, filename, width = 8, height = 5, dpi = 300) {
  ggplot2::ggsave(
    filename = filename,
    plot = plot_object,
    width = width,
    height = height,
    dpi = dpi,
    bg = "white"
  )
}