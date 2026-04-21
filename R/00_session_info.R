# ─────────────────────────────────────────────────────────────────────────────
# 00_session_info.R
# Purpose : Capture and save full R session info for reproducibility.
#           Run this script after any package install or update.
# Output  : session_info.txt in project root
# ─────────────────────────────────────────────────────────────────────────────

library(here)

# ── 1. Print to console ───────────────────────────────────────────────────────
sessionInfo()

# ── 2. Save to file ───────────────────────────────────────────────────────────
session_output <- capture.output(sessionInfo())

writeLines(
  c(
    paste("Session captured:", Sys.time()),
    paste("Platform:", Sys.info()["sysname"]),
    "",
    session_output
  ),
  con = here("session_info.txt")
)

message("✓ session_info.txt written to project root.")

# ── 3. Package inventory ──────────────────────────────────────────────────────
# List all packages used across project scripts
project_packages <- c(
  "tidyverse",
  "survival",
  "survminer",
  "gtsummary",
  "patchwork",
  "ggpubr",
  "ggrepel",
  "ggdist",
  "ggtext",
  "gghighlight",
  "scales",
  "here",
  "janitor",
  "gt",
  "renv"
)

installed <- installed.packages()[, "Version"]

pkg_check <- data.frame(
  package = project_packages,
  installed_version = installed[project_packages],
  stringsAsFactors = FALSE
)

missing_pkgs <- pkg_check[is.na(pkg_check$installed_version), "package"]

if (length(missing_pkgs) > 0) {
  message("⚠ The following packages are NOT installed:")
  message(paste(" -", missing_pkgs, collapse = "\n"))
  message("\nInstall them with:")
  message(paste0('install.packages(c("', paste(missing_pkgs, collapse = '", "'), '"))'))
} else {
  message("✓ All project packages are installed.")
  print(pkg_check)
}
