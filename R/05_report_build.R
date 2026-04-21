# ─────────────────────────────────────────────────────────────────────────────
# 05_report_build.R
# Purpose : Orchestrate the full pipeline and render the Quarto report.
#           Run this script to execute all analysis steps end-to-end and
#           produce the final HTML dashboard in docs/.
# Usage   :
#   Option A — Run in RStudio: source("R/05_report_build.R")
#   Option B — From terminal : Rscript R/05_report_build.R
#   Option C — Manual render : quarto render report/final_report.qmd
# ─────────────────────────────────────────────────────────────────────────────

library(here)

cat("
╔══════════════════════════════════════════════════════════════╗
║   Clinical Survival Analysis Dashboard — Build Pipeline      ║
║   Dataset: SUPPORT2 | Vanderbilt Biostatistics               ║
╚══════════════════════════════════════════════════════════════╝
\n")

# ── Helper: timed step runner ─────────────────────────────────────────────────
run_step <- function(step_num, script_name, description) {
  cat(sprintf("\n[Step %d] %s\n", step_num, description))
  cat(rep("─", 60), "\n", sep = "")
  start_time <- proc.time()

  tryCatch(
    source(here("R", script_name)),
    error = function(e) {
      cat(sprintf("\n✗ ERROR in %s:\n  %s\n", script_name, conditionMessage(e)))
      stop(e)
    }
  )

  elapsed <- round((proc.time() - start_time)[["elapsed"]], 1)
  cat(sprintf("\n✓ Step %d complete in %.1f seconds\n", step_num, elapsed))
}

# ── Pipeline execution ────────────────────────────────────────────────────────
pipeline_start <- proc.time()

run_step(1, "00_session_info.R",        "Capture session info")
run_step(2, "01_load_and_clean.R",       "Load and clean SUPPORT2 data")
run_step(3, "02_exploratory_analysis.R", "Build exploratory plots (8 charts)")
run_step(4, "03_survival_models.R",      "Fit survival models (KM + Cox)")
run_step(5, "04_visualization_polish.R", "Generate polished final charts")

# ── Render Quarto report ──────────────────────────────────────────────────────
cat("\n[Step 6] Render Quarto report to docs/\n")
cat(rep("─", 60), "\n", sep = "")

# Check if quarto CLI is available
quarto_available <- nchar(Sys.which("quarto")) > 0

if (quarto_available) {
  result <- system(
    paste(
      "quarto render",
      here("report", "final_report.qmd"),
      "--output-dir", here("docs")
    ),
    intern = TRUE
  )
  cat(paste(result, collapse = "\n"), "\n")
  cat("✓ Report rendered to docs/final_report.html\n")
} else {
  # Fallback: use quarto R package if installed
  if (requireNamespace("quarto", quietly = TRUE)) {
    quarto::quarto_render(
      input      = here("report", "final_report.qmd"),
      output_dir = here("docs")
    )
    cat("✓ Report rendered via quarto R package\n")
  } else {
    cat("⚠ Quarto not found. To render manually:\n")
    cat("  1. Install Quarto from https://quarto.org/docs/get-started/\n")
    cat("  2. Run: quarto render report/final_report.qmd --output-dir docs\n")
    cat("  — OR —\n")
    cat("  install.packages('quarto')\n")
    cat("  quarto::quarto_render('report/final_report.qmd', output_dir = 'docs')\n")
  }
}

# ── Total time ────────────────────────────────────────────────────────────────
total_time <- round((proc.time() - pipeline_start)[["elapsed"]], 1)

cat(sprintf("
╔══════════════════════════════════════════════════════════════╗
║   Pipeline complete in %.1f seconds                          
║   Output: docs/final_report.html                             
║   To publish: push to GitHub → enable Pages from /docs       
╚══════════════════════════════════════════════════════════════╝
\n", total_time))
