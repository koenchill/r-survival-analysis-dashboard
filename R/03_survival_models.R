# ─────────────────────────────────────────────────────────────────────────────
# 03_survival_models.R
# Purpose : Fit Kaplan-Meier survival curves, run log-rank tests, fit Cox
#           proportional hazards model, check assumptions, create risk groups,
#           and export model objects for use in the dashboard report.
# Input   : data/processed/support_clean.rds
# Output  : data/processed/model_objects.rds
#           output/plots/09_*.png through output/plots/13_*.png
# ─────────────────────────────────────────────────────────────────────────────

library(tidyverse)
library(survival)
library(survminer)
library(gtsummary)
library(gghighlight)
library(patchwork)
library(scales)
library(here)

# ── 0. Load data and theme ────────────────────────────────────────────────────
df <- readRDS(here("data", "processed", "support_clean.rds"))

theme_clinical <- function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title      = element_text(face = "bold", size = base_size + 2,
                                     margin = margin(b = 6)),
      plot.subtitle   = element_text(color = "grey40", size = base_size - 1,
                                     margin = margin(b = 10)),
      plot.caption    = element_text(color = "grey55", size = 9, hjust = 0),
      axis.title      = element_text(size = base_size - 1, color = "grey30"),
      axis.text       = element_text(size = base_size - 2, color = "grey30"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "grey90", linewidth = 0.4),
      legend.position = "bottom",
      plot.margin     = margin(16, 16, 16, 16)
    )
}

save_plot <- function(p, filename, w = 10, h = 7) {
  ggsave(
    filename = here("output", "plots", filename),
    plot     = p,
    width    = w,
    height   = h,
    dpi      = 180,
    bg       = "white"
  )
  message(paste("✓ Saved:", filename))
}

# ── 1. Build Surv object ──────────────────────────────────────────────────────
surv_obj <- Surv(time  = df$survival_time,
                 event = df$event)

# ── 2. Overall Kaplan-Meier curve ────────────────────────────────────────────
km_overall <- survfit(surv_obj ~ 1, data = df)

summary_overall <- surv_summary(km_overall)
median_survival  <- surv_median(km_overall)$median

p9 <- ggsurvplot(
  fit         = km_overall,
  data        = df,
  conf.int    = TRUE,
  risk.table  = TRUE,
  risk.table.height = 0.25,
  surv.median.line  = "hv",
  palette     = "#2C3E50",
  xlab        = "Time (days)",
  ylab        = "Survival Probability",
  title       = "Overall Survival Curve — SUPPORT2 Cohort",
  subtitle    = paste0("Median survival: ", round(median_survival),
                       " days | n = ", nrow(df),
                       " | Events: ", sum(df$event)),
  ggtheme     = theme_clinical(),
  font.main   = c(14, "bold"),
  font.submain = c(11, "plain", "grey40")
)

# Save survminer object (uses ggsave differently)
surv_plot_file <- here("output", "plots", "09_km_overall.png")
ggsave(surv_plot_file,
       print(p9, newpage = FALSE),
       width = 10, height = 8, dpi = 180, bg = "white")
message("✓ Saved: 09_km_overall.png")

# ── 3. KM by sex ──────────────────────────────────────────────────────────────
km_sex    <- survfit(surv_obj ~ sex, data = df)
lr_sex    <- survdiff(surv_obj ~ sex, data = df)
pval_sex  <- 1 - pchisq(lr_sex$chisq, df = length(lr_sex$n) - 1)

p10 <- ggsurvplot(
  fit        = km_sex,
  data       = df,
  conf.int   = TRUE,
  pval       = TRUE,
  pval.method = TRUE,
  risk.table = TRUE,
  risk.table.height = 0.25,
  surv.median.line  = "hv",
  palette    = c("#2980B9", "#E74C3C"),
  legend.labs = levels(df$sex),
  xlab       = "Time (days)",
  ylab       = "Survival Probability",
  title      = "Survival by Sex",
  subtitle   = paste0("Log-rank p = ", formatC(pval_sex, format = "e", digits = 2)),
  ggtheme    = theme_clinical()
)

ggsave(here("output", "plots", "10_km_by_sex.png"),
       print(p10, newpage = FALSE),
       width = 10, height = 8, dpi = 180, bg = "white")
message("✓ Saved: 10_km_by_sex.png")

# ── 4. KM by disease group ────────────────────────────────────────────────────
km_disease <- survfit(surv_obj ~ disease_group, data = df)
lr_disease <- survdiff(surv_obj ~ disease_group, data = df)
pval_dis   <- 1 - pchisq(lr_disease$chisq, df = length(lr_disease$n) - 1)

p11 <- ggsurvplot(
  fit        = km_disease,
  data       = df,
  conf.int   = FALSE,   # suppress for readability with many groups
  pval       = TRUE,
  risk.table = TRUE,
  risk.table.height = 0.30,
  surv.median.line  = "h",
  palette    = "Dark2",
  xlab       = "Time (days)",
  ylab       = "Survival Probability",
  title      = "Survival by Primary Disease Group",
  subtitle   = paste0("Log-rank p = ", formatC(pval_dis, format = "e", digits = 2)),
  ggtheme    = theme_clinical(),
  legend     = "right"
)

ggsave(here("output", "plots", "11_km_by_disease.png"),
       print(p11, newpage = FALSE),
       width = 12, height = 9, dpi = 180, bg = "white")
message("✓ Saved: 11_km_by_disease.png")

# ── 5. Cox Proportional Hazards Model ────────────────────────────────────────
cox_model <- coxph(
  Surv(survival_time, event) ~
    age +
    sex +
    disease_group +
    comorbidities +
    creatinine +
    mean_bp +
    heart_rate +
    tiss_score,
  data  = df,
  ties  = "efron",
  x     = TRUE   # keep design matrix for concordance
)

cat("\n── Cox Model Summary ──────────────────────────────\n")
print(summary(cox_model))

# ── 6. Proportional hazards assumption check ──────────────────────────────────
ph_test <- cox.zph(cox_model)
cat("\n── Schoenfeld Residuals (PH Test) ─────────────────\n")
print(ph_test)

# Plot Schoenfeld residuals
ph_plot_file <- here("output", "plots", "12_schoenfeld_residuals.png")
png(ph_plot_file, width = 1800, height = 1200, res = 180)
par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))
plot(ph_test)
dev.off()
message("✓ Saved: 12_schoenfeld_residuals.png")

# ── 7. Hazard ratio forest plot (gtsummary + ggplot2) ─────────────────────────
cox_tbl <- tbl_regression(
  cox_model,
  exponentiate = TRUE,
  label = list(
    age           ~ "Age (years)",
    sex           ~ "Sex",
    disease_group ~ "Disease Group",
    comorbidities ~ "Comorbidities (n)",
    creatinine    ~ "Creatinine (mg/dL)",
    mean_bp       ~ "Mean BP (mmHg)",
    heart_rate    ~ "Heart Rate (bpm)",
    tiss_score    ~ "TISS Score"
  )
) %>%
  add_n() %>%
  add_nevent() %>%
  bold_p(t = 0.05) %>%
  bold_labels() %>%
  italicize_levels()

# Print the table (renders in RStudio Viewer)
cox_tbl

# Also save a forest plot as a ggplot object
cox_forest_data <- broom::tidy(cox_model, exponentiate = TRUE, conf.int = TRUE) %>%
  filter(!str_detect(term, "Intercept")) %>%
  mutate(
    term      = str_replace_all(term, "disease_group", "Dx: "),
    term      = str_replace_all(term, "sex", "Sex: "),
    term      = factor(term, levels = rev(term)),
    sig       = p.value < 0.05,
    direction = ifelse(estimate > 1, "Increased risk", "Decreased risk")
  )

p12b <- cox_forest_data %>%
  ggplot(aes(x = estimate, y = term, color = direction, alpha = sig)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey50",
             linewidth = 0.8) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                 height = 0.25, linewidth = 0.7) +
  geom_point(size = 3.5) +
  scale_x_log10(breaks = c(0.5, 0.75, 1.0, 1.25, 1.5, 2.0, 3.0)) +
  scale_color_manual(values = c("Increased risk" = "#C0392B",
                                "Decreased risk" = "#27AE60")) +
  scale_alpha_manual(values = c("TRUE" = 1, "FALSE" = 0.45),
                     guide = "none") +
  labs(
    title    = "Cox Model: Hazard Ratios with 95% Confidence Intervals",
    subtitle = "Log-scale x-axis | Faded points = non-significant (p ≥ 0.05)",
    x        = "Hazard Ratio (log scale)",
    y        = NULL,
    color    = "Effect Direction",
    caption  = "Source: SUPPORT2 | Cox PH model | Reference: HR = 1.0"
  ) +
  theme_clinical() +
  theme(legend.position = "top")

save_plot(p12b, "12b_cox_forest_plot.png", w = 11, h = 7)

# ── 8. Risk stratification from Cox linear predictor ─────────────────────────
# Use the model's linear predictor (log hazard score) to assign risk groups
df <- df %>%
  mutate(
    lp_score   = predict(cox_model, type = "lp"),
    risk_group = cut(lp_score,
                     breaks = quantile(lp_score, probs = c(0, 1/3, 2/3, 1),
                                       na.rm = TRUE),
                     labels = c("Low Risk", "Moderate Risk", "High Risk"),
                     include.lowest = TRUE)
  )

# Save updated data with risk scores
saveRDS(df, here("data", "processed", "support_clean.rds"))
message("✓ Risk groups added and dataset re-saved")

cat("\n── Risk Group Distribution ────────────────────────\n")
df %>%
  count(risk_group) %>%
  mutate(pct = scales::percent(n / sum(n))) %>%
  print()

# ── 9. KM by predicted risk group ────────────────────────────────────────────
surv_obj_risk <- Surv(df$survival_time, df$event)
km_risk       <- survfit(surv_obj_risk ~ risk_group, data = df)
lr_risk       <- survdiff(surv_obj_risk ~ risk_group, data = df)
pval_risk     <- 1 - pchisq(lr_risk$chisq, df = length(lr_risk$n) - 1)

p13 <- ggsurvplot(
  fit        = km_risk,
  data       = df,
  conf.int   = TRUE,
  pval       = TRUE,
  risk.table = TRUE,
  risk.table.height = 0.25,
  surv.median.line  = "hv",
  palette    = c("#27AE60", "#F39C12", "#C0392B"),
  legend.labs = c("Low Risk", "Moderate Risk", "High Risk"),
  xlab       = "Time (days)",
  ylab       = "Survival Probability",
  title      = "Survival by Predicted Risk Group",
  subtitle   = paste0("Risk groups derived from Cox model linear predictor | ",
                      "Log-rank p = ", formatC(pval_risk, format = "e", digits = 2)),
  ggtheme    = theme_clinical()
)

ggsave(here("output", "plots", "13_km_by_risk_group.png"),
       print(p13, newpage = FALSE),
       width = 10, height = 8, dpi = 180, bg = "white")
message("✓ Saved: 13_km_by_risk_group.png")

# ── 10. Save all model objects for the report ─────────────────────────────────
model_objects <- list(
  km_overall   = km_overall,
  km_sex       = km_sex,
  km_disease   = km_disease,
  km_risk      = km_risk,
  cox_model    = cox_model,
  cox_tbl      = cox_tbl,
  ph_test      = ph_test,
  pval_sex     = pval_sex,
  pval_disease = pval_dis,
  pval_risk    = pval_risk,
  c_index      = cox_model$concordance[["concordance"]]
)

saveRDS(model_objects, here("data", "processed", "model_objects.rds"))
message("✓ Model objects saved to data/processed/model_objects.rds")

# ── 11. Key findings summary ──────────────────────────────────────────────────
cat("\n── Key Findings ────────────────────────────────────\n")
cat("Median overall survival    :", round(median_survival), "days\n")
cat("Cox concordance (C-index)  :", round(cox_model$concordance[["concordance"]], 3), "\n")
cat("PH test global p-value     :", round(ph_test$table["GLOBAL", "p"], 4), "\n")
cat("Log-rank (sex) p-value     :", formatC(pval_sex, format = "e", digits = 2), "\n")
cat("Log-rank (disease) p-value :", formatC(pval_dis, format = "e", digits = 2), "\n")
cat("Log-rank (risk groups) p   :", formatC(pval_risk, format = "e", digits = 2), "\n")
cat("────────────────────────────────────────────────────\n")
message("\n── Script 03 complete ──────────────────────────────\n")
