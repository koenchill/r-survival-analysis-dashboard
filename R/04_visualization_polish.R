# ─────────────────────────────────────────────────────────────────────────────
# 04_visualization_polish.R
# Purpose : Create final presentation-grade charts using ggplot2 extensions
#           (ggtext, ggrepel, gghighlight, ggdist, patchwork, ggpubr).
#           These are the charts that go into the final report and README.
# Input   : data/processed/support_clean.rds
#           data/processed/model_objects.rds
# Output  : output/plots/14_*.png through output/plots/17_*.png
# ─────────────────────────────────────────────────────────────────────────────

library(tidyverse)
library(survival)
library(survminer)
library(ggtext)
library(ggrepel)
library(gghighlight)
library(ggdist)
library(ggpubr)
library(patchwork)
library(scales)
library(here)

# ── 0. Load data and models ──────────────────────────────────────────────────
df      <- readRDS(here("data", "processed", "support_clean.rds"))
models  <- readRDS(here("data", "processed", "model_objects.rds"))

save_plot <- function(p, filename, w = 11, h = 7) {
  ggsave(
    filename = here("output", "plots", filename),
    plot     = p,
    width    = w,
    height   = h,
    dpi      = 200,
    bg       = "white"
  )
  message(paste("✓ Saved:", filename))
}

# ── PLOT 14: Risk group distribution — ggdist raincloud ──────────────────────
p14 <- df %>%
  filter(!is.na(risk_group)) %>%
  ggplot(aes(x = risk_group, y = survival_time,
             fill = risk_group, color = risk_group)) +
  stat_halfeye(
    adjust = 0.7, width = 0.55, justification = -0.25,
    .width = c(0.5, 0.9), point_size = 1.5, alpha = 0.75
  ) +
  geom_boxplot(
    width = 0.15, outlier.shape = NA,
    color = "grey25", alpha = 0.5, linewidth = 0.6
  ) +
  scale_fill_manual(values = c(
    "Low Risk"      = "#27AE60",
    "Moderate Risk" = "#F39C12",
    "High Risk"     = "#C0392B"
  )) +
  scale_color_manual(values = c(
    "Low Risk"      = "#27AE60",
    "Moderate Risk" = "#F39C12",
    "High Risk"     = "#C0392B"
  )) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "**Survival Time Distribution Across Predicted Risk Groups**",
    subtitle = "Risk groups derived from Cox model linear predictor score<br>
    <span style='color:#27AE60'>**Low Risk**</span> · 
    <span style='color:#F39C12'>**Moderate Risk**</span> · 
    <span style='color:#C0392B'>**High Risk**</span>",
    x        = "Predicted Risk Group",
    y        = "Survival Time (days)",
    caption  = "Source: SUPPORT2 | Visualization: ggdist | Model: Cox PH"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title      = element_markdown(face = "bold", size = 15),
    plot.subtitle   = element_markdown(color = "grey40", size = 11,
                                       margin = margin(b = 10)),
    plot.caption    = element_text(color = "grey55", size = 9),
    legend.position = "none",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

save_plot(p14, "14_raincloud_risk_groups.png")

# ── PLOT 15: Creatinine by risk group — gghighlight focus ────────────────────
creatinine_medians <- df %>%
  filter(!is.na(risk_group)) %>%
  group_by(risk_group) %>%
  summarise(median_creat = median(creatinine, na.rm = TRUE), .groups = "drop")

p15_base <- df %>%
  filter(!is.na(risk_group), !is.na(creatinine)) %>%
  ggplot(aes(x = creatinine, fill = risk_group)) +
  geom_histogram(bins = 35, alpha = 0.85, color = "white", linewidth = 0.15) +
  scale_fill_manual(values = c(
    "Low Risk"      = "#27AE60",
    "Moderate Risk" = "#F39C12",
    "High Risk"     = "#C0392B"
  )) +
  scale_x_continuous(limits = c(0, 10), labels = number_format(accuracy = 0.1)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  facet_wrap(~risk_group, ncol = 1, scales = "free_y") +
  geom_vline(
    data = creatinine_medians,
    aes(xintercept = median_creat, color = risk_group),
    linetype = "dashed", linewidth = 1
  ) +
  scale_color_manual(values = c(
    "Low Risk"      = "#1A7A48",
    "Moderate Risk" = "#C17D00",
    "High Risk"     = "#922B21"
  )) +
  labs(
    title    = "**Serum Creatinine Distribution by Risk Group**",
    subtitle = "Higher creatinine (kidney dysfunction) concentrates in the High Risk group\nDashed line = group median",
    x        = "Creatinine (mg/dL)",
    y        = "Number of Patients",
    caption  = "Source: SUPPORT2 | Creatinine clipped at 10 mg/dL for readability"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_markdown(face = "bold", size = 14),
    plot.subtitle    = element_text(color = "grey40", size = 10),
    strip.background = element_rect(fill = "grey92", color = NA),
    strip.text       = element_text(face = "bold"),
    legend.position  = "none",
    panel.grid.minor = element_blank()
  )

save_plot(p15_base, "15_creatinine_by_risk_group.png", w = 9, h = 9)

# ── PLOT 16: Mean BP vs. Survival colored by risk — ggrepel for extremes ─────
# Find patients with extreme combinations (high BP + very short survival)
extremes <- df %>%
  filter(!is.na(risk_group)) %>%
  filter(
    (mean_bp > quantile(mean_bp, 0.95, na.rm = TRUE) |
     mean_bp < quantile(mean_bp, 0.05, na.rm = TRUE)) &
    survival_time < 100
  ) %>%
  mutate(label = paste0("BP:", round(mean_bp), "\n", round(survival_time), "d"))

p16 <- df %>%
  filter(!is.na(risk_group)) %>%
  ggplot(aes(x = mean_bp, y = survival_time, color = risk_group)) +
  geom_point(alpha = 0.3, size = 1.4) +
  geom_smooth(aes(group = risk_group), method = "lm", se = FALSE,
              linewidth = 1.1, alpha = 0.9) +
  geom_label_repel(
    data        = extremes,
    aes(label   = label),
    size        = 2.8,
    color       = "grey20",
    fill        = alpha("white", 0.85),
    box.padding = 0.4,
    max.overlaps = 12,
    segment.color = "grey60"
  ) +
  scale_color_manual(values = c(
    "Low Risk"      = "#27AE60",
    "Moderate Risk" = "#F39C12",
    "High Risk"     = "#C0392B"
  )) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "**Mean Blood Pressure vs. Survival Time by Risk Group**",
    subtitle = "Linear trend lines by group | Labeled: extreme BP with short survival",
    x        = "Mean Arterial Blood Pressure (mmHg)",
    y        = "Survival Time (days)",
    color    = "Risk Group",
    caption  = "Source: SUPPORT2 | Labels: ggrepel | Trend: OLS per group"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title      = element_markdown(face = "bold", size = 14),
    plot.subtitle   = element_text(color = "grey40", size = 10),
    panel.grid.minor = element_blank(),
    legend.position = "top"
  )

save_plot(p16, "16_bp_vs_survival_by_risk.png")

# ── PLOT 17: Publication-ready composite — ggpubr arrangement ─────────────────
# Mortality rate by age group (for composite)
p_age_mort <- df %>%
  filter(!is.na(age_group)) %>%
  group_by(age_group) %>%
  summarise(
    n             = n(),
    deaths        = sum(event == 1),
    mortality_pct = deaths / n * 100,
    .groups = "drop"
  ) %>%
  ggplot(aes(x = age_group, y = mortality_pct, fill = age_group)) +
  geom_col(width = 0.6, alpha = 0.85) +
  geom_text(aes(label = paste0(round(mortality_pct), "%\n(n=", n, ")")),
            vjust = -0.3, size = 3.5, color = "grey25", fontface = "bold") +
  scale_fill_manual(values = c("#4A90D9", "#5BA85A", "#E8A838", "#D95A4A")) +
  scale_y_continuous(
    limits = c(0, 100),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.1))
  ) +
  labs(
    title   = "Mortality Rate by Age Group",
    x       = "Age Group",
    y       = "Mortality (%)",
    caption = "Source: SUPPORT2"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none",
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        plot.title = element_text(face = "bold"))

# Risk group counts
p_risk_counts <- df %>%
  filter(!is.na(risk_group)) %>%
  mutate(outcome = factor(event, labels = c("Censored", "Died"))) %>%
  count(risk_group, outcome) %>%
  ggplot(aes(x = risk_group, y = n, fill = outcome)) +
  geom_col(width = 0.6, alpha = 0.85) +
  geom_text(aes(label = n),
            position = position_stack(vjust = 0.5),
            color = "white", fontface = "bold", size = 3.5) +
  scale_fill_manual(values = c("Censored" = "#2980B9", "Died" = "#C0392B")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(
    title   = "Outcomes by Predicted Risk Group",
    x       = "Risk Group",
    y       = "Patients",
    fill    = "Outcome",
    caption = "Source: SUPPORT2"
  ) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        plot.title = element_text(face = "bold"),
        legend.position = "bottom")

# Arrange with patchwork
p17 <- (p_age_mort | p_risk_counts) +
  plot_annotation(
    title   = "Patient Risk Profile — SUPPORT2 Cohort",
    subtitle = "Left: mortality climbs with age | Right: predicted risk aligns with actual outcomes",
    caption = "Data: SUPPORT2, Vanderbilt Biostatistics | Analysis: R / ggplot2 / patchwork",
    theme   = theme(
      plot.title    = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 11, color = "grey40"),
      plot.caption  = element_text(size = 9, color = "grey55")
    )
  )

save_plot(p17, "17_composite_risk_profile.png", w = 13, h = 6)

message("\n── Script 04 complete: 4 polished plots saved ──────────────────────\n")
