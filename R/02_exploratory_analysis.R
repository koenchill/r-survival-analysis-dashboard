# ─────────────────────────────────────────────────────────────────────────────
# 02_exploratory_analysis.R
# Purpose : Build all exploratory visualizations using ggplot2 and extensions.
#           Covers: bar charts, histograms, density plots, boxplots,
#           scatter plots, facet grids, ggdist half-violins, ggrepel labels,
#           ggtext formatted titles, and theme customization.
# Input   : data/processed/support_clean.rds
# Output  : output/plots/01_*.png through output/plots/08_*.png
# ─────────────────────────────────────────────────────────────────────────────

library(tidyverse)
library(ggrepel)
library(ggdist)
library(ggtext)
library(gghighlight)
library(patchwork)
library(scales)
library(here)

# ── 0. Load data and set shared theme ────────────────────────────────────────
df <- readRDS(here("data", "processed", "support_clean.rds"))

# Project-wide plot theme — clean, publication-ready
theme_clinical <- function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title      = element_markdown(face = "bold", size = base_size + 2,
                                         margin = margin(b = 6)),
      plot.subtitle   = element_text(color = "grey40", size = base_size - 1,
                                     margin = margin(b = 10)),
      plot.caption    = element_text(color = "grey55", size = 9, hjust = 0),
      axis.title      = element_text(size = base_size - 1, color = "grey30"),
      axis.text       = element_text(size = base_size - 2, color = "grey30"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "grey90", linewidth = 0.4),
      legend.position = "bottom",
      legend.title    = element_text(size = base_size - 2),
      plot.margin     = margin(16, 16, 16, 16)
    )
}

# Color palette — accessible, clinical feel
clr_event   <- "#C0392B"   # red    = died
clr_censor  <- "#2980B9"   # blue   = censored / survived
clr_palette <- c("#2C3E50", "#E74C3C", "#27AE60", "#F39C12",
                 "#8E44AD", "#16A085", "#D35400", "#2980B9")

save_plot <- function(p, filename, w = 10, h = 6.5) {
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

# ── PLOT 1: Bar chart — Patient count by disease group ────────────────────────
p1 <- df %>%
  count(disease_group, event_label = ifelse(event == 1, "Died", "Censored")) %>%
  # fallback if above doesn't parse: group_by disease_group and count
  { df %>%
      mutate(outcome = factor(event, labels = c("Survived / Censored", "Died"))) %>%
      count(disease_group, outcome) } %>%
  mutate(disease_group = fct_reorder(disease_group, n, sum)) %>%
  ggplot(aes(x = disease_group, y = n, fill = outcome)) +
  geom_col(width = 0.7, alpha = 0.9) +
  geom_text(aes(label = n), position = position_stack(vjust = 0.5),
            size = 3.2, color = "white", fontface = "bold") +
  scale_fill_manual(values = c("Survived / Censored" = clr_censor,
                                "Died"                = clr_event)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  coord_flip() +
  labs(
    title    = "**Patient Distribution by Primary Diagnosis**",
    subtitle = "Stacked by survival outcome — color indicates death vs. censoring",
    x        = NULL,
    y        = "Number of Patients",
    fill     = "Outcome",
    caption  = "Source: SUPPORT2 dataset — Vanderbilt Biostatistics | n = 1,500"
  ) +
  theme_clinical()

save_plot(p1, "01_bar_disease_group.png")

# ── PLOT 2: Histogram — Distribution of survival time ────────────────────────
median_surv <- median(df$survival_time, na.rm = TRUE)

p2 <- df %>%
  ggplot(aes(x = survival_time)) +
  geom_histogram(aes(fill = after_stat(x > median_surv)),
                 bins = 40, color = "white", linewidth = 0.2, alpha = 0.85) +
  geom_vline(xintercept = median_surv, linetype = "dashed",
             color = "#E74C3C", linewidth = 0.9) +
  annotate("text",
           x     = median_surv + 20,
           y     = Inf,
           label = paste0("Median: ", round(median_surv), " days"),
           vjust = 1.5, hjust = 0, color = "#E74C3C",
           size  = 3.8, fontface = "bold") +
  scale_fill_manual(values = c("FALSE" = "#2980B9", "TRUE" = "#27AE60"),
                    labels  = c("Below median", "Above median"),
                    name    = "Survival vs. Median") +
  scale_x_continuous(labels = comma) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(
    title    = "**Distribution of Patient Survival Time**",
    subtitle = "Days from study entry to death or last follow-up",
    x        = "Survival Time (days)",
    y        = "Number of Patients",
    caption  = "Source: SUPPORT2 | Dashed line = median survival"
  ) +
  theme_clinical()

save_plot(p2, "02_histogram_survival_time.png")

# ── PLOT 3: Density plot — Survival time by event status ─────────────────────
p3 <- df %>%
  mutate(outcome = factor(event, labels = c("Censored (Survived)", "Died"))) %>%
  ggplot(aes(x = survival_time, fill = outcome, color = outcome)) +
  geom_density(alpha = 0.4, linewidth = 0.8) +
  scale_fill_manual(values  = c("Censored (Survived)" = clr_censor,
                                 "Died"                = clr_event)) +
  scale_color_manual(values = c("Censored (Survived)" = clr_censor,
                                 "Died"                = clr_event)) +
  scale_x_continuous(labels = comma) +
  labs(
    title    = "**Survival Time Distribution by Outcome**",
    subtitle = "Density curves reveal how death and censoring differ in timing",
    x        = "Survival Time (days)",
    y        = "Density",
    fill     = "Outcome",
    color    = "Outcome",
    caption  = "Source: SUPPORT2 | Curves normalized — area sums to 1 per group"
  ) +
  theme_clinical()

save_plot(p3, "03_density_survival_by_outcome.png")

# ── PLOT 4: ggdist half-violin + dots — Age by event status ──────────────────
# More informative than a boxplot; shows full distribution shape
p4 <- df %>%
  mutate(outcome = factor(event, labels = c("Censored", "Died"))) %>%
  ggplot(aes(x = outcome, y = age, fill = outcome, color = outcome)) +
  stat_halfeye(
    adjust  = 0.8,
    width   = 0.6,
    justification = -0.2,
    .width  = 0,
    point_colour = NA,
    alpha   = 0.7
  ) +
  geom_boxplot(
    width       = 0.15,
    outlier.shape = NA,
    alpha       = 0.5,
    color       = "grey30"
  ) +
  stat_dots(
    side       = "left",
    dotsize    = 0.4,
    justification = 1.1,
    binwidth   = 1.5,
    alpha      = 0.4
  ) +
  scale_fill_manual(values  = c("Censored" = clr_censor, "Died" = clr_event)) +
  scale_color_manual(values = c("Censored" = clr_censor, "Died" = clr_event)) +
  labs(
    title    = "**Patient Age Distribution by Survival Outcome**",
    subtitle = "Half-violin shows density; box shows median and IQR; dots show individual patients",
    x        = "Outcome",
    y        = "Age (years)",
    caption  = "Source: SUPPORT2 | Visualization: ggdist"
  ) +
  theme_clinical() +
  theme(legend.position = "none")

save_plot(p4, "04_halfeye_age_by_outcome.png")

# ── PLOT 5: Scatter plot — Age vs. survival time with ggrepel labels ─────────
# Label outliers: very old patients with very long survival
outliers <- df %>%
  filter(age > 80, survival_time > 500) %>%
  mutate(label = paste0("Age ", round(age), "\n", round(survival_time), " days"))

p5 <- df %>%
  mutate(outcome = factor(event, labels = c("Censored", "Died"))) %>%
  ggplot(aes(x = age, y = survival_time, color = outcome)) +
  geom_point(alpha = 0.35, size = 1.6) +
  geom_smooth(method = "loess", se = TRUE, linewidth = 1,
              color = "grey20", fill = "grey80", alpha = 0.3) +
  geom_label_repel(
    data        = outliers,
    aes(label   = label),
    size        = 3,
    color       = "grey20",
    fill        = "white",
    box.padding = 0.4,
    max.overlaps = 10,
    segment.color = "grey50"
  ) +
  scale_color_manual(values = c("Censored" = clr_censor, "Died" = clr_event)) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "**Age vs. Survival Time**",
    subtitle = "LOESS trend line with 95% CI | Labeled: elderly patients with long survival",
    x        = "Age at Enrollment (years)",
    y        = "Survival Time (days)",
    color    = "Outcome",
    caption  = "Source: SUPPORT2 | Labels: ggrepel"
  ) +
  theme_clinical()

save_plot(p5, "05_scatter_age_vs_survival.png")

# ── PLOT 6: Facet grid — Survival time density by disease group and sex ───────
p6 <- df %>%
  mutate(outcome = factor(event, labels = c("Censored", "Died"))) %>%
  ggplot(aes(x = survival_time, fill = outcome)) +
  geom_histogram(bins = 25, alpha = 0.75, color = "white", linewidth = 0.1) +
  facet_grid(sex ~ disease_group, scales = "free_y") +
  scale_fill_manual(values = c("Censored" = clr_censor, "Died" = clr_event)) +
  scale_x_continuous(labels = label_number(scale = 1/365, suffix = "yr")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(
    title    = "**Survival Time by Disease Group and Sex**",
    subtitle = "Each panel = one disease/sex combination | x-axis in years",
    x        = "Survival Time",
    y        = "Count",
    fill     = "Outcome",
    caption  = "Source: SUPPORT2 | Panels: ggplot2 facet_grid()"
  ) +
  theme_clinical(base_size = 10) +
  theme(
    strip.background = element_rect(fill = "grey92", color = NA),
    strip.text       = element_text(face = "bold", size = 9),
    panel.spacing    = unit(0.6, "lines")
  )

save_plot(p6, "06_facet_by_disease_and_sex.png", w = 14, h = 8)

# ── PLOT 7: Comorbidity count bar chart ──────────────────────────────────────
p7 <- df %>%
  mutate(
    outcome      = factor(event, labels = c("Censored", "Died")),
    comorbidities = factor(pmin(comorbidities, 5),
                           labels = c("0", "1", "2", "3", "4", "5+"))
  ) %>%
  count(comorbidities, outcome) %>%
  group_by(comorbidities) %>%
  mutate(pct = n / sum(n)) %>%
  ungroup() %>%
  ggplot(aes(x = comorbidities, y = pct, fill = outcome)) +
  geom_col(width = 0.65, alpha = 0.9) +
  geom_text(aes(label = scales::percent(pct, accuracy = 1)),
            position = position_stack(vjust = 0.5),
            size = 3.3, color = "white", fontface = "bold") +
  scale_fill_manual(values = c("Censored" = clr_censor, "Died" = clr_event)) +
  scale_y_continuous(labels = percent_format(), expand = expansion(mult = c(0, 0.02))) +
  labs(
    title    = "**Mortality Rate by Number of Comorbid Conditions**",
    subtitle = "More comorbidities associate with higher death proportion",
    x        = "Number of Comorbidities",
    y        = "Proportion of Patients",
    fill     = "Outcome",
    caption  = "Source: SUPPORT2 | 5+ combines all patients with 5 or more conditions"
  ) +
  theme_clinical()

save_plot(p7, "07_comorbidity_mortality_rate.png")

# ── PLOT 8: Patchwork composite summary panel ─────────────────────────────────
# Combine 3 key charts into one shareable figure
p8 <- (p2 | p3) / p4 +
  plot_annotation(
    title   = "Clinical Overview: SUPPORT2 Patient Cohort",
    subtitle = "Top row: survival time distribution and density by outcome | Bottom: age by outcome",
    caption = "Data: SUPPORT2, Vanderbilt Biostatistics | Analysis: R / ggplot2 / ggdist / patchwork",
    theme   = theme(
      plot.title    = element_text(size = 15, face = "bold"),
      plot.subtitle = element_text(size = 11, color = "grey40"),
      plot.caption  = element_text(size = 9,  color = "grey55")
    )
  )

save_plot(p8, "08_composite_overview.png", w = 14, h = 10)

message("\n── Script 02 complete: 8 plots saved to output/plots/ ─────────────\n")
