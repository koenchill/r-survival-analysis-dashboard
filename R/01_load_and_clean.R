# ─────────────────────────────────────────────────────────────────────────────
# 01_load_and_clean.R
# Purpose : Load the SUPPORT2 clinical dataset from Vanderbilt Biostatistics,
#           sample 1,500 patients, clean and encode variables, and save a
#           processed file for all downstream scripts.
# Dataset : SUPPORT2 — Study to Understand Prognoses and Preferences for
#           Outcomes and Risks of Treatments (Knaus et al., 1995)
#           Source  : https://hbiostat.org/data/
# Output  : data/processed/support_clean.rds
#           data/processed/data_dictionary.csv
# ─────────────────────────────────────────────────────────────────────────────

library(tidyverse)
library(janitor)
library(here)

set.seed(42)  # reproducibility anchor

# ── 1. Load raw data ──────────────────────────────────────────────────────────
message("Loading SUPPORT2 dataset from Vanderbilt Biostatistics...")

load(url("https://hbiostat.org/data/repo/support2.sav"))

# The object loaded is named 'support2' — rename for clarity
raw <- support2
message(paste("✓ Raw dataset loaded:", nrow(raw), "rows,", ncol(raw), "columns"))

# Save a copy of raw data locally (untouched)
saveRDS(raw, here("data", "raw", "support2_raw.rds"))
message("✓ Raw data saved to data/raw/support2_raw.rds")

# ── 2. Sample 1,500 patients ─────────────────────────────────────────────────
df <- raw %>%
  slice_sample(n = 1500) %>%
  clean_names()   # snake_case all column names (janitor)

message(paste("✓ Sampled", nrow(df), "patients"))

# ── 3. Inspect structure ──────────────────────────────────────────────────────
glimpse(df)

# ── 4. Select and rename core variables ──────────────────────────────────────
# Key variable reference for SUPPORT2:
#   d.time   = days from study entry to death or censoring  → survival_time
#   death    = 1 if died, 0 if censored                     → event
#   age      = patient age in years
#   sex      = patient sex (male / female)
#   dzgroup  = disease group (primary diagnosis category)
#   num.co   = number of comorbidities
#   edu      = years of education
#   income   = household income category
#   avtisst  = TISS score (treatment intensity)
#   meanbp   = mean arterial blood pressure
#   hrt      = heart rate
#   resp     = respiratory rate
#   temp     = body temperature
#   sod      = serum sodium
#   crea     = serum creatinine (kidney function)
#   wblc     = white blood cell count

df_clean <- df %>%
  select(
    survival_time = d.time,
    event         = death,
    age,
    sex,
    disease_group = dzgroup,
    comorbidities = num.co,
    education_yrs = edu,
    income,
    tiss_score    = avtisst,
    mean_bp       = meanbp,
    heart_rate    = hrt,
    resp_rate     = resp,
    temperature   = temp,
    sodium        = sod,
    creatinine    = crea,
    wbc           = wblc
  ) %>%
  # ── 5. Type conversions ────────────────────────────────────────────────────
  mutate(
    # Outcome variables
    survival_time = as.numeric(survival_time),
    event         = as.integer(event),

    # Demographics
    age = as.numeric(age),
    sex = factor(sex, levels = c("male", "female"), labels = c("Male", "Female")),

    # Clinical groups
    disease_group = factor(disease_group),
    income        = factor(income),

    # Numeric clinical markers
    across(c(comorbidities, tiss_score, mean_bp, heart_rate,
             resp_rate, temperature, sodium, creatinine, wbc),
           as.numeric),

    # Derived: age groups (for stratified analysis)
    age_group = cut(age,
                    breaks = c(0, 50, 65, 75, Inf),
                    labels = c("< 50", "50–64", "65–74", "75+"),
                    right  = FALSE),

    # Derived: risk score proxy from comorbidities + creatinine + mean_bp
    # (simple index; proper risk stratification done in script 03)
    crude_risk_score = scale(comorbidities)[,1] +
                       scale(creatinine)[,1] -
                       scale(mean_bp)[,1]
  )

# ── 6. Check missingness ──────────────────────────────────────────────────────
miss_summary <- df_clean %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "n_missing") %>%
  mutate(pct_missing = round(n_missing / nrow(df_clean) * 100, 1)) %>%
  filter(n_missing > 0) %>%
  arrange(desc(pct_missing))

message("\nMissingness summary (variables with any NA):")
print(miss_summary)

# Remove rows missing survival time or event status (cannot model without these)
n_before <- nrow(df_clean)
df_clean <- df_clean %>%
  filter(!is.na(survival_time), !is.na(event), survival_time > 0)
n_after  <- nrow(df_clean)

message(paste0("\n✓ Removed ", n_before - n_after,
               " rows with missing survival outcome. Final n = ", n_after))

# ── 7. Summary statistics ─────────────────────────────────────────────────────
cat("\n── Patient Summary ──────────────────────────────\n")
cat("Total patients      :", nrow(df_clean), "\n")
cat("Events (deaths)     :", sum(df_clean$event == 1), "\n")
cat("Mortality rate      :", round(mean(df_clean$event == 1) * 100, 1), "%\n")
cat("Median survival     :", median(df_clean$survival_time, na.rm = TRUE), "days\n")
cat("Age range           :", min(df_clean$age, na.rm = TRUE),
    "–", max(df_clean$age, na.rm = TRUE), "years\n")
cat("Disease groups      :", nlevels(df_clean$disease_group), "\n")
cat("─────────────────────────────────────────────────\n")

# ── 8. Data dictionary ────────────────────────────────────────────────────────
data_dictionary <- tibble(
  variable     = names(df_clean),
  type         = sapply(df_clean, class),
  description  = c(
    "Days from study entry to death or censoring (primary time variable)",
    "Death indicator: 1 = died, 0 = censored (primary event variable)",
    "Patient age in years at enrollment",
    "Patient sex (Male / Female)",
    "Primary diagnosis group at admission",
    "Number of comorbid conditions",
    "Years of formal education",
    "Household income category",
    "Therapeutic Intervention Scoring System — measure of treatment intensity",
    "Mean arterial blood pressure (mmHg)",
    "Heart rate (beats per minute)",
    "Respiratory rate (breaths per minute)",
    "Body temperature (°C)",
    "Serum sodium (mEq/L)",
    "Serum creatinine — kidney function marker (mg/dL)",
    "White blood cell count (x1000/μL)",
    "Derived: age category for stratified analysis",
    "Derived: crude risk index from comorbidities, creatinine, and blood pressure"
  ),
  example_values = sapply(df_clean, function(x) {
    if (is.factor(x)) paste(levels(x)[1:min(3, nlevels(x))], collapse = " | ")
    else paste(round(head(x[!is.na(x)], 3), 2), collapse = ", ")
  })
)

write_csv(data_dictionary, here("data", "processed", "data_dictionary.csv"))
message("✓ Data dictionary saved to data/processed/data_dictionary.csv")

# ── 9. Save processed dataset ─────────────────────────────────────────────────
saveRDS(df_clean, here("data", "processed", "support_clean.rds"))
message("✓ Processed dataset saved to data/processed/support_clean.rds")
message("\n── Script 01 complete ──────────────────────────\n")
