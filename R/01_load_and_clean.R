# 01_load_and_clean.R
# Purpose : Load the SUPPORT2 clinical dataset, sample 1,500 patients,
# clean and encode variables, and save processed outputs.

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
  "Hmisc",
  "dplyr",
  "tidyr",
  "readr",
  "janitor",
  "here",
  "tibble"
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

set.seed(42)

dir.create(here::here("data"), showWarnings = FALSE, recursive = TRUE)
dir.create(here::here("data", "raw"), showWarnings = FALSE, recursive = TRUE)
dir.create(here::here("data", "processed"), showWarnings = FALSE, recursive = TRUE)
dir.create(here::here("report"), showWarnings = FALSE, recursive = TRUE)

message("Loading SUPPORT2 dataset from Vanderbilt Biostatistics via Hmisc...")

Hmisc::getHdata("support2")

if (!exists("support2")) {
  stop("support2 was not loaded.")
}

raw <- tibble::as_tibble(support2) %>%
  janitor::clean_names()

required_columns <- c(
  "d_time",
  "death",
  "age",
  "sex",
  "dzgroup",
  "num_co",
  "edu",
  "income",
  "avtisst",
  "meanbp",
  "hrt",
  "resp",
  "temp",
  "sod",
  "crea",
  "wblc"
)

missing_columns <- setdiff(required_columns, names(raw))
if (length(missing_columns) > 0) {
  stop(
    paste(
      "Dataset is missing required columns:",
      paste(missing_columns, collapse = ", ")
    )
  )
}

message(sprintf("Raw dataset loaded: %s rows, %s columns", nrow(raw), ncol(raw)))

saveRDS(raw, here::here("data", "raw", "support2_raw.rds"))
message("Raw data saved to data/raw/support2_raw.rds")

sample_size <- min(1500, nrow(raw))

df <- raw %>%
  dplyr::slice_sample(n = sample_size)

message(sprintf("Sampled %s patients", nrow(df)))

df_clean <- df %>%
  dplyr::transmute(
    survival_time = as.numeric(d_time),
    event = as.integer(death),
    age = as.numeric(age),
    sex = dplyr::case_when(
      suppressWarnings(as.numeric(as.character(sex))) == 1 ~ "Male",
      suppressWarnings(as.numeric(as.character(sex))) == 0 ~ "Female",
      tolower(as.character(sex)) %in% c("male", "m") ~ "Male",
      tolower(as.character(sex)) %in% c("female", "f") ~ "Female",
      TRUE ~ NA_character_
    ),
    disease_group = as.character(dzgroup),
    comorbidities = as.numeric(num_co),
    education_yrs = as.numeric(edu),
    income = as.character(income),
    tiss_score = as.numeric(avtisst),
    mean_bp = as.numeric(meanbp),
    heart_rate = as.numeric(hrt),
    resp_rate = as.numeric(resp),
    temperature = as.numeric(temp),
    sodium = as.numeric(sod),
    creatinine = as.numeric(crea),
    wbc = as.numeric(wblc)
  ) %>%
  dplyr::mutate(
    event = dplyr::if_else(event == 1L, 1L, 0L),
    sex = factor(sex, levels = c("Male", "Female")),
    disease_group = factor(disease_group),
    income = factor(income),
    age_group = cut(
      age,
      breaks = c(0, 50, 65, 75, Inf),
      labels = c("<50", "50-64", "65-74", "75+"),
      right = FALSE
    )
  )

safe_zscore <- function(x) {
  if (all(is.na(x))) {
    return(rep(NA_real_, length(x)))
  }
  s <- stats::sd(x, na.rm = TRUE)
  if (is.na(s) || s == 0) {
    return(rep(0, length(x)))
  }
  as.numeric((x - mean(x, na.rm = TRUE)) / s)
}

df_clean <- df_clean %>%
  dplyr::mutate(
    crude_risk_score =
      safe_zscore(comorbidities) +
      safe_zscore(creatinine) -
      safe_zscore(mean_bp)
  )

missing_summary <- df_clean %>%
  dplyr::summarise(dplyr::across(dplyr::everything(), ~ sum(is.na(.)))) %>%
  tidyr::pivot_longer(
    cols = dplyr::everything(),
    names_to = "variable",
    values_to = "n_missing"
  ) %>%
  dplyr::mutate(
    pct_missing = round((n_missing / nrow(df_clean)) * 100, 1)
  ) %>%
  dplyr::arrange(dplyr::desc(pct_missing), variable)

n_before <- nrow(df_clean)

df_clean <- df_clean %>%
  dplyr::filter(
    !is.na(survival_time),
    !is.na(event),
    survival_time > 0
  )

n_after <- nrow(df_clean)
rows_removed <- n_before - n_after

patient_summary <- c(
  "SUPPORT2 load and clean completed successfully.",
  sprintf("Raw rows: %s", nrow(raw)),
  sprintf("Sampled rows: %s", sample_size),
  sprintf("Final rows: %s", nrow(df_clean)),
  sprintf("Rows removed for missing or invalid survival outcome: %s", rows_removed),
  sprintf("Deaths: %s", sum(df_clean$event == 1, na.rm = TRUE)),
  sprintf("Censored: %s", sum(df_clean$event == 0, na.rm = TRUE)),
  sprintf("Mortality rate: %.1f%%", mean(df_clean$event == 1, na.rm = TRUE) * 100),
  sprintf("Median survival: %.1f days", stats::median(df_clean$survival_time, na.rm = TRUE)),
  sprintf("Age range: %.1f to %.1f years", min(df_clean$age, na.rm = TRUE), max(df_clean$age, na.rm = TRUE)),
  sprintf("Disease groups: %s", nlevels(df_clean$disease_group))
)

data_dictionary <- tibble::tibble(
  variable = names(df_clean),
  type = vapply(df_clean, function(x) paste(class(x), collapse = ", "), character(1)),
  description = c(
    "Days from study entry to death or censoring",
    "Death indicator, 1 equals died and 0 equals censored",
    "Patient age in years at enrollment",
    "Patient sex",
    "Primary diagnosis group at admission",
    "Number of comorbid conditions",
    "Years of formal education",
    "Household income category",
    "Therapeutic Intervention Scoring System value",
    "Mean arterial blood pressure in mmHg",
    "Heart rate in beats per minute",
    "Respiratory rate in breaths per minute",
    "Body temperature",
    "Serum sodium",
    "Serum creatinine",
    "White blood cell count",
    "Derived age category",
    "Derived crude risk score based on comorbidities, creatinine, and mean blood pressure"
  ),
  example_values = vapply(
    df_clean,
    function(x) {
      x_non_na <- x[!is.na(x)]
      if (length(x_non_na) == 0) {
        return("NA")
      }
      if (is.factor(x)) {
        return(paste(utils::head(levels(x), 3), collapse = " | "))
      }
      if (is.character(x)) {
        return(paste(utils::head(unique(x_non_na), 3), collapse = " | "))
      }
      if (is.numeric(x)) {
        return(paste(round(utils::head(x_non_na, 3), 2), collapse = ", "))
      }
      paste(utils::head(x_non_na, 3), collapse = ", ")
    },
    character(1)
  )
)

readr::write_csv(missing_summary, here::here("report", "support_missingness_summary.csv"))
readr::write_csv(data_dictionary, here::here("data", "processed", "data_dictionary.csv"))
saveRDS(df_clean, here::here("data", "processed", "support_clean.rds"))
writeLines(patient_summary, con = here::here("report", "load_clean_log.txt"))

message("Missingness summary saved to report/support_missingness_summary.csv")
message("Data dictionary saved to data/processed/data_dictionary.csv")
message("Processed dataset saved to data/processed/support_clean.rds")
message("Load log saved to report/load_clean_log.txt")
message("Script 01 complete.")