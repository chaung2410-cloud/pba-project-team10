# ============================================================
# 01_data_prep.R
# Build the Milestone 4 state-year panel used in the submitted PDF.
#
# Inputs (put these in data/raw/):
#   flourishingStateYear.csv
#   mw_state_annual.xlsx
#
# Run from the repository root:
#   Rscript code/01_data_prep.R
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(readxl)
  library(tibble)
})

options(scipen = 999)

# ---- Settings: these match Milestone 4 -----------------------
THRESH <- 7.25
BORDER <- c("PA", "KY")
FIRST_YEAR <- 2011
LAST_YEAR <- 2022

EXPECTED_TREATED <- c(
  "AR", "DE", "HI", "MD", "MN", "MO",
  "NE", "NJ", "NY", "SD", "VA", "WV"
)
EXPECTED_CONTROLS <- c(
  "AL", "GA", "IA", "ID", "IN", "KS", "LA", "MS",
  "NC", "ND", "NH", "OK", "SC", "TN", "TX", "UT", "WI", "WY"
)

# ---- 0. Locate repository root -------------------------------
get_script_path <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg) == 0L) return(NA_character_)
  normalizePath(sub("^--file=", "", file_arg[1]),
                winslash = "/", mustWork = FALSE)
}

script_path <- get_script_path()
script_dir <- if (!is.na(script_path)) dirname(script_path) else NA_character_
root_candidates <- unique(c(
  getwd(),
  if (!is.na(script_dir)) script_dir,
  if (!is.na(script_dir)) dirname(script_dir),
  dirname(getwd())
))

find_input <- function(root, filenames) {
  candidates <- unlist(lapply(filenames, function(fn) c(
    file.path(root, "data", "raw", fn),
    file.path(root, "data", fn),
    file.path(root, fn)
  )), use.names = FALSE)
  hits <- candidates[file.exists(candidates)]
  if (length(hits) == 0L) return(NA_character_)
  normalizePath(hits[1], winslash = "/", mustWork = TRUE)
}

input_check <- lapply(root_candidates, function(root) {
  c(
    jobsat = find_input(root, "flourishingStateYear.csv"),
    wages = find_input(root, "mw_state_annual.xlsx")
  )
})
found <- which(vapply(input_check, function(x) all(!is.na(x)), logical(1)))

if (length(found) > 0L) {
  PROJECT_ROOT <- normalizePath(root_candidates[found[1]], winslash = "/")
} else {
  PROJECT_ROOT <- normalizePath(getwd(), winslash = "/")
}
setwd(PROJECT_ROOT)

jobsat_file <- find_input(PROJECT_ROOT, "flourishingStateYear.csv")
mw_file <- find_input(PROJECT_ROOT, "mw_state_annual.xlsx")

if (is.na(jobsat_file)) {
  stop(
    "Cannot find data/raw/flourishingStateYear.csv.\n",
    "This is the raw job-satisfaction outcome file used for the submitted Milestone 4 PDF.\n",
    "The uploaded mw_jobsat_samples.xlsx workbook is not a substitute: its prepared panels use a different treatment sample (15 treated states) and omit NE, SD, and WV, which are included in the PDF sample.\n",
    "Put the original flourishingStateYear.csv in data/raw/ and run this script again."
  )
}
if (is.na(mw_file)) {
  stop(
    "Cannot find data/raw/mw_state_annual.xlsx.\n",
    "The uploaded mw_selected_states.xlsx contains only the 18 control states and the two flagged border states; it is not the full wage source needed for the 12 treated / 18 control sample. Put the original mw_state_annual.xlsx in data/raw/ and run this script again."
  )
}

message("Project root: ", PROJECT_ROOT)
message("Job-satisfaction data: ", jobsat_file)
message("Minimum-wage data:     ", mw_file)

# ---- 1. Read job-satisfaction data ----------------------------
jobsat_raw <- read_csv(jobsat_file, show_col_types = FALSE)
required_jobsat_columns <- c("FIPS", "year", "variable", "stat", "validtweets")
missing_jobsat_columns <- setdiff(required_jobsat_columns, names(jobsat_raw))
if (length(missing_jobsat_columns) > 0L) {
  stop(
    "Missing column(s) in flourishingStateYear.csv: ",
    paste(missing_jobsat_columns, collapse = ", ")
  )
}

jobsat <- jobsat_raw |>
  filter(variable == "jobsat") |>
  select(-variable) |>
  rename(Year = year) |>
  mutate(
    FIPS = as.integer(FIPS),
    Year = as.integer(Year),
    stat = as.numeric(stat),
    validtweets = as.numeric(validtweets)
  )

if (nrow(jobsat) == 0L) {
  stop("No rows with variable == 'jobsat' were found in flourishingStateYear.csv.")
}
if (anyDuplicated(jobsat[c("FIPS", "Year")]) > 0L) {
  stop("Duplicate FIPS-Year rows found in the jobsat outcome data.")
}

# ---- 2. Read and standardize annual minimum wages -------------
mw_raw <- read_excel(mw_file, sheet = 1)
required_wage_columns <- c(
  "State FIPS Code", "Name", "State Abbreviation", "Year",
  "Annual State Minimum", "Annual State Average", "Annual State Maximum"
)
missing_wage_columns <- setdiff(required_wage_columns, names(mw_raw))
if (length(missing_wage_columns) > 0L) {
  stop(
    "Missing column(s) in the minimum-wage workbook: ",
    paste(missing_wage_columns, collapse = ", ")
  )
}

mw <- mw_raw |>
  transmute(
    FIPS = as.integer(`State FIPS Code`),
    state = as.character(Name),
    abbr = as.character(`State Abbreviation`),
    Year = as.integer(Year),
    mw_min = as.numeric(`Annual State Minimum`),
    mw_avg = as.numeric(`Annual State Average`),
    mw_max = as.numeric(`Annual State Maximum`)
  ) |>
  filter(Year >= FIRST_YEAR, Year <= LAST_YEAR) |>
  arrange(abbr, Year)

if (anyDuplicated(mw[c("FIPS", "Year")]) > 0L) {
  stop("Duplicate FIPS-Year rows found in the minimum-wage workbook.")
}

# ---- 3. Assign treatment and control groups ------------------
# A state is treated when its 2011 maximum state minimum wage was
# exactly $7.25 and its maximum wage later rose above $7.25.
# States already above $7.25 in 2011 are excluded. PA and KY are
# excluded as flagged border states, as in the Milestone 4 analysis.

groups <- mw |>
  group_by(abbr, state, FIPS) |>
  summarise(
    wage_2011 = if (any(Year == FIRST_YEAR)) {
      mw_max[match(FIRST_YEAR, Year)]
    } else {
      NA_real_
    },
    first_cross_year = if (any(mw_max > THRESH, na.rm = TRUE)) {
      min(Year[mw_max > THRESH], na.rm = TRUE)
    } else {
      NA_integer_
    },
    .groups = "drop"
  ) |>
  mutate(
    group = case_when(
      abbr %in% BORDER ~ "flagged_border",
      is.na(wage_2011) ~ "flagged_missing_2011",
      wage_2011 > THRESH ~ "flagged_already_above",
      !is.na(first_cross_year) ~ "treated",
      TRUE ~ "control"
    )
  ) |>
  arrange(group, abbr)

# This guard prevents a different treatment definition from being
# accidentally used to recreate the submitted Milestone 4 result.
actual_treated <- sort(groups$abbr[groups$group == "treated"])
actual_controls <- sort(groups$abbr[groups$group == "control"])
if (!identical(actual_treated, sort(EXPECTED_TREATED))) {
  stop(
    "The treated-state roster does not match Milestone 4.\nExpected: ",
    paste(sort(EXPECTED_TREATED), collapse = ", "),
    "\nFound: ", paste(actual_treated, collapse = ", "),
    "\nCheck the wage workbook and threshold/grouping rule."
  )
}
if (!identical(actual_controls, sort(EXPECTED_CONTROLS))) {
  stop(
    "The control-state roster does not match Milestone 4.\nExpected: ",
    paste(sort(EXPECTED_CONTROLS), collapse = ", "),
    "\nFound: ", paste(actual_controls, collapse = ", "),
    "\nCheck the wage workbook and border-state exclusions."
  )
}

# ---- 4. Build the state-year panel ----------------------------
panel <- mw |>
  inner_join(
    groups |> select(abbr, group, first_cross_year),
    by = "abbr"
  ) |>
  filter(group %in% c("control", "treated")) |>
  mutate(
    treated = as.integer(group == "treated"),
    post = as.integer(treated == 1L & Year >= first_cross_year),
    cohort = if_else(treated == 1L, as.character(first_cross_year), "Never")
  ) |>
  left_join(jobsat, by = c("FIPS", "Year")) |>
  arrange(Year, FIPS)

panel_states <- panel |>
  distinct(abbr, group) |>
  count(group, name = "n_states")

if (n_distinct(panel$FIPS) != length(EXPECTED_TREATED) + length(EXPECTED_CONTROLS)) {
  stop("The final panel does not contain the expected 30 states.")
}
if (!all(c("stat", "validtweets") %in% names(panel))) {
  stop("The final panel is missing stat or validtweets.")
}

# ---- 5. Save clean files and diagnostics ---------------------
dir.create(file.path(PROJECT_ROOT, "data", "clean"), recursive = TRUE,
           showWarnings = FALSE)
dir.create(file.path(PROJECT_ROOT, "output"), recursive = TRUE,
           showWarnings = FALSE)

write_csv(mw, file.path("data", "clean", "annual_minimum_wage.csv"))
write_csv(groups, file.path("data", "clean", "groups.csv"))
write_csv(panel, file.path("data", "clean", "panel.csv"))

write_csv(
  panel_states,
  file.path("output", "group_diagnostics.csv")
)

panel_diagnostics <- panel |>
  group_by(Year, group) |>
  summarise(
    n_state_years = n(),
    n_with_stat = sum(!is.na(stat)),
    n_with_10000_validtweets = sum(validtweets >= 10000, na.rm = TRUE),
    .groups = "drop"
  )
write_csv(panel_diagnostics, file.path("output", "panel_diagnostics.csv"))

message("Data preparation complete.")
message("Treated states: ", length(actual_treated), " | Control states: ", length(actual_controls))
message("Panel rows: ", nrow(panel))
message("Wrote data/clean/panel.csv and supporting diagnostics.")
