# ============================================================
# 02_headline_table.R
# Estimate the Milestone 4 minimum-wage / job-satisfaction results.
# Run after code/01_data_prep.R from the repository root:
#   Rscript code/02_headline_table.R
#
# Main samples:
#   A: all years (estimation years 2013-2022)
#   B: before COVID (estimation years 2013-2019)
#   C: without 2020 (estimation years 2013-2019 and 2021-2022)
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(tibble)
  library(sandwich)
  library(lmtest)
})

options(scipen = 999)

# ---- Settings: match the submitted Milestone 4 PDF ------------
MIN_TWEETS <- 10000
FIRST_YEAR <- 2013
EV_MIN <- -4
EV_MAX <- 6
BOOT_REPS <- 500
SEED <- 123

EXPECTED_N <- c(A = 295L, B = 206L, C = 265L)
EXPECTED_STATES <- c(A = 30L, B = 30L, C = 30L)

# ---- 0. Locate the repository root ----------------------------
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

has_panel <- function(root) {
  file.exists(file.path(root, "data", "clean", "panel.csv"))
}
matched_roots <- root_candidates[vapply(root_candidates, has_panel, logical(1))]
if (length(matched_roots) == 0L) {
  stop(
    "Cannot find data/clean/panel.csv. Run code/01_data_prep.R first from the repository root."
  )
}
PROJECT_ROOT <- normalizePath(matched_roots[1], winslash = "/")
setwd(PROJECT_ROOT)

panel <- read_csv(file.path("data", "clean", "panel.csv"), show_col_types = FALSE)
required_panel_columns <- c(
  "FIPS", "abbr", "Year", "treated", "first_cross_year",
  "post", "stat", "validtweets"
)
missing_panel_columns <- setdiff(required_panel_columns, names(panel))
if (length(missing_panel_columns) > 0L) {
  stop("The clean panel is missing: ", paste(missing_panel_columns, collapse = ", "))
}

# ---- 1. Define the three samples ------------------------------
samples <- list(
  A = panel,
  B = filter(panel, Year <= 2019),
  C = filter(panel, Year != 2020)
)

sample_label <- c(
  A = "A: all years (2013-2022)",
  B = "B: before COVID (to 2019)",
  C = "C: without 2020"
)

# Use the observations that satisfy the same rule in all samples.
prep <- function(s) {
  s |>
    mutate(
      FIPS = as.integer(FIPS),
      Year = as.integer(Year),
      treated = as.integer(treated),
      first_cross_year = as.integer(first_cross_year),
      stat = as.numeric(stat),
      validtweets = as.numeric(validtweets)
    ) |>
    filter(
      Year >= FIRST_YEAR,
      validtweets >= MIN_TWEETS,
      !is.na(stat)
    ) |>
    mutate(
      g = if_else(treated == 1L, first_cross_year, 0L),
      rel = if_else(treated == 1L, Year - first_cross_year, NA_real_),
      post = as.integer(treated == 1L & Year >= first_cross_year)
    ) |>
    arrange(FIPS, Year)
}

# ---- 2. Estimator 1: two-way fixed effects --------------------
# stat ~ post + state fixed effects + year fixed effects.
# Standard errors are clustered by state; the 95% CI uses G-1 df.
twfe_overall <- function(d) {
  model <- lm(stat ~ post + factor(FIPS) + factor(Year), data = d)
  vcov_cluster <- sandwich::vcovCL(model, cluster = d$FIPS)
  test <- lmtest::coeftest(model, vcov. = vcov_cluster)

  if (!"post" %in% rownames(test)) {
    stop("TWFE did not estimate the post coefficient.")
  }

  estimate <- unname(test["post", 1])
  std_error <- unname(test["post", 2])
  n_states <- dplyr::n_distinct(d$FIPS)
  t_critical <- qt(0.975, df = n_states - 1L)

  tibble(
    est = estimate,
    se = std_error,
    lo = estimate - t_critical * std_error,
    hi = estimate + t_critical * std_error
  )
}

# Event-study TWFE; event year -1 is the omitted reference period.
twfe_event <- function(d) {
  d_event <- d |>
    filter(treated == 0L | (rel >= EV_MIN & rel <= EV_MAX))

  event_years <- setdiff(EV_MIN:EV_MAX, -1L)
  event_years <- event_years[vapply(event_years, function(e) {
    any(d_event$treated == 1L & d_event$rel == e, na.rm = TRUE)
  }, logical(1))]

  if (length(event_years) == 0L) {
    return(tibble(e = -1L, est = 0, se = 0, lo = 0, hi = 0))
  }

  event_names <- paste0(
    "ev_",
    ifelse(event_years < 0, paste0("m", abs(event_years)), event_years)
  )
  for (j in seq_along(event_years)) {
    d_event[[event_names[j]]] <- as.integer(
      d_event$treated == 1L & d_event$rel == event_years[j]
    )
  }

  model_formula <- as.formula(paste(
    "stat ~", paste(event_names, collapse = " + "),
    "+ factor(FIPS) + factor(Year)"
  ))
  model <- lm(model_formula, data = d_event)
  model_coefs <- coef(model)
  estimable <- event_names[!is.na(model_coefs[event_names])]

  if (length(estimable) == 0L) {
    return(tibble(e = -1L, est = 0, se = 0, lo = 0, hi = 0))
  }

  vcov_cluster <- sandwich::vcovCL(model, cluster = d_event$FIPS)
  test <- lmtest::coeftest(model, vcov. = vcov_cluster)
  estimable <- estimable[estimable %in% rownames(test)]

  event_results <- tibble(
    event_name = estimable,
    est = as.numeric(test[estimable, 1]),
    se = as.numeric(test[estimable, 2])
  ) |>
    mutate(
      e = event_years[match(event_name, event_names)],
      df_cluster = dplyr::n_distinct(d_event$FIPS) - 1L,
      t_critical = qt(0.975, df = df_cluster),
      lo = est - t_critical * se,
      hi = est + t_critical * se
    ) |>
    select(e, est, se, lo, hi)

  bind_rows(
    event_results,
    tibble(e = -1L, est = 0, se = 0, lo = 0, hi = 0)
  ) |>
    arrange(e)
}

# ---- 3. Estimator 2: Callaway-Sant'Anna-style estimator -------
# For each treatment cohort g and year t:
# ATT(g,t) = [Y_t - Y_(g-1)]_treated - [Y_t - Y_(g-1)]_never-treated.
# Cohorts without a usable g-1 base year are omitted.
cs_core <- function(Y, g) {
  year_values <- as.integer(colnames(Y))
  control_rows <- which(g == 0L)
  treated_cohorts <- sort(unique(g[g > 0L & !is.na(g)]))
  output <- list()

  if (length(control_rows) == 0L || length(treated_cohorts) == 0L) {
    return(tibble())
  }

  for (cohort_year in treated_cohorts) {
    base_year <- as.character(cohort_year - 1L)
    if (!base_year %in% colnames(Y)) next

    treated_rows <- which(g == cohort_year)
    for (j in seq_along(year_values)) {
      current_year <- year_values[j]
      if (current_year == cohort_year - 1L) next

      treated_change <- Y[treated_rows, j] - Y[treated_rows, base_year]
      control_change <- Y[control_rows, j] - Y[control_rows, base_year]
      treated_change <- treated_change[is.finite(treated_change)]
      control_change <- control_change[is.finite(control_change)]

      if (length(treated_change) == 0L || length(control_change) == 0L) next

      output[[length(output) + 1L]] <- tibble(
        g = cohort_year,
        e = current_year - cohort_year,
        att = mean(treated_change) - mean(control_change),
        n = length(treated_rows)
      )
    }
  }

  bind_rows(output)
}

cs_agg <- function(att) {
  if (nrow(att) == 0L) {
    return(list(
      es = tibble(e = integer(), est = numeric(), n = integer()),
      co = tibble(g = integer(), est = numeric(), n = integer()),
      overall = NA_real_
    ))
  }

  event_study <- att |>
    filter(e >= EV_MIN, e <= EV_MAX) |>
    group_by(e) |>
    summarise(
      est = weighted.mean(att, w = n),
      n = sum(n),
      .groups = "drop"
    )

  cohort_post <- att |>
    filter(e >= 0) |>
    group_by(g) |>
    summarise(
      est = mean(att),
      n = dplyr::first(n),
      .groups = "drop"
    )

  overall <- if (nrow(cohort_post) > 0L) {
    weighted.mean(cohort_post$est, w = cohort_post$n)
  } else {
    NA_real_
  }

  list(es = event_study, co = cohort_post, overall = overall)
}

safe_ci <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0L) return(c(NA_real_, NA_real_))
  as.numeric(quantile(x, c(0.025, 0.975), na.rm = TRUE, names = FALSE))
}

cs_run <- function(d) {
  wide <- d |>
    select(FIPS, Year, stat) |>
    pivot_wider(names_from = Year, values_from = stat) |>
    left_join(distinct(d, FIPS, g), by = "FIPS") |>
    arrange(FIPS)

  g <- wide$g
  Y <- as.matrix(select(wide, -FIPS, -g))
  storage.mode(Y) <- "double"

  base <- cs_agg(cs_core(Y, g))
  if (!is.finite(base$overall)) {
    stop("Callaway-Sant'Anna-style estimator could not be calculated for this sample.")
  }

  # State-level bootstrap, resampling states within cohort and controls.
  set.seed(SEED)
  boots <- lapply(seq_len(BOOT_REPS), function(b) {
    index_by_group <- split(seq_along(g), g)
    draw <- unlist(lapply(index_by_group, function(ix) {
      ix[sample.int(length(ix), size = length(ix), replace = TRUE)]
    }), use.names = FALSE)
    cs_agg(cs_core(Y[draw, , drop = FALSE], g[draw]))
  })

  overall_boot <- vapply(boots, function(x) x$overall, numeric(1))
  overall_ci <- safe_ci(overall_boot)

  event_results <- lapply(seq_len(nrow(base$es)), function(i) {
    event_time <- base$es$e[i]
    boot_values <- vapply(boots, function(x) {
      match_index <- match(event_time, x$es$e)
      if (is.na(match_index)) NA_real_ else x$es$est[match_index]
    }, numeric(1))
    ci <- safe_ci(boot_values)
    tibble(
      e = event_time,
      est = base$es$est[i],
      lo = ci[1],
      hi = ci[2]
    )
  })

  event_table <- bind_rows(event_results) |>
    bind_rows(tibble(e = -1L, est = 0, lo = 0, hi = 0)) |>
    arrange(e)

  list(
    overall = tibble(est = base$overall, lo = overall_ci[1], hi = overall_ci[2]),
    es = event_table,
    n_treated_used = sum(base$co$n),
    dropped = setdiff(sort(unique(g[g > 0L])), base$co$g)
  )
}

# ---- 4. Run estimates for samples A, B, and C -----------------
set.seed(SEED)
headline_rows <- list()
event_rows <- list()
cs_dropped_rows <- list()

for (sample_id in names(samples)) {
  d <- prep(samples[[sample_id]])
  if (nrow(d) == 0L) {
    stop("No observations remain in sample ", sample_id, " after applying the analysis filter.")
  }

  twfe <- twfe_overall(d)
  cs <- cs_run(d)

  if (length(cs$dropped) > 0L) {
    message(
      "Sample ", sample_id,
      ": Callaway-Sant'Anna-style estimator omits cohort(s) without a usable base year: ",
      paste(cs$dropped, collapse = ", ")
    )
    cs_dropped_rows[[sample_id]] <- tibble(
      sample = sample_label[[sample_id]],
      dropped_cohort = cs$dropped
    )
  }

  n_treated <- n_distinct(d$FIPS[d$treated == 1L])
  n_control <- n_distinct(d$FIPS[d$treated == 0L])
  n_states <- n_distinct(d$FIPS)

  headline_rows[[sample_id]] <- bind_rows(
    mutate(
      twfe,
      estimator = "TWFE",
      n_treated_used = n_treated
    ),
    mutate(
      cs$overall,
      estimator = "Callaway-Sant'Anna-style",
      n_treated_used = cs$n_treated_used
    )
  ) |>
    mutate(
      sample = sample_label[[sample_id]],
      n_obs = nrow(d),
      n_states = n_states,
      n_control = n_control
    )

  event_rows[[sample_id]] <- bind_rows(
    mutate(twfe_event(d), estimator = "TWFE"),
    mutate(cs$es, estimator = "Callaway-Sant'Anna-style")
  ) |>
    mutate(sample = sample_label[[sample_id]])

  message(
    "Sample ", sample_id, ": ", nrow(d), " state-year observations; ",
    n_treated, " treated states; ", n_control, " control states."
  )
}

tab <- bind_rows(headline_rows) |>
  select(sample, estimator, est, lo, hi, n_obs, n_states,
         n_treated_used, n_control)

# Check the observation counts against the submitted Milestone 4 PDF.
observed_n <- setNames(
  vapply(names(samples), function(s) {
    tab$n_obs[tab$sample == sample_label[[s]]][1]
  }, integer(1)),
  names(samples)
)
if (!identical(as.integer(observed_n), as.integer(EXPECTED_N))) {
  stop(
    "The sample sizes do not match the submitted Milestone 4 PDF.\n",
    "Expected A/B/C: ", paste(EXPECTED_N, collapse = "/"),
    "; found: ", paste(observed_n, collapse = "/"),
    ". Check the raw outcome CSV and data-preparation inputs before pushing."
  )
}

observed_states <- setNames(
  vapply(names(samples), function(s) {
    tab$n_states[tab$sample == sample_label[[s]]][1]
  }, integer(1)),
  names(samples)
)
if (!identical(as.integer(observed_states), as.integer(EXPECTED_STATES))) {
  stop("The estimation samples do not contain the expected 30 states in A, B, and C.")
}

# ---- 5. Save headline and event-study results -----------------
dir.create("output", showWarnings = FALSE, recursive = TRUE)
write_csv(tab, "output/table1_headline.csv")
write_csv(bind_rows(event_rows), "output/event_study_estimates.csv")
write_csv(bind_rows(cs_dropped_rows), "output/callaway_santanna_dropped_cohorts.csv")

# Formatted table corresponding to the uploaded Milestone 4 PDF.
f3 <- function(x) ifelse(is.na(x), "NA", sprintf("%.3f", x))
ci_text <- function(lo, hi) {
  ifelse(is.na(lo) | is.na(hi), "NA", sprintf("[%.3f, %.3f]", lo, hi))
}

format_sample <- function(sample_id) {
  sample_name <- sample_label[[sample_id]]
  tw <- tab |> filter(sample == sample_name, estimator == "TWFE")
  cs <- tab |> filter(sample == sample_name, estimator == "Callaway-Sant'Anna-style")
  if (nrow(tw) != 1L || nrow(cs) != 1L) {
    stop("Expected exactly one TWFE and one C-S-style estimate for sample ", sample_id)
  }
  c(
    f3(tw$est),
    ci_text(tw$lo, tw$hi),
    f3(cs$est),
    ci_text(cs$lo, cs$hi),
    as.character(tw$n_obs),
    paste0(tw$n_treated_used, " / ", tw$n_control)
  )
}

formatted_table <- tibble(
  statistic = c(
    "TWFE estimate",
    "95% CI (clustered by state)",
    "Callaway-Sant'Anna-style estimate",
    "95% CI (state bootstrap)",
    "Observations (state-years)",
    "Treated / control states"
  ),
  A = format_sample("A"),
  B = format_sample("B"),
  C = format_sample("C")
)
names(formatted_table) <- c(
  " ",
  "A: all years (2013-2022)",
  "B: before COVID (2013-2019)",
  "C: without 2020"
)
write_csv(formatted_table, "output/table1_headline_formatted.csv")

# Additional summary numbers and pre-treatment estimates for the write-up.
a <- prep(samples$A) |>
  group_by(Year) |>
  mutate(score_centered = stat - mean(stat, na.rm = TRUE)) |>
  ungroup()

write_csv(
  tibble(
    item = c(
      "SD of score across states within a year (sample A)",
      "Mean score, control states (sample A)",
      "Observations, sample A",
      "States, sample A"
    ),
    value = c(
      sd(a$score_centered, na.rm = TRUE),
      mean(a$stat[a$treated == 0L], na.rm = TRUE),
      nrow(a),
      n_distinct(a$FIPS)
    )
  ),
  "output/numbers_for_writeup.csv"
)

pre_period <- bind_rows(event_rows) |>
  filter(sample == sample_label[["A"]], e < 0) |>
  arrange(estimator, e)
write_csv(pre_period, "output/pre_period_estimates_sample_A.csv")

writeLines(capture.output(sessionInfo()), "output/R_session_info.txt")

message("\nMilestone 4 estimation complete.")
message("Wrote output/table1_headline_formatted.csv")
message("Wrote output/event_study_estimates.csv and supporting diagnostics.")
message("The observation-count check passed: A=295, B=206, C=265.")
