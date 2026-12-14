# ============================================================================
# 02_headline_table.R
# Final job-satisfaction analysis for Team 10 PBA project
#
# INPUT:
#   data/clean/panel.csv (created by 01_data_prep.R)
#
# RUN from the repository root:
#   Rscript 02_headline_table.R
#
# MAIN SAMPLE:
#   State-years with >= 10,000 valid tweets, 2013-2022.
#   Expected: 295 state-years, 12 treated states, 18 never-treated states.
#
# ESTIMATORS:
#   1. Callaway-Sant'Anna-style group-time ATT, using never-treated controls,
#      the last observed pre-treatment year as each cohort's base period, and
#      a state-level bootstrap stratified by treatment cohort. Group-time
#      weights are based on treated states with observed current and base outcomes.
#   2. TWFE with state and year fixed effects and standard errors clustered
#      by state. CIs and p-values use t inference with clusters - 1 degrees
#      of freedom. TWFE is reported as a benchmark under staggered adoption.
#
# ADDITIONAL SENSITIVITY:
#   A 2013-2018-only specification checks whether the main conclusion is
#   sensitive to excluding 2019 onward, when Twitter geolocation/data
#   composition may have changed. States first treated after 2018 are coded
#   as never-treated within this restricted period.
#
# OUTPUTS:
#   output/ contains headline estimates, event-study estimates, pre-trend
#   cohort-contribution diagnostics, cohort effects, robustness results
#   (including CS p-values), descriptive tables, figures, and R session info.
#
# NOTE:
#   This script uses the panel produced by 01_data_prep.R. It does not require
#   mw_jobsat_charts.xlsx; that workbook was used for exploratory charts and
#   is not a required input to the reproducible pipeline.
# ============================================================================

# ---- 0. Packages and settings ----------------------------------------------
needed <- c("dplyr", "tidyr", "readr", "tibble", "ggplot2", "sandwich", "MASS")
missing_packages <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0L) {
  stop(
    "Please install the following packages before running this script: ",
    paste(missing_packages, collapse = ", "),
    "\nExample: install.packages(c(",
    paste(sprintf('"%s"', missing_packages), collapse = ", "), "))",
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(tibble)
  library(ggplot2)
  library(sandwich)
})

options(scipen = 999)

MIN_TWEETS <- 10000L
FIRST_YEAR <- 2013L
BOOT_REPS <- 1000L
SEED <- 7L
EVENT_MIN <- -5L
EVENT_MAX <- 5L

EXPECTED_N <- 295L
EXPECTED_STATES <- 30L
EXPECTED_TREATED <- 12L
EXPECTED_CONTROLS <- 18L

if (!file.exists(file.path("data", "clean", "panel.csv"))) {
  stop(
    "Cannot find data/clean/panel.csv. Run 01_data_prep.R first from the repository root.",
    call. = FALSE
  )
}

dir.create("output", recursive = TRUE, showWarnings = FALSE)

# ---- 1. Read and validate the prepared state-year panel --------------------
raw_panel <- read_csv(file.path("data", "clean", "panel.csv"), show_col_types = FALSE) |>
  mutate(
    FIPS = as.integer(FIPS),
    Year = as.integer(Year),
    treated = as.integer(treated),
    first_cross_year = as.integer(first_cross_year),
    mw_max = as.numeric(mw_max),
    stat = as.numeric(stat),
    validtweets = as.numeric(validtweets),
    G = if_else(treated == 1L, first_cross_year, 0L),
    y = stat
  )

required_columns <- c(
  "FIPS", "state", "abbr", "Year", "mw_max", "group", "treated",
  "first_cross_year", "stat", "validtweets", "G", "y"
)
missing_columns <- setdiff(required_columns, names(raw_panel))
if (length(missing_columns) > 0L) {
  stop("The prepared panel is missing required columns: ",
       paste(missing_columns, collapse = ", "), call. = FALSE)
}
if (anyDuplicated(raw_panel[c("FIPS", "Year")]) > 0L) {
  stop("Duplicate state-year observations found in data/clean/panel.csv.", call. = FALSE)
}
if (any(raw_panel$treated == 1L & is.na(raw_panel$first_cross_year))) {
  stop("Treated states are missing first_cross_year values.", call. = FALSE)
}
state_group_check <- raw_panel |>
  group_by(abbr) |>
  summarise(n_treatment_cohorts = n_distinct(G), .groups = "drop")
if (any(state_group_check$n_treatment_cohorts != 1L)) {
  stop("At least one state has inconsistent treatment timing across years.", call. = FALSE)
}

n_treated_all <- n_distinct(raw_panel$FIPS[raw_panel$treated == 1L])
n_control_all <- n_distinct(raw_panel$FIPS[raw_panel$treated == 0L])
if (n_treated_all != EXPECTED_TREATED || n_control_all != EXPECTED_CONTROLS) {
  stop(
    "Treatment groups do not match the final Milestone 4 definition. Expected 12 treated / 18 controls; found ",
    n_treated_all, " treated / ", n_control_all, " controls.",
    call. = FALSE
  )
}

# The primary sample uses the same inclusion rule as the expanded analysis:
# 2013 onward, at least 10,000 valid tweets, and a non-missing score.
make_sample <- function(data = raw_panel, tweet_floor = MIN_TWEETS,
                         start_year = FIRST_YEAR, include_2012 = FALSE,
                         exclude_years = integer(0)) {
  keep <- !is.na(data$y) & !is.na(data$validtweets) &
    data$validtweets >= tweet_floor & data$Year >= start_year
  if (include_2012) {
    keep <- keep | (!is.na(data$y) & data$Year == 2012L)
  }
  if (length(exclude_years) > 0L) {
    keep <- keep & !(data$Year %in% exclude_years)
  }
  out <- data[keep, , drop = FALSE]
  out$G <- as.integer(out$G)
  out
}

D <- make_sample()
main_n <- nrow(D)
main_states <- n_distinct(D$FIPS)
main_treated <- n_distinct(D$FIPS[D$G > 0L])
main_controls <- n_distinct(D$FIPS[D$G == 0L])

cat("Main sample: ", main_n, " state-years; ", main_states,
    " states (", main_treated, " treated, ", main_controls,
    " never-treated).\n", sep = "")

if (main_n != EXPECTED_N || main_states != EXPECTED_STATES ||
    main_treated != EXPECTED_TREATED || main_controls != EXPECTED_CONTROLS) {
  stop(
    "The analysis sample does not match the expected 295 state-years / 30 states / 12 treated / 18 controls. ",
    "Check the raw data, 01_data_prep.R, and the 10,000-tweet filter before interpreting results.",
    call. = FALSE
  )
}

# ---- 2. Helper functions ----------------------------------------------------
weighted_mean_safe <- function(x, w) {
  keep <- is.finite(x) & is.finite(w) & w > 0
  if (!any(keep)) return(NA_real_)
  sum(x[keep] * w[keep]) / sum(w[keep])
}

# Convert an unbalanced state-year sample into a state x year outcome matrix.
make_panel_matrix <- function(data, weights = NULL) {
  if (anyDuplicated(data[c("abbr", "Year")]) > 0L) {
    stop("Duplicate state-year rows found while constructing the analysis matrix.")
  }
  Y <- tapply(data$y, list(data$abbr, data$Year), function(z) {
    if (all(is.na(z))) NA_real_ else mean(z, na.rm = TRUE)
  })
  state_names <- rownames(Y)
  state_info <- data |>
    distinct(abbr, G) |>
    arrange(match(abbr, state_names))
  G <- state_info$G[match(state_names, state_info$abbr)]
  if (is.null(weights)) {
    w <- rep(1, length(state_names))
  } else {
    w <- as.numeric(weights[state_names])
  }
  names(w) <- state_names
  list(Y = Y, G = G, w = w, years = as.integer(colnames(Y)), states = state_names)
}

# Estimate ATT(g,t) relative to the last observed sample year before cohort g.
# If no pre-treatment year exists (the 2013 cohort in the 2013+ baseline),
# that cohort is omitted from the baseline CS aggregation.
att_cells <- function(Y, G, w, years) {
  output <- list()
  k <- 0L
  cohorts <- sort(unique(G[G > 0L]))
  controls <- which(G == 0L)
  if (length(controls) == 0L) return(tibble())

  for (g in cohorts) {
    prior_years <- which(years < g)
    if (length(prior_years) == 0L) next
    base_index <- max(prior_years)
    treated_rows <- which(G == g)

    for (j in seq_along(years)) {
      if (j == base_index) next
      change <- Y[, j] - Y[, base_index]

      treated_values <- change[treated_rows]
      treated_weights <- w[treated_rows]
      valid_treated <- is.finite(treated_values) & is.finite(treated_weights) & treated_weights > 0

      control_values <- change[controls]
      control_weights <- w[controls]
      valid_controls <- is.finite(control_values) & is.finite(control_weights) & control_weights > 0

      treated_change <- weighted_mean_safe(treated_values, treated_weights)
      control_change <- weighted_mean_safe(control_values, control_weights)
      att <- treated_change - control_change

      if (is.finite(att) && any(valid_treated) && any(valid_controls)) {
        k <- k + 1L
        output[[k]] <- tibble(
          g = g,
          t = years[j],
          e = years[j] - g,
          att = att,
          # Weight each group-time ATT by treated states that actually have
          # both a current and base-period outcome, not the full cohort roster.
          n_treated_weight = sum(treated_weights[valid_treated]),
          n_treated_states = sum(valid_treated),
          n_control_states = sum(valid_controls)
        )
      }
    }
  }
  bind_rows(output)
}

aggregate_att <- function(cells, cohorts, event_min = -10L, event_max = 10L) {
  event_grid <- event_min:event_max
  event_estimates <- setNames(rep(NA_real_, length(event_grid)), paste0("es_", event_grid))

  for (e in event_grid) {
    current <- cells[cells$e == e, , drop = FALSE]
    if (nrow(current) > 0L) {
      event_estimates[paste0("es_", e)] <- weighted_mean_safe(
        current$att, current$n_treated_weight
      )
    }
  }

  group_estimates <- setNames(rep(NA_real_, length(cohorts)), paste0("grp_", cohorts))
  group_weights <- setNames(rep(NA_real_, length(cohorts)), paste0("grp_", cohorts))
  post_cells <- cells[cells$e >= 0L, , drop = FALSE]

  for (g in cohorts) {
    current <- post_cells[post_cells$g == g, , drop = FALSE]
    if (nrow(current) > 0L) {
      group_estimates[paste0("grp_", g)] <- mean(current$att, na.rm = TRUE)
      # Cohort aggregation weight reflects the average effective treated
      # sample contributing to that cohort's post-treatment cells.
      group_weights[paste0("grp_", g)] <- mean(current$n_treated_weight, na.rm = TRUE)
    }
  }

  valid_groups <- is.finite(group_estimates) & is.finite(group_weights) & group_weights > 0
  overall <- if (any(valid_groups)) {
    weighted_mean_safe(group_estimates[valid_groups], group_weights[valid_groups])
  } else {
    NA_real_
  }

  post_event <- event_estimates[paste0("es_", 0:event_max)]
  dynamic <- if (any(is.finite(post_event))) mean(post_event, na.rm = TRUE) else NA_real_

  c(event_estimates, group_estimates, overall = overall, dynamic = dynamic)
}

safe_ci <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 2L) return(c(NA_real_, NA_real_))
  as.numeric(quantile(x, c(0.025, 0.975), names = FALSE, na.rm = TRUE))
}

cs_estimate <- function(data, weights = NULL, bootstrap_reps = BOOT_REPS,
                        seed = SEED, event_min = -10L, event_max = 10L) {
  p <- make_panel_matrix(data, weights)
  cohorts <- sort(unique(p$G[p$G > 0L]))
  cells <- att_cells(p$Y, p$G, p$w, p$years)
  if (nrow(cells) == 0L) {
    stop("The CS-style estimator produced no estimable group-time ATT cells.")
  }

  estimates <- aggregate_att(cells, cohorts, event_min, event_max)
  strata <- split(seq_along(p$G), p$G)
  boot <- matrix(
    NA_real_, nrow = bootstrap_reps, ncol = length(estimates),
    dimnames = list(NULL, names(estimates))
  )
  set.seed(seed)

  for (b in seq_len(bootstrap_reps)) {
    sampled_rows <- unlist(lapply(strata, function(ix) {
      ix[sample.int(length(ix), size = length(ix), replace = TRUE)]
    }), use.names = FALSE)
    boot_cells <- att_cells(
      p$Y[sampled_rows, , drop = FALSE],
      p$G[sampled_rows],
      p$w[sampled_rows],
      p$years
    )
    if (nrow(boot_cells) > 0L) {
      boot[b, ] <- aggregate_att(boot_cells, cohorts, event_min, event_max)
    }
  }

  boot_se <- apply(boot, 2L, sd, na.rm = TRUE)
  result <- tibble(
    name = names(estimates),
    est = as.numeric(estimates),
    se = as.numeric(boot_se)
  ) |>
    filter(is.finite(est)) |>
    mutate(
      lo = est - 1.96 * se,
      hi = est + 1.96 * se,
      p = 2 * (1 - pnorm(abs(est / se)))
    )

  list(result = result, cells = cells, bootstrap = boot, panel = p)
}

get_estimate <- function(results, name) {
  results[results$name == name, , drop = FALSE]
}

# TWFE sample excludes treated states without a usable pre-treatment period.
twfe_sample <- function(data) {
  has_pre <- unique(data$abbr[data$G > 0L & data$Year < data$G])
  data[data$G == 0L | data$abbr %in% has_pre, , drop = FALSE]
}

fit_clustered_lm <- function(formula, data, weights = NULL) {
  # Work on a local data-frame copy. Put observation weights inside `data`
  # so model.frame()/lm() can resolve them reliably when evaluating the model.
  data <- as.data.frame(data)

  if (is.null(weights)) {
    model <- lm(formula, data = data)
  } else {
    if (is.null(names(weights))) {
      stop("State weights must be a named numeric vector keyed by state abbreviation.")
    }
    aligned_weights <- unname(as.numeric(weights[as.character(data$abbr)]))
    if (length(aligned_weights) != nrow(data) ||
        any(!is.finite(aligned_weights)) || any(aligned_weights <= 0)) {
      stop("Weighted TWFE received missing, non-finite, or non-positive state weights.")
    }
    data$.analysis_weight <- aligned_weights
    model <- lm(formula, data = data, weights = .analysis_weight)
  }
  cluster_id <- as.character(data$abbr)
  cluster_count <- dplyr::n_distinct(cluster_id)
  if (cluster_count < 2L) stop("Cluster-robust inference requires at least two state clusters.")

  vc <- sandwich::vcovCL(model, cluster = cluster_id, type = "HC1", cadjust = TRUE)
  standard_errors <- sqrt(diag(vc))
  list(
    model = model,
    coefficients = coef(model),
    se = standard_errors,
    cluster_count = cluster_count,
    cluster_df = cluster_count - 1L,
    covariance_type = "CR1 (state-clustered HC1 with finite-cluster adjustment)"
  )
}

twfe_overall <- function(data, weights = NULL) {
  estimation_data <- twfe_sample(data)
  estimation_data$D <- as.numeric(
    estimation_data$G > 0L & estimation_data$Year >= estimation_data$G
  )
  fit <- fit_clustered_lm(y ~ D + factor(abbr) + factor(Year), estimation_data, weights)
  estimate <- unname(fit$coefficients[["D"]])
  std_error <- unname(fit$se[["D"]])
  if (!is.finite(estimate) || !is.finite(std_error) || std_error <= 0) {
    stop("TWFE returned a non-finite estimate or cluster-robust standard error for D.")
  }
  critical_value <- qt(0.975, df = fit$cluster_df)
  statistic <- estimate / std_error
  tibble(
    est = estimate,
    se = std_error,
    lo = estimate - critical_value * std_error,
    hi = estimate + critical_value * std_error,
    p = 2 * pt(abs(statistic), df = fit$cluster_df, lower.tail = FALSE),
    n_obs = nrow(estimation_data),
    n_states = n_distinct(estimation_data$abbr),
    treated_states = n_distinct(estimation_data$abbr[estimation_data$G > 0L]),
    control_states = n_distinct(estimation_data$abbr[estimation_data$G == 0L]),
    cluster_df = fit$cluster_df,
    covariance_type = fit$covariance_type
  )
}

twfe_event <- function(data, event_min = EVENT_MIN, event_max = EVENT_MAX,
                       lead_bin = event_min - 1L, lag_bin = event_max + 1L) {
  estimation_data <- twfe_sample(data)
  relative_time <- ifelse(
    estimation_data$G > 0L,
    estimation_data$Year - estimation_data$G,
    NA_real_
  )
  event_label <- function(e) if (e < 0L) paste0("em", abs(e)) else paste0("ep", e)
  terms <- character(0)

  for (e in setdiff(event_min:event_max, -1L)) {
    variable <- as.numeric(!is.na(relative_time) & relative_time == e)
    if (sum(variable) > 0L) {
      nm <- event_label(e)
      estimation_data[[nm]] <- variable
      terms <- c(terms, nm)
    }
  }

  lead_variable <- as.numeric(!is.na(relative_time) & relative_time <= lead_bin)
  if (sum(lead_variable) > 0L) {
    estimation_data$event_lead_bin <- lead_variable
    terms <- c(terms, "event_lead_bin")
  }
  lag_variable <- as.numeric(!is.na(relative_time) & relative_time >= lag_bin)
  if (sum(lag_variable) > 0L) {
    estimation_data$event_lag_bin <- lag_variable
    terms <- c(terms, "event_lag_bin")
  }

  if (length(terms) == 0L) stop("No event-time indicators could be estimated for TWFE.")
  formula <- reformulate(c(terms, "factor(abbr)", "factor(Year)"), response = "y")
  fit <- fit_clustered_lm(formula, estimation_data)

  cluster_df <- fit$cluster_df
  critical_value <- qt(0.975, df = cluster_df)
  rows <- lapply(event_min:event_max, function(e) {
    if (e == -1L) {
      return(tibble(e = e, est = 0, se = 0, lo = 0, hi = 0))
    }
    nm <- event_label(e)
    if (!nm %in% names(fit$coefficients) || is.na(fit$coefficients[[nm]])) return(NULL)
    estimate <- unname(fit$coefficients[[nm]])
    std_error <- unname(fit$se[[nm]])
    tibble(
      e = e, est = estimate, se = std_error,
      lo = estimate - critical_value * std_error,
      hi = estimate + critical_value * std_error
    )
  })
  bind_rows(rows)
}

# ---- 3. Main estimates: CS-style ATT and TWFE -------------------------------
cat("\nRunning main estimates with ", BOOT_REPS, " state-bootstrap draws...\n", sep = "")
main_cs <- cs_estimate(D)
main_twfe <- twfe_overall(D)
cs_results <- main_cs$result
write_csv(main_cs$cells, file.path("output", "step6_cs_group_time_cells.csv"))

group_weighted <- get_estimate(cs_results, "overall")
dynamic_average <- get_estimate(cs_results, "dynamic")

cs_used_cohorts <- sort(unique(main_cs$cells$g))
cs_estimation_states <- D |>
  distinct(abbr, G) |>
  filter(G == 0L | G %in% cs_used_cohorts)
cs_estimation_data <- D |>
  filter(abbr %in% cs_estimation_states$abbr)

headline <- bind_rows(
  group_weighted |> mutate(
    estimator = "Callaway-Sant'Anna-style: cohort-weighted overall ATT",
    n_obs = nrow(cs_estimation_data),
    n_states = n_distinct(cs_estimation_states$abbr),
    treated_states_used = n_distinct(cs_estimation_states$abbr[cs_estimation_states$G > 0L]),
    control_states_used = n_distinct(cs_estimation_states$abbr[cs_estimation_states$G == 0L])
  ),
  dynamic_average |> mutate(
    estimator = "Callaway-Sant'Anna-style: average post-event effect",
    n_obs = nrow(cs_estimation_data),
    n_states = n_distinct(cs_estimation_states$abbr),
    treated_states_used = n_distinct(cs_estimation_states$abbr[cs_estimation_states$G > 0L]),
    control_states_used = n_distinct(cs_estimation_states$abbr[cs_estimation_states$G == 0L])
  ),
  main_twfe |> transmute(
    name = "TWFE", est, se, lo, hi, p,
    estimator = "TWFE: state and year fixed effects",
    n_obs, n_states, treated_states_used = treated_states,
    control_states_used = control_states
  )
) |>
  select(estimator, est, se, lo, hi, p, n_obs, n_states,
         treated_states_used, control_states_used)

write_csv(headline, file.path("output", "table1_headline.csv"))
write_csv(
  tibble(
    estimator = c("CS-style ATT", "TWFE"),
    n_obs = c(nrow(cs_estimation_data), main_twfe$n_obs),
    n_states = c(n_distinct(cs_estimation_states$abbr), main_twfe$n_states),
    treated_states_used = c(
      n_distinct(cs_estimation_states$abbr[cs_estimation_states$G > 0L]),
      main_twfe$treated_states
    ),
    control_states_used = c(
      n_distinct(cs_estimation_states$abbr[cs_estimation_states$G == 0L]),
      main_twfe$control_states
    ),
    note = c(
      "2013 treatment cohort omitted from baseline CS ATT because no pre-treatment year is available in the 2013+ sample.",
      "Treated states without an observed pre-treatment year are excluded by twfe_sample()."
    )
  ),
  file.path("output", "step5_estimator_sample_sizes.csv")
)
cat("\n--- Headline estimates (main sample) ---\n")
print(headline, n = Inf)

# ---- 4. Event study and joint pre-trend test -------------------------------
cs_event <- cs_results |>
  filter(grepl("^es_", name)) |>
  mutate(e = as.integer(sub("^es_", "", name))) |>
  filter(e >= EVENT_MIN, e <= EVENT_MAX) |>
  select(e, est, se, lo, hi, p) |>
  bind_rows(tibble(e = -1L, est = 0, se = 0, lo = 0, hi = 0, p = NA_real_)) |>
  arrange(e)

twfe_event_results <- twfe_event(D)

# Joint Wald-style test of CS pre-treatment event coefficients e = -5,...,-2.
lead_names <- paste0("es_", -5:-2)
lead_names <- intersect(lead_names, colnames(main_cs$bootstrap))
lead_test <- tibble(
  tested_leads = length(lead_names),
  chi_square = NA_real_,
  df = NA_integer_,
  p_value = NA_real_,
  bootstrap_draws = 0L,
  note = NA_character_
)

if (length(lead_names) > 0L) {
  boot_leads <- main_cs$bootstrap[, lead_names, drop = FALSE]
  boot_leads <- boot_leads[complete.cases(boot_leads), , drop = FALSE]
  beta_leads <- cs_results$est[match(lead_names, cs_results$name)]
  if (nrow(boot_leads) >= 10L && all(is.finite(beta_leads))) {
    covariance <- stats::cov(boot_leads)
    covariance_rank <- qr(covariance)$rank
    if (is.finite(covariance_rank) && covariance_rank > 0L) {
      statistic <- as.numeric(t(beta_leads) %*% MASS::ginv(covariance) %*% beta_leads)
      lead_test$chi_square <- statistic
      lead_test$df <- covariance_rank
      lead_test$p_value <- pchisq(statistic, df = covariance_rank, lower.tail = FALSE)
      lead_test$bootstrap_draws <- nrow(boot_leads)
      lead_test$note <- "Joint test uses the bootstrap covariance matrix of the available CS pre-treatment estimates."
    } else {
      lead_test$note <- "The bootstrap covariance matrix has zero rank; joint test not calculated."
    }
  } else {
    lead_test$bootstrap_draws <- nrow(boot_leads)
    lead_test$note <- "Insufficient complete bootstrap draws or unavailable lead estimates; joint test not calculated."
  }
} else {
  lead_test$note <- "No requested pre-treatment event coefficients were estimable."
}

# Show exactly which treatment cohorts contribute to each tested pre-treatment
# event time. This matters because event-time leads are not balanced across
# cohorts in a staggered-adoption design and some leads may be supported by
# only one cohort (or even one treated state).
pretrend_cohort_contributors <- main_cs$cells |>
  filter(e %in% -5:-2) |>
  transmute(
    event_time = e,
    calendar_year = t,
    cohort = g,
    treated_states_contributing = n_treated_states,
    control_states_contributing = n_control_states,
    treated_state_weight = n_treated_weight
  ) |>
  arrange(event_time, cohort)

pretrend_lead_summary <- pretrend_cohort_contributors |>
  group_by(event_time) |>
  summarise(
    calendar_years = paste(calendar_year, collapse = "; "),
    contributing_cohorts = paste0(
      cohort, " (", calendar_year, ", ",
      treated_states_contributing, " treated state(s))",
      collapse = "; "
    ),
    n_contributing_cohorts = n_distinct(cohort),
    n_treated_states_across_cohorts = sum(treated_states_contributing),
    .groups = "drop"
  ) |>
  arrange(event_time)

write_csv(pretrend_cohort_contributors,
          file.path("output", "step6_pretrend_cohort_contributors.csv"))
write_csv(pretrend_lead_summary,
          file.path("output", "step6_pretrend_lead_summary.csv"))

lead_contributor_text <- if (nrow(pretrend_lead_summary) > 0L) {
  paste0(
    " Lead contributions (event time: cohort [calendar year; treated states]): ",
    paste0(
      "e=", pretrend_lead_summary$event_time, ": ",
      pretrend_lead_summary$contributing_cohorts,
      collapse = "; "
    ),
    "."
  )
} else {
  " No cohort contribution details were available for the requested leads."
}
lead_test$note <- paste0(lead_test$note, lead_contributor_text)

write_csv(cs_event, file.path("output", "step6_cs_event_study.csv"))
write_csv(twfe_event_results, file.path("output", "step6_twfe_event_study.csv"))
write_csv(lead_test, file.path("output", "step6_joint_pretrend_test.csv"))
write_csv(
  bind_rows(
    cs_event |> mutate(estimator = "CS-style"),
    twfe_event_results |> mutate(estimator = "TWFE")
  ) |> arrange(estimator, e),
  file.path("output", "step6_event_study_combined.csv")
)

cat("\n--- Joint pre-trend test ---\n")
print(lead_test)

# ---- 5. Cohort-specific effects --------------------------------------------
# The 2013 cohort has no pre-treatment year in the 2013+ baseline sample.
# It is estimated separately using available 2012 outcome observations as a
# thin baseline; 2012 observations are included only when stat is observed.
D_with_2012 <- make_sample(include_2012 = TRUE)
cs_with_2012 <- cs_estimate(D_with_2012)

cohort_effects <- cs_results |>
  filter(grepl("^grp_", name)) |>
  mutate(cohort = as.integer(sub("^grp_", "", name)), note = "Baseline sample")

cohort_2013 <- get_estimate(cs_with_2012$result, "grp_2013")
if (nrow(cohort_2013) == 1L) {
  cohort_2013 <- cohort_2013 |>
    mutate(cohort = 2013L, note = "Uses available 2012 observations as the pre-treatment base year")
  cohort_effects <- bind_rows(cohort_effects, cohort_2013)
}

cohort_counts <- D |>
  filter(G > 0L) |>
  group_by(G) |>
  summarise(states = n_distinct(abbr), .groups = "drop") |>
  rename(cohort = G)

cohort_effects <- cohort_effects |>
  left_join(cohort_counts, by = "cohort") |>
  mutate(
    significant_at_5pct = if_else(is.finite(lo) & is.finite(hi), lo > 0 | hi < 0, NA),
    cohort_note = if_else(cohort == 2021L & states == 1L,
                          "Single treated state; interpret cohort-specific uncertainty cautiously.",
                          note)
  ) |>
  arrange(cohort) |>
  select(cohort, states, est, se, lo, hi, p, significant_at_5pct, note, cohort_note)

write_csv(cohort_effects, file.path("output", "step7_cohort_effects.csv"))
cat("\n--- Cohort-specific effects ---\n")
print(cohort_effects, n = Inf)

# ---- 6. Compare overall estimators -----------------------------------------
overall_comparison <- bind_rows(
  group_weighted |> mutate(estimator = "CS-style: cohort-weighted overall ATT"),
  dynamic_average |> mutate(estimator = "CS-style: dynamic average of post-event effects"),
  main_twfe |> transmute(
    name = "TWFE", est, se, lo, hi, p,
    estimator = "TWFE: state and year fixed effects"
  )
) |>
  select(estimator, est, se, lo, hi, p)
write_csv(overall_comparison, file.path("output", "step8_overall.csv"))

# ---- 7. Robustness checks ---------------------------------------------------
safe_attempt <- function(expression) {
  tryCatch(
    list(value = force(expression), error = NA_character_),
    error = function(e) list(value = NULL, error = conditionMessage(e))
  )
}

specification_result <- function(data, label, weights = NULL) {
  cs_attempt <- safe_attempt(cs_estimate(data, weights = weights)$result)
  twfe_attempt <- safe_attempt(twfe_overall(data, weights = weights))

  cs <- cs_attempt$value
  cs_overall <- if (!is.null(cs)) get_estimate(cs, "overall") else tibble()
  tw <- twfe_attempt$value

  if (!is.na(cs_attempt$error)) {
    message("CS-style estimator failed for [", label, "]: ", cs_attempt$error)
  }
  if (!is.na(twfe_attempt$error)) {
    message("TWFE estimator failed for [", label, "]: ", twfe_attempt$error)
  }

  tibble(
    specification = label,
    CS_est = if (!is.null(cs) && nrow(cs_overall) == 1L) cs_overall$est else NA_real_,
    CS_se = if (!is.null(cs) && nrow(cs_overall) == 1L) cs_overall$se else NA_real_,
    CS_lo = if (!is.null(cs) && nrow(cs_overall) == 1L) cs_overall$lo else NA_real_,
    CS_hi = if (!is.null(cs) && nrow(cs_overall) == 1L) cs_overall$hi else NA_real_,
    CS_p = if (!is.null(cs) && nrow(cs_overall) == 1L) cs_overall$p else NA_real_,
    CS_error = if (is.na(cs_attempt$error)) "" else cs_attempt$error,
    TWFE_est = if (!is.null(tw) && nrow(tw) == 1L) tw$est else NA_real_,
    TWFE_se = if (!is.null(tw) && nrow(tw) == 1L) tw$se else NA_real_,
    TWFE_lo = if (!is.null(tw) && nrow(tw) == 1L) tw$lo else NA_real_,
    TWFE_hi = if (!is.null(tw) && nrow(tw) == 1L) tw$hi else NA_real_,
    TWFE_p = if (!is.null(tw) && nrow(tw) == 1L) tw$p else NA_real_,
    TWFE_n_obs = if (!is.null(tw) && nrow(tw) == 1L) tw$n_obs else NA_integer_,
    TWFE_n_states = if (!is.null(tw) && nrow(tw) == 1L) tw$n_states else NA_integer_,
    TWFE_treated_states = if (!is.null(tw) && nrow(tw) == 1L) tw$treated_states else NA_integer_,
    TWFE_control_states = if (!is.null(tw) && nrow(tw) == 1L) tw$control_states else NA_integer_,
    TWFE_error = if (is.na(twfe_attempt$error)) "" else twfe_attempt$error,
    input_n_obs = nrow(data),
    input_treated_states = n_distinct(data$abbr[data$G > 0L]),
    input_never_treated_states = n_distinct(data$abbr[data$G == 0L])
  )
}

# Reclassify every state under an alternative wage threshold. States that do
# not cross the alternative threshold remain in the sample as never-treated.
retime_threshold <- function(threshold) {
  threshold_cohorts <- raw_panel |>
    group_by(abbr) |>
    summarise(
      G_alt = if (any(mw_max > threshold, na.rm = TRUE)) {
        min(Year[mw_max > threshold], na.rm = TRUE)
      } else {
        0L
      },
      .groups = "drop"
    )
  data <- D
  data$G <- as.integer(threshold_cohorts$G_alt[match(data$abbr, threshold_cohorts$abbr)])
  data
}

threshold_table <- raw_panel |>
  distinct(abbr, state) |>
  arrange(abbr)
for (threshold in c(7.25, 8, 9)) {
  threshold_cohorts <- raw_panel |>
    group_by(abbr) |>
    summarise(
      first_cross = if (any(mw_max > threshold, na.rm = TRUE)) {
        min(Year[mw_max > threshold], na.rm = TRUE)
      } else {
        NA_integer_
      },
      .groups = "drop"
    )
  threshold_table[[paste0("first_year_above_", gsub("\\.", "_", as.character(threshold)))]] <-
    threshold_cohorts$first_cross[match(threshold_table$abbr, threshold_cohorts$abbr)]
}
write_csv(threshold_table, file.path("output", "step9_treatment_years_by_threshold.csv"))

# Before-COVID sample: states first treated after 2019 are treated as never-treated
# for this restricted period, because no post-treatment observations are present.
sample_B <- D[D$Year <= 2019L, , drop = FALSE]
sample_B$G[sample_B$G > 2019L] <- 0L
sample_C <- D[D$Year != 2020L, , drop = FALSE]
sample_C_alt <- D[!D$Year %in% c(2020L, 2021L), , drop = FALSE]

# Restrict to 2013-2018 to assess sensitivity to post-2018 changes in the
# Twitter data environment. The 2021 cohort has no treatment exposure during
# this restricted period, so recode it as never-treated for this specification.
sample_pre_2019 <- D[D$Year <= 2018L, , drop = FALSE]
sample_pre_2019$G[sample_pre_2019$G > 2018L] <- 0L

# Leave-one-cohort-out checks remove the cohort's states from the estimation sample.
leave_out_cohort <- function(cohort_year) D[D$G != cohort_year, , drop = FALSE]

state_weights <- tapply(D$validtweets, D$abbr, mean, na.rm = TRUE)

cat("\nRunning robustness checks (this may take several minutes)...\n")
robustness <- bind_rows(
  specification_result(D, "Baseline: threshold > $7.25"),
  specification_result(retime_threshold(8), "Alternative treatment threshold: > $8.00"),
  specification_result(retime_threshold(9), "Alternative treatment threshold: > $9.00"),
  specification_result(make_sample(tweet_floor = 5000), "Minimum 5,000 valid tweets"),
  specification_result(make_sample(tweet_floor = 25000), "Minimum 25,000 valid tweets"),
  specification_result(D_with_2012, "Include 2012 thin pre-period"),
  specification_result(D, "Weighted by state mean valid tweets", weights = state_weights),
  specification_result(sample_B, "Before COVID: 2013-2019"),
  specification_result(sample_C, "Exclude 2020"),
  specification_result(sample_C_alt, "Exclude 2020 and 2021"),
  specification_result(
    sample_pre_2019,
    "Pre-2019 period only: 2013-2018 (2021 cohort treated as never-treated)"
  ),
  specification_result(leave_out_cohort(2014L), "Leave out 2014 cohort"),
  specification_result(leave_out_cohort(2015L), "Leave out 2015 cohort"),
  specification_result(leave_out_cohort(2021L), "Leave out 2021 cohort")
)
write_csv(robustness, file.path("output", "step9_robustness.csv"))
write_csv(
  robustness |>
    select(specification, CS_error, TWFE_error, TWFE_n_obs, TWFE_n_states,
           TWFE_treated_states, TWFE_control_states),
  file.path("output", "step9_robustness_diagnostics.csv")
)
write_csv(
  robustness |>
    filter(grepl("^Pre-2019 period only", specification)),
  file.path("output", "step9_pre_2019_sensitivity.csv")
)
cat("\n--- Robustness results ---\n")
print(robustness, n = Inf)

# ---- 8. Descriptive statistics and sample diagnostics ----------------------
annual_descriptives <- D |>
  group_by(Year) |>
  summarise(
    observations = n(),
    mean_score = mean(y, na.rm = TRUE),
    sd_score = sd(y, na.rm = TRUE),
    median_score = median(y, na.rm = TRUE),
    q25 = quantile(y, 0.25, na.rm = TRUE),
    q75 = quantile(y, 0.75, na.rm = TRUE),
    min_score = min(y, na.rm = TRUE),
    max_score = max(y, na.rm = TRUE),
    mean_valid_tweets = mean(validtweets, na.rm = TRUE),
    .groups = "drop"
  )
write_csv(annual_descriptives, file.path("output", "step3_annual_descriptives.csv"))

sample_diagnostics <- D |>
  group_by(Year, group) |>
  summarise(
    state_years = n(),
    mean_score = mean(y, na.rm = TRUE),
    mean_valid_tweets = mean(validtweets, na.rm = TRUE),
    .groups = "drop"
  )
write_csv(sample_diagnostics, file.path("output", "sample_diagnostics_by_year_group.csv"))

cohort_trends <- D |>
  mutate(cohort = if_else(G == 0L, "Never-treated", as.character(G))) |>
  group_by(cohort, Year) |>
  summarise(
    mean_score = mean(y, na.rm = TRUE),
    states = n_distinct(abbr),
    .groups = "drop"
  )
write_csv(cohort_trends, file.path("output", "step4_cohort_trends.csv"))

sample_summary <- tibble(
  item = c(
    "Main analysis observations (state-years)",
    "Main analysis states",
    "Treated states",
    "Never-treated control states",
    "Minimum valid tweets per included state-year",
    "Main analysis first year",
    "Main analysis last year"
  ),
  value = c(
    nrow(D), n_distinct(D$abbr), n_distinct(D$abbr[D$G > 0L]),
    n_distinct(D$abbr[D$G == 0L]), MIN_TWEETS,
    min(D$Year), max(D$Year)
  )
)
write_csv(sample_summary, file.path("output", "numbers_for_writeup.csv"))

# ---- 9. Figures -------------------------------------------------------------
cohort_palette <- c(
  "2013" = "#1b9e77", "2014" = "#d95f02", "2015" = "#7570b3",
  "2021" = "#e7298a", "Never-treated" = "#444444"
)
plot_theme <- theme_minimal(base_size = 11)

# Figure 1: wage heatmap; black outline marks the first year above $7.25.
state_order <- raw_panel |>
  group_by(abbr, state) |>
  summarise(G = first(G), final_wage = max(mw_max, na.rm = TRUE), .groups = "drop") |>
  mutate(order_key = if_else(G == 0L, 9999L, G)) |>
  arrange(order_key, desc(final_wage))
heat_data <- raw_panel |>
  mutate(abbr = factor(abbr, levels = rev(state_order$abbr)))
first_cross_data <- raw_panel |>
  filter(treated == 1L, Year == first_cross_year) |>
  mutate(abbr = factor(abbr, levels = rev(state_order$abbr)))

p_wage_heatmap <- ggplot(heat_data, aes(factor(Year), abbr, fill = mw_max)) +
  geom_tile(colour = "white", linewidth = 0.3) +
  geom_tile(data = first_cross_data, fill = NA, colour = "black", linewidth = 0.8) +
  scale_fill_viridis_c(option = "plasma", name = "Highest minimum\nwage in effect ($)") +
  labs(title = "State minimum wage by year", subtitle = "Outlined cells mark the first year above $7.25",
       x = "Year", y = "State") +
  plot_theme + theme(panel.grid = element_blank(), axis.text.y = element_text(size = 7))

# Figure 2: annual distribution of the job-satisfaction score.
p_score_distribution <- ggplot(D, aes(factor(Year), y)) +
  geom_boxplot(fill = "lightblue", outlier.colour = "red", outlier.size = 1) +
  labs(title = "Distribution of job-satisfaction scores by year",
       subtitle = "State-years with at least 10,000 valid tweets",
       x = "Year", y = "Job-satisfaction score") + plot_theme

# Figure 3: mean scores by treatment cohort.
cohort_plot_data <- cohort_trends |>
  mutate(cohort = factor(cohort, levels = names(cohort_palette)))
p_cohort_trends <- ggplot(cohort_plot_data,
                          aes(Year, mean_score, colour = cohort, group = cohort)) +
  geom_line(linewidth = 1) + geom_point(size = 1.5) +
  geom_vline(xintercept = c(2013, 2014, 2015, 2021), linetype = "dashed", alpha = 0.45) +
  scale_colour_manual(values = cohort_palette, drop = FALSE) +
  scale_x_continuous(breaks = 2013:2022) +
  labs(title = "Average job satisfaction by treatment cohort",
       x = "Year", y = "Mean job-satisfaction score", colour = "Treatment cohort") + plot_theme

# Figure 4: event-study estimates from both estimators.
event_plot_data <- bind_rows(
  cs_event |> mutate(estimator = "CS-style"),
  twfe_event_results |> mutate(estimator = "TWFE")
) |>
  mutate(e_plot = e + if_else(estimator == "CS-style", -0.08, 0.08))
p_event_study <- ggplot(event_plot_data,
                        aes(e_plot, est, colour = estimator, shape = estimator)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_vline(xintercept = -0.5, linetype = "dashed", colour = "grey50") +
  geom_pointrange(aes(ymin = lo, ymax = hi)) +
  scale_x_continuous(breaks = EVENT_MIN:EVENT_MAX) +
  labs(title = "Event-study estimates: CS-style and TWFE",
       subtitle = "Event year -1 is the omitted reference period",
       x = "Years relative to first year above $7.25",
       y = "Estimated effect on job satisfaction (95% CI)", colour = "Estimator") + plot_theme

# Figure 5: cohort-specific CS-style ATT.
p_cohort_effects <- ggplot(cohort_effects, aes(y = factor(cohort))) +
  geom_vline(xintercept = 0, colour = "grey50") +
  geom_segment(aes(x = lo, xend = hi, yend = factor(cohort)), linewidth = 0.6) +
  geom_point(aes(x = est)) +
  labs(title = "Cohort-specific treatment effects",
       x = "Average post-treatment ATT (95% CI)", y = "First treatment year") + plot_theme

# Figure 6: overall estimate comparison.
p_overall <- ggplot(overall_comparison, aes(y = estimator)) +
  geom_vline(xintercept = 0, colour = "grey50") +
  geom_segment(aes(x = lo, xend = hi, yend = estimator), linewidth = 0.6) +
  geom_point(aes(x = est)) +
  labs(title = "Overall treatment-effect estimates",
       x = "Estimated effect on job satisfaction (95% CI)", y = NULL) + plot_theme

# Figure 7: robustness estimates.
robustness_plot_data <- bind_rows(
  robustness |> transmute(specification, estimator = "CS-style", est = CS_est, lo = CS_lo, hi = CS_hi),
  robustness |> transmute(specification, estimator = "TWFE", est = TWFE_est, lo = TWFE_lo, hi = TWFE_hi)
) |>
  mutate(
    specification = factor(specification, levels = rev(robustness$specification)),
    y_position = as.numeric(specification) + if_else(estimator == "CS-style", -0.13, 0.13)
  ) |>
  filter(is.finite(est), is.finite(lo), is.finite(hi))
robustness_labels <- levels(robustness_plot_data$specification)
p_robustness <- ggplot(robustness_plot_data,
                       aes(x = est, y = y_position, colour = estimator, shape = estimator)) +
  geom_vline(xintercept = 0, colour = "grey50") +
  geom_segment(aes(x = lo, xend = hi, yend = y_position), linewidth = 0.6) +
  geom_point() +
  scale_y_continuous(breaks = seq_along(robustness_labels), labels = robustness_labels) +
  labs(title = "Robustness of the overall treatment-effect estimate",
       x = "Estimated effect on job satisfaction (95% CI)", y = NULL,
       colour = "Estimator") + plot_theme

save_figure <- function(plot, filename, width = 9, height = 5) {
  tryCatch(
    ggsave(filename, plot, width = width, height = height, dpi = 180),
    error = function(e) warning("Could not save ", filename, ": ", conditionMessage(e))
  )
}

save_figure(p_wage_heatmap, file.path("output", "figure1_wage_heatmap.png"), 9, 8)
save_figure(p_score_distribution, file.path("output", "figure2_score_distribution.png"), 9, 5)
save_figure(p_cohort_trends, file.path("output", "figure3_cohort_trends.png"), 9, 5)
save_figure(p_event_study, file.path("output", "figure4_event_study.png"), 9, 5)
save_figure(p_cohort_effects, file.path("output", "figure5_cohort_effects.png"), 8, 5)
save_figure(p_overall, file.path("output", "figure6_overall_estimates.png"), 9, 5)
save_figure(p_robustness, file.path("output", "figure7_robustness.png"), 10, 8)

# ---- 10. Reproducibility information ---------------------------------------
writeLines(capture.output(sessionInfo()), file.path("output", "R_session_info.txt"))
writeLines(
  c(
    paste0("Input: ", file.path("data", "clean", "panel.csv")),
    paste0("Minimum valid tweets: ", MIN_TWEETS),
    paste0("Main sample years: ", min(D$Year), "-", max(D$Year)),
    paste0("Bootstrap repetitions: ", BOOT_REPS),
    paste0("Bootstrap seed: ", SEED),
    "Additional sensitivity: 2013-2018 only; states first treated after 2018 are coded as never-treated in that period.",
    paste0("Main sample observations: ", nrow(D)),
    paste0("Main sample states: ", n_distinct(D$abbr)),
    paste0("Treated states: ", n_distinct(D$abbr[D$G > 0L])),
    paste0("Never-treated states: ", n_distinct(D$abbr[D$G == 0L])),
    paste0("TWFE estimation observations: ", main_twfe$n_obs),
    paste0("TWFE estimation states: ", main_twfe$n_states),
    paste0("TWFE treated states used: ", main_twfe$treated_states),
    paste0("TWFE control states used: ", main_twfe$control_states),
    "TWFE confidence intervals and p-values use t inference with (number of state clusters - 1) degrees of freedom."
  ),
  file.path("output", "analysis_settings.txt")
)

cat("\nAnalysis complete. Results and figures are saved in: ", normalizePath("output"), "\n", sep = "")
cat("Please review all output tables and figures before using estimates in the final report.\n")
