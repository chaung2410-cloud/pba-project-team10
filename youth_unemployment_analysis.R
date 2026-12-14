library(readxl)
library(did)
library(dplyr)
library(tidyr)
library(ggplot2)
library(fixest)
library(broom)
library(purrr)
library(stringr)
library(forcats)
library(scales)
data <- read_excel(
  "C:/Users/ADMIN/OneDrive/Documents/PBA/PBA DATA/minimum_wage_unemployment_samples.xlsx"
)
data <- data %>%
  rename(
    state = State,
    year = Year,
    age_group = Age_Group,
    unemployment_rate = Unemployment_Rate,
    min_wage = Minimum_Wage,
    treatment = Treatment,
    first_treatment_year = First_Treatment_Year,
    post = Post
  ) %>%
  mutate(
    state = as.character(state),
    year = as.integer(year),
    age_group = as.character(age_group),
    unemployment_rate = as.numeric(unemployment_rate),
    min_wage = as.numeric(min_wage),
    treatment = as.integer(treatment),
    first_treatment_year = as.integer(first_treatment_year),
    post = as.integer(post)
  )
data %>%
  distinct(state, treatment, first_treatment_year) %>%
  arrange(first_treatment_year, state)
# Check whether treatment status is constant within each state
data %>%
  group_by(state) %>%
  summarise(
    treatment_values = n_distinct(treatment),
    cohort_values = n_distinct(first_treatment_year),
    .groups = "drop"
  ) %>%
  filter(
    treatment_values > 1 |
      cohort_values > 1
  )

# Check whether Post matches treatment timing
data %>%
  mutate(
    expected_post = ifelse(
      treatment == 1 &
        year >= first_treatment_year,
      1, 0
    )
  ) %>%
  filter(post != expected_post) %>%
  select(
    state, year, treatment,
    first_treatment_year, post, expected_post
  )

# Count states in each treatment cohort
cohort_summary <- data %>%
  distinct(state, first_treatment_year) %>%
  count(first_treatment_year) %>%
  arrange(first_treatment_year)

print(cohort_summary)

early_treated_states <- data %>%
  distinct(state, first_treatment_year) %>%
  filter(first_treatment_year == 2011) %>%
  arrange(state)

print(early_treated_states)
# Exclude states already treated in 2011
baseline_data <- data %>%
  filter(
    is.na(first_treatment_year) |
      first_treatment_year != 2011
  )
# Check the number of states
baseline_data %>%
  distinct(state) %>%
  count()
# Check treatment cohorts
baseline_data %>%
  distinct(state, first_treatment_year) %>%
  count(first_treatment_year) %>%
  arrange(first_treatment_year)

# Sample A: Full period, 2011–2022
sample_A <- baseline_data %>%
  filter(year >= 2011, year <= 2022)

# Sample B: Pre-COVID period, 2011–2019
sample_B <- baseline_data %>%
  filter(year >= 2011, year <= 2019)

# Sample C: Full period excluding 2020
sample_C <- baseline_data %>%
  filter(year >= 2011, year <= 2022, year != 2020)

sample_summary <- bind_rows(
  sample_A %>% mutate(sample = "A: 2011–2022"),
  sample_B %>% mutate(sample = "B: 2011–2019"),
  sample_C %>% mutate(sample = "C: Excluding 2020")
) %>%
  group_by(sample) %>%
  summarise(
    number_of_states = n_distinct(state),
    number_of_observations = n(),
    first_year = min(year),
    last_year = max(year),
    .groups = "drop"
  )

print(sample_summary)

#Step 1
# Remove duplicate age-group observations
wage_plot_data <- baseline_data %>%
  distinct(state, year, min_wage)

# Order states by treatment year
state_order <- baseline_data %>%
  distinct(state, first_treatment_year) %>%
  mutate(
    cohort_order = ifelse(
      is.na(first_treatment_year),
      9999,
      first_treatment_year
    )
  ) %>%
  arrange(cohort_order, state) %>%
  pull(state)

wage_plot_data <- wage_plot_data %>%
  mutate(state = factor(state, levels = rev(state_order)))

# Create heat map
ggplot(wage_plot_data,
       aes(x = year, y = state, fill = min_wage)) +
  geom_tile(color = "white", linewidth = 0.2) +
  scale_fill_viridis_c(
    name = "Minimum Wage ($)",
    option = "C"
  ) +
  scale_x_continuous(breaks = 2011:2022) +
  labs(
    title = "State Minimum Wage Trends (2011–2022)",
    x = "Year",
    y = "State"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )

#Step 3
ggplot(
  baseline_data,
  aes(x = factor(year), y = unemployment_rate)
) +
  geom_boxplot(
    fill = "lightblue",
    color = "steelblue",
    outlier.color = "red"
  ) +
  facet_wrap(~ age_group) +
  labs(
    title = "Distribution of Youth Unemployment Rates (2011–2022)",
    x = "Year",
    y = "Unemployment Rate (%)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Assign treatment cohort labels
sample_A <- sample_A %>%
  mutate(
    cohort = if_else(
      is.na(first_treatment_year),
      0L,
      as.integer(first_treatment_year)
    ),
    cohort_label = case_when(
      cohort == 0 ~ "Never-treated",
      TRUE ~ paste0(cohort, " cohort")
    )
  )

# Calculate average unemployment by cohort, age group, and year
cohort_trends <- sample_A %>%
  group_by(age_group, cohort, year) %>%
  summarise(
    avg_unemployment = mean(unemployment_rate, na.rm = TRUE),
    number_of_states = n_distinct(state),
    .groups = "drop"
  )
treatment_lines <- data.frame(
  cohort = c(
    "2013 cohort",
    "2014 cohort",
    "2015 cohort",
    "2021 cohort"
  ),
  treatment_year = c(2013, 2014, 2015, 2021)
)
#Age 16-19 group
ggplot(
  filter(cohort_trends, age_group == "16–19"),
  aes(
    x = year,
    y = avg_unemployment,
    color = cohort,
    group = cohort
  )
) +
  geom_vline(
    xintercept = c(2013, 2014, 2015, 2021),
    color = "grey70",
    linetype = "dashed",
    linewidth = 0.5
  ) +
  geom_line(linewidth = 1.2, na.rm = TRUE) +
  geom_point(size = 2, na.rm = TRUE) +
  scale_x_continuous(breaks = 2011:2022) +
  labs(
    title = "Average Youth Unemployment by Treatment Cohort (Ages 16–19)",
    x = "Year",
    y = "Average Unemployment Rate (%)",
    color = "Treatment Cohort"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

#Age 20-24 group
ggplot(
  filter(cohort_trends, age_group == "20–24"),
  aes(
    x = year,
    y = avg_unemployment,
    color = cohort,
    group = cohort
  )
) +
  geom_vline(
    xintercept = c(2013, 2014, 2015, 2021),
    color = "grey70",
    linetype = "dashed",
    linewidth = 0.5
  ) +
  geom_line(linewidth = 1.2, na.rm = TRUE) +
  geom_point(size = 2, na.rm = TRUE) +
  scale_x_continuous(breaks = 2011:2022) +
  labs(
    title = "Average Youth Unemployment by Treatment Cohort (Ages 20–24)",
    x = "Year",
    y = "Average Unemployment Rate (%)",
    color = "Treatment Cohort"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

#Data cleaning#Step 6
baseline_data <- baseline_data %>%
  mutate(state_id = as.integer(factor(state)))

sample_A <- baseline_data %>%
  filter(year >= 2011, year <= 2022)

sample_B <- baseline_data %>%
  filter(year >= 2011, year <= 2019)

sample_C <- baseline_data %>%
  filter(year >= 2011, year <= 2022, year != 2020)
#16-19
age_data <- sample_A %>%
  filter(age_group == "16–19")
cs_A <- sample_A %>%
  mutate(
    cohort = if_else(
      is.na(first_treatment_year),
      0L,
      as.integer(first_treatment_year)
    )
  )
run_cs <- function(df, age) {
  
  age_data <- df %>%
    filter(age_group == age)
  
  did::att_gt(
    yname = "unemployment_rate",
    tname = "year",
    idname = "state_id",
    gname = "cohort",
    data = age_data,
    control_group = "nevertreated",
    panel = TRUE,
    base_period = "universal",
    allow_unbalanced_panel = TRUE,
    est_method = "dr",
    bstrap = TRUE,
    biters = 999,
    cband = FALSE,
    clustervars = "state_id"
  )
}
cs_A_16_19 <- run_cs(cs_A, "16–19")

summary(cs_A_16_19)
overall_A_16_19 <- did::aggte(
  cs_A_16_19,
  type = "simple",
  na.rm = TRUE
)

event_A_16_19 <- did::aggte(
  cs_A_16_19,
  type = "dynamic",
  min_e = -5,
  max_e = 5,
  na.rm = TRUE
)

group_A_16_19 <- did::aggte(
  cs_A_16_19,
  type = "group",
  na.rm = TRUE
)

summary(overall_A_16_19)
summary(event_A_16_19)
summary(group_A_16_19)

#20-24
cs_A_20_24 <- run_cs(cs_A, "20–24")

summary(cs_A_20_24)
overall_A_20_24 <- did::aggte(
  cs_A_20_24,
  type = "simple",
  na.rm = TRUE
)

event_A_20_24 <- did::aggte(
  cs_A_20_24,
  type = "dynamic",
  min_e = -5,
  max_e = 5,
  na.rm = TRUE
)

group_A_20_24 <- did::aggte(
  cs_A_20_24,
  type = "group",
  na.rm = TRUE
)

summary(overall_A_20_24)
summary(event_A_20_24)
summary(group_A_20_24)

#Step 7
cs_group <- function(res) {
  a <- did::aggte(
    res,
    type = "group",
    na.rm = TRUE
  )
  
  tibble(
    cohort = a$egt,
    est = a$att.egt,
    se = a$se.egt
  ) %>%
    mutate(
      lo = est - qnorm(0.975) * se,
      hi = est + qnorm(0.975) * se
    )
}
group_results_A <- bind_rows(
  cs_group(cs_A_16_19) %>%
    mutate(age_group = "16–19"),
  cs_group(cs_A_20_24) %>%
    mutate(age_group = "20–24")
) %>%
  select(age_group, cohort, est, se, lo, hi)

print(group_results_A)

#create plot for step 7
ggplot(
  group_results_A,
  aes(
    x = factor(cohort),
    y = est,
    color = age_group,
    group = age_group
  )
) +
  
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "gray40"
  ) +
  
  geom_point(
    position = position_dodge(width = 0.5),
    size = 3
  ) +
  
  geom_errorbar(
    aes(ymin = lo, ymax = hi),
    position = position_dodge(width = 0.5),
    width = 0.2
  ) +
  
  labs(
    title = "Group-Specific Treatment Effects by Cohort",
    subtitle = "Callaway and Sant'Anna (CS) Estimator, Sample A",
    x = "First Treatment Year",
    y = "Average Treatment Effect on the Treated (ATT)",
    color = "Age Group"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )


#Step 6 (cont)
#TWFE event-study
prep <- function(df) {
  df %>%
    mutate(
      cohort = if_else(
        is.na(first_treatment_year),
        0L,
        as.integer(first_treatment_year)
      ),
      treatment = as.integer(cohort > 0),
      post = as.integer(
        cohort > 0 & year >= cohort
      ),
      post_treatment = treatment * post,
      rel_time = if_else(
        treatment == 1,
        year - first_treatment_year,
        -1000L
      )
    )
}

cs_A <- prep(sample_A)

#Step 6 (cont)
# CS dynamic ATT
cs_A_16_19_event <- cs_event(cs_A_16_19)
cs_A_20_24_event <- cs_event(cs_A_20_24)

# TWFE event study
twfe_A_16_19 <- twfe_event(
  cs_A %>% filter(age_group == "16–19")
)

twfe_A_20_24 <- twfe_event(
  cs_A %>% filter(age_group == "20–24")
)

# Check results
print(twfe_A_16_19)
print(twfe_A_20_24)


#Combine CS and TWFE event-study results
event_results_A <- bind_rows(
  
  cs_event(cs_A_16_19) %>%
    mutate(
      age_group = "16–19",
      estimator = "CS"
    ),
  
  cs_event(cs_A_20_24) %>%
    mutate(
      age_group = "20–24",
      estimator = "CS"
    ),
  
  twfe_A_16_19 %>%
    mutate(
      age_group = "16–19",
      estimator = "TWFE"
    ),
  
  twfe_A_20_24 %>%
    mutate(
      age_group = "20–24",
      estimator = "TWFE"
    )
  
) %>%
  arrange(age_group, estimator, rel)

print(event_results_A)

#Create the event-study plot
ggplot(
  event_results_A,
  aes(
    x = rel,
    y = est,
    color = estimator,
    group = estimator
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "gray50"
  ) +
  geom_vline(
    xintercept = -0.5,
    linetype = "dotted",
    color = "gray50"
  ) +
  geom_errorbar(
    aes(ymin = lo, ymax = hi),
    width = 0.15,
    na.rm = TRUE
  ) +
  geom_line() +
  geom_point(size = 2) +
  facet_wrap(~age_group) +
  scale_x_continuous(breaks = -5:5) +
  labs(
    title = "Event-Study Estimates: CS vs. TWFE",
    subtitle = "Minimum Wage Effects on Youth Unemployment, Sample A (2011–2022)",
    x = "Years Relative to Treatment",
    y = "Estimated Treatment Effect",
    color = "Estimator"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

#Step 8: Overall ATT Comparison: Callaway & Sant’Anna (CS) vs. TWFE plot
plot_data_A <- estimator_comparison_A %>%
  mutate(
    age_group = factor(age_group, levels = c("16–19", "20–24")),
    estimator = factor(estimator, levels = c("CS", "TWFE"))
  )

print(plot_data_A)
#Create plot
p_overall_A <- ggplot(
  plot_data_A,
  aes(
    x = est,
    y = age_group,
    color = estimator,
    shape = estimator
  )
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "gray50"
  ) +
  geom_errorbar(
    aes(xmin = lo, xmax = hi),
    orientation = "y",
    width = 0.15,
    position = position_dodge(width = 0.5),
    linewidth = 0.8
  ) +
  geom_point(
    position = position_dodge(width = 0.5),
    size = 3
  ) +
  scale_color_manual(
    values = c("CS" = "#1f4e79", "TWFE" = "#c0504d")
  ) +
  scale_shape_manual(
    values = c("CS" = 16, "TWFE" = 17)
  ) +
  labs(
    title = "Overall ATT: CS vs. TWFE",
    subtitle = "Minimum Wage Effects on Youth Unemployment, Sample A (2011–2022)",
    x = "Estimated Average Treatment Effect (ATT)",
    y = "Age Group",
    color = "Estimator",
    shape = "Estimator"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

print(p_overall_A)


#Step 9.1
#Create alternative treatment samples
make_alt_sample <- function(df, threshold) {
  
  cohort_table <- df %>%
    group_by(state) %>%
    summarise(
      cohort = {
        treated_years <- year[
          !is.na(min_wage) & min_wage > threshold
        ]
        
        if (length(treated_years) > 0) {
          min(treated_years)
        } else {
          0L
        }
      },
      .groups = "drop"
    )
  
  df %>%
    select(-any_of(c(
      "cohort", "cohort_label", "post_treatment"
    ))) %>%
    select(-treatment, -post) %>%
    left_join(cohort_table, by = "state") %>%
    mutate(
      treatment = as.integer(cohort > 0),
      post = as.integer(cohort > 0 & year >= cohort),
      post_treatment = treatment * post
    )
}

sample_A <- sample_A %>%
  mutate(
    cohort = if_else(
      is.na(first_treatment_year),
      0L,
      as.integer(first_treatment_year)
    )
  )
sample_A_8 <- make_alt_sample(sample_A, 8.00)

sample_A_9 <- make_alt_sample(sample_A, 9.00)
#Cohort comparison
check_cohorts <- function(df, threshold_name) {
  
  df %>%
    distinct(state, cohort) %>%
    count(cohort, name = "number_of_states") %>%
    mutate(threshold = threshold_name) %>%
    select(threshold, cohort, number_of_states)
}

bind_rows(
  check_cohorts(sample_A, "Baseline: >$7.25"),
  check_cohorts(sample_A_8, "Alternative: >$8.00"),
  check_cohorts(sample_A_9, "Alternative: >$9.00")
)
#Verify which states change treatment timing
cohort_comparison <- sample_A %>%
distinct(state, cohort) %>%
  rename(baseline_cohort = cohort) %>%
  left_join(
    sample_A_8 %>%
      distinct(state, cohort) %>%
      rename(cohort_8 = cohort),
    by = "state"
  ) %>%
  left_join(
    sample_A_9 %>%
      distinct(state, cohort) %>%
      rename(cohort_9 = cohort),
    by = "state"
  ) %>%
  arrange(state)

print(cohort_comparison, n = Inf)
#Estimate alternative CS and TWFE models
run_threshold_models <- function(df, threshold_label) {
  
  # CS estimation
  cs_16_19 <- run_cs(df, "16–19")
  cs_20_24 <- run_cs(df, "20–24")
  
  # Combine CS and TWFE results
  bind_rows(
    
    cs_overall(cs_16_19) %>%
      mutate(age_group = "16–19", estimator = "CS"),
    
    cs_overall(cs_20_24) %>%
      mutate(age_group = "20–24", estimator = "CS"),
    
    twfe_overall(df %>% filter(age_group == "16–19")) %>%
      mutate(age_group = "16–19", estimator = "TWFE"),
    
    twfe_overall(df %>% filter(age_group == "20–24")) %>%
      mutate(age_group = "20–24", estimator = "TWFE")
    
  ) %>%
    mutate(threshold = threshold_label)
}
results_8 <- run_threshold_models(
  sample_A_8,
  "Above $8.00"
)

results_9 <- run_threshold_models(
  sample_A_9,
  "Above $9.00"
)
robustness_results_A <- bind_rows(
  results_8,
  results_9
)

print(robustness_results_A)

#Step 9.3: Alternative Sample Periods
# Sample B: 2011–2019
sample_B <- sample_A %>%
  filter(year >= 2011, year <= 2019) %>%
  mutate(
    cohort = if_else(
      is.na(first_treatment_year) | first_treatment_year > 2019,
      0L,
      as.integer(first_treatment_year)
    ),
    treatment = as.integer(cohort > 0),
    post = as.integer(cohort > 0 & year >= cohort),
    post_treatment = treatment * post
  )

# Sample C: 2011–2022, excluding 2020
sample_C <- sample_A %>%
  filter(year != 2020) %>%
  mutate(
    cohort = if_else(
      is.na(first_treatment_year),
      0L,
      as.integer(first_treatment_year)
    ),
    treatment = as.integer(cohort > 0),
    post = as.integer(cohort > 0 & year >= cohort),
    post_treatment = treatment * post
  )
#compare treatment cohorts
check_sample_cohorts <- function(df, sample_name) {
  df %>%
    distinct(state, cohort) %>%
    count(cohort, name = "number_of_states") %>%
    mutate(sample = sample_name) %>%
    select(sample, cohort, number_of_states)
}

bind_rows(
  check_sample_cohorts(sample_A, "A: 2011–2022"),
  check_sample_cohorts(sample_B, "B: 2011–2019"),
  check_sample_cohorts(sample_C, "C: Excluding 2020")
)
#Estimate CS and TWFE for Samples B and C
run_sample_models <- function(df, sample_label) {
  
  # CS estimation
  cs_16_19 <- run_cs(df, "16–19")
  cs_20_24 <- run_cs(df, "20–24")
  
  # Combine CS and TWFE
  bind_rows(
    
    cs_overall(cs_16_19) %>%
      mutate(age_group = "16–19", estimator = "CS"),
    
    cs_overall(cs_20_24) %>%
      mutate(age_group = "20–24", estimator = "CS"),
    
    twfe_overall(df %>% filter(age_group == "16–19")) %>%
      mutate(age_group = "16–19", estimator = "TWFE"),
    
    twfe_overall(df %>% filter(age_group == "20–24")) %>%
      mutate(age_group = "20–24", estimator = "TWFE")
    
  ) %>%
    mutate(sample = sample_label)
}

results_B <- run_sample_models(
  sample_B,
  "B: 2011–2019"
)

results_C <- run_sample_models(
  sample_C,
  "C: Excluding 2020"
)

robustness_period_results <- bind_rows(
  results_B,
  results_C
)

print(robustness_period_results)

