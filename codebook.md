
# Codebook: Minimum Wage Research

## Part 1: Youth Unemployment and Minimum Wage

### Dataset description
This dataset contains information on youth unemployment rates and minimum wages across six US states from 2018 to 2024.

### Variables

| Variable | Description |
|---|---|
| state | Name of the US state |
| year | Year of observation |
| age_group | Age category of the youth population |
| unemployment_rate | Youth unemployment rate (%) |
| min_wage | State minimum wage ($ per hour) |
| treatment | 1 = California, New York, Washington; 0 = comparison states |
| post | 1 = 2021 onwards; 0 = before 2021 |
| did | Interaction between treatment and post |

### Treatment definition
The treatment group consists of California, New York, and Washington. The remaining states form the comparison group.

### Time period
2018–2024.

### Data preparation
The data preparation script converts variables to their appropriate types and creates the treatment, post, and DiD variables.

## Part 2: Job Satisfaction and Minimum Wage (Milestone 4)

### Dataset description

This dataset contains information on job satisfaction scores and minimum wages across 30 US states from 2011 to 2022, consisting of 12 treated states and 18 control states. Job satisfaction is measured using a tweet-based score ranging from -1 to 1.

### Variables

| Variable | Description |
|---|---|
| FIPS | Numerical identifier of the US state |
| state | Name of the US state |
| abbr | State abbreviation |
| Year | Year of observation |
| stat | Job satisfaction score (-1 to 1) |
| validtweets | Number of valid tweets |
| mw_min | Lowest minimum wage during the year ($ per hour) |
| mw_avg | Annual average minimum wage ($ per hour) |
| mw_max | Highest minimum wage during the year ($ per hour) |
| group | Treated or control group |
| first_cross_year | First year the maximum minimum wage exceeded $7.25; missing for control states |
| treated | 1 = treated state; 0 = control state |
| post | 1 = treated state in or after its treatment year; 0 = otherwise |
| cohort | First treatment year; "Never" for control states |
| g | Treatment cohort year; 0 = never-treated state |
| rel | Years relative to treatment; missing for control states |

### Treatment definition

The treatment group consists of 12 states whose annual maximum minimum wage was at or below $7.25 in 2011 and subsequently exceeded this threshold.

Treated states: AR, DE, HI, MD, MN, MO, NE, NJ, NY, SD, VA, and WV.

Control states: AL, GA, IA, ID, IN, KS, LA, MS, NC, ND, NH, OK, SC, TN, TX, UT, WI, and WY.

States already above $7.25 in 2011, along with Pennsylvania and Kentucky, are excluded.

### Time period

Data preparation covers 2011–2022.

- Sample A: 2013–2022.
- Sample B: 2013–2019.
- Sample C: 2013–2022, excluding 2020.

Observations with missing job satisfaction scores or fewer than 10,000 valid tweets are excluded from the analysis.

### Data preparation

The data preparation script (01_data_prep.R) merges flourishingStateYear.csv and mw_state_annual.xlsx using FIPS and Year, standardizes variable types, identifies treatment groups, and generates a panel of 360 state-year observations.

The analysis script (02_headline_table.R) creates additional treatment variables and estimates treatment effects for Milestone 4.
