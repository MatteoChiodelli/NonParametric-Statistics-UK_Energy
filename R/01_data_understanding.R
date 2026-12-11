# ============================================================
# NONPARAMETRIC STATISTICS - PROJECT ON THE ENERGY MARKET
# 01. DATA UNDERSTANDING
# ============================================================
# This script explores the structure and characteristics of
# the original datasets before performing data cleaning.
#
# The main objectives are to:
# - Understand the available variables and data structure.
# - Identify households and their socioeconomic characteristics.
# - Explore the composition of the tariff groups.
# - Investigate missing values and potential inconsistencies.
# - Assess the temporal coverage of electricity consumption.
# - Understand the structure of half-hourly consumption profiles.
#
# No observations are removed or modified at this stage.
# The results will guide the subsequent data cleaning decisions.

# ============================================================
# TERMINOLOGY AND DEFINITIONS
# ============================================================

# Household:
# The statistical unit of our analysis, uniquely identified
# by the variable LCLid.

# Tariff groups (stdorToU):
#
# - Std (Standard): households that remained on a fixed
#   electricity tariff throughout the trial.
#
# - ToU (Time of Use): households that participated in the
#   dynamic tariff trial, with electricity prices varying
#   over time according to predefined price signals.

# Socioeconomic classification (ACORN):
# ACORN (A Classification of Residential Neighbourhoods)
# is a geodemographic classification system that describes
# the socioeconomic characteristics of residential areas.
#
# The dataset provides two levels of classification:
#
# - Acorn: 17 detailed socioeconomic categories (A-Q).
# - Acorn_grouped: three broader socioeconomic macro-groups.

# Socioeconomic macro-groups:
#
# - Affluent (ACORN A-E): relatively prosperous residential
#   areas, generally associated with greater economic resources.
#
# - Comfortable (ACORN F-J): residential areas generally
#   associated with intermediate socioeconomic conditions.
#
# - Adversity (ACORN K-Q): residential areas generally
#   associated with greater socioeconomic disadvantage.
#
# - ACORN- and ACORN-U: households without a classification
#   within the three socioeconomic macro-groups of interest.

# Note:
# ACORN describes the socioeconomic characteristics of
# residential areas rather than directly measuring individual
# household income or wealth.

# ============================================================
# 1. HOUSEHOLD INFORMATION
# ============================================================

# Import household metadata
household_legend <- read.csv(
  file.path(data_dir, "informations_households.csv"),
  header = TRUE
)

# Import detailed socioeconomic information
acorn_details <- read.csv(
  file.path(data_dir, "acorn_details.csv"),
  header = TRUE,
  fileEncoding = "windows-1252"
)

# ------------------------------------------------------------
# 1.1 Dataset structure
# ------------------------------------------------------------
# We explore the structure of the household dataset to
# understand its dimensions, available variables and data types.

# Number of rows and columns
dim(household_legend)

# Variable names
names(household_legend)

# Variable types and dataset structure
str(household_legend)

# First six observations
head(household_legend)

# General summary
summary(household_legend)

# Findings:
# The dataset contains 5,566 observations and 5 variables,
# all stored as character strings.
# It provides household identifiers, tariff groups,
# socioeconomic classifications and references to the
# corresponding consumption data blocks.

# ------------------------------------------------------------
# 1.2 Household identifiers and duplicates
# ------------------------------------------------------------
# We check the uniqueness and completeness of household
# identifiers to ensure that each household is represented
# only once in the metadata.

# Total number of observations
nrow(household_legend)

# Number of unique household identifiers
length(unique(household_legend$LCLid))

# Number of duplicated household identifiers
sum(duplicated(household_legend$LCLid))

# Number of missing household identifiers
sum(is.na(household_legend$LCLid))

# Number of empty household identifiers
sum(trimws(household_legend$LCLid) == "", na.rm = TRUE)

# Findings:
# All 5,566 household identifiers are unique.
# No duplicated, missing or empty identifiers are detected.
# Each row therefore corresponds to a distinct household.

# ------------------------------------------------------------
# 1.3 Missing values and ACORN classification
# ------------------------------------------------------------
# We investigate missing values and the distribution of ACORN
# categories to assess the completeness and consistency of
# the socioeconomic classification across households.
# Number of missing values for each variable

colSums(is.na(household_legend))

# Number of empty strings for each variable
colSums(household_legend == "", na.rm = TRUE)

# Distribution of detailed ACORN categories
table(household_legend$Acorn, useNA = "always")

# Distribution of grouped ACORN categories
table(household_legend$Acorn_grouped, useNA = "always")

# Cross-tabulation of detailed and grouped ACORN categories
table(household_legend$Acorn,
      household_legend$Acorn_grouped,
      useNA = "always")

# Findings:
# No explicit missing values (NA) or empty strings are detected.
# However, 51 households (0.92%) are classified as ACORN-
# or ACORN-U and do not belong to the three socioeconomic
# macro-groups of interest.
# The detailed and grouped ACORN classifications are consistent.

# ------------------------------------------------------------
# 1.4 Tariff group composition
# ------------------------------------------------------------
# We investigate the size and socioeconomic composition
# of the two tariff groups to identify potential imbalances
# between households assigned to Std and ToU.

# Number of households in each tariff group
table(household_legend$stdorToU)

# Percentage of households in each tariff group
round(prop.table(table(household_legend$stdorToU)) * 100, 2)

# Cross-tabulation of tariff groups and socioeconomic categories
tariff_acorn_table <- table(
  household_legend$stdorToU,
  household_legend$Acorn_grouped
)

tariff_acorn_table

# Socioeconomic composition within each tariff group (%)
# margin = 1 allows to compute percentages wrt each tariff group,
# instead of the entire dataset
round(prop.table(tariff_acorn_table, margin = 1) * 100, 2)

# Distribution of households without a valid socioeconomic
# classification across tariff groups (ACORN- or ACORN-U)
table(
  household_legend$stdorToU[
    household_legend$Acorn_grouped %in% c("ACORN-", "ACORN-U")
  ]
)

# Findings:
# The dataset contains 4,443 Std households (79.82%)
# and 1,123 ToU households (20.18%).
#
# The two tariff groups differ in their socioeconomic
# composition. The ToU group has a higher proportion of
# Affluent households (43.63% vs 38.31%) and a lower
# proportion of Adversity households (26.54% vs 34.17%).
# The proportion of Comfortable households is slightly
# higher in the ToU group (28.76% vs 26.65%).
#
# Among the 51 households without a valid socioeconomic
# classification, 39 belong to Std and 12 to ToU,
# representing 0.88% and 1.07% of their respective groups.
#
# The observed socioeconomic imbalance motivates accounting
# for ACORN categories when assessing the effect of the
# dynamic tariff on electricity consumption.

# ============================================================
# 2. DETAILED ACORN INFORMATION
# ============================================================

# ------------------------------------------------------------
# 2.1 Dataset structure
# ------------------------------------------------------------
# We explore the detailed ACORN dataset to understand
# the demographic and socioeconomic characteristics
# associated with the different ACORN categories.

# Number of rows and columns
dim(acorn_details)

# Variable names
names(acorn_details)

# Variable types and dataset structure
str(acorn_details)

# First six observations
head(acorn_details)

# Number of missing values for each variable
colSums(is.na(acorn_details))

# Findings:
# The dataset contains 826 rows and 20 variables.
# Three character variables describe the indicators,
# while 17 numerical variables provide the corresponding
# values for each detailed ACORN category (A-Q).
#
# Each row represents an indicator rather than an
# individual household.
# No explicit missing values (NA) are detected.

# ------------------------------------------------------------
# 2.2 Available socioeconomic characteristics
# ------------------------------------------------------------
# We identify the available socioeconomic and demographic
# indicators to better understand the characteristics
# of the different ACORN categories.

# Available main categories
unique(acorn_details$MAIN.CATEGORIES)

# Number of indicators within each main category
table(acorn_details$MAIN.CATEGORIES)

# Available subcategories
unique(acorn_details$CATEGORIES)

# Examples of socioeconomic and demographic indicators
head(acorn_details$REFERENCE, 30)

# Findings:
# The dataset covers 15 main thematic categories and
# 84 subcategories, providing a broad description of
# demographic, socioeconomic and behavioural characteristics.
#
# Housing, family, economy, finance, digital technology
# and environmental attitudes are particularly relevant
# to our research objectives.
#
# These indicators may help contextualize differences
# in electricity consumption and responsiveness to
# dynamic tariffs across ACORN groups.
#
# However, the indicators describe ACORN categories
# rather than individual households. They will therefore
# primarily be used to support the interpretation of
# the results rather than as household-level covariates.

# ============================================================
# 3. DAILY CONSUMPTION DATASET
# ============================================================

# ------------------------------------------------------------
# 3.1 Dataset structure
# ------------------------------------------------------------
# We explore the daily electricity consumption dataset
# to understand its structure, available consumption
# indicators and level of temporal aggregation.
#
# This dataset provides a preliminary overview of household
# electricity consumption and will help identify potential
# data quality issues before analysing half-hourly profiles.

# Import daily electricity consumption data
daily_consumption <- read.csv(
  file.path(data_dir, "daily_dataset.csv"),
  header = TRUE
)

# Number of rows and columns
dim(daily_consumption)

# Variable names
names(daily_consumption)

# Variable types and dataset structure
str(daily_consumption)

# First six observations
head(daily_consumption)

# General summary
summary(daily_consumption)

# Number of missing values for each variable
colSums(is.na(daily_consumption))

# Variable definitions:
# LCLid         : unique household identifier
# day           : date of electricity consumption
# energy_median : median half-hourly consumption (kWh)
# energy_mean   : mean half-hourly consumption (kWh)
# energy_max    : maximum half-hourly consumption (kWh)
# energy_count  : number of available half-hourly measurements
# energy_std    : standard deviation of half-hourly consumption
# energy_sum    : total recorded daily consumption (kWh)
# energy_min    : minimum half-hourly consumption (kWh)

# Findings:
# The daily consumption dataset contains 3,510,433
# observations and 9 variables, covering 5,566 unique
# household identifiers and 829 distinct dates.
#
# The dataset provides daily summaries of half-hourly
# electricity consumption, including total consumption,
# mean, median, minimum, maximum and standard deviation.
#
# The energy_count variable ranges from 0 to 48,
# indicating that some days contain incomplete or
# entirely unavailable consumption measurements.
#
# Most consumption statistics contain 30 missing values,
# while energy_std contains 11,331 missing values.
# The relationship between missing statistics and the
# number of available measurements requires further
# investigation.
#
# Recorded daily consumption ranges from 0 to 332.556 kWh,
# suggesting the need to investigate potentially unusual
# consumption values.
#
# No observations are removed at this stage.

# ------------------------------------------------------------
# 3.2 Household coverage
# ------------------------------------------------------------
# We verify the correspondence between household identifiers
# in the daily consumption dataset and the household metadata
# to ensure that consumption records can be linked to tariff
# and socioeconomic information.

# Unique household identifiers in each dataset
daily_ids <- unique(daily_consumption$LCLid)
legend_ids <- unique(household_legend$LCLid)

# Number of unique households in each dataset
length(daily_ids)
length(legend_ids)

# Households in the metadata without daily consumption records
setdiff(legend_ids, daily_ids)

# Households with daily consumption records but no metadata
setdiff(daily_ids, legend_ids)

# Check whether the two sets of identifiers are identical
setequal(daily_ids, legend_ids)

# Findings:
# Both datasets contain the same 5,566 unique household
# identifiers.
#
# No households are found exclusively in either dataset.
# Therefore, all daily consumption records can be linked
# to their corresponding tariff and socioeconomic metadata.

# ------------------------------------------------------------
# 3.3 Household-day identifiers and duplicates
# ------------------------------------------------------------

# We verify the uniqueness of household-day combinations
# to ensure that each household has at most one daily
# consumption record for each date.

# Number of duplicated household-day combinations
sum(duplicated(daily_consumption[, c("LCLid", "day")]))

# Number of entirely duplicated rows
sum(duplicated(daily_consumption))

# Findings:
# No duplicated household-day combinations are detected.
# No entirely duplicated rows are found.
#
# Each household-day combination uniquely identifies
# a daily consumption record.
# Therefore, no duplicate removal is required.

# ------------------------------------------------------------
# 3.4 Daily measurement completeness
# ------------------------------------------------------------
# We investigate the number of available half-hourly
# measurements per household-day to assess data completeness
# and identify records that may not be suitable for
# constructing comparable daily consumption profiles.

# Distribution of the number of available measurements
table(daily_consumption$energy_count)

# Number of complete daily records
sum(daily_consumption$energy_count == 48)

# Number of partially incomplete daily records
sum(daily_consumption$energy_count > 0 &
      daily_consumption$energy_count < 48)

# Number of daily records without valid measurements
sum(daily_consumption$energy_count == 0)

# Percentage of complete daily records
mean(daily_consumption$energy_count == 48) * 100

# Number of available measurements when energy_sum is missing
table(
  daily_consumption$energy_count[
    is.na(daily_consumption$energy_sum)
  ]
)

# Number of available measurements when energy_std is missing
table(
  daily_consumption$energy_count[
    is.na(daily_consumption$energy_std)
  ]
)

# Findings:
# Among the 3,510,433 daily consumption records:
# - 3,469,352 contain 48 measurements (98.83%).
# - 41,051 contain between 1 and 47 measurements (1.17%).
# - 30 contain no valid measurements.
#
# Most incomplete records contain either 47 measurements
# (21,209 records) or only one measurement (11,301 records).
#
# Missing values in energy_sum occur exclusively when
# no valid measurements are available.
#
# Missing values in energy_std occur exclusively when
# fewer than two measurements are available, consistently
# with the definition of the sample standard deviation.
#
# These findings support retaining daily records with
# 48 valid measurements to construct comparable daily
# consumption profiles.
#
# However, the completeness of the half-hourly time grid
# must also be verified using the original consumption
# profiles.
#
# No observations are removed at this stage.

# ------------------------------------------------------------
# 3.5 Consumption data quality
# ------------------------------------------------------------
# We investigate potentially anomalous consumption values
# and assess the internal consistency of daily consumption
# statistics before defining the data cleaning criteria.

# ------------------------------------------------------------
# A. Negative and zero consumption values
# ------------------------------------------------------------
# Number of records containing negative consumption values
sum(daily_consumption$energy_min < 0, na.rm = TRUE)

# Number of records with zero total daily consumption
sum(daily_consumption$energy_sum == 0, na.rm = TRUE)

# Number of complete daily records with zero consumption
sum(daily_consumption$energy_count == 48 &
      daily_consumption$energy_sum == 0, na.rm = TRUE)

# Number of households with at least one complete
# zero-consumption day
length(unique(
  daily_consumption$LCLid[
    which(daily_consumption$energy_count == 48 &
            daily_consumption$energy_sum == 0)
  ]
))

# Identify complete daily records with zero consumption
zero_days <- daily_consumption[
  which(daily_consumption$energy_count == 48 &
          daily_consumption$energy_sum == 0),
]

# Number of zero-consumption days per affected household
zero_days_per_household <- table(zero_days$LCLid)

# Distribution of zero-consumption days across households
summary(as.numeric(zero_days_per_household))

# Households with the highest number of zero-consumption days
head(sort(zero_days_per_household, decreasing = TRUE), 10)

# Number of households with only one zero-consumption day
sum(zero_days_per_household == 1)

# Number of households with more than 30 zero-consumption days
sum(zero_days_per_household > 30)

# Findings:
# No negative consumption values are detected.
#
# A total of 15,138 daily records have zero recorded
# electricity consumption, of which 14,877 contain
# all 48 half-hourly measurements.
#
# Complete zero-consumption days affect 225 households
# (4.04% of all households).
#
# Among the affected households, the median number of
# zero-consumption days is 23, while the mean is 66.12.
# The maximum reaches 781 days for a single household.
#
# Only 11 households have a single zero-consumption day,
# while 91 households have more than 30 such days.
#
# Zero-consumption records are therefore concentrated
# among a relatively small subset of households.
#
# These observations may reflect genuine zero consumption,
# prolonged vacancy or potential meter failures.
#
# Further investigation of their temporal distribution
# and household-specific frequency is required before
# defining appropriate cleaning criteria.
#
# No observations are removed at this stage.

# ------------------------------------------------------------
# B. Internal consistency of consumption statistics
# ------------------------------------------------------------
# Check whether daily total consumption is consistent
# with the mean and the number of available measurements
sum_difference <- abs(
  daily_consumption$energy_sum -
    daily_consumption$energy_mean *
    daily_consumption$energy_count
)

# Summary of absolute discrepancies
summary(sum_difference)

# Maximum absolute discrepancy
max(sum_difference, na.rm = TRUE)

# Number of discrepancies exceeding numerical tolerance
sum(sum_difference > 1e-6, na.rm = TRUE)

# Check whether the median lies between minimum and maximum
sum(
  daily_consumption$energy_median <
    daily_consumption$energy_min |
    daily_consumption$energy_median >
    daily_consumption$energy_max,
  na.rm = TRUE
)

# Check whether the mean lies between minimum and maximum
sum(
  daily_consumption$energy_mean <
    daily_consumption$energy_min - 1e-6 |
    daily_consumption$energy_mean >
    daily_consumption$energy_max + 1e-6,
  na.rm = TRUE
)

# Check for negative standard deviations
sum(daily_consumption$energy_std < 0, na.rm = TRUE)

# Findings:
# Daily consumption statistics are internally consistent.
#
# The maximum absolute discrepancy between energy_sum
# and energy_mean multiplied by energy_count is
# approximately 1.14e-13, which is negligible and
# consistent with numerical precision limitations.
#
# No discrepancies exceed the numerical tolerance
# of 1e-6.
#
# Both mean and median consumption lie within the
# corresponding minimum and maximum values.
#
# No negative standard deviations are detected.
#
# The 30 missing discrepancies correspond to records
# without valid consumption measurements.
#
# No internal inconsistencies are identified.
# However, mathematical consistency does not guarantee
# the accuracy of the original meter measurements.

# ------------------------------------------------------------
# C. Extremely high consumption values
# ------------------------------------------------------------

# We investigate the upper tail of the daily consumption
# distribution to identify potentially unusual values.
#
# Only complete daily records are considered to ensure
# comparability in terms of measurement availability.

# Select complete daily consumption records
complete_daily <- daily_consumption[
  daily_consumption$energy_count == 48,
]

# Explore the upper tail of daily consumption
quantile(
  complete_daily$energy_sum,
  probs = c(0.50, 0.75, 0.90, 0.95, 0.99, 0.999, 1),
  na.rm = TRUE
)

# Identify the 20 highest daily consumption records
highest_consumption <- head(
  complete_daily[
    order(complete_daily$energy_sum, decreasing = TRUE),
  ],
  20
)

# Inspect the corresponding households and dates
highest_consumption[, c(
  "LCLid", "day", "energy_sum",
  "energy_min", "energy_max", "energy_mean"
)]

# Number of distinct households among the 20 highest records
length(unique(highest_consumption$LCLid))

# ------------------------------------------------------------
# C. Extremely high consumption values
# ------------------------------------------------------------
# We investigate the upper tail of the daily consumption
# distribution to identify potentially unusual values.
#
# Only complete daily records are considered to ensure
# comparability in terms of measurement availability.

# Select complete daily consumption records
complete_daily <- daily_consumption[
  daily_consumption$energy_count == 48,
]

# Explore the upper tail of daily consumption
quantile(
  complete_daily$energy_sum,
  probs = c(0.50, 0.75, 0.90, 0.95, 0.99, 0.999, 1),
  na.rm = TRUE
)

# Identify the 20 highest daily consumption records
highest_consumption <- head(
  complete_daily[
    order(complete_daily$energy_sum, decreasing = TRUE),
  ],
  20
)

# Inspect the corresponding households and dates
highest_consumption[, c(
  "LCLid", "day", "energy_sum",
  "energy_min", "energy_max", "energy_mean"
)]

# Number of distinct households among the 20 highest records
length(unique(highest_consumption$LCLid))

# Identify households associated with the highest
# daily consumption records
extreme_ids <- unique(highest_consumption$LCLid)

# Inspect their tariff and socioeconomic characteristics
household_legend[
  household_legend$LCLid %in% extreme_ids,
  c("LCLid", "stdorToU", "Acorn", "Acorn_grouped")
]

# Frequency of each household among the 20 highest records
table(highest_consumption$LCLid)

# Findings:
# Among complete daily records, median electricity
# consumption is 7.844 kWh, while the 99th and 99.9th
# percentiles are approximately 45.84 and 87.21 kWh.
#
# The maximum daily consumption reaches 332.556 kWh,
# indicating a particularly extended upper tail.
#
# The 20 highest daily consumption records belong
# to only three distinct households:
# - MAC002670: 15 records.
# - MAC001862: 3 records.
# - MAC004179: 2 records.
#
# The extreme records of household MAC002670 are
# concentrated in November and December 2012.
#
# Several extreme daily records exhibit unusually
# high minimum half-hourly consumption, suggesting
# persistently elevated consumption throughout the day
# rather than isolated consumption peaks.
#
# All three households belong to the Std tariff group
# and the Affluent socioeconomic macro-group, although
# they belong to different detailed ACORN categories
# (ACORN-A, ACORN-D and ACORN-E).
#
# The concentration of the highest consumption records
# within the same tariff and socioeconomic groups may
# influence subsequent group comparisons, particularly
# when using non-robust statistics such as the mean.
#
# This further motivates the use of robust statistical
# methods and functional depth measures.
#
# These households may represent potential magnitude
# outliers and will be further investigated through
# functional exploratory data analysis.
#
# No observations are removed based solely on their
# high consumption levels.

# ============================================================
# 4. TEMPORAL COVERAGE
# ============================================================
# This section investigates the temporal coverage of
# electricity consumption records across households.
#
# The main objective is to identify comparable observation
# periods before and after the introduction of the dynamic
# tariff, accounting for staggered household entry,
# incomplete temporal coverage and potential meter failures.

# ------------------------------------------------------------
# 4.1 Overall temporal coverage
# ------------------------------------------------------------
# We identify the overall observation period and investigate
# the temporal distribution of daily consumption records.

# Convert the day variable to Date format
daily_dates <- as.Date(
  daily_consumption$day,
  format = "%Y-%m-%d"
)

# Check for missing values after date conversion
sum(is.na(daily_dates))

# First and last observation dates
min(daily_dates)
max(daily_dates)

# Number of distinct observation dates
length(unique(daily_dates))

# Expected sequence of calendar days
expected_dates <- seq(
  from = min(daily_dates),
  to = max(daily_dates),
  by = "day"
)

# Total number of calendar days in the observation period
length(expected_dates)

# Identify dates entirely absent from the dataset
expected_dates[!expected_dates %in% daily_dates]

# Number of daily records by year
table(format(daily_dates, "%Y"))

# Number of daily records by year and month
table(format(daily_dates, "%Y-%m"))

# Findings:
# The dataset covers the period from 23 November 2011
# to 28 February 2014, corresponding to 829 calendar days.
#
# All dates are successfully converted to Date format,
# with no missing values introduced during conversion.
#
# No calendar dates are entirely absent from the dataset.
# However, this does not imply continuous observation
# or complete measurements for individual households.
#
# The number of daily records increases substantially
# throughout 2012, consistently with a gradual entry
# of households into the trial.
#
# The dataset contains 1,263,580 daily records in 2012
# and 1,940,231 in 2013.
#
# Monthly record counts become relatively stable
# towards the end of 2012 and throughout 2013.
#
# These findings motivate the selection of comparable
# observation periods before and after the introduction
# of the dynamic tariff.
#
# The final observation window will be selected after
# investigating household-specific temporal coverage
# and measurement completeness.

# ------------------------------------------------------------
# 4.2 Household-specific temporal coverage
# ------------------------------------------------------------
# We investigate the observation period of each household
# to identify staggered entry, early exit and missing
# days within individual observation periods.

# First observation date for each household
first_dates <- tapply(
  daily_dates,
  daily_consumption$LCLid,
  min
)

# Last observation date for each household
last_dates <- tapply(
  daily_dates,
  daily_consumption$LCLid,
  max
)

# Number of observed days per household
observed_days <- table(daily_consumption$LCLid)

# Create a household-level temporal coverage dataset
household_coverage <- data.frame(
  LCLid = names(first_dates),
  first_date = as.Date(
    as.numeric(first_dates),
    origin = "1970-01-01"
  ),
  last_date = as.Date(
    as.numeric(last_dates),
    origin = "1970-01-01"
  ),
  observed_days = as.numeric(
    observed_days[names(first_dates)]
  )
)

# Number of expected days within each observation period
household_coverage$expected_days <- as.integer(
  household_coverage$last_date -
    household_coverage$first_date
) + 1

# Number of missing days within each observation period
household_coverage$missing_days <-
  household_coverage$expected_days -
  household_coverage$observed_days

# Percentage of observed days within each observation period
household_coverage$coverage_pct <-
  household_coverage$observed_days /
  household_coverage$expected_days * 100

# Inspect the resulting household-level dataset
dim(household_coverage)
head(household_coverage)
summary(household_coverage)

# Number of households without missing days
sum(household_coverage$missing_days == 0)

# Number of households with at least one missing day
sum(household_coverage$missing_days > 0)

# Total number of missing household-day records
sum(household_coverage$missing_days)

# Number of households with temporal coverage below 95%
sum(household_coverage$coverage_pct < 95)

# Number of households with temporal coverage below 90%
sum(household_coverage$coverage_pct < 90)

# Identify the 10 households with the lowest temporal coverage
head(
  household_coverage[
    order(household_coverage$coverage_pct),
  ],
  10
)

# Number of households first observed in 2013
sum(household_coverage$first_date >= as.Date("2013-01-01"))

# Number of households last observed before 2013
sum(household_coverage$last_date < as.Date("2013-01-01"))

# Number of households observed until the end of the dataset
sum(household_coverage$last_date == max(daily_dates))

# Findings:
# Household-specific observation periods vary considerably,
# reflecting staggered entry and early exit from the
# observation period.
#
# Approximately 50% of households were first observed
# by 15 May 2012 and 75% by 23 June 2012.
#
# A total of 4,987 households (89.60%) have records
# extending to the last available date, 28 February 2014.
#
# The median household has 651 observed days.
# Mean temporal coverage within individual observation
# periods is 99.81%, with a median of 100%.
#
# A total of 4,833 households (86.83%) have no missing
# days within their individual observation periods,
# while 733 households have at least one missing day.
#
# Overall, 4,088 household-day records are absent
# within individual observation periods.
#
# Only 29 households have temporal coverage below 95%,
# and 18 households have coverage below 90%.
#
# The five households with the lowest temporal coverage
# exhibit coverage below 10% and have their last
# observation on 18 or 19 December 2012.
# This temporal concentration may indicate a common
# recording issue, although its cause remains unknown.
#
# A total of 12 households are first observed in 2013,
# while 38 households are last observed before 2013.
#
# Consequently, at most 5,516 households can potentially
# contribute to the comparison between 2012 and 2013.
#
# These findings highlight the importance of accounting
# for staggered entry, early exit and internal data gaps
# when defining comparable observation periods.
#
# Temporal coverage measures the presence of daily
# records, regardless of measurement completeness.
#
# No observations are removed at this stage.

# ------------------------------------------------------------
# 4.3 Daily and monthly household coverage
# ------------------------------------------------------------
# We investigate the evolution of household availability
# over time, distinguishing between recorded days and
# days containing all 48 half-hourly measurements.

# ------------------------------------------------------------
# A. Daily household coverage
# ------------------------------------------------------------
# Number of households with a daily record for each date
daily_household_counts <- table(daily_dates)

# Number of households with a complete record for each date
daily_complete_counts <- table(
  factor(
    daily_dates[daily_consumption$energy_count == 48],
    levels = expected_dates
  )
)

# Create a daily coverage dataset
daily_coverage <- data.frame(
  day = expected_dates,
  observed_households = as.numeric(
    daily_household_counts[as.character(expected_dates)]
  ),
  complete_households = as.numeric(daily_complete_counts)
)

# Number of households with incomplete daily records
daily_coverage$incomplete_households <-
  daily_coverage$observed_households -
  daily_coverage$complete_households

# Percentage of complete records for each date
daily_coverage$completeness_pct <-
  daily_coverage$complete_households /
  daily_coverage$observed_households * 100

# Inspect the daily coverage dataset
dim(daily_coverage)
head(daily_coverage)
summary(daily_coverage)

# Findings:
# The daily coverage dataset contains 829 observations,
# corresponding to all calendar days in the overall
# observation period.
#
# The number of observed households per day ranges
# from 13 to 5,541, with a median of 5,138.
#
# The median number of households with complete daily
# records is 5,100.
#
# Daily measurement completeness is generally high,
# with a mean of 98.22% and a median of 99.37%.
#
# Mean daily completeness differs from the overall
# measurement completeness calculated in Section 3.4
# (98.83%), since each calendar day receives equal
# weight regardless of the number of observed households.
#
# The median number of households with incomplete
# daily records is 23, while the maximum reaches 4,987.
#
# This unusually high maximum suggests the presence
# of potential widespread recording problems on
# specific dates.
#
# These dates will be further investigated in
# Section 4.4 to distinguish systematic recording
# issues from household-specific problems.
#
# No observations are removed at this stage.

# ------------------------------------------------------------
# B. Monthly household coverage
# ------------------------------------------------------------
# We summarize daily household availability at the
# monthly level to identify periods with sufficiently
# stable and complete electricity consumption records.

# Extract year and month from each calendar date
daily_coverage$year_month <- format(
  daily_coverage$day,
  "%Y-%m"
)

# Calculate the mean daily number of observed households
monthly_observed <- tapply(
  daily_coverage$observed_households,
  daily_coverage$year_month,
  mean
)

# Calculate the mean daily number of complete households
monthly_complete <- tapply(
  daily_coverage$complete_households,
  daily_coverage$year_month,
  mean
)

# Calculate the minimum daily number of complete households
monthly_min_complete <- tapply(
  daily_coverage$complete_households,
  daily_coverage$year_month,
  min
)

# Calculate the maximum daily number of complete households
monthly_max_complete <- tapply(
  daily_coverage$complete_households,
  daily_coverage$year_month,
  max
)

# Calculate mean daily completeness for each month
monthly_completeness <- tapply(
  daily_coverage$completeness_pct,
  daily_coverage$year_month,
  mean
)

# Create a monthly coverage dataset
monthly_coverage <- data.frame(
  year_month = names(monthly_observed),
  mean_observed_households = as.numeric(monthly_observed),
  mean_complete_households = as.numeric(monthly_complete),
  min_complete_households = as.numeric(monthly_min_complete),
  max_complete_households = as.numeric(monthly_max_complete),
  mean_completeness_pct = as.numeric(monthly_completeness)
)

# Inspect the monthly coverage dataset
dim(monthly_coverage)
print(monthly_coverage)

# Findings:
# The monthly coverage dataset contains 28 observations,
# corresponding to the months between November 2011
# and February 2014.
#
# The mean daily number of observed households increases
# substantially throughout 2012, reflecting staggered
# entry into the observation period.
#
# Household availability reaches its maximum in
# November 2012, with approximately 5,528 observed
# households and 5,498 complete households per day.
#
# A gradual decline in household availability is
# observed throughout 2013, suggesting progressive
# attrition during the observation period.
#
# Monthly measurement completeness remains relatively
# high from July 2012 onwards and throughout 2013,
# with mean daily completeness consistently above 98%.
#
# Lower completeness is observed in May and June 2012
# and in the final months of the observation period.
#
# In February 2014, the minimum daily number of complete
# households is zero, indicating at least one day
# without complete daily records.
#
# The comparison between 2012 and 2013 reveals substantial
# differences in household availability during the first
# months of 2012.
#
# Household availability becomes more comparable during
# the second half of 2012, particularly from September
# and October onwards.
#
# Potential observation windows include:
# - July to December.
# - September to December.
# - October to December.
#
# The final observation window will be selected by
# evaluating the trade-off between the length of the
# observation period, measurement completeness and
# the number of households available in both years.
#
# Similar household counts do not necessarily imply
# that the same households are observed in both periods.
#
# No observations are removed at this stage.

# ------------------------------------------------------------
# 4.4 Common data gaps and potential meter failures
# ------------------------------------------------------------
# We identify dates characterized by unusually widespread
# incomplete measurements to investigate potential
# systematic recording problems.

# ------------------------------------------------------------
# A. Identification of problematic dates
# ------------------------------------------------------------
# Identify the 20 dates with the highest number
# of incomplete household records
highest_incomplete_dates <- head(
  daily_coverage[
    order(
      daily_coverage$incomplete_households,
      decreasing = TRUE
    ),
  ],
  20
)

print(highest_incomplete_dates)

# Identify the 20 dates with the lowest percentage
# of complete household records
lowest_completeness_dates <- head(
  daily_coverage[
    order(daily_coverage$completeness_pct),
  ],
  20
)

print(lowest_completeness_dates)

# Number of dates with completeness below 95%
sum(daily_coverage$completeness_pct < 95)

# Number of dates with completeness below 90%
sum(daily_coverage$completeness_pct < 90)

# Number of dates with completeness below 80%
sum(daily_coverage$completeness_pct < 80)

# Identify dates without any complete household records
daily_coverage[
  daily_coverage$complete_households == 0,
]

# Findings:
# Daily measurement completeness is generally high,
# although several dates exhibit unusually widespread
# incomplete household records.
#
# A total of 44 dates have completeness below 95%,
# 21 dates have completeness below 90%, and
# 10 dates have completeness below 80%.
#
# Only two dates have no complete household records:
# 23 November 2011 and 28 February 2014.
#
# These dates correspond to the first and last days
# of the overall observation period, suggesting that
# incomplete measurements may be related to the
# beginning and end of data collection.
#
# A particularly relevant cluster of incomplete
# measurements is observed between 13 and 17 June 2012.
#
# During these five consecutive days, the number of
# households with incomplete records ranges from
# 758 to 865, while daily completeness ranges from
# approximately 76.61% to 81.04%.
#
# Other potentially problematic dates include
# 16-17 May 2012, 25 May 2012, 18 October 2012,
# 11-12 December 2012 and 19-20 January 2014.
#
# The concentration of incomplete measurements across
# numerous households on the same dates suggests
# potential systematic recording problems rather than
# exclusively household-specific issues.
#
# However, the underlying causes cannot be established
# from daily completeness statistics alone.
#
# No dates or households are removed at this stage.

# ------------------------------------------------------------------------------
# B. Comparison with previously identified problematic dates (in Main_NonPara-R)
# ------------------------------------------------------------------------------
# Define the dates previously identified as potentially
# problematic in the preliminary project plan
previously_flagged_dates <- c(
  as.Date("2012-05-25"),
  seq(
    as.Date("2012-06-13"),
    as.Date("2012-06-17"),
    by = "day"
  ),
  as.Date("2012-07-04"),
  seq(
    as.Date("2012-12-11"),
    as.Date("2012-12-17"),
    by = "day"
  ),
  as.Date(c(
    "2014-01-19",
    "2014-01-20",
    "2014-02-28"
  ))
)

# Inspect completeness on previously identified dates
daily_coverage[
  daily_coverage$day %in% previously_flagged_dates,
]

# Identify additional dates with completeness below 95%
# that were not included in the preliminary project plan
additional_problematic_dates <- daily_coverage[
  daily_coverage$completeness_pct < 95 &
    !daily_coverage$day %in% previously_flagged_dates,
]

print(additional_problematic_dates)

# Identify additional problematic dates within
# the two years of interest
additional_problematic_dates[
  format(additional_problematic_dates$day, "%Y") %in%
    c("2012", "2013"),
]

# Findings:
# Among the 17 dates previously identified as potentially
# problematic in the preliminary project plan, 11 exhibit
# daily measurement completeness below 95%.
#
# The remaining six dates exhibit completeness above 99%:
# 4 July 2012 and 13-17 December 2012.
#
# Within the previously flagged December 2012 period,
# reduced completeness is concentrated on 11 and 12
# December, while completeness returns to high levels
# from 13 December onwards.
#
# Therefore, daily measurement completeness alone does
# not provide sufficient evidence to justify the exclusion
# of all previously flagged dates.
#
# However, high completeness does not necessarily imply
# that all recorded consumption values are reliable.
#
# A total of 33 additional dates with completeness below
# 95% are identified outside the preliminary list.
#
# Of these, 23 belong to 2011, nine to 2012 and one
# to 2013.
#
# Particularly relevant additional dates within the
# candidate observation windows are:
# - 25 July 2012.
# - 18 October 2012.
# - 4 October 2013.
#
# These findings motivate the definition of systematic
# and reproducible data cleaning criteria rather than
# relying exclusively on a predetermined list of dates.
#
# Further investigation is required to distinguish
# incomplete measurements from other potential
# recording problems.
#
# No dates or households are removed at this stage.

# ------------------------------------------------------------
# C. Nature of incomplete measurements
# ------------------------------------------------------------
# We investigate the severity of incomplete measurements
# on problematic dates by examining the number of
# available half-hourly observations per household.

# Select previously flagged dates and additional dates
# with completeness below 95%
dates_to_investigate <- sort(unique(c(
  previously_flagged_dates,
  additional_problematic_dates$day
)))

# Restrict the investigation to 2012 and 2013
dates_to_investigate <- dates_to_investigate[
  format(dates_to_investigate, "%Y") %in%
    c("2012", "2013")
]

# Identify records corresponding to the selected dates
problematic_index <- daily_dates %in% dates_to_investigate

# Extract the number of available half-hourly measurements
problematic_counts <-
  daily_consumption$energy_count[problematic_index]

problematic_dates <- daily_dates[problematic_index]

# Classify daily records according to the number
# of available half-hourly measurements
measurement_categories <- cut(
  problematic_counts,
  breaks = c(-1, 0, 1, 23, 46, 47, 48),
  labels = c(
    "0",
    "1",
    "2-23",
    "24-46",
    "47",
    "48"
  )
)

# Distribution of measurement counts by problematic date
measurement_count_table <- table(
  problematic_dates,
  measurement_categories
)

print(measurement_count_table)

# Percentage distribution within each date
round(
  prop.table(measurement_count_table, margin = 1) * 100,
  2
)

# Findings:
# The analysis of measurement counts reveals two main
# patterns of incomplete daily records:
# - Severe incompleteness, with only one available
#   half-hourly measurement.
# - Near-complete records, with 47 available
#   half-hourly measurements.
#
# Particularly interesting patterns are observed
# across consecutive dates.
#
# On 16 May 2012, 296 households have only one
# measurement, while on 17 May 2012, 309 households
# have 47 measurements.
#
# A similar pattern is observed on 11 and 12 December
# 2012, with 442 households having one measurement
# on the first day and 481 households having
# 47 measurements on the following day.
#
# The period between 13 and 17 June 2012 also exhibits
# substantial concentrations of records with either
# one or 47 available measurements.
#
# These patterns suggest potential systematic
# recording, transmission or timestamp-related issues
# rather than exclusively isolated missing measurements.
#
# However, further investigation is required to determine
# whether the same households are affected across
# consecutive dates.
#
# No records with zero available measurements are
# identified among the 24 investigated dates.
#
# The previously flagged dates of 4 July 2012 and
# 13-17 December 2012 do not exhibit widespread
# measurement incompleteness.
#
# Measurement counts alone cannot identify the specific
# missing half-hourly intervals or establish the
# underlying causes of these patterns.
#
# No observations are removed at this stage.

# ------------------------------------------------------------
# D. Household overlap across consecutive problematic dates
# ------------------------------------------------------------
# We investigate whether the same households exhibit
# severe incompleteness on one day and near-complete
# records on the following day.

# May 2012

# Households with one measurement on 16 May
may_16_ids <- daily_consumption$LCLid[
  daily_dates == as.Date("2012-05-16") &
    daily_consumption$energy_count == 1
]

# Households with 47 measurements on 17 May
may_17_ids <- daily_consumption$LCLid[
  daily_dates == as.Date("2012-05-17") &
    daily_consumption$energy_count == 47
]

# Identify households affected on both dates
may_overlap <- intersect(may_16_ids, may_17_ids)

# Number of households in each set and their intersection
length(may_16_ids)
length(may_17_ids)
length(may_overlap)

# Percentage overlap relative to each set
length(may_overlap) / length(may_16_ids) * 100
length(may_overlap) / length(may_17_ids) * 100


# December 2012

# Households with one measurement on 11 December
dec_11_ids <- daily_consumption$LCLid[
  daily_dates == as.Date("2012-12-11") &
    daily_consumption$energy_count == 1
]

# Households with 47 measurements on 12 December
dec_12_ids <- daily_consumption$LCLid[
  daily_dates == as.Date("2012-12-12") &
    daily_consumption$energy_count == 47
]

# Identify households affected on both dates
dec_overlap <- intersect(dec_11_ids, dec_12_ids)

# Number of households in each set and their intersection
length(dec_11_ids)
length(dec_12_ids)
length(dec_overlap)

# Percentage overlap relative to each set
length(dec_overlap) / length(dec_11_ids) * 100
length(dec_overlap) / length(dec_12_ids) * 100

# Findings:
# A substantial household overlap is observed across
# consecutive problematic dates in both May and
# December 2012.
#
# Among the 296 households with only one measurement
# on 16 May, 294 have exactly 47 measurements on
# 17 May, corresponding to an overlap of 99.32%.
#
# These common households also represent 95.15%
# of the households with 47 measurements on 17 May.
#
# Similarly, among the 442 households with only one
# measurement on 11 December, 437 have exactly
# 47 measurements on 12 December, corresponding
# to an overlap of 98.87%.
#
# These common households represent 90.85% of the
# households with 47 measurements on 12 December.
#
# The recurrence of this pattern across different
# periods provides strong descriptive evidence of
# systematic recording problems affecting multiple
# households simultaneously.
#
# For the overlapping households, only 48 out of
# the expected 96 half-hourly measurements are
# available across the two consecutive days.
#
# However, the exact mechanism underlying these
# anomalies cannot be established from daily
# measurement counts alone.
#
# Further investigation of half-hourly records may
# help identify the specific missing time intervals.
#
# No observations are removed at this stage.

# ============================================================
# 4.5 Temporal distribution of zero consumption
# ============================================================
# We investigate the relative frequency, persistence
# and temporal distribution of zero-consumption days
# to distinguish occasional zero consumption from
# potentially systematic recording anomalies.

# ------------------------------------------------------------
# A. Relative frequency of zero-consumption days
# ------------------------------------------------------------
# Count complete daily records for each household
complete_days_per_household <- table(
  complete_daily$LCLid
)

# Count complete zero-consumption days for each household
zero_days_per_household <- table(
  zero_days$LCLid
)

# Create a dataset for households affected by
# complete zero-consumption days
zero_consumption_summary <- data.frame(
  LCLid = names(zero_days_per_household),
  zero_days = as.numeric(zero_days_per_household),
  complete_days = as.numeric(
    complete_days_per_household[
      names(zero_days_per_household)
    ]
  )
)

# Calculate the percentage of complete days
# with zero electricity consumption
zero_consumption_summary$zero_pct <-
  zero_consumption_summary$zero_days /
  zero_consumption_summary$complete_days * 100

# Inspect the resulting dataset
dim(zero_consumption_summary)
head(zero_consumption_summary)
summary(zero_consumption_summary)

# Identify the 15 households with the highest
# relative frequency of zero-consumption days
head(
  zero_consumption_summary[
    order(
      zero_consumption_summary$zero_pct,
      decreasing = TRUE
    ),
  ],
  15
)

# Number of households with more than 10%
# of complete days characterized by zero consumption
sum(zero_consumption_summary$zero_pct > 10)

# Number of households with more than 25%
sum(zero_consumption_summary$zero_pct > 25)

# Number of households with more than 50%
sum(zero_consumption_summary$zero_pct > 50)

# Number of households with exclusively
# zero-consumption complete days
sum(zero_consumption_summary$zero_pct == 100)

# Findings:
# A total of 225 households exhibit at least one
# complete day with zero electricity consumption.
#
# Among these households, the median percentage of
# zero-consumption days is 4.47%, while the mean
# percentage is 11.79%.
#
# The difference between the mean and median suggests
# a right-skewed distribution, with a limited number
# of households exhibiting extremely high frequencies
# of zero consumption.
#
# Specifically:
# - 67 households have more than 10% zero-consumption days.
# - 29 households have more than 25%.
# - 13 households have more than 50%.
# - One household has exclusively zero-consumption
#   complete days.
#
# Household MAC004067 exhibits zero consumption
# across all 642 complete daily records.
#
# Other particularly extreme cases include MAC002594,
# MAC000197 and MAC004672, with zero-consumption
# frequencies of approximately 98.49%, 95.59%
# and 90.00%, respectively.
#
# Persistent zero consumption may reflect prolonged
# household inactivity, meter malfunction or other
# recording problems.
#
# Households with exclusively zero consumption
# also present methodological difficulties for
# normalized functional consumption profiles,
# since normalization requires a positive total
# electricity consumption.
#
# Nevertheless, the most extreme cases represent
# a very small proportion of the overall sample.
#
# Further investigation of temporal persistence
# and group composition is required before defining
# appropriate exclusion criteria.
#
# No households or observations are removed at this stage.

# ------------------------------------------------------------
# B. Persistence of zero consumption
# ------------------------------------------------------------
# We investigate whether zero-consumption days occur
# occasionally or are concentrated in prolonged
# sequences of consecutive calendar days.

# Convert zero-consumption dates into Date format
zero_days$day <- as.Date(zero_days$day)

# Split zero-consumption dates by household
zero_dates_by_household <- split(
  zero_days$day,
  zero_days$LCLid
)

# Define a function to identify consecutive
# zero-consumption spells
get_zero_spells <- function(dates) {
  
  # Sort dates chronologically
  dates <- sort(unique(dates))
  
  # Calculate the distance between consecutive dates
  date_gaps <- as.numeric(diff(dates))
  
  # Start a new spell whenever the gap exceeds one day
  spell_id <- cumsum(c(TRUE, date_gaps > 1))
  
  # Calculate the length of each spell
  spell_lengths <- as.numeric(table(spell_id))
  
  return(spell_lengths)
}

# Apply the function to each affected household
zero_spells <- lapply(
  zero_dates_by_household,
  get_zero_spells
)

# Calculate the number of zero-consumption spells
zero_consumption_summary$n_zero_spells <- sapply(
  zero_spells[zero_consumption_summary$LCLid],
  length
)

# Calculate the longest consecutive zero-consumption spell
zero_consumption_summary$max_zero_spell <- sapply(
  zero_spells[zero_consumption_summary$LCLid],
  max
)

# Calculate the mean spell length
zero_consumption_summary$mean_zero_spell <- sapply(
  zero_spells[zero_consumption_summary$LCLid],
  mean
)

# Calculate the percentage of zero-consumption days
# belonging to the longest spell
zero_consumption_summary$longest_spell_share <-
  zero_consumption_summary$max_zero_spell /
  zero_consumption_summary$zero_days * 100

# Inspect the updated dataset
dim(zero_consumption_summary)
head(zero_consumption_summary)
summary(zero_consumption_summary)

# Identify the 15 households with the longest
# consecutive zero-consumption spells
head(
  zero_consumption_summary[
    order(
      zero_consumption_summary$max_zero_spell,
      decreasing = TRUE
    ),
  ],
  15
)

# Number of households with at least seven
# consecutive zero-consumption days
sum(zero_consumption_summary$max_zero_spell >= 7)

# Number of households with at least 30
# consecutive zero-consumption days
sum(zero_consumption_summary$max_zero_spell >= 30)

# Number of households with at least 90
# consecutive zero-consumption days
sum(zero_consumption_summary$max_zero_spell >= 90)

# Number of households with at least 180
# consecutive zero-consumption days
sum(zero_consumption_summary$max_zero_spell >= 180)

# Findings:
# Among the 225 households affected by zero consumption,
# the median number of distinct zero-consumption spells
# is three, while the mean is approximately 7.80.
#
# The median longest consecutive zero-consumption spell
# is 10 days, while the mean is approximately 22.96 days.
#
# Specifically:
# - 138 households exhibit at least seven consecutive
#   zero-consumption days.
# - 52 households exhibit at least 30 consecutive days.
# - 10 households exhibit at least 90 consecutive days.
# - Three households exhibit at least 180 consecutive days.
#
# The longest observed zero-consumption spell consists
# of 224 consecutive days for household MAC004067.
#
# The analysis reveals substantial heterogeneity in the
# temporal structure of zero consumption.
#
# For example, household MAC000037 exhibits a high
# zero-consumption frequency (78.74%), distributed
# across 147 distinct spells, with a maximum duration
# of only 14 consecutive days.
#
# In contrast, household MAC002976 exhibits a similar
# zero-consumption frequency (73.02%), but only two
# distinct spells, with a maximum duration of 137 days.
#
# Therefore, relative frequency and temporal persistence
# provide complementary information about the nature
# of zero-consumption patterns.
#
# Prolonged zero-consumption spells may reflect
# household inactivity, meter malfunction or other
# persistent recording problems.
#
# Missing or incomplete daily records interrupt
# consecutive zero-consumption spells. Consequently,
# the observed spell lengths may underestimate the
# actual duration of zero-consumption periods.
#
# No households or observations are removed at this stage.

# ------------------------------------------------------------
# C. Temporal and group distribution of zero consumption
# ------------------------------------------------------------
# We investigate whether zero-consumption days are
# concentrated in specific periods, tariff groups
# or socioeconomic categories.

# ------------------------------------------------------------
# C.1 Annual and monthly distribution
# ------------------------------------------------------------
# Count complete household-day records by year
annual_complete_days <- table(
  substr(complete_daily$day, 1, 4)
)

# Count complete zero-consumption records by year
annual_zero_days <- table(
  factor(
    format(zero_days$day, "%Y"),
    levels = names(annual_complete_days)
  )
)

# Create an annual zero-consumption summary
annual_zero_summary <- data.frame(
  year = names(annual_complete_days),
  complete_days = as.numeric(annual_complete_days),
  zero_days = as.numeric(annual_zero_days)
)

# Calculate annual zero-consumption frequency
annual_zero_summary$zero_pct <-
  annual_zero_summary$zero_days /
  annual_zero_summary$complete_days * 100

print(annual_zero_summary)


# Count complete household-day records by month
monthly_complete_days <- table(
  substr(complete_daily$day, 1, 7)
)

# Count complete zero-consumption records by month
monthly_zero_days <- table(
  factor(
    format(zero_days$day, "%Y-%m"),
    levels = names(monthly_complete_days)
  )
)

# Create a monthly zero-consumption summary
monthly_zero_summary <- data.frame(
  year_month = names(monthly_complete_days),
  complete_days = as.numeric(monthly_complete_days),
  zero_days = as.numeric(monthly_zero_days)
)

# Calculate monthly zero-consumption frequency
monthly_zero_summary$zero_pct <-
  monthly_zero_summary$zero_days /
  monthly_zero_summary$complete_days * 100

print(monthly_zero_summary)

# Identify the five months with the highest
# relative frequency of zero-consumption records
head(
  monthly_zero_summary[
    order(
      monthly_zero_summary$zero_pct,
      decreasing = TRUE
    ),
  ],
  5
)

# Verify consistency with the overall number
# of complete zero-consumption records
sum(annual_zero_summary$zero_days)
sum(monthly_zero_summary$zero_days)

# ------------------------------------------------------------
# C.2 Distribution by tariff group
# ------------------------------------------------------------
# Create a household-level dataset containing
# households with at least one complete daily record
household_zero_summary <- data.frame(
  LCLid = names(complete_days_per_household),
  complete_days = as.numeric(complete_days_per_household)
)

# Match the number of zero-consumption days
# to each household
household_zero_summary$zero_days <- as.numeric(
  zero_days_per_household[
    household_zero_summary$LCLid
  ]
)

# Assign zero to households without
# complete zero-consumption days
household_zero_summary$zero_days[
  is.na(household_zero_summary$zero_days)
] <- 0

# Match household information using household identifiers
legend_index <- match(
  household_zero_summary$LCLid,
  household_legend$LCLid
)

# Add tariff and socioeconomic information
household_zero_summary$stdorToU <-
  household_legend$stdorToU[legend_index]

household_zero_summary$Acorn_grouped <-
  household_legend$Acorn_grouped[legend_index]

# Calculate household-specific zero-consumption frequency
household_zero_summary$zero_pct <-
  household_zero_summary$zero_days /
  household_zero_summary$complete_days * 100

# Identify households affected by zero consumption
household_zero_summary$has_zero <-
  household_zero_summary$zero_days > 0

# Identify households with more than 50%
# of complete days characterized by zero consumption
household_zero_summary$high_zero <-
  household_zero_summary$zero_pct > 50

# Inspect the household-level dataset
dim(household_zero_summary)
head(household_zero_summary)
summary(household_zero_summary)

# Verify consistency with previous results
sum(household_zero_summary$zero_days)
sum(household_zero_summary$has_zero)
sum(household_zero_summary$high_zero)

# Check whether all households are matched
# to the household legend
sum(is.na(legend_index))


# Summarize zero-consumption indicators by tariff group
tariff_zero_summary <- aggregate(
  cbind(
    complete_days,
    zero_days,
    has_zero,
    high_zero
  ) ~ stdorToU,
  data = household_zero_summary,
  FUN = sum
)

# Count households with complete records by tariff group
tariff_zero_summary$n_households <- as.numeric(
  table(household_zero_summary$stdorToU)[
    tariff_zero_summary$stdorToU
  ]
)

# Percentage of households affected by zero consumption
tariff_zero_summary$affected_households_pct <-
  tariff_zero_summary$has_zero /
  tariff_zero_summary$n_households * 100

# Percentage of complete household-day records
# characterized by zero consumption
tariff_zero_summary$zero_days_pct <-
  tariff_zero_summary$zero_days /
  tariff_zero_summary$complete_days * 100

# Percentage of households with more than 50%
# of complete days characterized by zero consumption
tariff_zero_summary$high_zero_households_pct <-
  tariff_zero_summary$high_zero /
  tariff_zero_summary$n_households * 100

print(tariff_zero_summary)

# ------------------------------------------------------------
# C.3 Distribution by ACORN group
# ------------------------------------------------------------
# Summarize zero-consumption indicators
# by socioeconomic group
acorn_zero_summary <- aggregate(
  cbind(
    complete_days,
    zero_days,
    has_zero,
    high_zero
  ) ~ Acorn_grouped,
  data = household_zero_summary,
  FUN = sum
)

# Count households with complete records
# by socioeconomic group
acorn_zero_summary$n_households <- as.numeric(
  table(household_zero_summary$Acorn_grouped)[
    acorn_zero_summary$Acorn_grouped
  ]
)

# Percentage of households affected by zero consumption
acorn_zero_summary$affected_households_pct <-
  acorn_zero_summary$has_zero /
  acorn_zero_summary$n_households * 100

# Percentage of complete household-day records
# characterized by zero consumption
acorn_zero_summary$zero_days_pct <-
  acorn_zero_summary$zero_days /
  acorn_zero_summary$complete_days * 100

# Percentage of households with more than 50%
# of complete days characterized by zero consumption
acorn_zero_summary$high_zero_households_pct <-
  acorn_zero_summary$high_zero /
  acorn_zero_summary$n_households * 100

print(acorn_zero_summary)


# Identify households with particularly high
# zero-consumption frequencies
high_zero_households <- household_zero_summary[
  household_zero_summary$high_zero,
]

# Sort these households by zero-consumption frequency
high_zero_households <- high_zero_households[
  order(
    high_zero_households$zero_pct,
    decreasing = TRUE
  ),
]

# Inspect tariff and socioeconomic information
# for the most extreme households
print(high_zero_households)

# Cross-tabulate tariff and socioeconomic groups
# among households with high zero-consumption frequency
table(
  high_zero_households$stdorToU,
  high_zero_households$Acorn_grouped
)

# Findings:
# A total of 14,877 complete zero-consumption records
# are identified across the entire observation period,
# representing approximately 0.43% of all complete
# household-day records.
#
# The annual frequency of zero consumption increases
# from 0.36% in 2012 to 0.47% in 2013.
#
# Monthly frequencies exhibit some fluctuations,
# with relatively higher values in August and December
# in both years.
#
# However, changes in household composition and
# temporal coverage prevent a definitive interpretation
# of these patterns as seasonal effects.
#
# A total of 5,560 households have at least one
# complete daily record, confirming that six households
# have no complete daily observations.
#
# Five of these households belong to the Std group
# and one belongs to the ToU group.
#
# Regarding tariff groups:
# - 4.17% of Std households and 3.57% of ToU households
#   exhibit at least one complete zero-consumption day.
# - Zero-consumption records represent 0.48% of
#   complete Std records and 0.24% of complete ToU records.
# - Twelve Std households and one ToU household
#   exhibit zero consumption in more than 50%
#   of their complete daily records.
#
# Regarding socioeconomic groups:
# - Comfortable households exhibit the lowest
#   percentage of affected households among the
#   three main ACORN categories.
# - Affluent and Adversity households exhibit
#   relatively similar percentages of affected households.
# - ACORN-U exhibits substantially higher relative
#   frequencies of zero consumption, although this
#   category contains only 49 households.
#
# Two of the 13 households with particularly high
# zero-consumption frequencies belong to ACORN-U.
#
# These include MAC004067, which exhibits exclusively
# zero-consumption complete records, and MAC004672,
# which exhibits a zero-consumption frequency of 90%.
#
# The observed differences between tariff and
# socioeconomic groups highlight the importance of
# monitoring changes in sample composition during
# the data cleaning process.
#
# These differences are descriptive and cannot be
# interpreted as causal effects of tariff assignment
# or socioeconomic characteristics.
#
# Zero-consumption frequencies should be reassessed
# within the final selected observation window.
#
# No households or observations are removed at this stage.

# ============================================================
# 4.6 Comparable observation periods
# ============================================================
# We compare alternative observation windows to identify
# a suitable balance between temporal coverage,
# sample size and comparability across years.

# ------------------------------------------------------------
# A. Comparison of candidate observation windows
# ------------------------------------------------------------
# Define candidate observation windows
candidate_windows <- data.frame(
  window = c(
    "Jan-Dec",
    "Jun-Dec",
    "Jul-Dec",
    "Sep-Dec",
    "Oct-Dec"
  ),
  start_month = c(1, 6, 7, 9, 10)
)

# Define alternative minimum coverage thresholds
coverage_thresholds <- c(80, 90, 95, 100)

# Extract dates of complete daily records
complete_dates <- as.Date(complete_daily$day)

# Extract year and month
complete_year <- as.integer(
  format(complete_dates, "%Y")
)

complete_month <- as.integer(
  format(complete_dates, "%m")
)

# Store household identifiers
all_household_ids <- household_legend$LCLid

# Initialize lists to store the results
window_household_coverage <- list()
window_results <- list()

# Evaluate each candidate observation window
for (w in seq_len(nrow(candidate_windows))) {
  
  # Extract window information
  window_name <- candidate_windows$window[w]
  start_month <- candidate_windows$start_month[w]
  
  # Define the starting and ending dates for each year
  start_2012 <- as.Date(
    sprintf("2012-%02d-01", start_month)
  )
  
  start_2013 <- as.Date(
    sprintf("2013-%02d-01", start_month)
  )
  
  end_2012 <- as.Date("2012-12-31")
  end_2013 <- as.Date("2013-12-31")
  
  # Calculate the expected number of calendar days
  expected_2012 <- as.integer(
    end_2012 - start_2012
  ) + 1
  
  expected_2013 <- as.integer(
    end_2013 - start_2013
  ) + 1
  
  # Select complete records within each observation window
  index_2012 <- complete_year == 2012 &
    complete_month >= start_month
  
  index_2013 <- complete_year == 2013 &
    complete_month >= start_month
  
  # Count complete days per household in each year
  counts_2012 <- table(
    factor(
      complete_daily$LCLid[index_2012],
      levels = all_household_ids
    )
  )
  
  counts_2013 <- table(
    factor(
      complete_daily$LCLid[index_2013],
      levels = all_household_ids
    )
  )
  
  # Create a household-level coverage dataset
  window_coverage <- data.frame(
    LCLid = all_household_ids,
    stdorToU = household_legend$stdorToU,
    Acorn_grouped = household_legend$Acorn_grouped,
    complete_days_2012 = as.numeric(counts_2012),
    complete_days_2013 = as.numeric(counts_2013)
  )
  
  # Calculate coverage percentages separately by year
  window_coverage$coverage_2012 <-
    window_coverage$complete_days_2012 /
    expected_2012 * 100
  
  window_coverage$coverage_2013 <-
    window_coverage$complete_days_2013 /
    expected_2013 * 100
  
  # Calculate minimum coverage across the two years
  window_coverage$min_coverage <- pmin(
    window_coverage$coverage_2012,
    window_coverage$coverage_2013
  )
  
  # Store household-level coverage information
  window_household_coverage[[window_name]] <-
    window_coverage
  
  # Evaluate each alternative coverage threshold
  for (threshold in coverage_thresholds) {
    
    # Identify households satisfying the threshold
    # in both years
    eligible <- window_coverage$min_coverage >= threshold
    
    # Identify households with valid ACORN information
    valid_acorn <- window_coverage$Acorn_grouped %in%
      c("Affluent", "Comfortable", "Adversity")
    
    # Store sample sizes for the current combination
    window_results[[length(window_results) + 1]] <-
      data.frame(
        window = window_name,
        expected_days_2012 = expected_2012,
        expected_days_2013 = expected_2013,
        threshold = threshold,
        n_households = sum(eligible),
        n_std = sum(
          eligible & window_coverage$stdorToU == "Std"
        ),
        n_tou = sum(
          eligible & window_coverage$stdorToU == "ToU"
        ),
        n_valid_acorn = sum(
          eligible & valid_acorn
        ),
        n_std_valid_acorn = sum(
          eligible & valid_acorn &
            window_coverage$stdorToU == "Std"
        ),
        n_tou_valid_acorn = sum(
          eligible & valid_acorn &
            window_coverage$stdorToU == "ToU"
        )
      )
  }
}

# Combine results into a single comparison table
window_comparison <- do.call(
  rbind,
  window_results
)

# Calculate the percentage of retained households
window_comparison$retained_pct <-
  window_comparison$n_households /
  nrow(household_legend) * 100

# Inspect the complete comparison table
print(window_comparison)

# Inspect results using a 90% coverage threshold
window_comparison[
  window_comparison$threshold == 90,
]

# Inspect results using a 95% coverage threshold
window_comparison[
  window_comparison$threshold == 95,
]

# Findings:
# The comparison of alternative observation windows
# reveals a substantial trade-off between temporal
# coverage, data completeness and sample size.
#
# Using the entire calendar year would result in
# a substantial reduction in the number of eligible
# households due to staggered household entry in 2012.
#
# A 100% coverage requirement also results in
# considerable sample reductions across all windows.
#
# The July-December window appears particularly
# promising when using a minimum coverage threshold
# of 90% in both years.
#
# Under this criterion, 4,301 households are eligible,
# including 4,267 households with valid ACORN
# information:
# - 3,391 Std households.
# - 876 ToU households.
#
# In comparison, the September-December window
# retains 4,292 households with valid ACORN information.
#
# Therefore, extending the observation window from
# September-December to July-December provides
# 62 additional calendar days per year, with a net
# reduction of only 25 eligible households with
# valid ACORN information.
#
# Increasing the minimum coverage threshold from
# 90% to 95% within the July-December window reduces
# the eligible sample with valid ACORN information
# from 4,267 to 3,999 households.
#
# Consequently, the July-December window with a 90%
# minimum coverage threshold represents a promising
# preliminary compromise between sample size and
# temporal coverage.
#
# A 95% threshold and alternative observation windows
# may subsequently be considered for robustness checks.
#
# However, the final choice requires further assessment
# of sample composition, monthly coverage and
# half-hourly data quality.
#
# No definitive observation window or exclusion
# criterion is established at this stage.

# ------------------------------------------------------------
# B. Sample composition and potential selection bias
# ------------------------------------------------------------
# We investigate whether the coverage requirements
# affect tariff and socioeconomic groups differently.

# Define valid socioeconomic categories
valid_acorn_groups <- c(
  "Affluent",
  "Comfortable",
  "Adversity"
)

# Select the original households with valid
# socioeconomic information
original_valid_households <- household_legend[
  household_legend$Acorn_grouped %in%
    valid_acorn_groups,
]

# Original sample composition by tariff and ACORN
original_composition <- table(
  original_valid_households$stdorToU,
  original_valid_households$Acorn_grouped
)

print(original_composition)

# Original socioeconomic composition within tariff groups
round(
  prop.table(original_composition, margin = 1) * 100,
  2
)


# Define the candidate windows and thresholds
# to investigate in greater detail
selected_windows <- c(
  "Jul-Dec",
  "Sep-Dec",
  "Oct-Dec"
)

selected_thresholds <- c(90, 95)

# Initialize a list to store composition results
composition_results <- list()

# Evaluate sample composition for each combination
for (window_name in selected_windows) {
  
  # Retrieve household-level coverage information
  current_coverage <-
    window_household_coverage[[window_name]]
  
  for (threshold in selected_thresholds) {
    
    # Identify eligible households with valid ACORN
    eligible_households <- current_coverage[
      current_coverage$min_coverage >= threshold &
        current_coverage$Acorn_grouped %in%
        valid_acorn_groups,
    ]
    
    # Calculate the composition of the eligible sample
    eligible_composition <- table(
      factor(
        eligible_households$stdorToU,
        levels = rownames(original_composition)
      ),
      factor(
        eligible_households$Acorn_grouped,
        levels = colnames(original_composition)
      )
    )
    
    # Calculate retention rates within each subgroup
    retention_rates <-
      eligible_composition /
      original_composition * 100
    
    # Calculate socioeconomic composition
    # within each tariff group
    eligible_proportions <- prop.table(
      eligible_composition,
      margin = 1
    ) * 100
    
    # Calculate changes in socioeconomic composition
    # relative to the original sample
    composition_changes <-
      eligible_proportions -
      prop.table(
        original_composition,
        margin = 1
      ) * 100
    
    # Store results for the current combination
    result_name <- paste(
      window_name,
      threshold,
      sep = "_"
    )
    
    composition_results[[result_name]] <- list(
      counts = eligible_composition,
      retention_pct = round(retention_rates, 2),
      composition_pct = round(eligible_proportions, 2),
      composition_change_pp = round(
        composition_changes,
        2
      )
    )
  }
}

# Inspect the results for all candidate combinations
print(composition_results)

# Findings:
# Retention rates differ across socioeconomic groups,
# indicating that coverage-based selection is not
# entirely neutral with respect to sample composition.
#
# For the July-December window with a 90% coverage
# threshold, Affluent households exhibit the highest
# retention rates in both tariff groups:
# - 80.85% for Std households.
# - 86.33% for ToU households.
#
# Comfortable households exhibit the lowest
# retention rates in both tariff groups.
#
# Consequently, the proportion of Affluent households
# increases by 1.93 percentage points in the Std group
# and by 4.18 percentage points in the ToU group.
#
# Coverage-based selection therefore partially
# amplifies the socioeconomic imbalance already
# present between tariff groups.
#
# The October-December window better preserves
# the original socioeconomic composition, but
# provides a shorter observation period.
#
# The July-December window remains a promising
# candidate, although differential retention should
# be considered in subsequent analyses.
#
# These results identify selection differences
# with respect to observed socioeconomic categories,
# but cannot establish the presence or absence
# of selection bias in the estimated tariff effect.
#
# No households are removed at this stage.

# ------------------------------------------------------------
# C. Monthly coverage within candidate observation windows
# ------------------------------------------------------------
# We investigate whether high overall temporal coverage
# also guarantees adequate coverage of individual months.

# ------------------------------------------------------------
# C.1 Construction of household-level monthly coverage
# ------------------------------------------------------------
# Define all months in the two years of interest
month_starts <- seq(
  from = as.Date("2012-01-01"),
  to = as.Date("2013-12-01"),
  by = "month"
)

# Define monthly identifiers
month_labels <- format(month_starts, "%Y-%m")

# Define the starting date of the following month
next_month_starts <- c(
  month_starts[-1],
  as.Date("2014-01-01")
)

# Calculate the actual number of calendar days
# in each month, accounting for leap years
expected_monthly_days <- as.integer(
  next_month_starts - month_starts
)

# Assign month identifiers to expected day counts
names(expected_monthly_days) <- month_labels

# Inspect the expected number of days per month
print(expected_monthly_days)


# Select complete daily records from 2012 and 2013
two_year_index <- complete_year %in% c(2012, 2013)

# Count complete days for each household and month
monthly_household_counts <- table(
  factor(
    complete_daily$LCLid[two_year_index],
    levels = all_household_ids
  ),
  factor(
    format(complete_dates[two_year_index], "%Y-%m"),
    levels = month_labels
  )
)

# Convert the table into a matrix
monthly_household_counts <- as.matrix(
  monthly_household_counts
)

# Calculate monthly coverage percentages
monthly_household_coverage <- sweep(
  monthly_household_counts,
  MARGIN = 2,
  STATS = expected_monthly_days,
  FUN = "/"
) * 100

# Inspect matrix dimensions
dim(monthly_household_counts)
dim(monthly_household_coverage)

# Inspect the first households and months
monthly_household_counts[1:6, 1:6]

round(
  monthly_household_coverage[1:6, 1:6],
  2
)

# Check the range of monthly coverage percentages
range(monthly_household_coverage)

# Check for invalid coverage percentages
sum(monthly_household_coverage > 100)
sum(monthly_household_coverage < 0)

# Verify consistency with the total number
# of complete daily records in 2012 and 2013
sum(monthly_household_counts)
sum(two_year_index)

# ------------------------------------------------------------
# C.2 Monthly coverage across candidate windows
# ------------------------------------------------------------
# Initialize a list to store monthly coverage results
monthly_coverage_results <- list()

# Evaluate the selected candidate observation windows
for (window_name in selected_windows) {
  
  # Retrieve household-level overall coverage
  current_coverage <-
    window_household_coverage[[window_name]]
  
  # Identify the starting month of the current window
  start_month <- candidate_windows$start_month[
    match(window_name, candidate_windows$window)
  ]
  
  # Identify the relevant months in both years
  relevant_months <- as.integer(
    format(month_starts, "%m")
  ) >= start_month
  
  # Evaluate the selected overall coverage thresholds
  for (threshold in selected_thresholds) {
    
    # Select households satisfying overall coverage
    # requirements and having valid ACORN information
    eligible_ids <- current_coverage$LCLid[
      current_coverage$min_coverage >= threshold &
        current_coverage$Acorn_grouped %in%
        valid_acorn_groups
    ]
    
    # Extract monthly coverage for eligible households
    selected_monthly_coverage <-
      monthly_household_coverage[
        eligible_ids,
        relevant_months,
        drop = FALSE
      ]
    
    # Summarize coverage separately for each month
    monthly_summary <- data.frame(
      year_month = colnames(selected_monthly_coverage),
      
      n_households = length(eligible_ids),
      
      mean_coverage = colMeans(
        selected_monthly_coverage
      ),
      
      median_coverage = apply(
        selected_monthly_coverage,
        2,
        median
      ),
      
      min_coverage = apply(
        selected_monthly_coverage,
        2,
        min
      ),
      
      below_50 = colSums(
        selected_monthly_coverage < 50
      ),
      
      below_80 = colSums(
        selected_monthly_coverage < 80
      ),
      
      below_90 = colSums(
        selected_monthly_coverage < 90
      )
    )
    
    # Remove unnecessary row names
    rownames(monthly_summary) <- NULL
    
    # Store results for the current combination
    result_name <- paste(
      window_name,
      threshold,
      sep = "_"
    )
    
    monthly_coverage_results[[result_name]] <-
      monthly_summary
  }
}

# Inspect monthly coverage for the main candidate
print(monthly_coverage_results[["Jul-Dec_90"]])

# Inspect monthly coverage using a stricter threshold
print(monthly_coverage_results[["Jul-Dec_95"]])

# Inspect alternative observation windows
print(monthly_coverage_results[["Sep-Dec_90"]])
print(monthly_coverage_results[["Sep-Dec_95"]])

print(monthly_coverage_results[["Oct-Dec_90"]])
print(monthly_coverage_results[["Oct-Dec_95"]])

# ------------------------------------------------------------
# C.3 Impact of additional monthly coverage requirements
# ------------------------------------------------------------
# Define alternative minimum monthly coverage thresholds
# A threshold of zero represents no additional requirement
monthly_thresholds <- c(0, 50, 80, 90)

# Initialize a list to store the results
monthly_selection_results <- list()

# Evaluate each candidate observation window
for (window_name in selected_windows) {
  
  # Retrieve overall household-level coverage
  current_coverage <-
    window_household_coverage[[window_name]]
  
  # Identify the starting month
  start_month <- candidate_windows$start_month[
    match(window_name, candidate_windows$window)
  ]
  
  # Identify the relevant months
  relevant_months <- as.integer(
    format(month_starts, "%m")
  ) >= start_month
  
  # Calculate the minimum monthly coverage
  # for each household across both years
  min_monthly_coverage <- apply(
    monthly_household_coverage[
      current_coverage$LCLid,
      relevant_months,
      drop = FALSE
    ],
    1,
    min
  )
  
  # Evaluate alternative overall coverage thresholds
  for (threshold in selected_thresholds) {
    
    # Identify households satisfying the original
    # overall coverage and ACORN requirements
    overall_eligible <-
      current_coverage$min_coverage >= threshold &
      current_coverage$Acorn_grouped %in%
      valid_acorn_groups
    
    # Evaluate additional monthly coverage requirements
    for (monthly_threshold in monthly_thresholds) {
      
      # Identify households satisfying both requirements
      eligible <- overall_eligible &
        min_monthly_coverage >= monthly_threshold
      
      # Store sample sizes and sample reductions
      monthly_selection_results[[
        length(monthly_selection_results) + 1
      ]] <- data.frame(
        
        window = window_name,
        
        overall_threshold = threshold,
        
        monthly_threshold = monthly_threshold,
        
        original_eligible = sum(overall_eligible),
        
        n_households = sum(eligible),
        
        n_std = sum(
          eligible & current_coverage$stdorToU == "Std"
        ),
        
        n_tou = sum(
          eligible & current_coverage$stdorToU == "ToU"
        ),
        
        n_removed = sum(overall_eligible) -
          sum(eligible),
        
        retained_pct = sum(eligible) /
          sum(overall_eligible) * 100
      )
    }
  }
}

# Combine results into a single comparison table
monthly_selection_comparison <- do.call(
  rbind,
  monthly_selection_results
)

# Inspect the complete comparison table
print(monthly_selection_comparison)

# Focus on the main candidate observation window
monthly_selection_comparison[
  monthly_selection_comparison$window == "Jul-Dec",
]

# Compare candidate windows using 90% overall
# coverage and 80% minimum monthly coverage
monthly_selection_comparison[
  monthly_selection_comparison$overall_threshold == 90 &
    monthly_selection_comparison$monthly_threshold == 80,
]

# Findings:
# The monthly coverage matrix contains 5,566 households
# and 24 months, covering January 2012 to December 2013.
#
# All coverage percentages are within the valid
# range of 0% to 100%.
#
# The matrix contains 3,171,706 complete daily records,
# consistently with the original daily dataset.
#
# For the July-December window with a 90% overall
# coverage threshold, median monthly coverage is
# equal to 100% in every selected month.
#
# However, July 2012 exhibits lower coverage than
# the remaining months:
# - Mean monthly coverage: 96.32%.
# - Minimum monthly coverage: 41.94%.
# - 295 households with monthly coverage below 80%.
# - 465 households with monthly coverage below 90%.
#
# This pattern is consistent with the staggered
# household entry observed during 2012, although
# other sources of missing observations may contribute.
#
# Increasing the overall coverage threshold to 95%
# improves monthly coverage but does not completely
# eliminate concentrated periods of missing observations.
#
# Introducing an additional minimum monthly coverage
# threshold of 80% reduces the eligible July-December
# sample from 4,267 to 3,945 households when using
# a 90% overall coverage threshold.
#
# Combining a 95% overall coverage threshold with
# an 80% monthly coverage threshold retains 3,930
# households, including 3,135 Std and 795 ToU households.
#
# Therefore, once the monthly coverage requirement
# is introduced, increasing the overall threshold
# from 90% to 95% results in only 15 additional
# household exclusions.
#
# Shorter observation windows exhibit greater
# stability with respect to monthly coverage criteria.
#
# These findings highlight the importance of assessing
# both overall and monthly temporal coverage.
#
# Additional monthly requirements may improve temporal
# comparability when constructing representative
# household-level functional profiles.
#
# However, the final selection criteria must also
# account for sample composition, daily comparability
# and half-hourly data quality.
#
# No definitive exclusion criterion is established
# and no households are removed at this stage.

# ------------------------------------------------------------
# D. Temporal comparability between tariff groups
# ------------------------------------------------------------
# We investigate whether the selected tariff groups
# exhibit comparable temporal coverage.

# ------------------------------------------------------------
# D.1 Daily coverage by tariff group
# ------------------------------------------------------------
# Define the candidate observation windows
comparison_windows <- c("Jul-Dec", "Sep-Dec", "Oct-Dec")

# Define preliminary coverage requirements
overall_requirement <- 95
monthly_requirement <- 80

# Initialize lists to store the results
candidate_samples <- list()
daily_group_coverage <- list()
daily_group_summary <- list()

# Evaluate each candidate observation window
for (window_name in comparison_windows) {
  
  # Retrieve household-level overall coverage
  current_coverage <-
    window_household_coverage[[window_name]]
  
  # Identify the starting month
  start_month <- candidate_windows$start_month[
    match(window_name, candidate_windows$window)
  ]
  
  # Identify the relevant months
  relevant_months <- as.integer(
    format(month_starts, "%m")
  ) >= start_month
  
  # Calculate minimum monthly coverage
  min_monthly_coverage <- apply(
    monthly_household_coverage[
      current_coverage$LCLid,
      relevant_months,
      drop = FALSE
    ],
    1,
    min
  )
  
  # Select households satisfying all requirements
  selected_sample <- current_coverage[
    current_coverage$min_coverage >= overall_requirement &
      min_monthly_coverage >= monthly_requirement &
      current_coverage$Acorn_grouped %in%
      valid_acorn_groups,
  ]
  
  # Store the selected household information
  candidate_samples[[window_name]] <- selected_sample
  
  # Identify selected households by tariff group
  std_ids <- selected_sample$LCLid[
    selected_sample$stdorToU == "Std"
  ]
  
  tou_ids <- selected_sample$LCLid[
    selected_sample$stdorToU == "ToU"
  ]
  
  # Construct the expected calendar dates
  selected_dates <- c(
    seq(
      as.Date(sprintf("2012-%02d-01", start_month)),
      as.Date("2012-12-31"),
      by = "day"
    ),
    seq(
      as.Date(sprintf("2013-%02d-01", start_month)),
      as.Date("2013-12-31"),
      by = "day"
    )
  )
  
  # Identify complete records in the selected window
  date_index <- complete_dates %in% selected_dates
  
  # Identify complete records by tariff group
  std_index <- date_index &
    complete_daily$LCLid %in% std_ids
  
  tou_index <- date_index &
    complete_daily$LCLid %in% tou_ids
  
  # Count complete Std records for each calendar day
  std_daily_counts <- table(
    factor(
      complete_dates[std_index],
      levels = selected_dates
    )
  )
  
  # Count complete ToU records for each calendar day
  tou_daily_counts <- table(
    factor(
      complete_dates[tou_index],
      levels = selected_dates
    )
  )
  
  # Construct a daily coverage dataset
  daily_comparison <- data.frame(
    day = selected_dates,
    year = format(selected_dates, "%Y"),
    std_complete = as.numeric(std_daily_counts),
    tou_complete = as.numeric(tou_daily_counts)
  )
  
  # Calculate daily coverage percentages
  daily_comparison$std_coverage <-
    daily_comparison$std_complete /
    length(std_ids) * 100
  
  daily_comparison$tou_coverage <-
    daily_comparison$tou_complete /
    length(tou_ids) * 100
  
  # Calculate the difference in coverage
  # between tariff groups in percentage points
  daily_comparison$coverage_difference <-
    daily_comparison$tou_coverage -
    daily_comparison$std_coverage
  
  # Calculate the absolute coverage difference
  daily_comparison$absolute_difference <-
    abs(daily_comparison$coverage_difference)
  
  # Store daily coverage information
  daily_group_coverage[[window_name]] <-
    daily_comparison
  
  # Summarize daily coverage differences
  daily_group_summary[[window_name]] <- data.frame(
    window = window_name,
    n_std = length(std_ids),
    n_tou = length(tou_ids),
    
    mean_std_coverage =
      mean(daily_comparison$std_coverage),
    
    mean_tou_coverage =
      mean(daily_comparison$tou_coverage),
    
    mean_signed_difference =
      mean(daily_comparison$coverage_difference),
    
    mean_absolute_difference =
      mean(daily_comparison$absolute_difference),
    
    max_absolute_difference =
      max(daily_comparison$absolute_difference),
    
    days_difference_above_2 =
      sum(daily_comparison$absolute_difference > 2),
    
    days_difference_above_5 =
      sum(daily_comparison$absolute_difference > 5),
    
    days_difference_above_10 =
      sum(daily_comparison$absolute_difference > 10)
  )
}

# Combine summary results
daily_group_comparison <- do.call(
  rbind,
  daily_group_summary
)

print(daily_group_comparison)

# Inspect daily coverage separately by year
aggregate(
  cbind(
    std_coverage,
    tou_coverage,
    coverage_difference,
    absolute_difference
  ) ~ year,
  data = daily_group_coverage[["Jul-Dec"]],
  FUN = mean
)

# Identify the 15 dates with the largest coverage
# differences for the main candidate window
main_daily_coverage <- daily_group_coverage[["Jul-Dec"]]

head(
  main_daily_coverage[
    order(
      main_daily_coverage$absolute_difference,
      decreasing = TRUE
    ),
  ],
  15
)

# ------------------------------------------------------------
# D.2 Comparable calendar dates across years
# ------------------------------------------------------------
# Extract calendar dates without the year
complete_month_day <- format(
  complete_dates,
  "%m-%d"
)

# Initialize lists to store household-level results
common_date_results <- list()
common_date_summary <- list()

# Evaluate each candidate observation window
for (window_name in comparison_windows) {
  
  # Retrieve the candidate household sample
  selected_sample <- candidate_samples[[window_name]]
  
  selected_ids <- selected_sample$LCLid
  
  # Identify the starting month
  start_month <- candidate_windows$start_month[
    match(window_name, candidate_windows$window)
  ]
  
  # Construct the expected calendar dates
  calendar_days <- format(
    seq(
      as.Date(sprintf("2013-%02d-01", start_month)),
      as.Date("2013-12-31"),
      by = "day"
    ),
    "%m-%d"
  )
  
  # Select complete records for each year
  index_2012 <- complete_year == 2012 &
    complete_month >= start_month &
    complete_daily$LCLid %in% selected_ids
  
  index_2013 <- complete_year == 2013 &
    complete_month >= start_month &
    complete_daily$LCLid %in% selected_ids
  
  # Construct household-calendar day matrices
  calendar_2012 <- table(
    factor(
      complete_daily$LCLid[index_2012],
      levels = selected_ids
    ),
    factor(
      complete_month_day[index_2012],
      levels = calendar_days
    )
  )
  
  calendar_2013 <- table(
    factor(
      complete_daily$LCLid[index_2013],
      levels = selected_ids
    ),
    factor(
      complete_month_day[index_2013],
      levels = calendar_days
    )
  )
  
  # Identify calendar dates available in both years
  common_dates <- calendar_2012 > 0 &
    calendar_2013 > 0
  
  # Calculate the number of common dates per household
  selected_sample$n_common_days <- rowSums(
    common_dates
  )
  
  # Calculate common calendar-day coverage
  selected_sample$common_coverage <-
    selected_sample$n_common_days /
    length(calendar_days) * 100
  
  # Store household-level results
  common_date_results[[window_name]] <-
    selected_sample
  
  # Summarize common coverage by tariff group
  for (tariff in c("Std", "ToU")) {
    
    group_coverage <- selected_sample$common_coverage[
      selected_sample$stdorToU == tariff
    ]
    
    common_date_summary[[
      length(common_date_summary) + 1
    ]] <- data.frame(
      window = window_name,
      tariff = tariff,
      n_households = length(group_coverage),
      mean_common_coverage = mean(group_coverage),
      median_common_coverage = median(group_coverage),
      min_common_coverage = min(group_coverage),
      below_90 = sum(group_coverage < 90),
      below_95 = sum(group_coverage < 95),
      perfect_overlap = sum(group_coverage == 100)
    )
  }
}

# Combine and inspect the results
common_date_comparison <- do.call(
  rbind,
  common_date_summary
)

print(common_date_comparison)

# Inspect the distribution for the main candidate
summary(
  common_date_results[["Jul-Dec"]]$common_coverage
)

# Identify households with the lowest common coverage
main_common_dates <- common_date_results[["Jul-Dec"]]

head(
  main_common_dates[
    order(main_common_dates$common_coverage),
    c(
      "LCLid",
      "stdorToU",
      "Acorn_grouped",
      "coverage_2012",
      "coverage_2013",
      "n_common_days",
      "common_coverage"
    )
  ],
  10
)

# ------------------------------------------------------------
# D.3 Weekday and weekend representation
# ------------------------------------------------------------
# Initialize a list to store day-type results
day_type_results <- list()

# Evaluate each candidate observation window
for (window_name in comparison_windows) {
  
  # Retrieve daily coverage information
  current_daily <- daily_group_coverage[[window_name]]
  
  # Identify weekdays and weekends
  # ISO weekday numbers: Monday = 1, Sunday = 7
  current_daily$day_type <- ifelse(
    as.integer(format(current_daily$day, "%u")) <= 5,
    "Weekday",
    "Weekend"
  )
  
  # Retrieve the selected household sample
  selected_sample <- candidate_samples[[window_name]]
  
  # Evaluate each year separately
  for (year_value in c("2012", "2013")) {
    
    year_data <- current_daily[
      current_daily$year == year_value,
    ]
    
    # Evaluate each tariff group
    for (tariff in c("Std", "ToU")) {
      
      # Count selected households in the tariff group
      n_group <- sum(
        selected_sample$stdorToU == tariff
      )
      
      # Select the corresponding daily record counts
      group_counts <- if (tariff == "Std") {
        year_data$std_complete
      } else {
        year_data$tou_complete
      }
      
      # Evaluate weekdays and weekends separately
      for (type in c("Weekday", "Weekend")) {
        
        type_index <- year_data$day_type == type
        
        # Calculate expected and observed records
        expected_records <- sum(type_index) * n_group
        
        observed_records <- sum(
          group_counts[type_index]
        )
        
        # Calculate expected representation
        expected_share <- mean(type_index) * 100
        
        # Calculate observed representation
        observed_share <- observed_records /
          sum(group_counts) * 100
        
        # Store coverage and representation indicators
        day_type_results[[
          length(day_type_results) + 1
        ]] <- data.frame(
          window = window_name,
          year = year_value,
          tariff = tariff,
          day_type = type,
          expected_records = expected_records,
          observed_records = observed_records,
          
          coverage_pct = observed_records /
            expected_records * 100,
          
          expected_share_pct = expected_share,
          
          observed_share_pct = observed_share,
          
          representation_difference_pp =
            observed_share - expected_share
        )
      }
    }
  }
}

# Combine results into a single table
day_type_comparison <- do.call(
  rbind,
  day_type_results
)

# Inspect the complete comparison table
print(day_type_comparison)

# Focus on the main candidate observation window
day_type_comparison[
  day_type_comparison$window == "Jul-Dec",
]

# Findings:
# All candidate observation windows exhibit high
# and comparable daily coverage across tariff groups.
#
# For the July-December window, using a 95% overall
# coverage threshold and an 80% monthly threshold,
# mean daily coverage is:
# - 99.36% for Std households.
# - 99.39% for ToU households.
#
# The mean absolute daily coverage difference
# between tariff groups is 0.226 percentage points.
#
# No calendar day exhibits an absolute coverage
# difference greater than 2 percentage points
# in any of the three candidate windows.
#
# Daily coverage remains highly comparable between
# tariff groups when considering each year separately.
#
# Several dates with relatively large coverage
# differences correspond to previously identified
# potentially problematic recording dates.
#
# Comparable coverage across tariff groups does not
# necessarily exclude common recording problems.
#
# For the July-December window, mean common
# calendar-day coverage across households is 98.74%,
# with a median of 98.91%.
#
# A total of 736 households exhibit perfect
# calendar-day overlap between the two years.
#
# Only 22 households exhibit common calendar-day
# coverage below 95%.
#
# The absence of common coverage below 90% is
# consistent with the imposed minimum overall
# coverage requirement of 95% in each year.
#
# Weekday and weekend representation is highly
# consistent with the expected calendar composition.
#
# Across all candidate windows, absolute differences
# between expected and observed representation
# remain below 0.12 percentage points.
#
# These findings support the temporal comparability
# of the selected tariff groups.
#
# However, high temporal comparability does not
# establish the absence of selection bias or
# guarantee the parallel trends assumption.
#
# Matching calendar dates across years may be
# considered as an alternative robustness strategy.
#
# No additional exclusion criterion is imposed
# and no households are removed at this stage.

# ============================================================
# 5. HALF-HOURLY CONSUMPTION DATASET
# ============================================================
# The half-hourly dataset provides the original
# intraday consumption measurements required for
# functional data analysis and load-shifting analysis.

# ------------------------------------------------------------
# 5.1 Dataset organization and structure
# ------------------------------------------------------------

# ------------------------------------------------------------
# A. File organization
# ------------------------------------------------------------
# Define the half-hourly block directory
hhblock_dir <- file.path(
  data_dir,
  "hhblock_dataset"
)

# Verify that the directory exists
dir.exists(hhblock_dir)

# Identify all CSV files in the directory
hhblock_files <- list.files(
  path = hhblock_dir,
  pattern = "\\.csv$",
  full.names = TRUE
)

# Count the available files
length(hhblock_files)

# Inspect the first and last file names
head(basename(hhblock_files), 10)
tail(basename(hhblock_files), 10)

# Extract block identifiers from file names
block_numbers <- as.integer(
  sub(
    "^block_([0-9]+)\\.csv$",
    "\\1",
    basename(hhblock_files)
  )
)

# Check whether all block identifiers are valid
sum(is.na(block_numbers))

# Inspect the available block numbers
sort(block_numbers)

# Check for duplicated block identifiers
sum(duplicated(block_numbers))

# Check for missing block identifiers
setdiff(
  0:111,
  block_numbers
)

# Sort files according to their numerical block identifiers
hhblock_files <- hhblock_files[
  order(block_numbers)
]

# Sort block identifiers accordingly
block_numbers <- sort(block_numbers)

# Retrieve file sizes in bytes
hhblock_sizes <- file.info(hhblock_files)$size

# Convert file sizes to megabytes
hhblock_sizes_mb <- hhblock_sizes / 1024^2

# Create a file-level information dataset
hhblock_file_summary <- data.frame(
  block = block_numbers,
  file = basename(hhblock_files),
  size_mb = hhblock_sizes_mb
)

# Inspect file information
head(hhblock_file_summary, 10)
tail(hhblock_file_summary, 10)

# Summarize individual file sizes
summary(hhblock_file_summary$size_mb)

# Calculate total dataset size in megabytes
sum(hhblock_file_summary$size_mb)

# Calculate total dataset size in gigabytes
sum(hhblock_file_summary$size_mb) / 1024

# Check for empty files
sum(hhblock_sizes == 0)

# ------------------------------------------------------------
# B. Inspection of a representative block
# ------------------------------------------------------------
# Select the first half-hourly block
sample_block_file <- hhblock_files[1]

# Inspect the selected file
print(sample_block_file)

# Import the first block
sample_hhblock <- read.csv(
  sample_block_file,
  header = TRUE
)

# Inspect dataset dimensions
dim(sample_hhblock)

# Inspect variable names
names(sample_hhblock)

# Inspect variable types
str(sample_hhblock)

# Inspect the first observations
head(sample_hhblock, 3)

# Inspect the last observations
tail(sample_hhblock, 3)

# Inspect memory usage
format(
  object.size(sample_hhblock),
  units = "MB"
)

# Identify half-hourly consumption variables
hh_columns <- grep(
  "^hh_[0-9]+$",
  names(sample_hhblock),
  value = TRUE
)

# Count half-hourly variables
length(hh_columns)

# Inspect half-hourly variable names
print(hh_columns)

# Identify expected half-hourly variables
expected_hh_columns <- paste0(
  "hh_",
  0:47
)

# Check for missing half-hourly variables
setdiff(
  expected_hh_columns,
  hh_columns
)

# Check for unexpected half-hourly variables
setdiff(
  hh_columns,
  expected_hh_columns
)

# Check whether variables are correctly ordered
identical(
  hh_columns,
  expected_hh_columns
)

# Identify non-consumption variables
setdiff(
  names(sample_hhblock),
  hh_columns
)

# Inspect the classes of consumption variables
sapply(
  sample_hhblock[hh_columns],
  class
)

# Count numeric consumption variables
sum(
  sapply(
    sample_hhblock[hh_columns],
    is.numeric
  )
)

# ------------------------------------------------------------
# C. Household allocation across blocks
# ------------------------------------------------------------

# Inspect block identifiers in the household legend
head(household_legend$file, 20)

# Count unique block identifiers
length(unique(household_legend$file))

# Inspect all block identifiers
sort(unique(household_legend$file))

# Count households assigned to each block
households_per_block <- table(
  household_legend$file
)

# Inspect household counts by block
print(households_per_block)

# Summarize the number of households per block
summary(
  as.numeric(households_per_block)
)

# Check the total number of assigned households
sum(households_per_block)

# Identify the block name of the imported file
sample_block_name <- tools::file_path_sans_ext(
  basename(sample_block_file)
)

print(sample_block_name)

# Identify households assigned to the selected block
expected_block_ids <- household_legend$LCLid[
  household_legend$file == sample_block_name
]

# Count expected households
length(expected_block_ids)

# Identify households actually observed in the block
observed_block_ids <- unique(
  sample_hhblock$LCLid
)

# Count observed households
length(observed_block_ids)

# Identify expected households absent from the block
setdiff(
  expected_block_ids,
  observed_block_ids
)

# Identify observed households not assigned
# to the selected block
setdiff(
  observed_block_ids,
  expected_block_ids
)

# Check whether expected and observed identifiers match
setequal(
  expected_block_ids,
  observed_block_ids
)

# Findings:
# The half-hourly dataset consists of 112 CSV files,
# with block identifiers ranging from 0 to 111.
#
# All expected blocks are available, with no missing,
# duplicated or invalid block identifiers.
# No empty files are detected.
#
# The total dataset size is approximately 1.56 GiB,
# with an average block size of 14.23 MiB.
#
# Sequential block processing is adopted to limit
# memory usage.
#
# The first block contains 25,286 observations
# and 50 variables:
# - LCLid: household identifier.
# - day: observation date.
# - hh_0 to hh_47: half-hourly consumption values.
#
# All 48 expected consumption variables are present,
# correctly ordered and numeric.
#
# The wide-format structure is suitable for the
# construction of functional consumption profiles.
#
# According to the household legend, blocks 0 to 110
# contain 50 assigned households each, while the
# final block contains 16 households.
#
# This allocation accounts for all 5,566 households
# and explains the smaller size of the final block.
#
# For block_0, the observed household identifiers
# perfectly match those assigned in the legend.
#
# The consistency of variable structure and household
# allocation must still be verified across all blocks.
#
# The exact temporal convention of the half-hourly
# measurements remains to be verified.
#
# No observations are removed at this stage.

# ============================================================
# 5.2 Household identifiers, duplicates and missing measurements
# ============================================================

# ------------------------------------------------------------
# A. Sequential data quality assessment
# ------------------------------------------------------------
# Define the expected dataset structure
expected_columns <- c(
  "LCLid",
  "day",
  expected_hh_columns
)

# Initialize lists for block-level and daily results
block_quality_results <- vector(
  "list",
  length(hhblock_files)
)

hh_daily_results <- vector(
  "list",
  length(hhblock_files)
)

# Process one block at a time
for (b in seq_along(hhblock_files)) {
  
  # Identify the current block
  block_name <- tools::file_path_sans_ext(
    basename(hhblock_files[b])
  )
  
  # Display processing progress
  message(
    "Processing ", block_name,
    " (", b, "/", length(hhblock_files), ")"
  )
  
  # Import the current block
  current_block <- read.csv(
    hhblock_files[b],
    header = TRUE
  )
  
  # Verify the expected column structure
  correct_structure <- identical(
    names(current_block),
    expected_columns
  )
  
  # Stop if the expected structure is not found
  if (!correct_structure) {
    stop("Unexpected column structure in ", block_name)
  }
  
  # Verify that consumption variables are numeric
  numeric_columns <- all(
    sapply(
      current_block[expected_hh_columns],
      is.numeric
    )
  )
  
  # Stop if non-numeric consumption columns are found
  if (!numeric_columns) {
    stop("Non-numeric consumption data in ", block_name)
  }
  
  # Identify expected household identifiers
  expected_ids <- household_legend$LCLid[
    household_legend$file == block_name
  ]
  
  # Identify observed household identifiers
  observed_ids <- unique(current_block$LCLid)
  
  # Check for missing or empty household identifiers
  invalid_ids <- is.na(current_block$LCLid) |
    trimws(current_block$LCLid) == ""
  
  # Convert observation dates
  current_dates <- as.Date(
    current_block$day,
    format = "%Y-%m-%d"
  )
  
  # Identify missing or invalid dates
  invalid_dates <- is.na(current_dates)
  
  # Identify duplicated household-day combinations
  duplicate_days <- duplicated(
    current_block[, c("LCLid", "day")]
  )
  
  # Convert consumption columns into a numeric matrix
  hh_matrix <- as.matrix(
    current_block[expected_hh_columns]
  )
  
  # Count available finite measurements per day
  available_measurements <- rowSums(
    is.finite(hh_matrix)
  )
  
  # Count missing measurements per day
  missing_measurements <- rowSums(
    is.na(hh_matrix)
  )
  
  # Count infinite measurements per day
  infinite_measurements <- rowSums(
    is.infinite(hh_matrix)
  )
  
  # Count negative measurements per day
  negative_measurements <- rowSums(
    hh_matrix < 0,
    na.rm = TRUE
  )
  
  # Count zero measurements per day
  zero_measurements <- rowSums(
    hh_matrix == 0,
    na.rm = TRUE
  )
  
  # Identify complete daily profiles
  complete_profiles <- available_measurements == 48
  
  # Identify complete zero-consumption days
  complete_zero_days <- complete_profiles &
    zero_measurements == 48
  
  # Calculate daily consumption totals
  hh_daily_sum <- rowSums(
    hh_matrix,
    na.rm = TRUE
  )
  
  # Assign NA when no finite measurements are available
  # or infinite measurements are present
  hh_daily_sum[
    available_measurements == 0 |
      infinite_measurements > 0
  ] <- NA_real_
  
  # Store compact household-day quality information
  hh_daily_results[[b]] <- data.frame(
    LCLid = current_block$LCLid,
    day = current_dates,
    block = block_name,
    hh_count = available_measurements,
    hh_missing = missing_measurements,
    hh_infinite = infinite_measurements,
    hh_negative = negative_measurements,
    hh_zero = zero_measurements,
    hh_sum = hh_daily_sum,
    hh_complete = complete_profiles,
    hh_complete_zero = complete_zero_days
  )
  
  # Store block-level quality indicators
  block_quality_results[[b]] <- data.frame(
    block = block_name,
    n_rows = nrow(current_block),
    n_columns = ncol(current_block),
    correct_structure = correct_structure,
    numeric_columns = numeric_columns,
    expected_households = length(expected_ids),
    observed_households = length(observed_ids),
    missing_households = length(
      setdiff(expected_ids, observed_ids)
    ),
    unexpected_households = length(
      setdiff(observed_ids, expected_ids)
    ),
    invalid_ids = sum(invalid_ids),
    invalid_dates = sum(invalid_dates),
    duplicated_days = sum(duplicate_days),
    missing_measurements = sum(missing_measurements),
    infinite_measurements = sum(infinite_measurements),
    negative_measurements = sum(negative_measurements),
    zero_measurements = sum(zero_measurements),
    complete_days = sum(complete_profiles),
    incomplete_days = sum(
      available_measurements > 0 &
        available_measurements < 48
    ),
    empty_days = sum(available_measurements == 0),
    complete_zero_days = sum(complete_zero_days),
    max_halfhour = max(
      hh_matrix[is.finite(hh_matrix)],
      na.rm = TRUE
    ),
    max_complete_daily_sum = max(
      hh_daily_sum[complete_profiles],
      na.rm = TRUE
    )
  )
  
  # Release the original block and consumption matrix
  rm(current_block, hh_matrix)
}

# Combine block-level quality results
hh_block_quality <- do.call(
  rbind,
  block_quality_results
)

# Combine household-day quality results
hh_daily_quality <- do.call(
  rbind,
  hh_daily_results
)

# Release temporary lists
rm(block_quality_results, hh_daily_results)

# Trigger garbage collection
gc()

# ------------------------------------------------------------
# B. Inspection of quality results
# ------------------------------------------------------------
# Inspect the dimensions of the resulting datasets
dim(hh_block_quality)
dim(hh_daily_quality)

# Inspect the first block-level results
head(hh_block_quality)

# Inspect the first household-day results
head(hh_daily_quality)

# Verify structural consistency across all blocks
table(hh_block_quality$correct_structure)
table(hh_block_quality$numeric_columns)

# Summarize additive quality indicators
quality_columns <- c(
  "n_rows",
  "expected_households",
  "observed_households",
  "missing_households",
  "unexpected_households",
  "invalid_ids",
  "invalid_dates",
  "duplicated_days",
  "missing_measurements",
  "infinite_measurements",
  "negative_measurements",
  "zero_measurements",
  "complete_days",
  "incomplete_days",
  "empty_days",
  "complete_zero_days"
)

colSums(
  hh_block_quality[quality_columns]
)

# Count unique households across all blocks
length(unique(hh_daily_quality$LCLid))

# Check correspondence with the household legend
setdiff(
  household_legend$LCLid,
  unique(hh_daily_quality$LCLid)
)

setdiff(
  unique(hh_daily_quality$LCLid),
  household_legend$LCLid
)

# Check duplicated household-day combinations
# across the entire dataset
sum(
  duplicated(
    hh_daily_quality[, c("LCLid", "day")]
  )
)

# Inspect the distribution of available measurements
table(hh_daily_quality$hh_count)

# Calculate the percentage of complete profiles
mean(hh_daily_quality$hh_complete) * 100

# Inspect the overall temporal coverage
range(
  hh_daily_quality$day,
  na.rm = TRUE
)

# Inspect maximum consumption values
summary(hh_block_quality$max_halfhour)
summary(hh_block_quality$max_complete_daily_sum)

# Identify blocks with the highest half-hourly values
head(
  hh_block_quality[
    order(
      hh_block_quality$max_halfhour,
      decreasing = TRUE
    ),
    c("block", "max_halfhour", "max_complete_daily_sum")
  ],
  10
)

# Inspect memory usage of the compact daily dataset
format(
  object.size(hh_daily_quality),
  units = "MB"
)

# Findings:
# All 112 half-hourly blocks were successfully processed.
#
# All blocks exhibit the expected column structure,
# with 48 numeric half-hourly consumption variables.
#
# The dataset contains 3,469,352 household-day records
# belonging to 5,560 distinct households.
#
# Six households listed in the household legend
# are absent from the half-hourly dataset.
#
# No unexpected household identifiers, invalid IDs,
# invalid dates or duplicated household-day records
# are detected.
#
# A total of 3,463,866 daily profiles contain
# 48 finite half-hourly measurements.
#
# The remaining 5,486 profiles contain exactly
# 47 available measurements and one missing value.
#
# Complete profiles account for 99.84% of all
# half-hourly household-day records.
#
# Interestingly, the total number of half-hourly
# records exactly matches the number of daily records
# with energy_count equal to 48.
#
# This suggests that the half-hourly dataset may
# have been constructed using a preliminary daily
# completeness criterion.
#
# However, the presence of 5,486 incomplete profiles
# indicates that energy_count equal to 48 does not
# necessarily guarantee a complete half-hourly profile.
#
# The exact correspondence between household-day
# records must be verified before drawing conclusions.
#
# No negative or infinite consumption measurements
# are detected.
#
# The dataset contains 1,986,614 individual zero
# measurements and 14,853 complete zero-consumption days.
#
# The maximum half-hourly consumption is 10.761 kWh,
# while the maximum complete daily consumption
# is 332.556 kWh.
#
# Both maximum values are consistent with those
# previously identified in the daily dataset.
#
# The systematic occurrence of profiles containing
# exactly 47 measurements requires further investigation.
#
# Sequential block processing successfully limits
# memory usage and produces a compact daily
# quality assessment dataset.
#
# No observations or households are removed
# at this stage.

# ============================================================
# 5.3 Negative, zero and extreme consumption values
# ============================================================

# ------------------------------------------------------------
# A. Distribution of zero measurements within daily profiles
# ------------------------------------------------------------
# Identify complete daily profiles
hh_complete_index <- hh_daily_quality$hh_complete

# Count the number of complete profiles
sum(hh_complete_index)

# Inspect the number of zero measurements
# within complete daily profiles
table(
  hh_daily_quality$hh_zero[hh_complete_index]
)

# Summarize the number of zero measurements
summary(
  hh_daily_quality$hh_zero[hh_complete_index]
)

# Count complete profiles without zero measurements
sum(
  hh_complete_index &
    hh_daily_quality$hh_zero == 0
)

# Count complete profiles with both zero
# and positive consumption measurements
sum(
  hh_complete_index &
    hh_daily_quality$hh_zero > 0 &
    hh_daily_quality$hh_zero < 48
)

# Count complete profiles with at least
# half of the measurements equal to zero
sum(
  hh_complete_index &
    hh_daily_quality$hh_zero >= 24
)

# Count completely zero profiles
sum(hh_daily_quality$hh_complete_zero)

# Define categories according to the number
# of zero measurements within complete profiles
zero_profile_categories <- cut(
  hh_daily_quality$hh_zero[hh_complete_index],
  breaks = c(-1, 0, 12, 24, 36, 47, 48),
  labels = c(
    "No zeros",
    "1-12 zeros",
    "13-24 zeros",
    "25-36 zeros",
    "37-47 zeros",
    "48 zeros"
  )
)

# Calculate frequencies and percentages
zero_profile_distribution <- table(
  zero_profile_categories
)

print(zero_profile_distribution)

round(
  prop.table(zero_profile_distribution) * 100,
  4
)

# Calculate the overall percentage of zero
# measurements among available measurements
sum(hh_daily_quality$hh_zero) /
  sum(hh_daily_quality$hh_count) * 100

# Count households with complete zero-consumption days
length(
  unique(
    hh_daily_quality$LCLid[
      hh_daily_quality$hh_complete_zero
    ]
  )
)

# ------------------------------------------------------------
# B. Distribution of daily consumption
# ------------------------------------------------------------
# Extract daily consumption totals from
# complete half-hourly profiles
hh_complete_sums <- hh_daily_quality$hh_sum[
  hh_complete_index
]

# Summarize complete daily consumption
summary(hh_complete_sums)

# Define the same quantiles used in Section 3.5 C
consumption_probs <- c(
  0.50,
  0.75,
  0.90,
  0.95,
  0.99,
  0.999,
  1
)

# Calculate quantiles from complete half-hourly profiles
hh_consumption_quantiles <- quantile(
  hh_complete_sums,
  probs = consumption_probs,
  na.rm = TRUE
)

# Calculate corresponding quantiles from the daily dataset
daily_consumption_quantiles <- quantile(
  complete_daily$energy_sum,
  probs = consumption_probs,
  na.rm = TRUE
)

# Compare consumption distributions
consumption_quantile_comparison <- data.frame(
  quantile = consumption_probs,
  daily_dataset = as.numeric(
    daily_consumption_quantiles
  ),
  halfhourly_dataset = as.numeric(
    hh_consumption_quantiles
  )
)

# Calculate differences between quantiles
consumption_quantile_comparison$difference <-
  consumption_quantile_comparison$halfhourly_dataset -
  consumption_quantile_comparison$daily_dataset

# Inspect the comparison
print(consumption_quantile_comparison)

# Compare average daily consumption
mean(complete_daily$energy_sum, na.rm = TRUE)
mean(hh_complete_sums, na.rm = TRUE)

# Compare median daily consumption
median(complete_daily$energy_sum, na.rm = TRUE)
median(hh_complete_sums, na.rm = TRUE)

# ------------------------------------------------------------
# C. Identification of extreme daily consumption profiles
# ------------------------------------------------------------
# Identify indices of complete half-hourly profiles
complete_hh_rows <- which(hh_complete_index)

# Identify the 20 highest complete daily consumption values
highest_hh_rows <- head(
  complete_hh_rows[
    order(
      hh_daily_quality$hh_sum[complete_hh_rows],
      decreasing = TRUE
    )
  ],
  20
)

# Extract the corresponding household-day information
highest_hh_consumption <- hh_daily_quality[
  highest_hh_rows,
  c(
    "LCLid",
    "day",
    "block",
    "hh_count",
    "hh_zero",
    "hh_sum"
  )
]

# Inspect the highest consumption records
print(highest_hh_consumption)

# Count distinct households among the top 20 records
length(unique(highest_hh_consumption$LCLid))

# Count extreme records by household
table(highest_hh_consumption$LCLid)

# Identify households from both extreme consumption analyses
extreme_daily_ids <- unique(
  highest_consumption$LCLid
)

extreme_hh_ids <- unique(
  highest_hh_consumption$LCLid
)

# Compare extreme household identifiers
setequal(
  extreme_daily_ids,
  extreme_hh_ids
)

# Construct household-day identifiers for the top 20 records
extreme_daily_keys <- paste(
  highest_consumption$LCLid,
  highest_consumption$day,
  sep = "_"
)

extreme_hh_keys <- paste(
  highest_hh_consumption$LCLid,
  highest_hh_consumption$day,
  sep = "_"
)

# Check whether the same household-day records
# appear among the 20 highest consumption values
setequal(
  extreme_daily_keys,
  extreme_hh_keys
)

# Identify any differences between the two sets
setdiff(
  extreme_daily_keys,
  extreme_hh_keys
)

setdiff(
  extreme_hh_keys,
  extreme_daily_keys
)

# Inspect socioeconomic and tariff information
household_legend[
  household_legend$LCLid %in% extreme_hh_ids,
  c(
    "LCLid",
    "stdorToU",
    "Acorn",
    "Acorn_grouped",
    "file"
  )
]

# ------------------------------------------------------------
# D. Preliminary investigation of incomplete profiles
# ------------------------------------------------------------
# Extract incomplete half-hourly profiles
hh_incomplete_profiles <- hh_daily_quality[
  !hh_daily_quality$hh_complete,
]

# Count incomplete profiles by calendar date
hh_incomplete_by_date <- sort(
  table(hh_incomplete_profiles$day),
  decreasing = TRUE
)

# Count distinct dates with incomplete profiles
length(hh_incomplete_by_date)

# Inspect the most affected dates
head(hh_incomplete_by_date, 20)

# Calculate the percentage of incomplete profiles
# associated with the most affected date
max(hh_incomplete_by_date) /
  nrow(hh_incomplete_profiles) * 100

# Count distinct affected households
length(unique(hh_incomplete_profiles$LCLid))

# Count incomplete profiles per household
hh_incomplete_by_household <- table(
  hh_incomplete_profiles$LCLid
)

# Inspect the distribution across households
summary(
  as.numeric(hh_incomplete_by_household)
)

table(
  as.numeric(hh_incomplete_by_household)
)

# Inspect the annual distribution
table(
  format(hh_incomplete_profiles$day, "%Y")
)

# Count incomplete profiles with all available
# consumption measurements equal to zero
sum(
  hh_incomplete_profiles$hh_zero ==
    hh_incomplete_profiles$hh_count
)

# Findings:
# Among the 3,463,866 complete half-hourly profiles,
# 95.68% contain no zero consumption measurements.
#
# A total of 134,883 complete profiles contain both
# zero and positive consumption measurements.
#
# A total of 27,884 complete profiles contain at least
# 24 zero measurements, including completely zero days.
#
# There are 14,853 completely zero profiles,
# accounting for 0.43% of complete daily profiles.
#
# These profiles belong to 225 distinct households,
# consistently with the previous daily dataset analysis.
#
# Zero measurements account for approximately 1.19%
# of all available half-hourly measurements.
#
# The presence of individual zero measurements does
# not necessarily indicate a recording problem.
#
# Daily consumption distributions are highly similar
# across the daily and half-hourly datasets.
#
# Mean daily consumption is 10.16473 kWh in the
# daily dataset and 10.16190 kWh among complete
# half-hourly profiles.
#
# Differences between the corresponding consumption
# quantiles are negligible in magnitude.
#
# The 20 highest daily consumption records correspond
# to exactly the same household-day combinations
# previously identified in the daily dataset.
#
# All extreme records belong to three Std households
# classified within the Affluent ACORN group.
#
# These observations represent potential magnitude
# outliers but are not automatically excluded.
#
# The 5,486 incomplete half-hourly profiles are
# concentrated across only five calendar dates.
#
# In particular, 5,460 incomplete profiles occur
# on December 18, 2012, accounting for 99.53%
# of all incomplete profiles.
#
# Each of the 5,486 affected households exhibits
# exactly one incomplete half-hourly profile.
#
# The concentration of incomplete profiles suggests
# a systematic recording or data processing anomaly.
#
# The main affected date does not correspond to
# a daylight saving time transition.
#
# A total of 24 incomplete profiles contain only
# zero values among their available measurements.
#
# This number matches the difference between the
# complete zero-consumption day counts obtained
# from the two datasets.
#
# Exact household-day correspondence and the nature
# of the missing measurements require further checks.
#
# No observations or households are removed
# at this stage.

# ============================================================
# 5.4 Consistency with the daily consumption dataset
# ============================================================

# ------------------------------------------------------------
# A. Household-day correspondence
# ------------------------------------------------------------
# Construct unique household-day identifiers
daily_complete_keys <- paste(
  complete_daily$LCLid,
  complete_daily$day,
  sep = "_"
)

hh_quality_keys <- paste(
  hh_daily_quality$LCLid,
  hh_daily_quality$day,
  sep = "_"
)

# Check the number of records in both datasets
length(daily_complete_keys)
length(hh_quality_keys)

# Verify the uniqueness of household-day identifiers
sum(duplicated(daily_complete_keys))
sum(duplicated(hh_quality_keys))

# Identify daily records absent from the half-hourly dataset
daily_only_keys <- setdiff(
  daily_complete_keys,
  hh_quality_keys
)

# Identify half-hourly records absent from the complete
# daily dataset
hh_only_keys <- setdiff(
  hh_quality_keys,
  daily_complete_keys
)

# Count unmatched records
length(daily_only_keys)
length(hh_only_keys)

# Inspect examples of unmatched records, if present
head(daily_only_keys, 10)
head(hh_only_keys, 10)

# Check exact correspondence between household-day sets
setequal(
  daily_complete_keys,
  hh_quality_keys
)

# Match each half-hourly record to its corresponding
# complete daily record
daily_match_index <- match(
  hh_quality_keys,
  daily_complete_keys
)

# Count unmatched half-hourly records
sum(is.na(daily_match_index))

# Identify successfully matched records
matched_index <- !is.na(daily_match_index)

# Calculate the percentage of matched records
mean(matched_index) * 100

# ------------------------------------------------------------
# B. Measurement count consistency
# ------------------------------------------------------------
# Retrieve the corresponding daily measurement counts
matched_daily_counts <- complete_daily$energy_count[
  daily_match_index
]

# Compare measurement counts across datasets
table(
  Daily = matched_daily_counts,
  Halfhourly = hh_daily_quality$hh_count,
  useNA = "ifany"
)

# Calculate differences in measurement counts
count_difference <- matched_daily_counts -
  hh_daily_quality$hh_count

# Inspect the distribution of count differences
table(
  count_difference,
  useNA = "ifany"
)

# Count matched records with inconsistent counts
sum(
  matched_index & count_difference != 0,
  na.rm = TRUE
)

# Count complete half-hourly profiles with
# inconsistent measurement counts
sum(
  matched_index &
    hh_daily_quality$hh_complete &
    count_difference != 0,
  na.rm = TRUE
)

# Count incomplete half-hourly profiles with
# inconsistent measurement counts
sum(
  matched_index &
    !hh_daily_quality$hh_complete &
    count_difference != 0,
  na.rm = TRUE
)

# ------------------------------------------------------------
# C. Daily consumption consistency
# ------------------------------------------------------------
# Retrieve corresponding daily consumption totals
matched_daily_sums <- complete_daily$energy_sum[
  daily_match_index
]

# Calculate signed consumption differences
hh_sum_difference <- matched_daily_sums -
  hh_daily_quality$hh_sum

# Calculate absolute consumption differences
hh_absolute_difference <- abs(
  hh_sum_difference
)

# Define a numerical tolerance for floating-point errors
comparison_tolerance <- 1e-6

# Identify matched complete and incomplete profiles
matched_complete <- matched_index &
  hh_daily_quality$hh_complete

matched_incomplete <- matched_index &
  !hh_daily_quality$hh_complete

# Count missing consumption differences
sum(
  matched_index & is.na(hh_sum_difference)
)

# Summarize consumption differences for complete profiles
summary(
  hh_sum_difference[matched_complete]
)

# Summarize absolute differences for complete profiles
summary(
  hh_absolute_difference[matched_complete]
)

# Count complete profiles with differences
# exceeding the numerical tolerance
sum(
  matched_complete &
    hh_absolute_difference > comparison_tolerance,
  na.rm = TRUE
)

# Calculate the maximum absolute difference
# among complete profiles
max(
  hh_absolute_difference[matched_complete],
  na.rm = TRUE
)

# Summarize consumption differences for incomplete profiles
summary(
  hh_sum_difference[matched_incomplete]
)

# Calculate quantiles of incomplete-profile differences
quantile(
  hh_sum_difference[matched_incomplete],
  probs = c(0, 0.25, 0.50, 0.75, 0.95, 0.99, 1),
  na.rm = TRUE
)

# Classify differences among incomplete profiles
incomplete_sum_differences <- hh_sum_difference[
  matched_incomplete
]

# Count approximately zero differences
sum(
  abs(incomplete_sum_differences) <=
    comparison_tolerance,
  na.rm = TRUE
)

# Count positive differences
sum(
  incomplete_sum_differences > comparison_tolerance,
  na.rm = TRUE
)

# Count negative differences
sum(
  incomplete_sum_differences < -comparison_tolerance,
  na.rm = TRUE
)

# Construct a compact comparison dataset
# for incomplete half-hourly profiles
incomplete_consumption_comparison <- data.frame(
  LCLid = hh_daily_quality$LCLid[matched_incomplete],
  day = hh_daily_quality$day[matched_incomplete],
  block = hh_daily_quality$block[matched_incomplete],
  daily_count = matched_daily_counts[matched_incomplete],
  hh_count = hh_daily_quality$hh_count[matched_incomplete],
  daily_sum = matched_daily_sums[matched_incomplete],
  hh_sum = hh_daily_quality$hh_sum[matched_incomplete],
  difference = incomplete_sum_differences
)

# Inspect the first incomplete-profile comparisons
head(incomplete_consumption_comparison, 10)

# Identify the largest absolute differences
head(
  incomplete_consumption_comparison[
    order(
      abs(incomplete_consumption_comparison$difference),
      decreasing = TRUE
    ),
  ],
  10
)

# Summarize consumption differences by affected date
aggregate(
  difference ~ day,
  data = incomplete_consumption_comparison,
  FUN = function(x) {
    c(
      n = length(x),
      mean = mean(x),
      median = median(x),
      min = min(x),
      max = max(x)
    )
  }
)

# Identify inconsistent complete profiles, if present
inconsistent_complete_rows <- which(
  matched_complete &
    hh_absolute_difference > comparison_tolerance
)

# Inspect examples without printing the entire dataset
example_rows <- head(inconsistent_complete_rows, 10)

data.frame(
  LCLid = hh_daily_quality$LCLid[example_rows],
  day = hh_daily_quality$day[example_rows],
  daily_sum = matched_daily_sums[example_rows],
  hh_sum = hh_daily_quality$hh_sum[example_rows],
  difference = hh_sum_difference[example_rows]
)

# ------------------------------------------------------------
# D. Missing households and zero-consumption days
# ------------------------------------------------------------
# Identify households without complete daily records
no_complete_daily_ids <- setdiff(
  household_legend$LCLid,
  unique(complete_daily$LCLid)
)

# Identify households absent from the half-hourly dataset
missing_hh_ids <- setdiff(
  household_legend$LCLid,
  unique(hh_daily_quality$LCLid)
)

# Inspect the two sets of household identifiers
print(no_complete_daily_ids)
print(missing_hh_ids)

# Compare the two sets
setequal(
  no_complete_daily_ids,
  missing_hh_ids
)

# Identify any differences between the sets
setdiff(
  no_complete_daily_ids,
  missing_hh_ids
)

setdiff(
  missing_hh_ids,
  no_complete_daily_ids
)

# Inspect tariff and socioeconomic information
# for households absent from the half-hourly dataset
household_legend[
  household_legend$LCLid %in% missing_hh_ids,
  c("LCLid", "stdorToU", "Acorn", "Acorn_grouped", "file")
]

# Identify complete zero-consumption days
# according to the daily dataset
daily_zero_keys <- daily_complete_keys[
  which(complete_daily$energy_sum == 0)
]

# Identify complete zero-consumption profiles
# according to the half-hourly dataset
hh_zero_keys <- hh_quality_keys[
  hh_daily_quality$hh_complete_zero
]

# Count zero-consumption records in each dataset
length(daily_zero_keys)
length(hh_zero_keys)

# Identify zero-consumption days present only
# in the daily dataset
daily_only_zero_keys <- setdiff(
  daily_zero_keys,
  hh_zero_keys
)

# Identify zero-consumption days present only
# in the half-hourly dataset
hh_only_zero_keys <- setdiff(
  hh_zero_keys,
  daily_zero_keys
)

# Count discrepancies
length(daily_only_zero_keys)
length(hh_only_zero_keys)

# Identify incomplete profiles with all available
# measurements equal to zero
incomplete_zero_index <-
  !hh_daily_quality$hh_complete &
  hh_daily_quality$hh_count > 0 &
  hh_daily_quality$hh_zero == hh_daily_quality$hh_count

# Construct the corresponding household-day identifiers
incomplete_zero_keys <- hh_quality_keys[
  incomplete_zero_index
]

# Check whether incomplete zero profiles explain
# the difference between the two zero-day counts
setequal(
  daily_only_zero_keys,
  incomplete_zero_keys
)

# Inspect the corresponding observations
hh_daily_quality[
  incomplete_zero_index,
  c("LCLid", "day", "block", "hh_count", "hh_zero", "hh_sum")
]

# Inspect corresponding consumption totals
data.frame(
  LCLid = hh_daily_quality$LCLid[incomplete_zero_index],
  day = hh_daily_quality$day[incomplete_zero_index],
  daily_sum = matched_daily_sums[incomplete_zero_index],
  hh_sum = hh_daily_quality$hh_sum[incomplete_zero_index],
  difference = hh_sum_difference[incomplete_zero_index]
)

# Findings:
# The complete daily dataset and the half-hourly
# dataset contain exactly the same 3,469,352
# household-day combinations.
#
# No duplicated or unmatched household-day keys
# are detected in either dataset.
#
# The half-hourly dataset therefore corresponds
# exactly to the subset of daily records with
# energy_count equal to 48.
#
# Measurement counts are consistent for all
# 3,463,866 complete half-hourly profiles.
#
# The remaining 5,486 profiles contain one fewer
# measurement than reported in the daily dataset.
#
# For all complete half-hourly profiles, reconstructed
# daily consumption totals agree with the corresponding
# daily dataset totals within numerical precision.
#
# The maximum absolute difference is approximately
# 5.68e-14 kWh.
#
# No complete profiles exhibit differences exceeding
# the numerical tolerance of 1e-6 kWh.
#
# Among incomplete profiles, 5,416 exhibit positive
# differences between daily and half-hourly totals,
# while 70 exhibit approximately zero differences.
#
# No negative differences exceeding the numerical
# tolerance are detected.
#
# The mean consumption difference is 0.2314 kWh,
# the median is 0.129 kWh and the maximum is 3.194 kWh.
#
# These findings are consistent with the hypothesis
# that one consumption measurement is not represented
# in each incomplete half-hourly profile.
#
# A potential reconstruction strategy consists of
# recovering the missing measurement as the difference
# between the reported daily consumption total and
# the sum of available half-hourly measurements.
#
# This reconstruction requires validation of the
# temporal alignment and the underlying measurements.
#
# The six households absent from the half-hourly
# dataset correspond exactly to those without any
# daily records with energy_count equal to 48.
#
# These households consist of five Std households
# and one ToU household.
#
# The difference of 24 complete zero-consumption
# days between the two datasets is fully explained
# by incomplete half-hourly profiles.
#
# All 24 profiles occur on December 18, 2012,
# and have zero consumption totals in both datasets.
#
# Overall, the two datasets exhibit strong consistency
# in household-day identifiers and consumption totals.
#
# No observations are removed and no missing
# measurements are reconstructed at this stage.

# ============================================================
# 5.5 Temporal alignment and daylight saving time
# ============================================================

# ------------------------------------------------------------
# A. Identification of daylight saving time transitions
# ------------------------------------------------------------
# Define UK daylight saving time transition dates
# within the observation period
dst_transitions <- data.frame(
  day = as.Date(c(
    "2012-03-25",
    "2012-10-28",
    "2013-03-31",
    "2013-10-27"
  )),
  transition = c(
    "Spring",
    "Autumn",
    "Spring",
    "Autumn"
  ),
  expected_local_intervals = c(
    46, 50, 46, 50
  )
)

# Inspect transition dates
print(dst_transitions)

# Define diagnostic windows around each transition
dst_windows <- do.call(
  rbind,
  lapply(
    seq_len(nrow(dst_transitions)),
    function(i) {
      data.frame(
        transition_date = dst_transitions$day[i],
        transition = dst_transitions$transition[i],
        day = dst_transitions$day[i] + (-2:2),
        relative_day = -2:2
      )
    }
  )
)

# Inspect diagnostic windows
print(dst_windows)

# ------------------------------------------------------------
# B. Measurement counts around DST transitions
# ------------------------------------------------------------
# Identify daily records within diagnostic windows
dst_daily_index <- daily_dates %in% dst_windows$day

# Extract relevant daily records
dst_daily_records <- daily_consumption[
  dst_daily_index,
  c("LCLid", "day", "energy_count", "energy_sum")
]

# Convert dates to Date format
dst_daily_records$day <- as.Date(
  dst_daily_records$day
)

# Inspect the distribution of measurement counts
# around each transition
dst_count_distribution <- table(
  dst_daily_records$day,
  dst_daily_records$energy_count
)

print(dst_count_distribution)

# Inspect measurement counts on transition dates only
table(
  dst_daily_records$day[
    dst_daily_records$day %in% dst_transitions$day
  ],
  dst_daily_records$energy_count[
    dst_daily_records$day %in% dst_transitions$day
  ]
)

# Retrieve daily coverage indicators
dst_daily_coverage <- daily_coverage[
  daily_coverage$day %in% dst_windows$day,
  c(
    "day",
    "observed_households",
    "complete_households",
    "incomplete_households",
    "completeness_pct"
  )
]

# Inspect daily coverage around transition dates
print(dst_daily_coverage)

# Compare measurement counts on transition dates
# with those on neighboring dates
dst_daily_summary <- do.call(
  rbind,
  lapply(
    seq_len(nrow(dst_windows)),
    function(i) {
      
      current_day <- dst_windows$day[i]
      
      current_counts <- dst_daily_records$energy_count[
        dst_daily_records$day == current_day
      ]
      
      data.frame(
        transition_date = dst_windows$transition_date[i],
        transition = dst_windows$transition[i],
        day = current_day,
        relative_day = dst_windows$relative_day[i],
        n_households = length(current_counts),
        count_46 = sum(current_counts == 46),
        count_47 = sum(current_counts == 47),
        count_48 = sum(current_counts == 48),
        count_50 = sum(current_counts == 50),
        other_counts = sum(
          !current_counts %in% c(46, 47, 48, 50)
        ),
        complete_pct = if (length(current_counts) > 0) {
          mean(current_counts == 48) * 100
        } else {
          NA_real_
        }
      )
    }
  )
)

# Inspect the resulting comparison
print(dst_daily_summary)

# ------------------------------------------------------------
# C. Half-hourly profile availability during DST transitions
# ------------------------------------------------------------
# Identify half-hourly records within diagnostic windows
dst_hh_index <- hh_daily_quality$day %in%
  dst_windows$day

# Extract relevant half-hourly quality records
dst_hh_records <- hh_daily_quality[
  dst_hh_index,
  c("LCLid", "day", "hh_count", "hh_complete", "hh_sum")
]

# Inspect available half-hourly measurement counts
table(
  dst_hh_records$day,
  dst_hh_records$hh_count
)

# Summarize half-hourly availability by date
dst_hh_summary <- do.call(
  rbind,
  lapply(
    seq_len(nrow(dst_windows)),
    function(i) {
      
      current_day <- dst_windows$day[i]
      
      current_records <- dst_hh_records[
        dst_hh_records$day == current_day,
      ]
      
      data.frame(
        day = current_day,
        hh_records = nrow(current_records),
        hh_complete = sum(current_records$hh_complete),
        hh_incomplete = sum(!current_records$hh_complete)
      )
    }
  )
)

# Combine daily and half-hourly diagnostic summaries
dst_dataset_comparison <- merge(
  dst_daily_summary,
  dst_hh_summary,
  by = "day",
  sort = TRUE
)

# Calculate half-hourly availability relative
# to all observed daily records
dst_dataset_comparison$hh_availability_pct <-
  dst_dataset_comparison$hh_records /
  dst_dataset_comparison$n_households * 100

# Inspect the complete diagnostic comparison
print(dst_dataset_comparison)

# Inspect transition dates only
dst_dataset_comparison[
  dst_dataset_comparison$relative_day == 0,
]

# Verify whether daily records classified as complete
# are represented in the half-hourly dataset
sum(
  dst_dataset_comparison$count_48 !=
    dst_dataset_comparison$hh_records
)

# Check whether previously identified incomplete
# half-hourly profiles occur on DST transition dates
sum(
  hh_incomplete_profiles$day %in%
    dst_transitions$day
)

# ------------------------------------------------------------
# D. Implications for candidate observation windows
# ------------------------------------------------------------
# Identify DST transitions within each candidate window
dst_window_comparison <- do.call(
  rbind,
  lapply(
    seq_len(nrow(candidate_windows)),
    function(i) {
      
      current_start_month <- candidate_windows$start_month[i]
      
      transition_month <- as.integer(
        format(dst_transitions$day, "%m")
      )
      
      transition_year <- format(
        dst_transitions$day,
        "%Y"
      )
      
      included_transitions <-
        transition_month >= current_start_month
      
      data.frame(
        window = candidate_windows$window[i],
        transitions_2012 = sum(
          included_transitions &
            transition_year == "2012"
        ),
        transitions_2013 = sum(
          included_transitions &
            transition_year == "2013"
        ),
        spring_transitions = sum(
          included_transitions &
            dst_transitions$transition == "Spring"
        ),
        autumn_transitions = sum(
          included_transitions &
            dst_transitions$transition == "Autumn"
        )
      )
    }
  )
)

# Inspect transition counts across candidate windows
print(dst_window_comparison)

# Inspect transition dates included in the
# July-December candidate window
dst_transitions[
  as.integer(format(dst_transitions$day, "%m")) >= 7,
]

# Findings:
# Four daylight saving time transitions occur
# within the 2012-2013 observation period.
#
# Diagnostic windows include the transition date
# and the two preceding and following days.
#
# More than 99.65% of observed households exhibit
# 48 measurements on each DST transition date.
#
# No systematic pattern of 46 measurements during
# spring transitions or 50 measurements during
# autumn transitions is observed.
#
# No systematic reduction in daily completeness
# is detected on DST transition dates.
#
# These findings are consistent with either a fixed
# temporal reference or a preprocessing procedure
# that standardizes the number of daily measurements.
#
# All 17,262 half-hourly profiles available on
# DST transition dates contain 48 measurements.
#
# None of the 5,486 previously identified incomplete
# half-hourly profiles occurs on a DST transition date.
#
# Only two incomplete half-hourly profiles occur
# within the diagnostic windows, both on
# October 29, 2013.
#
# The systematic anomaly identified on
# December 18, 2012 does not coincide with
# a daylight saving time transition.
#
# All candidate observation windows are balanced
# in terms of the number and type of DST transitions
# included in 2012 and 2013.
#
# The July-December candidate window includes
# one autumn transition in each year.
#
# The exact temporal reference cannot be established
# from measurement counts alone.
#
# Further documentation or original timestamp checks
# are required before aligning consumption profiles
# with the dynamic tariff schedule.
#
# No observations are removed and no temporal
# adjustments are applied at this stage.

# ============================================================
# 5.6 Investigation of recording anomalies
# ============================================================

# ------------------------------------------------------------
# A. Extraction of incomplete and potentially anomalous profiles
# ------------------------------------------------------------
# Identify dates containing incomplete half-hourly profiles
incomplete_profile_dates <- sort(
  unique(hh_incomplete_profiles$day)
)

print(incomplete_profile_dates)

# Combine incomplete-profile dates with previously flagged dates
anomaly_dates <- sort(
  unique(
    c(
      incomplete_profile_dates,
      dates_to_investigate
    )
  )
)

print(anomaly_dates)

# Initialize lists for targeted profile extraction
incomplete_profile_results <- vector(
  "list",
  length(hhblock_files)
)

anomaly_profile_results <- vector(
  "list",
  length(hhblock_files)
)

# Process half-hourly blocks sequentially
for (b in seq_along(hhblock_files)) {
  
  block_name <- tools::file_path_sans_ext(
    basename(hhblock_files[b])
  )
  
  message(
    "Investigating block ",
    b,
    " of ",
    length(hhblock_files),
    ": ",
    block_name
  )
  
  # Read the current block
  current_block <- read.csv(
    hhblock_files[b],
    header = TRUE
  )
  
  # Convert calendar dates
  current_block$day <- as.Date(
    current_block$day
  )
  
  # Retain only dates relevant to the anomaly investigation
  targeted_block <- current_block[
    current_block$day %in% anomaly_dates,
  ]
  
  # Extract half-hourly measurements
  targeted_matrix <- as.matrix(
    targeted_block[expected_hh_columns]
  )
  
  # Count available and missing measurements
  targeted_counts <- rowSums(
    is.finite(targeted_matrix)
  )
  
  targeted_missing <- rowSums(
    is.na(targeted_matrix)
  )
  
  # Identify incomplete profiles
  incomplete_index <- targeted_counts < 48
  
  # Store incomplete profiles with their original measurements
  incomplete_profile_results[[b]] <- targeted_block[
    incomplete_index,
  ]
  
  # Calculate descriptive statistics for targeted profiles
  targeted_sums <- rowSums(
    targeted_matrix,
    na.rm = TRUE
  )
  
  targeted_sums[targeted_counts == 0] <- NA_real_
  
  # Store compact quality information
  anomaly_profile_results[[b]] <- data.frame(
    LCLid = targeted_block$LCLid,
    day = targeted_block$day,
    block = rep(block_name, nrow(targeted_block)),
    hh_count = targeted_counts,
    hh_missing = targeted_missing,
    hh_sum = targeted_sums,
    hh_zero = rowSums(
      targeted_matrix == 0,
      na.rm = TRUE
    ),
    hh_complete = targeted_counts == 48
  )
  
  # Release temporary objects
  rm(
    current_block,
    targeted_block,
    targeted_matrix
  )
}

# Combine extracted incomplete profiles
incomplete_raw_profiles <- do.call(
  rbind,
  incomplete_profile_results
)

# Combine targeted quality summaries
anomaly_profile_quality <- do.call(
  rbind,
  anomaly_profile_results
)

# Release temporary lists
rm(
  incomplete_profile_results,
  anomaly_profile_results
)

gc()

# Inspect extracted datasets
dim(incomplete_raw_profiles)
dim(anomaly_profile_quality)

# Verify the number of incomplete profiles
nrow(incomplete_raw_profiles) ==
  nrow(hh_incomplete_profiles)

# Construct household-day identifiers
incomplete_raw_keys <- paste(
  incomplete_raw_profiles$LCLid,
  incomplete_raw_profiles$day,
  sep = "_"
)

previous_incomplete_keys <- paste(
  hh_incomplete_profiles$LCLid,
  hh_incomplete_profiles$day,
  sep = "_"
)

# Verify exact correspondence with Section 5.3
setequal(
  incomplete_raw_keys,
  previous_incomplete_keys
)

# ------------------------------------------------------------
# B. Identification of missing measurement positions
# ------------------------------------------------------------
# Extract the original incomplete half-hourly profiles
incomplete_matrix <- as.matrix(
  incomplete_raw_profiles[expected_hh_columns]
)

# Identify missing measurement positions
missing_position_matrix <- is.na(
  incomplete_matrix
)

# Count missing measurements per profile
table(
  rowSums(missing_position_matrix)
)

# Verify that each profile contains exactly one missing value
stopifnot(
  all(rowSums(missing_position_matrix) == 1)
)

# Identify the missing column in each profile
missing_column_index <- max.col(
  missing_position_matrix,
  ties.method = "first"
)

# Retrieve missing half-hourly column names
missing_hh_column <- expected_hh_columns[
  missing_column_index
]

# Convert column names to half-hour indices
missing_hh_index <- as.integer(
  sub("hh_", "", missing_hh_column)
)

# Construct nominal half-hour labels
# Actual temporal alignment remains to be verified
missing_nominal_time <- sprintf(
  "%02d:%02d",
  missing_hh_index %/% 2,
  (missing_hh_index %% 2) * 30
)

# Construct missing-measurement information
missing_measurement_info <- data.frame(
  LCLid = incomplete_raw_profiles$LCLid,
  day = incomplete_raw_profiles$day,
  missing_column = missing_hh_column,
  missing_index = missing_hh_index,
  nominal_time = missing_nominal_time
)

# Inspect the first observations
head(missing_measurement_info, 10)

# Count missing measurements by half-hourly position
sort(
  table(missing_measurement_info$missing_column),
  decreasing = TRUE
)

# Count missing measurements by nominal time
table(
  missing_measurement_info$nominal_time
)

# Compare missing positions across affected dates
missing_position_by_date <- table(
  missing_measurement_info$day,
  missing_measurement_info$missing_column
)

print(missing_position_by_date)

# Calculate percentages within each affected date
round(
  prop.table(
    missing_position_by_date,
    margin = 1
  ) * 100,
  2
)

# ------------------------------------------------------------
# C. Distribution across tariff and socioeconomic groups
# ------------------------------------------------------------
# Match incomplete profiles to household information
missing_household_match <- match(
  missing_measurement_info$LCLid,
  household_legend$LCLid
)

# Add tariff information
missing_measurement_info$stdorToU <-
  household_legend$stdorToU[
    missing_household_match
  ]

# Add socioeconomic information
missing_measurement_info$Acorn_grouped <-
  household_legend$Acorn_grouped[
    missing_household_match
  ]

# Check unmatched households
sum(is.na(missing_household_match))

# Inspect incomplete profiles by tariff
table(
  missing_measurement_info$stdorToU
)

# Inspect incomplete profiles by socioeconomic group
table(
  missing_measurement_info$Acorn_grouped
)

# Inspect affected dates by tariff
table(
  missing_measurement_info$day,
  missing_measurement_info$stdorToU
)

# Inspect missing positions by tariff
table(
  missing_measurement_info$missing_column,
  missing_measurement_info$stdorToU
)

# Calculate date-specific incomplete-profile rates
anomaly_tariff_match <- match(
  anomaly_profile_quality$LCLid,
  household_legend$LCLid
)

anomaly_profile_quality$stdorToU <-
  household_legend$stdorToU[
    anomaly_tariff_match
  ]

# Count available profiles by affected date and tariff
affected_date_profiles <- anomaly_profile_quality[
  anomaly_profile_quality$day %in%
    incomplete_profile_dates,
]

available_profiles_by_tariff <- table(
  affected_date_profiles$day,
  affected_date_profiles$stdorToU
)

# Count incomplete profiles using the same categories
incomplete_profiles_by_tariff <- table(
  factor(
    missing_measurement_info$day,
    levels = rownames(available_profiles_by_tariff)
  ),
  factor(
    missing_measurement_info$stdorToU,
    levels = colnames(available_profiles_by_tariff)
  )
)

# Inspect denominators and incomplete-profile counts
print(available_profiles_by_tariff)
print(incomplete_profiles_by_tariff)

# Calculate incomplete-profile percentages
round(
  incomplete_profiles_by_tariff /
    available_profiles_by_tariff * 100,
  4
)

# ------------------------------------------------------------
# D. Potential algebraic reconstruction
# ------------------------------------------------------------
# Match incomplete profiles to complete daily records
reconstruction_daily_match <- match(
  incomplete_raw_keys,
  daily_complete_keys
)

# Verify that all incomplete profiles are matched
stopifnot(
  !anyNA(reconstruction_daily_match)
)

# Retrieve the corresponding daily statistics
reconstruction_daily_reference <- complete_daily[
  reconstruction_daily_match,
  c(
    "LCLid",
    "day",
    "energy_count",
    "energy_sum",
    "energy_mean",
    "energy_median",
    "energy_min",
    "energy_max",
    "energy_std"
  )
]

# Calculate consumption from available measurements
available_consumption <- rowSums(
  incomplete_matrix,
  na.rm = TRUE
)

# Recover the potential missing consumption value
reconstructed_values <-
  reconstruction_daily_reference$energy_sum -
  available_consumption

# Inspect reconstructed values
summary(reconstructed_values)

quantile(
  reconstructed_values,
  probs = c(
    0, 0.25, 0.50, 0.75, 0.95, 0.99, 1
  )
)

# Count materially negative reconstructed values
sum(
  reconstructed_values < -comparison_tolerance
)

# Count approximately zero reconstructed values
sum(
  abs(reconstructed_values) <= comparison_tolerance
)

# Count materially positive reconstructed values
sum(
  reconstructed_values > comparison_tolerance
)

# Check whether reconstructed values are compatible
# with the reported daily minimum and maximum
sum(
  reconstructed_values <
    reconstruction_daily_reference$energy_min -
    comparison_tolerance
)

sum(
  reconstructed_values >
    reconstruction_daily_reference$energy_max +
    comparison_tolerance
)

# Create a temporary copy for diagnostic reconstruction
reconstructed_matrix <- incomplete_matrix

# Replace negligible numerical deviations from zero
diagnostic_values <- reconstructed_values

diagnostic_values[
  abs(diagnostic_values) <= comparison_tolerance
] <- 0

# Insert reconstructed values into missing positions
reconstructed_matrix[
  cbind(
    seq_len(nrow(reconstructed_matrix)),
    missing_column_index
  )
] <- diagnostic_values

# Verify completeness after temporary reconstruction
sum(
  !is.finite(reconstructed_matrix)
)

# Verify nonnegative consumption
sum(
  reconstructed_matrix < 0
)

# ------------------------------------------------------------
# E. Validation using additional daily statistics
# ------------------------------------------------------------
# Recalculate daily statistics after reconstruction
reconstructed_statistics <- data.frame(
  energy_sum = rowSums(reconstructed_matrix),
  energy_mean = rowMeans(reconstructed_matrix),
  energy_median = apply(
    reconstructed_matrix,
    1,
    median
  ),
  energy_min = apply(
    reconstructed_matrix,
    1,
    min
  ),
  energy_max = apply(
    reconstructed_matrix,
    1,
    max
  ),
  energy_std = apply(
    reconstructed_matrix,
    1,
    sd
  )
)

# Define statistics to be compared
validation_statistics <- names(
  reconstructed_statistics
)

# Calculate differences for each daily statistic
reconstruction_differences <- data.frame(
  reconstructed_statistics -
    reconstruction_daily_reference[
      validation_statistics
    ]
)

# Summarize validation results
reconstruction_validation <- do.call(
  rbind,
  lapply(
    validation_statistics,
    function(statistic) {
      
      differences <- reconstruction_differences[[statistic]]
      
      data.frame(
        statistic = statistic,
        n_profiles = length(differences),
        n_missing = sum(is.na(differences)),
        mean_absolute_difference = mean(
          abs(differences),
          na.rm = TRUE
        ),
        max_absolute_difference = max(
          abs(differences),
          na.rm = TRUE
        ),
        n_above_tolerance = sum(
          abs(differences) > comparison_tolerance,
          na.rm = TRUE
        )
      )
    }
  )
)

# Inspect validation results
print(reconstruction_validation)

# Check the alternative population standard deviation
# in case the daily dataset uses a different convention
reconstructed_population_sd <-
  reconstructed_statistics$energy_std *
  sqrt(47 / 48)

# Compare sample and population SD conventions
sd_convention_comparison <- data.frame(
  convention = c("Sample SD", "Population SD"),
  mean_absolute_difference = c(
    mean(
      abs(
        reconstructed_statistics$energy_std -
          reconstruction_daily_reference$energy_std
      ),
      na.rm = TRUE
    ),
    mean(
      abs(
        reconstructed_population_sd -
          reconstruction_daily_reference$energy_std
      ),
      na.rm = TRUE
    )
  ),
  max_absolute_difference = c(
    max(
      abs(
        reconstructed_statistics$energy_std -
          reconstruction_daily_reference$energy_std
      ),
      na.rm = TRUE
    ),
    max(
      abs(
        reconstructed_population_sd -
          reconstruction_daily_reference$energy_std
      ),
      na.rm = TRUE
    )
  )
)

print(sd_convention_comparison)

# Validate profiles using statistics other than
# the sum and mean, which agree by construction
independent_validation_statistics <- c(
  "energy_median",
  "energy_min",
  "energy_max"
)

independent_validation_matrix <- as.matrix(
  reconstruction_differences[
    independent_validation_statistics
  ]
)

# Identify profiles satisfying all three checks
reconstruction_passed <- rowSums(
  is.finite(independent_validation_matrix) &
    abs(independent_validation_matrix) <=
    comparison_tolerance
) == length(independent_validation_statistics)

# Count profiles passing and failing validation
table(reconstruction_passed)

mean(reconstruction_passed) * 100

# Store diagnostic reconstruction results
reconstruction_results <- data.frame(
  missing_measurement_info,
  available_consumption = available_consumption,
  daily_consumption =
    reconstruction_daily_reference$energy_sum,
  reconstructed_value = reconstructed_values,
  median_difference =
    reconstruction_differences$energy_median,
  min_difference =
    reconstruction_differences$energy_min,
  max_difference =
    reconstruction_differences$energy_max,
  sd_difference =
    reconstruction_differences$energy_std,
  validation_passed = reconstruction_passed
)

# Inspect examples of reconstructed measurements
head(reconstruction_results, 10)

# Inspect profiles failing the validation checks
head(
  reconstruction_results[
    !reconstruction_results$validation_passed,
  ],
  20
)

# Inspect validation results by affected date
table(
  reconstruction_results$day,
  reconstruction_results$validation_passed
)

# ------------------------------------------------------------
# F. Investigation of previously flagged dates
# ------------------------------------------------------------
# Summarize half-hourly quality indicators by date
anomaly_date_summary <- do.call(
  rbind,
  lapply(
    seq_along(anomaly_dates),
    function(i) {
      
      current_day <- anomaly_dates[i]
      
      current_profiles <- anomaly_profile_quality[
        anomaly_profile_quality$day == current_day,
      ]
      
      complete_profiles <- current_profiles[
        current_profiles$hh_complete,
      ]
      
      n_complete <- nrow(complete_profiles)
      
      data.frame(
        day = current_day,
        hh_records = nrow(current_profiles),
        complete_profiles = n_complete,
        incomplete_profiles = sum(
          !current_profiles$hh_complete
        ),
        complete_zero_profiles = sum(
          complete_profiles$hh_zero == 48
        ),
        zero_profile_pct = if (n_complete > 0) {
          mean(
            complete_profiles$hh_zero == 48
          ) * 100
        } else {
          NA_real_
        },
        mean_daily_consumption = if (n_complete > 0) {
          mean(complete_profiles$hh_sum)
        } else {
          NA_real_
        },
        median_daily_consumption = if (n_complete > 0) {
          median(complete_profiles$hh_sum)
        } else {
          NA_real_
        },
        max_daily_consumption = if (n_complete > 0) {
          max(complete_profiles$hh_sum)
        } else {
          NA_real_
        }
      )
    }
  )
)

# Add the previously calculated daily coverage indicators
anomaly_date_summary <- merge(
  anomaly_date_summary,
  daily_coverage[
    ,
    c(
      "day",
      "observed_households",
      "complete_households",
      "incomplete_households",
      "completeness_pct"
    )
  ],
  by = "day",
  all.x = TRUE
)

# Inspect all targeted dates
print(anomaly_date_summary)

# Identify discrepancies between daily completeness
# and actual half-hourly completeness
anomaly_date_summary$complete_count_difference <-
  anomaly_date_summary$complete_households -
  anomaly_date_summary$complete_profiles

# Inspect dates with discrepancies
anomaly_date_summary[
  anomaly_date_summary$complete_count_difference != 0,
]

# Calculate the overall reference percentage
# of completely zero half-hourly profiles
reference_zero_pct <- mean(
  hh_daily_quality$hh_complete_zero[
    hh_daily_quality$hh_complete
  ]
) * 100

print(reference_zero_pct)

# Compare zero-profile percentages with the reference
anomaly_date_summary$zero_pct_difference <-
  anomaly_date_summary$zero_profile_pct -
  reference_zero_pct

# Inspect dates with the highest zero-profile percentages
head(
  anomaly_date_summary[
    order(
      anomaly_date_summary$zero_profile_pct,
      decreasing = TRUE
    ),
  ],
  10
)

# No original consumption measurements are modified.
# Reconstruction is performed exclusively on a
# temporary diagnostic copy of incomplete profiles.

# Findings:
#
# All 112 half-hourly blocks were processed
# sequentially to investigate recording anomalies.
#
# A total of 5,486 incomplete profiles and 111,614
# profiles associated with potentially problematic
# dates were extracted.
#
# The extracted incomplete profiles correspond
# exactly to those identified in previous sections.
#
# Each incomplete profile contains exactly one
# missing half-hourly measurement.
#
# Of the 5,486 missing measurements, 5,460
# (99.53%) occur on December 18, 2012,
# in column hh_30.
#
# The concentration of missing measurements in
# the same date and half-hourly position provides
# strong evidence of a systematic recording
# or preprocessing anomaly.
#
# The remaining 26 missing measurements are
# distributed across four additional dates.
#
# Overall, 4,379 incomplete profiles belong to
# the Standard group and 1,107 to the ToU group.
#
# On December 18, 2012, the incomplete-profile
# rates are 99.6344% for Standard households
# and 99.6377% for ToU households.
#
# The main recording anomaly therefore affects
# both tariff groups in almost identical proportions.
#
# Incomplete profiles are observed across all
# socioeconomic categories.
#
# Missing consumption values were reconstructed
# algebraically as the difference between the
# reported daily total and the sum of the
# 47 available half-hourly measurements.
#
# Reconstructed consumption values range from
# approximately 0 to 3.194 kWh, with a median
# of 0.129 kWh and a mean of 0.2314 kWh.
#
# A total of 70 reconstructed values are
# approximately zero and 5,416 are positive.
#
# No materially negative reconstructed values
# are observed.
#
# All reconstructed values are compatible with
# the corresponding daily minimum and maximum.
#
# Following temporary reconstruction, all
# 5,486 profiles contain 48 finite and
# nonnegative measurements.
#
# Recalculated daily sums, means, medians,
# minima, maxima and standard deviations agree
# with the corresponding daily dataset statistics
# within the numerical tolerance of 1e-6.
#
# All 5,486 profiles pass the additional
# validation checks.
#
# Agreement of the daily sum and mean is
# expected by construction.
#
# Agreement of the median, minimum, maximum
# and standard deviation provides additional
# evidence supporting the reconstruction.
#
# The daily dataset uses the sample standard
# deviation convention, with denominator n-1.
#
# The reconstruction represents a deterministic
# algebraic recovery rather than a conventional
# statistical imputation procedure.
#
# Across the 29 investigated dates, discrepancies
# between daily completeness and half-hourly
# completeness are entirely attributable to
# the 5,486 identified incomplete profiles.
#
# The overall percentage of complete profiles
# with zero daily consumption is 0.4288%.
#
# No substantial concentration of completely
# zero profiles is detected among the available
# complete profiles on the investigated dates.
#
# However, the comparison is exploratory and
# does not account for seasonal differences
# or changes in household composition.
#
# In particular, descriptive statistics for
# December 18, 2012, before reconstruction
# are based on only 20 complete profiles.
#
# Daily summary statistics cannot independently
# verify the temporal ordering of measurements.
#
# The exact temporal alignment remains to be
# confirmed using original timestamp information
# or dataset documentation.
#
# Algebraic reconstruction is a promising
# alternative to removing incomplete profiles.
#
# A sensitivity analysis excluding reconstructed
# profiles should be considered in later stages.
#
# No original observations are modified or
# removed during this diagnostic investigation.

# ============================================================
# 6. TARIFF INFORMATION
# ============================================================
# Objectives:
# - Understand the structure of the dynamic tariff schedule.
# - Identify tariff levels and check data quality.
# - Investigate the temporal distribution of price signals.
# - Assess compatibility with half-hourly consumption profiles.
# - Prepare tariff information for subsequent analyses
#   of energy saving, load shifting and economic savings.

# ============================================================
# 6.1 Dataset structure
# ============================================================

# ------------------------------------------------------------
# A. File identification and Excel sheet structure
# ------------------------------------------------------------
# Define the path to the tariff dataset
tariff_file <- file.path(
  data_dir,
  "Tariffs.xlsx"
)

# Verify that the file exists
file.exists(tariff_file)

# Stop execution if the file is unavailable
stopifnot(file.exists(tariff_file))

# Inspect file size in MB
file.info(tariff_file)$size / 1024^2

# Identify all available Excel sheets
tariff_sheets <- readxl::excel_sheets(
  tariff_file
)

# Inspect sheet names
print(tariff_sheets)

# Count available sheets
length(tariff_sheets)

# ------------------------------------------------------------
# B. Preliminary inspection of Excel sheets
# ------------------------------------------------------------
# Import the first 10 rows of each sheet without
# assuming that the first row contains column names
tariff_raw_preview <- setNames(
  lapply(
    tariff_sheets,
    function(sheet_name) {
      readxl::read_excel(
        tariff_file,
        sheet = sheet_name,
        col_names = FALSE,
        n_max = 10
      )
    }
  ),
  tariff_sheets
)

# Inspect the original layout of each sheet
for (sheet_name in tariff_sheets) {
  
  cat("\nSheet:", sheet_name, "\n")
  
  print(
    tariff_raw_preview[[sheet_name]],
    width = Inf
  )
}

# ------------------------------------------------------------
# C. Preliminary dataset import
# ------------------------------------------------------------
# Import all available sheets using the default
# column-name and data-type detection
tariff_data <- setNames(
  lapply(
    tariff_sheets,
    function(sheet_name) {
      readxl::read_excel(
        tariff_file,
        sheet = sheet_name
      )
    }
  ),
  tariff_sheets
)

# Inspect dimensions, variables and data types
# separately for each sheet
for (sheet_name in tariff_sheets) {
  
  cat("\n====================================\n")
  cat("Sheet:", sheet_name, "\n")
  cat("====================================\n")
  
  current_tariff_sheet <- tariff_data[[sheet_name]]
  
  # Inspect dataset dimensions
  cat("\nDimensions:\n")
  print(dim(current_tariff_sheet))
  
  # Inspect variable names
  cat("\nVariable names:\n")
  print(names(current_tariff_sheet))
  
  # Inspect variable types
  cat("\nData structure:\n")
  str(current_tariff_sheet)
  
  # Inspect the first observations
  cat("\nFirst observations:\n")
  print(
    head(current_tariff_sheet, 10),
    width = Inf
  )
  
  # Inspect the last observations
  cat("\nLast observations:\n")
  print(
    tail(current_tariff_sheet, 10),
    width = Inf
  )
  
  # Inspect descriptive summaries
  cat("\nDescriptive summaries:\n")
  print(summary(current_tariff_sheet))
  
  # Count missing values by variable
  cat("\nMissing values:\n")
  print(
    colSums(is.na(current_tariff_sheet))
  )
}

# ------------------------------------------------------------
# D. Summary of available tariff sheets
# ------------------------------------------------------------
# Construct a compact overview of the imported sheets
tariff_sheet_summary <- do.call(
  rbind,
  lapply(
    tariff_sheets,
    function(sheet_name) {
      
      current_sheet <- tariff_data[[sheet_name]]
      
      data.frame(
        sheet = sheet_name,
        n_rows = nrow(current_sheet),
        n_columns = ncol(current_sheet),
        n_missing_cells = sum(is.na(current_sheet)),
        n_duplicated_rows = sum(
          duplicated(current_sheet)
        )
      )
    }
  )
)

# Inspect the resulting overview
print(tariff_sheet_summary)

# No tariff observations are removed or modified
# during this preliminary inspection.

# Findings:
#
# The tariff dataset is stored in an Excel file
# of approximately 0.234 MB.
#
# The workbook contains three sheets, but only
# Sheet1 contains data.
#
# Sheet1 contains 17,520 observations and
# two variables: TariffDateTime and Tariff.
#
# TariffDateTime is imported as a POSIXct variable
# and identifies the half-hourly tariff interval.
#
# Tariff is a categorical character variable
# containing three distinct tariff categories.
#
# Numerical electricity prices are not directly
# provided in the tariff dataset.
#
# The corresponding prices must be obtained
# from the original trial documentation.
#
# The tariff schedule extends from January 1, 2013
# at 00:00 to December 31, 2013 at 23:30.
#
# The number of observations corresponds exactly
# to the expected number of half-hourly intervals
# in a non-leap year: 365 * 48 = 17,520.
#
# No missing values or duplicated rows are observed.
#
# Timestamp uniqueness and temporal regularity
# require further verification.
#
# The exact temporal reference remains unconfirmed.
#
# Sheet2 and Sheet3 are empty and are not relevant
# to subsequent analyses.
#
# No observations are removed or modified.

# ============================================================
# 6.2 Tariff levels and data quality
# ============================================================

# ------------------------------------------------------------
# A. Tariff categories and frequency distribution
# ------------------------------------------------------------
# Extract the relevant tariff sheet
tariff_schedule <- as.data.frame(
  tariff_data[["Sheet1"]]
)

# Identify distinct tariff categories
unique(tariff_schedule$Tariff)

# Count observations by tariff category
tariff_category_counts <- table(
  tariff_schedule$Tariff
)

print(tariff_category_counts)

# Calculate relative frequencies
tariff_category_pct <- prop.table(
  tariff_category_counts
) * 100

print(tariff_category_pct)

# Construct a frequency summary
tariff_frequency_summary <- data.frame(
  tariff = names(tariff_category_counts),
  n_intervals = as.integer(tariff_category_counts),
  percentage = as.numeric(tariff_category_pct),
  total_hours = as.numeric(tariff_category_counts) / 2
)

print(tariff_frequency_summary)

# Define expected tariff categories
expected_tariff_categories <- c(
  "High", "Normal", "Low"
)

# Check correspondence with expected categories
setequal(
  unique(tariff_schedule$Tariff),
  expected_tariff_categories
)

# Identify unexpected categories
setdiff(
  unique(tariff_schedule$Tariff),
  expected_tariff_categories
)

# Identify missing expected categories
setdiff(
  expected_tariff_categories,
  unique(tariff_schedule$Tariff)
)

# Check missing and empty tariff labels
sum(is.na(tariff_schedule$Tariff))

sum(
  trimws(tariff_schedule$Tariff) == "",
  na.rm = TRUE
)

# Check leading or trailing whitespace
sum(
  tariff_schedule$Tariff !=
    trimws(tariff_schedule$Tariff),
  na.rm = TRUE
)

# ------------------------------------------------------------
# B. Timestamp uniqueness and temporal regularity
# ------------------------------------------------------------
# Inspect the imported time-zone attribute
attr(
  tariff_schedule$TariffDateTime,
  "tzone"
)

# Check missing timestamps
sum(is.na(tariff_schedule$TariffDateTime))

# Count unique timestamps
length(
  unique(tariff_schedule$TariffDateTime)
)

# Count duplicated timestamps
sum(
  duplicated(tariff_schedule$TariffDateTime)
)

# Verify chronological ordering
all(
  diff(tariff_schedule$TariffDateTime) > 0
)

# Calculate time differences in minutes
tariff_time_gaps <- as.numeric(
  diff(tariff_schedule$TariffDateTime),
  units = "mins"
)

# Inspect the distribution of time differences
summary(tariff_time_gaps)

table(tariff_time_gaps)

# Count intervals that differ from 30 minutes
sum(
  abs(tariff_time_gaps - 30) > 1e-6
)

# Construct the expected half-hourly timestamp grid
# UTC is used as a computational reference only.
# This does not establish the original time convention.
expected_tariff_timestamps <- seq(
  from = as.POSIXct(
    "2013-01-01 00:00:00",
    tz = "UTC"
  ),
  to = as.POSIXct(
    "2013-12-31 23:30:00",
    tz = "UTC"
  ),
  by = "30 min"
)

# Count expected timestamps
length(expected_tariff_timestamps)

# Compare observed and expected timestamp grids
# using their numerical representations
missing_tariff_timestamps <- setdiff(
  as.numeric(expected_tariff_timestamps),
  as.numeric(tariff_schedule$TariffDateTime)
)

unexpected_tariff_timestamps <- setdiff(
  as.numeric(tariff_schedule$TariffDateTime),
  as.numeric(expected_tariff_timestamps)
)

# Count missing and unexpected timestamps
length(missing_tariff_timestamps)

length(unexpected_tariff_timestamps)

# Verify exact correspondence between timestamp grids
setequal(
  as.numeric(tariff_schedule$TariffDateTime),
  as.numeric(expected_tariff_timestamps)
)

# ------------------------------------------------------------
# C. Daily completeness and daylight saving time
# ------------------------------------------------------------
# Extract calendar dates using the imported clock labels
tariff_schedule$day <- as.Date(
  tariff_schedule$TariffDateTime,
  tz = "UTC"
)

# Extract nominal hours and minutes
tariff_schedule$hour <- as.integer(
  format(
    tariff_schedule$TariffDateTime,
    "%H",
    tz = "UTC"
  )
)

tariff_schedule$minute <- as.integer(
  format(
    tariff_schedule$TariffDateTime,
    "%M",
    tz = "UTC"
  )
)

# Inspect available minute values
table(tariff_schedule$minute)

# Construct nominal half-hourly indices
tariff_schedule$hh_index <-
  tariff_schedule$hour * 2 +
  tariff_schedule$minute / 30

# Inspect available half-hourly indices
sort(unique(tariff_schedule$hh_index))

# Verify correspondence with expected indices
setequal(
  unique(tariff_schedule$hh_index),
  0:47
)

# Count tariff intervals per calendar day
tariff_intervals_per_day <- table(
  tariff_schedule$day
)

# Inspect daily interval counts
summary(
  as.numeric(tariff_intervals_per_day)
)

table(
  as.numeric(tariff_intervals_per_day)
)

# Count distinct calendar dates
length(tariff_intervals_per_day)

# Count days with exactly 48 tariff intervals
sum(tariff_intervals_per_day == 48)

# Count days with incomplete or excessive intervals
sum(tariff_intervals_per_day < 48)

sum(tariff_intervals_per_day > 48)

# Check duplicated date and half-hour combinations
sum(
  duplicated(
    tariff_schedule[, c("day", "hh_index")]
  )
)

# Verify that every day contains each half-hour once
tariff_daily_grid <- table(
  tariff_schedule$day,
  factor(
    tariff_schedule$hh_index,
    levels = 0:47
  )
)

dim(tariff_daily_grid)

all(tariff_daily_grid == 1)

# Inspect 2013 daylight saving time transition dates
tariff_dst_dates <- as.Date(
  c("2013-03-31", "2013-10-27")
)

tariff_intervals_per_day[
  as.character(tariff_dst_dates)
]

# Inspect tariff categories on DST transition dates
table(
  tariff_schedule$day[
    tariff_schedule$day %in% tariff_dst_dates
  ],
  tariff_schedule$Tariff[
    tariff_schedule$day %in% tariff_dst_dates
  ]
)

# ------------------------------------------------------------
# D. Preliminary numerical tariff price mapping
# ------------------------------------------------------------
# Define provisional electricity prices in pence/kWh
# These values must be confirmed against the original
# trial documentation before economic analyses.
provisional_tariff_prices <- c(
  High = 67.20,
  Normal = 11.76,
  Low = 3.99
)

# Define the provisional Standard tariff price
provisional_standard_price <- 14.23

# Construct a tariff price comparison
tariff_price_comparison <- data.frame(
  tariff = names(provisional_tariff_prices),
  price_pence_kwh = as.numeric(
    provisional_tariff_prices
  )
)

# Calculate price differences relative to Standard
tariff_price_comparison$difference_from_standard <-
  tariff_price_comparison$price_pence_kwh -
  provisional_standard_price

# Calculate relative price differences
tariff_price_comparison$pct_difference_from_standard <-
  tariff_price_comparison$difference_from_standard /
  provisional_standard_price * 100

print(tariff_price_comparison)

# Check whether all observed categories can be mapped
sum(
  !tariff_schedule$Tariff %in%
    names(provisional_tariff_prices)
)

# Calculate the provisional price ratio
# between High and Low tariff intervals
provisional_tariff_prices["High"] /
  provisional_tariff_prices["Low"]

# Numerical prices remain provisional.
# No final price variable is assigned at this stage.
# No original tariff observations are removed or modified.

# Findings:
#
# The tariff schedule contains exactly three
# categories: High, Normal and Low.
#
# All observed categories correspond to the
# expected tariff categories.
#
# No missing, empty or incorrectly formatted
# tariff labels are identified.
#
# Of the 17,520 half-hourly intervals:
# - 788 (4.50%) are classified as High;
# - 15,072 (86.03%) are classified as Normal;
# - 1,660 (9.47%) are classified as Low.
#
# These correspond to 394 High tariff hours,
# 7,536 Normal tariff hours and 830 Low tariff hours.
#
# High and Low tariff intervals jointly account
# for approximately 13.97% of the annual schedule.
#
# The predominance of Normal tariff intervals
# motivates complementary analyses focusing
# specifically on High and Low tariff signals.
#
# All 17,520 timestamps are unique and
# chronologically ordered.
#
# All 17,519 consecutive timestamp differences
# are exactly 30 minutes.
#
# No missing, duplicated or unexpected
# timestamps are identified.
#
# The observed timestamp grid corresponds
# exactly to the expected half-hourly grid
# for the entire year 2013.
#
# All 365 calendar days contain exactly
# 48 tariff intervals.
#
# Every date and half-hour combination
# is represented exactly once.
#
# The nominal half-hour indices range
# from 0 to 47.
#
# The resulting daily tariff grid has
# dimensions 365 x 48.
#
# Both daylight saving time transition dates
# contain 48 intervals, all classified as Normal.
#
# The imported timestamps have a UTC attribute.
# However, this does not independently confirm
# the original temporal convention.
#
# Using the provisional electricity prices,
# the High tariff is approximately 372.24%
# more expensive than the Standard tariff.
#
# The Normal tariff is approximately 17.36%
# cheaper than the Standard tariff.
#
# The Low tariff is approximately 71.96%
# cheaper than the Standard tariff.
#
# The High tariff price is approximately
# 16.84 times the Low tariff price.
#
# The different tariff levels create substantial
# economic incentives for load shifting.
#
# Since the Normal tariff is already cheaper
# than the Standard tariff, economic savings
# may arise even without behavioral changes.
#
# Subsequent analyses should distinguish
# tariff-related savings, energy saving
# and load shifting.
#
# All observed tariff categories can be mapped
# to the provisional numerical prices.
#
# Numerical prices must still be confirmed
# against the original trial documentation.
#
# The exact temporal alignment between tariff
# and consumption data remains to be verified.
#
# No original tariff observations are removed
# or modified.

# ============================================================
# 6.3 Temporal distribution of tariff signals
# ============================================================

# ------------------------------------------------------------
# A. Monthly distribution of tariff signals
# ------------------------------------------------------------
# Extract calendar months
tariff_schedule$month <- as.integer(
  format(tariff_schedule$day, "%m")
)

# Count tariff intervals by month and category
monthly_tariff_counts <- table(
  tariff_schedule$month,
  tariff_schedule$Tariff
)

print(monthly_tariff_counts)

# Calculate tariff percentages within each month
monthly_tariff_pct <- prop.table(
  monthly_tariff_counts,
  margin = 1
) * 100

print(round(monthly_tariff_pct, 2))

# Convert half-hourly intervals into hours
monthly_tariff_hours <- monthly_tariff_counts / 2

print(monthly_tariff_hours)

# Calculate the distribution of each tariff category
# across the twelve months
monthly_tariff_distribution <- prop.table(
  monthly_tariff_counts,
  margin = 2
) * 100

print(round(monthly_tariff_distribution, 2))

# Identify months without High tariff intervals
rownames(monthly_tariff_counts)[
  monthly_tariff_counts[, "High"] == 0
]

# Identify months without Low tariff intervals
rownames(monthly_tariff_counts)[
  monthly_tariff_counts[, "Low"] == 0
]

# Identify months with the highest number
# of High and Low tariff intervals
which.max(monthly_tariff_counts[, "High"])

which.max(monthly_tariff_counts[, "Low"])

# ------------------------------------------------------------
# B. Daily distribution of tariff signals
# ------------------------------------------------------------
# Count tariff intervals by calendar date
daily_tariff_counts <- table(
  tariff_schedule$day,
  tariff_schedule$Tariff
)

# Construct daily tariff summary
daily_tariff_summary <- data.frame(
  day = as.Date(rownames(daily_tariff_counts)),
  high_intervals = as.integer(
    daily_tariff_counts[, "High"]
  ),
  normal_intervals = as.integer(
    daily_tariff_counts[, "Normal"]
  ),
  low_intervals = as.integer(
    daily_tariff_counts[, "Low"]
  )
)

# Convert interval counts into hours
daily_tariff_summary$high_hours <-
  daily_tariff_summary$high_intervals / 2

daily_tariff_summary$normal_hours <-
  daily_tariff_summary$normal_intervals / 2

daily_tariff_summary$low_hours <-
  daily_tariff_summary$low_intervals / 2

# Identify days containing High or Low tariff signals
daily_tariff_summary$has_high <-
  daily_tariff_summary$high_intervals > 0

daily_tariff_summary$has_low <-
  daily_tariff_summary$low_intervals > 0

# Classify days according to their tariff composition
daily_tariff_summary$tariff_day_type <- with(
  daily_tariff_summary,
  ifelse(
    has_high & has_low,
    "High and Low",
    ifelse(
      has_high,
      "High without Low",
      ifelse(
        has_low,
        "Low without High",
        "Normal only"
      )
    )
  )
)

# Inspect daily tariff information
head(daily_tariff_summary, 10)

# Count days by tariff composition
tariff_day_type_counts <- table(
  daily_tariff_summary$tariff_day_type
)

print(tariff_day_type_counts)

# Calculate percentages of each day type
round(
  prop.table(tariff_day_type_counts) * 100,
  2
)

# Count days containing High tariff signals
sum(daily_tariff_summary$has_high)

# Count days containing Low tariff signals
sum(daily_tariff_summary$has_low)

# Inspect High tariff duration on affected days
summary(
  daily_tariff_summary$high_hours[
    daily_tariff_summary$has_high
  ]
)

table(
  daily_tariff_summary$high_hours[
    daily_tariff_summary$has_high
  ]
)

# Inspect Low tariff duration on affected days
summary(
  daily_tariff_summary$low_hours[
    daily_tariff_summary$has_low
  ]
)

table(
  daily_tariff_summary$low_hours[
    daily_tariff_summary$has_low
  ]
)

# Extract calendar months
daily_tariff_summary$month <- as.integer(
  format(daily_tariff_summary$day, "%m")
)

# Compare tariff day types across months
monthly_tariff_day_types <- table(
  daily_tariff_summary$month,
  daily_tariff_summary$tariff_day_type
)

print(monthly_tariff_day_types)

# Inspect dates with the longest High tariff duration
head(
  daily_tariff_summary[
    order(
      daily_tariff_summary$high_hours,
      decreasing = TRUE
    ),
  ],
  10
)

# Inspect dates with the longest Low tariff duration
head(
  daily_tariff_summary[
    order(
      daily_tariff_summary$low_hours,
      decreasing = TRUE
    ),
  ],
  10
)

# ------------------------------------------------------------
# C. Intraday distribution of tariff signals
# ------------------------------------------------------------
# Count tariff intervals by nominal half-hour position
intraday_tariff_counts <- table(
  factor(
    tariff_schedule$hh_index,
    levels = 0:47
  ),
  tariff_schedule$Tariff
)

print(intraday_tariff_counts)

# Calculate tariff frequencies within each half-hour
intraday_tariff_pct <- prop.table(
  intraday_tariff_counts,
  margin = 1
) * 100

# Construct nominal half-hour labels
nominal_time_labels <- sprintf(
  "%02d:%02d",
  (0:47) %/% 2,
  ((0:47) %% 2) * 30
)

# Construct intraday tariff summary
intraday_tariff_summary <- data.frame(
  hh_index = 0:47,
  nominal_time = nominal_time_labels,
  high_count = as.integer(
    intraday_tariff_counts[, "High"]
  ),
  normal_count = as.integer(
    intraday_tariff_counts[, "Normal"]
  ),
  low_count = as.integer(
    intraday_tariff_counts[, "Low"]
  ),
  high_pct = as.numeric(
    intraday_tariff_pct[, "High"]
  ),
  normal_pct = as.numeric(
    intraday_tariff_pct[, "Normal"]
  ),
  low_pct = as.numeric(
    intraday_tariff_pct[, "Low"]
  )
)

print(intraday_tariff_summary)

# Identify half-hours in which High tariffs occur
intraday_tariff_summary[
  intraday_tariff_summary$high_count > 0,
]

# Identify half-hours in which Low tariffs occur
intraday_tariff_summary[
  intraday_tariff_summary$low_count > 0,
]

# Inspect the most frequent High tariff positions
head(
  intraday_tariff_summary[
    order(
      intraday_tariff_summary$high_count,
      decreasing = TRUE
    ),
  ],
  10
)

# Inspect the most frequent Low tariff positions
head(
  intraday_tariff_summary[
    order(
      intraday_tariff_summary$low_count,
      decreasing = TRUE
    ),
  ],
  10
)

# Identify weekdays and weekends
# ISO weekday numbering: Monday = 1, Sunday = 7
tariff_schedule$weekday_number <- as.integer(
  format(tariff_schedule$day, "%u")
)

tariff_schedule$day_type <- ifelse(
  tariff_schedule$weekday_number >= 6,
  "Weekend",
  "Weekday"
)

# Compare tariff categories between weekdays and weekends
tariff_weekday_counts <- table(
  tariff_schedule$day_type,
  tariff_schedule$Tariff
)

print(tariff_weekday_counts)

round(
  prop.table(
    tariff_weekday_counts,
    margin = 1
  ) * 100,
  2
)

# Bank holidays will be distinguished from regular
# weekdays in Section 7.

# ------------------------------------------------------------
# D. Duration of High and Low tariff events
# ------------------------------------------------------------
# Verify chronological ordering and temporal regularity
stopifnot(
  all(diff(tariff_schedule$TariffDateTime) > 0),
  all(abs(tariff_time_gaps - 30) <= 1e-6)
)

# Identify consecutive intervals with the same tariff
tariff_runs <- rle(
  tariff_schedule$Tariff
)

# Identify the ending position of each tariff event
tariff_run_end <- cumsum(
  tariff_runs$lengths
)

# Identify the starting position of each tariff event
tariff_run_start <-
  tariff_run_end - tariff_runs$lengths + 1

# Construct a tariff event dataset
tariff_events <- data.frame(
  event_id = seq_along(tariff_runs$values),
  tariff = tariff_runs$values,
  start_time = tariff_schedule$TariffDateTime[
    tariff_run_start
  ],
  last_interval = tariff_schedule$TariffDateTime[
    tariff_run_end
  ],
  n_intervals = tariff_runs$lengths,
  duration_hours = tariff_runs$lengths / 2
)

# Calculate the exclusive ending time of each event
tariff_events$end_time <-
  tariff_events$last_interval + 30 * 60

# Inspect the first tariff events
head(tariff_events, 15)

# Count consecutive tariff events by category
table(tariff_events$tariff)

# Extract High and Low tariff events
high_tariff_events <- tariff_events[
  tariff_events$tariff == "High",
]

low_tariff_events <- tariff_events[
  tariff_events$tariff == "Low",
]

# Inspect High tariff event durations
summary(high_tariff_events$duration_hours)

table(high_tariff_events$duration_hours)

# Inspect Low tariff event durations
summary(low_tariff_events$duration_hours)

table(low_tariff_events$duration_hours)

# Inspect the first High tariff events
head(high_tariff_events, 10)

# Inspect the first Low tariff events
head(low_tariff_events, 10)

# Extract nominal starting times
high_event_start_times <- format(
  high_tariff_events$start_time,
  "%H:%M",
  tz = "UTC"
)

low_event_start_times <- format(
  low_tariff_events$start_time,
  "%H:%M",
  tz = "UTC"
)

# Inspect starting-time distributions
table(high_event_start_times)

table(low_event_start_times)

# Identify events extending across midnight
tariff_events$crosses_midnight <-
  as.Date(tariff_events$start_time, tz = "UTC") !=
  as.Date(tariff_events$last_interval, tz = "UTC")

table(
  tariff_events$tariff,
  tariff_events$crosses_midnight
)

# Verify that all tariff intervals are represented
# in the event dataset
sum(tariff_events$n_intervals) ==
  nrow(tariff_schedule)

# Verify total duration of the tariff schedule
sum(tariff_events$duration_hours)

# Tariff events are defined as consecutive intervals
# belonging to the same tariff category.
# No original tariff observations are modified.

# Findings:
#
# High and Low tariff intervals are present in every
# month of 2013, although their temporal distribution
# is heterogeneous.
#
# June contains the highest number of High tariff
# intervals (120 intervals, corresponding to 60 hours
# and 8.33% of the monthly schedule).
#
# December contains the highest number of Low tariff
# intervals (306 intervals, corresponding to 153 hours
# and 20.56% of the monthly schedule).
#
# August contains the lowest number of High tariff
# intervals, while September contains the lowest
# number of Low tariff intervals.
#
# The July-December candidate window retains 324 High
# intervals and 762 Low intervals, corresponding to
# 41.12% and 45.90% of the respective annual totals.
#
# The temporal distribution of tariff signals should
# therefore be considered alongside household coverage
# when selecting the final analytical window.
#
# Among the 365 calendar days, 212 (58.08%) are
# Normal-only days, 49 (13.42%) contain High but no
# Low intervals, 76 (20.82%) contain Low but no High
# intervals, and 28 (7.67%) contain both High and
# Low tariff intervals.
#
# Overall, 77 days contain at least one High interval,
# while 104 days contain at least one Low interval.
#
# A total of 153 days (41.92% of the year) contain
# at least one High or Low tariff signal.
#
# Although High and Low intervals represent only
# 13.97% of the annual tariff schedule, they affect
# a substantially larger proportion of calendar days.
#
# Among affected days, the average daily duration
# is 5.12 hours for High tariffs and 7.98 hours
# for Low tariffs.
#
# Daily High tariff duration ranges from 1 to 17 hours,
# while daily Low tariff duration ranges from 1 to
# 24 hours.
#
# Two dates, 2013-03-29 and 2013-05-03, are entirely
# characterised by Low tariff intervals.
#
# Normal-only days should not be interpreted as
# untreated days, since ToU households remain subject
# to the Normal tariff rather than the Standard tariff.
#
# Both High and Low tariffs occur at all 48 nominal
# half-hourly positions during the year.
#
# High tariff intervals are most frequent between
# 17:00 and 23:00, with each half-hourly position
# classified as High on 34 days (9.32% of the year).
#
# This evening period contains 408 High tariff
# intervals, representing 51.78% of all annual
# High tariff intervals.
#
# Low tariff intervals are most frequent between
# 14:00 and 17:00, with each half-hourly position
# classified as Low on 42 days (11.51% of the year).
#
# The concentration of High tariff signals during
# evening hours motivates a specific investigation
# of evening consumption and potential load shifting.
#
# High tariff intervals are proportionally more
# frequent during weekends (5.93%) than weekdays
# (3.93%).
#
# Low tariff intervals are slightly more frequent
# during weekdays (9.74%) than weekends (8.81%).
#
# Calendar composition should therefore be considered
# in subsequent descriptive and inferential analyses.
#
# Consecutive intervals belonging to the same tariff
# category identify 282 tariff events, including
# 69 High, 92 Low and 111 Normal events.
#
# High tariff events have a median duration of 6 hours
# and a mean duration of 5.71 hours, ranging from
# 3 to 24 hours.
#
# Low tariff events have a median duration of 6 hours
# and a mean duration of 9.02 hours, ranging from
# 2 to 30 hours.
#
# Most High tariff events last either 3 or 6 hours
# (60 out of 69 events), while Low tariff events
# exhibit greater heterogeneity in their duration.
#
# The most frequent nominal starting time for High
# tariff events is 17:00, corresponding to 31 events.
#
# The most frequent nominal starting times for Low
# tariff events are 05:00 and 23:00, corresponding
# to 31 and 28 events, respectively.
#
# Nine High events and 37 Low events extend across
# midnight, highlighting the distinction between
# tariff events and calendar days containing signals.
#
# All 17,520 tariff intervals are represented in the
# event dataset, corresponding to a total duration
# of 8,760 hours.
#
# The temporal heterogeneity of tariff signals
# motivates complementary analyses distinguishing
# overall energy saving from intraday load shifting.
#
# Tariff-specific consumption comparisons should
# account for the timing, duration and calendar
# distribution of price signals.
#
# Tariff events are operationally defined as
# uninterrupted sequences of intervals belonging
# to the same tariff category.
#
# This definition may differ from the official
# trial definition of a tariff event.
#
# Nominal time labels are retained until the original
# timestamp convention and the exact alignment with
# consumption profiles are established.
#
# The observed tariff distribution describes
# scheduled price signals rather than actual
# household responses.
#
# No causal conclusions are drawn at this stage.
#
# No original tariff observations are removed
# or modified.

# ============================================================
# 6.4 Tariff compatibility and analytical windows
# ============================================================

# ------------------------------------------------------------
# A. Structural compatibility with consumption profiles
# ------------------------------------------------------------
# Extract the half-hourly positions from the consumption
# dataset column names
consumption_hh_indices <- as.integer(
  sub("^hh_", "", expected_hh_columns)
)

# Inspect the available consumption positions
print(consumption_hh_indices)

# Verify correspondence between tariff and consumption
# half-hourly positions
setequal(
  consumption_hh_indices,
  unique(tariff_schedule$hh_index)
)

# Construct a nominal correspondence table
tariff_consumption_mapping <- data.frame(
  hh_index = consumption_hh_indices,
  consumption_column = expected_hh_columns,
  nominal_time = sprintf(
    "%02d:%02d",
    consumption_hh_indices %/% 2,
    (consumption_hh_indices %% 2) * 30
  )
)

print(tariff_consumption_mapping)

# Extract all available consumption dates in 2013
consumption_dates_2013 <- sort(
  unique(
    hh_daily_quality$day[
      format(hh_daily_quality$day, "%Y") == "2013"
    ]
  )
)

# Extract all available tariff dates
tariff_dates_2013 <- sort(
  unique(tariff_schedule$day)
)

# Compare the number of available dates
length(consumption_dates_2013)

length(tariff_dates_2013)

# Identify consumption dates without tariff information
consumption_dates_2013[
  !consumption_dates_2013 %in% tariff_dates_2013
]

# Identify tariff dates without consumption information
tariff_dates_2013[
  !tariff_dates_2013 %in% consumption_dates_2013
]

# Verify calendar date correspondence
setequal(
  consumption_dates_2013,
  tariff_dates_2013
)

# Structural correspondence does not independently
# establish the original timestamp convention or
# the exact alignment of measurement intervals.

# ------------------------------------------------------------
# B. Construction of daily tariff profiles
# ------------------------------------------------------------
# Sort tariff observations by date and half-hour
ordered_tariff_schedule <- tariff_schedule[
  order(
    tariff_schedule$day,
    tariff_schedule$hh_index
  ),
]

# Verify that each day contains exactly 48 intervals
stopifnot(
  all(table(ordered_tariff_schedule$day) == 48)
)

# Verify the half-hourly ordering within each day
stopifnot(
  identical(
    as.integer(ordered_tariff_schedule$hh_index),
    rep(0:47, times = 365)
  )
)

# Construct a daily categorical tariff matrix
# Each row represents one calendar day
# Each column represents one nominal half-hour
daily_tariff_matrix <- matrix(
  ordered_tariff_schedule$Tariff,
  nrow = 365,
  ncol = 48,
  byrow = TRUE
)

# Assign calendar dates to matrix rows
rownames(daily_tariff_matrix) <- as.character(
  tariff_dates_2013
)

# Assign consumption-compatible column names
colnames(daily_tariff_matrix) <- expected_hh_columns

# Inspect matrix dimensions
dim(daily_tariff_matrix)

# Inspect the first five daily tariff profiles
daily_tariff_matrix[1:5, ]

# Verify that all tariff intervals are preserved
table(daily_tariff_matrix)

# Compare matrix frequencies with the original schedule
all(
  table(daily_tariff_matrix) ==
    tariff_category_counts
)

# Construct binary matrices identifying High and Low
# tariff positions within each calendar day
high_tariff_matrix <- daily_tariff_matrix == "High"

low_tariff_matrix <- daily_tariff_matrix == "Low"

normal_tariff_matrix <- daily_tariff_matrix == "Normal"

# Verify that each interval belongs to exactly
# one tariff category
all(
  high_tariff_matrix +
    low_tariff_matrix +
    normal_tariff_matrix == 1
)

# Count the number of High and Low intervals per day
matrix_high_counts <- rowSums(high_tariff_matrix)

matrix_low_counts <- rowSums(low_tariff_matrix)

# Match matrix dates with the daily tariff summary
tariff_summary_match <- match(
  rownames(daily_tariff_matrix),
  as.character(daily_tariff_summary$day)
)

# Verify consistency with previous daily summaries
all(
  matrix_high_counts ==
    daily_tariff_summary$high_intervals[
      tariff_summary_match
    ]
)

all(
  matrix_low_counts ==
    daily_tariff_summary$low_intervals[
      tariff_summary_match
    ]
)

# Construct a provisional numerical price matrix
# using the same daily and half-hourly structure
daily_price_matrix <- matrix(
  provisional_tariff_prices[
    as.vector(daily_tariff_matrix)
  ],
  nrow = nrow(daily_tariff_matrix),
  ncol = ncol(daily_tariff_matrix),
  dimnames = dimnames(daily_tariff_matrix)
)

# Inspect numerical price matrix dimensions
dim(daily_price_matrix)

# Inspect available numerical prices
table(daily_price_matrix)

# Verify that all tariff positions have a numerical price
sum(is.na(daily_price_matrix))

# Calculate the unweighted average scheduled price
mean(daily_price_matrix)

# Compare the unweighted average scheduled price
# with the provisional Standard tariff price
mean(daily_price_matrix) -
  provisional_standard_price

# This is a time-weighted average tariff price,
# not a consumption-weighted electricity price.
# It does not represent actual household expenditure.

# ------------------------------------------------------------
# C. Tariff signal availability across candidate windows
# ------------------------------------------------------------
# Define the candidate analytical windows
tariff_candidate_windows <- data.frame(
  window = c("Jul-Dec", "Sep-Dec", "Oct-Dec"),
  start_month = c(7, 9, 10)
)

# Initialise a list for window-level tariff summaries
tariff_window_results <- vector(
  "list",
  nrow(tariff_candidate_windows)
)

# Evaluate tariff signal availability within each window
for (i in seq_len(nrow(tariff_candidate_windows))) {
  
  # Identify the current candidate window
  current_window <- tariff_candidate_windows$window[i]
  
  current_start_month <-
    tariff_candidate_windows$start_month[i]
  
  # Select half-hourly tariff observations
  current_tariff <- tariff_schedule[
    tariff_schedule$month >= current_start_month,
  ]
  
  # Select daily tariff information
  current_tariff_days <- daily_tariff_summary[
    daily_tariff_summary$month >= current_start_month,
  ]
  
  # Count High, Low and Normal intervals
  n_high <- sum(current_tariff$Tariff == "High")
  
  n_low <- sum(current_tariff$Tariff == "Low")
  
  n_normal <- sum(current_tariff$Tariff == "Normal")
  
  # Construct the window-level summary
  tariff_window_results[[i]] <- data.frame(
    window = current_window,
    n_days = nrow(current_tariff_days),
    n_intervals = nrow(current_tariff),
    high_intervals = n_high,
    low_intervals = n_low,
    normal_intervals = n_normal,
    high_hours = n_high / 2,
    low_hours = n_low / 2,
    high_pct = n_high / nrow(current_tariff) * 100,
    low_pct = n_low / nrow(current_tariff) * 100,
    annual_high_retained =
      n_high / sum(tariff_schedule$Tariff == "High") * 100,
    annual_low_retained =
      n_low / sum(tariff_schedule$Tariff == "Low") * 100,
    high_days = sum(current_tariff_days$has_high),
    low_days = sum(current_tariff_days$has_low),
    both_signal_days = sum(
      current_tariff_days$has_high &
        current_tariff_days$has_low
    ),
    normal_only_days = sum(
      !current_tariff_days$has_high &
        !current_tariff_days$has_low
    ),
    signal_days = sum(
      current_tariff_days$has_high |
        current_tariff_days$has_low
    )
  )
}

# Combine candidate window summaries
tariff_window_comparison <- do.call(
  rbind,
  tariff_window_results
)

# Calculate the percentage of days containing
# at least one High or Low tariff signal
tariff_window_comparison$signal_days_pct <-
  tariff_window_comparison$signal_days /
  tariff_window_comparison$n_days * 100

# Inspect interval-level tariff availability
print(
  tariff_window_comparison[, c(
    "window",
    "n_days",
    "n_intervals",
    "high_intervals",
    "low_intervals",
    "normal_intervals",
    "high_hours",
    "low_hours"
  )]
)

# Inspect tariff signal concentration and annual retention
print(
  tariff_window_comparison[, c(
    "window",
    "high_pct",
    "low_pct",
    "annual_high_retained",
    "annual_low_retained"
  )]
)

# Inspect day-level tariff signal availability
print(
  tariff_window_comparison[, c(
    "window",
    "high_days",
    "low_days",
    "both_signal_days",
    "normal_only_days",
    "signal_days",
    "signal_days_pct"
  )]
)

# ------------------------------------------------------------
# D. Household-level availability of tariff signal days
# ------------------------------------------------------------
# Use the preliminary candidate samples identified
# in Section 4.6, based on at least 95% overall
# coverage and at least 80% monthly coverage

# Verify that the required candidate samples exist
stopifnot(
  all(
    tariff_candidate_windows$window %in%
      names(candidate_samples)
  )
)

# Extract complete half-hourly consumption profiles
# from the year 2013
hh_complete_2013 <- hh_daily_quality[
  hh_daily_quality$hh_complete &
    format(hh_daily_quality$day, "%Y") == "2013",
  c("LCLid", "day")
]

# Verify uniqueness of household-day combinations
sum(
  duplicated(
    hh_complete_2013[, c("LCLid", "day")]
  )
)

# Match consumption dates with daily tariff information
hh_tariff_match <- match(
  hh_complete_2013$day,
  daily_tariff_summary$day
)

# Count consumption profiles without tariff information
sum(is.na(hh_tariff_match))

# Stop if any consumption date cannot be matched
stopifnot(!anyNA(hh_tariff_match))

# Attach daily tariff signal indicators
hh_complete_2013$has_high <-
  daily_tariff_summary$has_high[hh_tariff_match]

hh_complete_2013$has_low <-
  daily_tariff_summary$has_low[hh_tariff_match]

# Attach daily tariff interval counts
hh_complete_2013$high_intervals <-
  daily_tariff_summary$high_intervals[hh_tariff_match]

hh_complete_2013$low_intervals <-
  daily_tariff_summary$low_intervals[hh_tariff_match]

# Extract calendar months
hh_complete_2013$month <- as.integer(
  format(hh_complete_2013$day, "%m")
)

# Initialise lists for household-level and group-level
# tariff signal coverage summaries
household_signal_coverage <- list()

group_signal_results <- list()

acorn_signal_results <- list()

# Evaluate actual signal coverage for each candidate sample
for (i in seq_len(nrow(tariff_candidate_windows))) {
  
  # Identify the current candidate window
  current_window <- tariff_candidate_windows$window[i]
  
  current_start_month <-
    tariff_candidate_windows$start_month[i]
  
  # Retrieve the corresponding candidate sample
  current_sample <- candidate_samples[[current_window]]
  
  # Extract household identifiers
  current_ids <- as.character(current_sample$LCLid)
  
  # Verify uniqueness of selected household identifiers
  stopifnot(!anyDuplicated(current_ids))
  
  # Select complete consumption profiles belonging
  # to the current candidate sample and window
  current_records <- hh_complete_2013[
    hh_complete_2013$LCLid %in% current_ids &
      hh_complete_2013$month >= current_start_month,
  ]
  
  # Identify expected tariff signal availability
  expected_signals <- tariff_window_comparison[
    tariff_window_comparison$window == current_window,
  ]
  
  # Count available complete High and Low signal days
  # and their corresponding half-hourly intervals
  current_household_counts <- aggregate(
    cbind(
      high_days = as.integer(current_records$has_high),
      low_days = as.integer(current_records$has_low),
      high_intervals = current_records$high_intervals,
      low_intervals = current_records$low_intervals
    ),
    by = list(LCLid = current_records$LCLid),
    FUN = sum
  )
  
  # Match all selected households with their observed
  # tariff signal counts
  current_match <- match(
    current_ids,
    current_household_counts$LCLid
  )
  
  # Construct household-level coverage information
  current_coverage <- data.frame(
    LCLid = current_ids,
    stdorToU = current_sample$stdorToU,
    Acorn_grouped = current_sample$Acorn_grouped,
    high_days =
      current_household_counts$high_days[current_match],
    low_days =
      current_household_counts$low_days[current_match],
    high_intervals =
      current_household_counts$high_intervals[current_match],
    low_intervals =
      current_household_counts$low_intervals[current_match]
  )
  
  # Assign zero availability to households without
  # any complete consumption profiles in the window
  count_columns <- c(
    "high_days",
    "low_days",
    "high_intervals",
    "low_intervals"
  )
  
  for (column_name in count_columns) {
    
    current_coverage[[column_name]][
      is.na(current_coverage[[column_name]])
    ] <- 0
  }
  
  # Calculate household-level signal day coverage
  current_coverage$high_day_coverage <-
    current_coverage$high_days /
    expected_signals$high_days * 100
  
  current_coverage$low_day_coverage <-
    current_coverage$low_days /
    expected_signals$low_days * 100
  
  # Calculate household-level signal interval coverage
  current_coverage$high_interval_coverage <-
    current_coverage$high_intervals /
    expected_signals$high_intervals * 100
  
  current_coverage$low_interval_coverage <-
    current_coverage$low_intervals /
    expected_signals$low_intervals * 100
  
  # Verify that coverage percentages are valid
  coverage_columns <- c(
    "high_day_coverage",
    "low_day_coverage",
    "high_interval_coverage",
    "low_interval_coverage"
  )
  
  stopifnot(
    all(current_coverage[coverage_columns] >= 0),
    all(current_coverage[coverage_columns] <= 100)
  )
  
  # Store household-level signal coverage
  household_signal_coverage[[current_window]] <-
    current_coverage
  
  # Define a function to summarise signal coverage
  summarise_signal_coverage <- function(x) {
    
    data.frame(
      n_households = nrow(x),
      mean_high_day_coverage = mean(x$high_day_coverage),
      median_high_day_coverage = median(x$high_day_coverage),
      min_high_day_coverage = min(x$high_day_coverage),
      mean_low_day_coverage = mean(x$low_day_coverage),
      median_low_day_coverage = median(x$low_day_coverage),
      min_low_day_coverage = min(x$low_day_coverage),
      mean_high_interval_coverage =
        mean(x$high_interval_coverage),
      mean_low_interval_coverage =
        mean(x$low_interval_coverage),
      high_coverage_below_90 =
        sum(x$high_day_coverage < 90),
      low_coverage_below_90 =
        sum(x$low_day_coverage < 90),
      no_high_days = sum(x$high_days == 0),
      no_low_days = sum(x$low_days == 0)
    )
  }
  
  # Summarise coverage separately for Std and ToU
  for (tariff_group in c("Std", "ToU")) {
    
    group_records <- current_coverage[
      current_coverage$stdorToU == tariff_group,
    ]
    
    group_summary <- summarise_signal_coverage(
      group_records
    )
    
    group_signal_results[[
      paste(current_window, tariff_group, sep = "_")
    ]] <- cbind(
      data.frame(
        window = current_window,
        tariff_group = tariff_group
      ),
      group_summary
    )
    
    # Summarise coverage within each ACORN group
    for (acorn_group in valid_acorn_groups) {
      
      acorn_records <- group_records[
        group_records$Acorn_grouped == acorn_group,
      ]
      
      if (nrow(acorn_records) > 0) {
        
        acorn_summary <- summarise_signal_coverage(
          acorn_records
        )
        
        acorn_signal_results[[
          paste(
            current_window,
            tariff_group,
            acorn_group,
            sep = "_"
          )
        ]] <- cbind(
          data.frame(
            window = current_window,
            tariff_group = tariff_group,
            acorn_group = acorn_group
          ),
          acorn_summary
        )
      }
    }
  }
}

# Combine tariff group coverage summaries
group_signal_comparison <- do.call(
  rbind,
  group_signal_results
)

rownames(group_signal_comparison) <- NULL

# Inspect household counts and signal day coverage
print(
  group_signal_comparison[, c(
    "window",
    "tariff_group",
    "n_households",
    "mean_high_day_coverage",
    "median_high_day_coverage",
    "min_high_day_coverage",
    "mean_low_day_coverage",
    "median_low_day_coverage",
    "min_low_day_coverage"
  )]
)

# Inspect signal interval coverage and households
# with limited signal day availability
print(
  group_signal_comparison[, c(
    "window",
    "tariff_group",
    "mean_high_interval_coverage",
    "mean_low_interval_coverage",
    "high_coverage_below_90",
    "low_coverage_below_90",
    "no_high_days",
    "no_low_days"
  )]
)

# Combine ACORN-specific coverage summaries
acorn_signal_comparison <- do.call(
  rbind,
  acorn_signal_results
)

rownames(acorn_signal_comparison) <- NULL

# Inspect signal coverage across socioeconomic groups
print(
  acorn_signal_comparison[, c(
    "window",
    "tariff_group",
    "acorn_group",
    "n_households",
    "mean_high_day_coverage",
    "mean_low_day_coverage",
    "mean_high_interval_coverage",
    "mean_low_interval_coverage"
  )]
)

# Inspect limited signal coverage across ACORN groups
print(
  acorn_signal_comparison[, c(
    "window",
    "tariff_group",
    "acorn_group",
    "high_coverage_below_90",
    "low_coverage_below_90",
    "no_high_days",
    "no_low_days"
  )]
)

# Tariff signals are used as common calendar references
# for both Std and ToU households.
# Std households are not exposed to dynamic prices.
#
# Coverage is evaluated using complete half-hourly
# consumption profiles only.
#
# The 90% signal coverage threshold is exploratory
# and does not constitute an exclusion criterion.
#
# No final analytical window is selected.
# No original observations are removed or modified.

# Findings:
#
# The tariff schedule and the half-hourly consumption
# dataset contain the same 48 nominal half-hourly
# positions and cover all 365 calendar days of 2013.
#
# No unmatched calendar dates are identified between
# the two datasets.
#
# The structural compatibility allows tariff information
# to be associated with consumption profiles through
# calendar dates and nominal half-hourly indices.
#
# However, the original timestamp convention and exact
# temporal alignment still require confirmation.
#
# A daily categorical tariff matrix of dimensions
# 365 x 48 is successfully constructed, preserving
# all 17,520 original tariff intervals.
#
# The corresponding binary matrices correctly identify
# High, Low and Normal tariff positions and are fully
# consistent with the previously constructed daily
# tariff summaries.
#
# A provisional numerical price matrix is constructed
# without missing values.
#
# Based on the provisional tariff prices, the
# time-weighted average scheduled ToU price is
# 13.51734 pence/kWh, compared with a Standard
# tariff price of 14.23 pence/kWh.
#
# The average scheduled ToU price is approximately
# 5.01% lower than the Standard tariff price.
#
# However, this comparison assumes uniform consumption
# across half-hourly intervals and does not represent
# actual household expenditure or realised savings.
#
# The July-December candidate window contains
# 184 calendar days, 324 High intervals and
# 762 Low intervals.
#
# These correspond to 41.12% of the annual High
# intervals and 45.90% of the annual Low intervals.
#
# The September-December window contains 122 days,
# 276 High intervals and 618 Low intervals.
#
# The October-December window contains 92 days,
# 228 High intervals and 582 Low intervals.
#
# The proportion of days containing at least one
# High or Low tariff signal increases as the
# analytical window becomes shorter, from 40.22%
# in July-December to 45.08% in September-December
# and 48.91% in October-December.
#
# Therefore, shorter windows provide a higher
# concentration of tariff signals, while longer
# windows preserve a greater absolute number of
# signals and greater seasonal variability.
#
# All complete half-hourly consumption profiles
# from 2013 are successfully matched with their
# corresponding daily tariff information.
#
# No duplicated household-day combinations or
# unmatched tariff dates are identified.
#
# Household-level signal coverage is consistently
# high across all three candidate analytical windows.
#
# Mean High and Low day coverage exceeds 99%
# for both Standard and ToU households in every
# candidate window.
#
# Median High and Low day coverage is equal to
# 100% in all tariff groups and candidate windows.
#
# Within the July-December candidate sample,
# mean High day coverage is 99.50% for Standard
# households and 99.60% for ToU households.
#
# Mean Low day coverage is 99.48% for Standard
# households and 99.45% for ToU households.
#
# Mean High interval coverage is 99.54% for
# Standard households and 99.60% for ToU households.
#
# Mean Low interval coverage is 99.48% for
# Standard households and 99.43% for ToU households.
#
# These results indicate that consumption data
# availability during tariff signals is highly
# comparable between the two tariff groups.
#
# Only two Standard households in the July-December
# candidate sample exhibit High day coverage
# below 90%.
#
# Both households belong to the Adversity category.
#
# No ToU households exhibit High or Low day coverage
# below 90% in any of the candidate windows.
#
# No selected households are entirely missing
# consumption profiles for High or Low signal days.
#
# Signal coverage is also consistently high across
# all socioeconomic categories.
#
# Adversity households exhibit slightly lower
# mean High day coverage than Affluent and
# Comfortable households within both tariff groups.
#
# However, the observed differences are small
# and do not indicate substantial socioeconomic
# imbalances in signal-related data availability.
#
# These results do not eliminate potential selection
# bias associated with trial participation or
# household eligibility criteria.
#
# The July-December window remains the preferred
# preliminary candidate, retaining 3,930 households,
# including 3,135 Standard and 795 ToU households.
#
# This window provides a favourable compromise
# between sample size, temporal coverage, seasonal
# variability and tariff signal availability.
#
# The high signal coverage observed across tariff
# and socioeconomic groups does not suggest the
# need for an additional signal-specific exclusion
# criterion at this stage.
#
# The tariff schedule provides a common temporal
# reference for Standard and ToU households.
# Standard households are not exposed to dynamic
# electricity prices.
#
# Signal coverage is evaluated using complete
# half-hourly consumption profiles only, before
# the reconstruction of missing measurements.
#
# The 90% signal coverage threshold remains
# exploratory and is not used as an exclusion
# criterion.
#
# Official electricity prices and exact temporal
# alignment must be confirmed before conducting
# tariff-specific consumption and economic analyses.
#
# No final analytical window is selected.
# No original observations are removed or modified.

# ============================================================
# 7. BANK HOLIDAYS AND CALENDAR INFORMATION
# ============================================================

# ------------------------------------------------------------
# A. Dataset structure and data quality
# ------------------------------------------------------------
# Define the bank holidays file path
bank_holidays_file <- file.path(
  data_dir,
  "uk_bank_holidays.csv"
)

# Verify that the file exists
file.exists(bank_holidays_file)

# Import the bank holidays dataset
bank_holidays <- read.csv(
  bank_holidays_file,
  header = TRUE,
  stringsAsFactors = FALSE
)

# Inspect dataset dimensions
dim(bank_holidays)

# Inspect variable names
names(bank_holidays)

# Inspect variable types
str(bank_holidays)

# Inspect the first observations
head(bank_holidays, 15)

# Inspect the last observations
tail(bank_holidays, 15)

# Inspect descriptive summaries
summary(bank_holidays)

# Count missing values by variable
colSums(is.na(bank_holidays))

# Count empty values in character variables
sapply(
  bank_holidays,
  function(x) {
    if (is.character(x)) {
      sum(trimws(x) == "", na.rm = TRUE)
    } else {
      0
    }
  }
)

# Count fully duplicated observations
sum(duplicated(bank_holidays))

# Identify the date column independently of capitalisation
holiday_date_column <- names(bank_holidays)[
  tolower(names(bank_holidays)) == "bank holidays" |
    tolower(names(bank_holidays)) == "bank.holidays" |
    tolower(names(bank_holidays)) == "date" |
    tolower(names(bank_holidays)) == "day" |
    tolower(names(bank_holidays)) == "bank_holidays"
]

# Inspect the identified date column
print(holiday_date_column)

# Verify that exactly one date column is identified
stopifnot(length(holiday_date_column) == 1)

# Identify additional descriptive variables
holiday_description_columns <- setdiff(
  names(bank_holidays),
  holiday_date_column
)

# Inspect distinct values of descriptive variables
lapply(
  bank_holidays[holiday_description_columns],
  unique
)

# ------------------------------------------------------------
# B. Temporal coverage of bank holidays
# ------------------------------------------------------------
# Convert holiday dates into Date format
holiday_dates <- as.Date(
  bank_holidays[[holiday_date_column]],
  format = "%Y-%m-%d"
)

# Count dates that could not be converted
sum(is.na(holiday_dates))

# Verify successful date conversion
stopifnot(!anyNA(holiday_dates))

# Inspect the temporal range
min(holiday_dates)

max(holiday_dates)

# Count distinct holiday dates
length(unique(holiday_dates))

# Identify duplicated holiday dates
bank_holidays[
  duplicated(holiday_dates) |
    duplicated(holiday_dates, fromLast = TRUE),
]

# Count holiday observations by year
table(format(holiday_dates, "%Y"))

# Count distinct holiday dates by year
table(
  format(unique(holiday_dates), "%Y")
)

# Extract holidays within the consumption dataset period
holiday_dates_in_study <- sort(
  unique(
    holiday_dates[
      holiday_dates >= min(expected_dates) &
        holiday_dates <= max(expected_dates)
    ]
  )
)

# Inspect holiday dates within the study period
print(holiday_dates_in_study)

# Count holidays within the study period
length(holiday_dates_in_study)

# Extract holiday observations from 2012 and 2013
holiday_records_2012_2013 <- bank_holidays[
  format(holiday_dates, "%Y") %in% c("2012", "2013"),
]

# Inspect holiday names and dates
print(holiday_records_2012_2013)

# Identify the weekday associated with each holiday
holiday_weekday_summary <- data.frame(
  day = holiday_dates_in_study,
  year = as.integer(
    format(holiday_dates_in_study, "%Y")
  ),
  weekday_number = as.integer(
    format(holiday_dates_in_study, "%u")
  ),
  weekday = weekdays(holiday_dates_in_study)
)

print(holiday_weekday_summary)

# Count holidays occurring during weekends
sum(holiday_weekday_summary$weekday_number >= 6)

# Count holidays occurring during weekdays
sum(holiday_weekday_summary$weekday_number <= 5)

# Check whether holiday dates are represented
# in the consumption dataset
sum(!holiday_dates_in_study %in% daily_coverage$day)

# The geographical applicability of the holiday
# calendar must be confirmed before final classification.
# London follows the England and Wales bank holiday calendar.

# ------------------------------------------------------------
# C. Construction of a provisional common calendar
# ------------------------------------------------------------
# Construct a calendar covering the full study period
study_calendar <- data.frame(
  day = expected_dates
)

# Extract calendar year
study_calendar$year <- as.integer(
  format(study_calendar$day, "%Y")
)

# Extract calendar month
study_calendar$month <- as.integer(
  format(study_calendar$day, "%m")
)

# Extract calendar day of the month
study_calendar$day_of_month <- as.integer(
  format(study_calendar$day, "%d")
)

# Extract weekday numbers
# Monday = 1, Sunday = 7
study_calendar$weekday_number <- as.integer(
  format(study_calendar$day, "%u")
)

# Construct English weekday labels
study_calendar$weekday <- factor(
  study_calendar$weekday_number,
  levels = 1:7,
  labels = c(
    "Monday",
    "Tuesday",
    "Wednesday",
    "Thursday",
    "Friday",
    "Saturday",
    "Sunday"
  )
)

# Identify weekends
study_calendar$is_weekend <-
  study_calendar$weekday_number >= 6

# Provisionally identify bank holidays
# using the dates supplied in the dataset
study_calendar$is_bank_holiday <-
  study_calendar$day %in% holiday_dates_in_study

# Construct mutually exclusive day categories
# Bank holidays take precedence over weekends
study_calendar$day_type <- ifelse(
  study_calendar$is_bank_holiday,
  "Bank holiday",
  ifelse(
    study_calendar$is_weekend,
    "Weekend",
    "Regular weekday"
  )
)

# Define a consistent ordering of day categories
study_calendar$day_type <- factor(
  study_calendar$day_type,
  levels = c(
    "Regular weekday",
    "Weekend",
    "Bank holiday"
  )
)

# Inspect calendar dimensions
dim(study_calendar)

# Inspect the first calendar observations
head(study_calendar, 10)

# Inspect the last calendar observations
tail(study_calendar, 10)

# Verify that all calendar dates are unique
sum(duplicated(study_calendar$day))

# Verify correspondence with the expected date grid
setequal(study_calendar$day, expected_dates)

# Count missing calendar information
colSums(is.na(study_calendar))

# Inspect the distribution of day categories
table(study_calendar$day_type)

# Calculate relative frequencies
prop.table(
  table(study_calendar$day_type)
) * 100

# Inspect calendar composition by year
calendar_year_counts <- table(
  study_calendar$year,
  study_calendar$day_type
)

print(calendar_year_counts)

# Calculate within-year percentages
print(
  prop.table(calendar_year_counts, margin = 1) * 100
)

# Inspect all dates classified as bank holidays
print(
  study_calendar[
    study_calendar$is_bank_holiday,
  ]
)

# Verify that the day categories are mutually exclusive
sum(study_calendar$day_type == "Regular weekday") +
  sum(study_calendar$day_type == "Weekend") +
  sum(study_calendar$day_type == "Bank holiday") ==
  nrow(study_calendar)

# ------------------------------------------------------------
# D. Calendar composition and tariff signal distribution
# ------------------------------------------------------------
# Initialise a list for candidate window comparisons
calendar_window_results <- list()

# Compare calendar composition across candidate windows
for (i in seq_len(nrow(tariff_candidate_windows))) {
  
  # Identify the current candidate window
  current_window <- tariff_candidate_windows$window[i]
  
  current_start_month <-
    tariff_candidate_windows$start_month[i]
  
  # Select the same calendar months in 2012 and 2013
  current_calendar <- study_calendar[
    study_calendar$year %in% c(2012, 2013) &
      study_calendar$month >= current_start_month,
  ]
  
  # Count day categories separately by year
  current_calendar_counts <- table(
    current_calendar$year,
    current_calendar$day_type
  )
  
  # Calculate within-year percentages
  current_calendar_pct <- prop.table(
    current_calendar_counts,
    margin = 1
  ) * 100
  
  # Construct a candidate window summary
  calendar_window_results[[current_window]] <-
    data.frame(
      window = current_window,
      year = as.integer(
        rownames(current_calendar_counts)
      ),
      n_days = rowSums(current_calendar_counts),
      regular_weekdays = as.integer(
        current_calendar_counts[, "Regular weekday"]
      ),
      weekends = as.integer(
        current_calendar_counts[, "Weekend"]
      ),
      bank_holidays = as.integer(
        current_calendar_counts[, "Bank holiday"]
      ),
      regular_weekday_pct = as.numeric(
        current_calendar_pct[, "Regular weekday"]
      ),
      weekend_pct = as.numeric(
        current_calendar_pct[, "Weekend"]
      ),
      bank_holiday_pct = as.numeric(
        current_calendar_pct[, "Bank holiday"]
      )
    )
}

# Combine candidate window summaries
calendar_window_comparison <- do.call(
  rbind,
  calendar_window_results
)

rownames(calendar_window_comparison) <- NULL

# Inspect calendar composition across candidate windows
print(calendar_window_comparison)

# Initialise a list for calendar composition differences
calendar_difference_results <- list()

# Compare 2013 and 2012 calendar composition
for (current_window in tariff_candidate_windows$window) {
  
  # Extract the current window summary
  current_summary <- calendar_window_comparison[
    calendar_window_comparison$window == current_window,
  ]
  
  # Separate the two study years
  calendar_2012 <- current_summary[
    current_summary$year == 2012,
  ]
  
  calendar_2013 <- current_summary[
    current_summary$year == 2013,
  ]
  
  # Calculate differences in calendar composition
  # expressed in percentage points
  calendar_difference_results[[current_window]] <-
    data.frame(
      window = current_window,
      regular_weekday_difference_pp =
        calendar_2013$regular_weekday_pct -
        calendar_2012$regular_weekday_pct,
      weekend_difference_pp =
        calendar_2013$weekend_pct -
        calendar_2012$weekend_pct,
      bank_holiday_difference_pp =
        calendar_2013$bank_holiday_pct -
        calendar_2012$bank_holiday_pct
    )
}

# Combine calendar composition differences
calendar_difference_comparison <- do.call(
  rbind,
  calendar_difference_results
)

rownames(calendar_difference_comparison) <- NULL

print(calendar_difference_comparison)

# Match half-hourly tariff observations with calendar dates
tariff_calendar_match <- match(
  tariff_schedule$day,
  study_calendar$day
)

# Count unmatched tariff observations
sum(is.na(tariff_calendar_match))

# Verify that every tariff observation has calendar information
stopifnot(!anyNA(tariff_calendar_match))

# Create a separate tariff dataset with calendar information
tariff_calendar <- tariff_schedule

# Attach the three-category calendar classification
tariff_calendar$calendar_day_type <-
  study_calendar$day_type[tariff_calendar_match]

# Count tariff intervals by calendar category
calendar_tariff_counts <- table(
  tariff_calendar$calendar_day_type,
  tariff_calendar$Tariff
)

print(calendar_tariff_counts)

# Calculate tariff frequencies within each day category
calendar_tariff_pct <- prop.table(
  calendar_tariff_counts,
  margin = 1
) * 100

print(calendar_tariff_pct)

# Match daily tariff summaries with calendar information
daily_tariff_calendar_match <- match(
  daily_tariff_summary$day,
  study_calendar$day
)

# Verify complete calendar correspondence
stopifnot(!anyNA(daily_tariff_calendar_match))

# Create a separate daily tariff calendar
daily_tariff_calendar <- daily_tariff_summary

# Attach the calendar classification
daily_tariff_calendar$calendar_day_type <-
  study_calendar$day_type[daily_tariff_calendar_match]

# Count daily tariff signal types by calendar category
calendar_signal_day_counts <- table(
  daily_tariff_calendar$calendar_day_type,
  daily_tariff_calendar$tariff_day_type
)

print(calendar_signal_day_counts)

# Calculate relative frequencies within each calendar category
print(
  prop.table(
    calendar_signal_day_counts,
    margin = 1
  ) * 100
)

# Inspect tariff signals on individual bank holidays
print(
  daily_tariff_calendar[
    daily_tariff_calendar$calendar_day_type == "Bank holiday",
    c(
      "day",
      "high_intervals",
      "normal_intervals",
      "low_intervals",
      "tariff_day_type"
    )
  ]
)

# Calendar classification remains provisional until
# the geographical applicability and completeness
# of the bank holiday dataset are confirmed.
#
# Bank holidays are retained as potentially informative
# observations rather than automatically excluded.
#
# No original consumption or tariff observations
# are removed or modified.

# Findings:
#
# The bank holiday dataset contains 25 observations
# and two character variables, identifying holiday
# dates and their corresponding descriptions.
#
# No missing values, empty values, duplicated
# observations or duplicated dates are identified.
#
# The dataset contains nine holiday records for 2012,
# eight for 2013 and eight for 2014.
#
# No geographical classification is provided.
#
# Although all dates are successfully converted into
# Date format, several inconsistencies are identified
# between holiday dates and their descriptions.
#
# These inconsistencies suggest that some dates may
# have been affected by a day-month inversion during
# the original preparation of the dataset.
#
# For example, the 2012 New Year's Day substitute
# holiday is recorded in February, while the 2013
# Easter Monday holiday is recorded in January.
#
# Successful date conversion therefore establishes
# syntactic validity but does not guarantee the
# substantive correctness of calendar information.
#
# The holiday dataset also lacks information for
# 2011, despite the consumption dataset beginning
# on 2011-11-23.
#
# A provisional common calendar containing 829 dates
# and nine variables is successfully constructed.
#
# All study dates are represented exactly once,
# without missing calendar information.
#
# Three mutually exclusive day categories are defined:
# Regular weekday, Weekend and Bank holiday.
#
# Bank holidays take precedence over weekends
# in the categorical classification.
#
# Based on the original holiday dates, the provisional
# calendar contains 576 regular weekdays, 235 weekend
# days and 18 bank holidays.
#
# Preliminary comparisons indicate relatively small
# differences in calendar composition between 2012
# and 2013 across the candidate analytical windows.
#
# All tariff observations are successfully matched
# with the corresponding calendar dates.
#
# However, the identified holiday date inconsistencies
# affect both the calendar composition comparisons
# and the distribution of tariff signals by day type.
#
# Consequently, these numerical results should not
# be interpreted as definitive findings.
#
# The holiday dates must be validated against an
# official England and Wales bank holiday calendar
# before constructing the final analytical dataset.
#
# Calendar information may subsequently be used
# to distinguish consumption patterns across day
# categories and assess the robustness of results
# to differences in calendar composition.
#
# Bank holidays are not automatically excluded
# from the analytical sample.
#
# No original observations are removed or modified.

# ============================================================
# 7.1 Additional bank holiday validation
# ============================================================

# ------------------------------------------------------------
# A. Identification of potential date inconsistencies
# ------------------------------------------------------------
# Document potential day-month inversions identified
# by comparing holiday dates with their descriptions
holiday_date_issues <- data.frame(
  original_date = as.Date(c(
    "2012-02-01",
    "2012-06-04",
    "2012-09-04",
    "2012-07-05",
    "2012-04-06",
    "2012-05-06",
    "2013-01-04",
    "2013-06-05"
  )),
  proposed_date = as.Date(c(
    "2012-01-02",
    "2012-04-06",
    "2012-04-09",
    "2012-05-07",
    "2012-06-04",
    "2012-06-05",
    "2013-04-01",
    "2013-05-06"
  ))
)

# Match potentially incorrect dates with original records
holiday_issue_match <- match(
  holiday_date_issues$original_date,
  holiday_dates
)

# Verify that all potentially incorrect dates exist
stopifnot(!anyNA(holiday_issue_match))

# Attach the original holiday descriptions
holiday_date_issues$holiday_type <-
  bank_holidays$Type[holiday_issue_match]

# Compare original and proposed weekdays
holiday_date_issues$original_weekday <-
  weekdays(holiday_date_issues$original_date)

holiday_date_issues$proposed_weekday <-
  weekdays(holiday_date_issues$proposed_date)

# Inspect the proposed corrections
print(holiday_date_issues)

# Count potentially incorrect dates
nrow(holiday_date_issues)

# Calculate the proportion of potentially incorrect dates
nrow(holiday_date_issues) /
  nrow(bank_holidays) * 100

# Verify whether proposed corrections correspond
# to an inversion of the original day and month
holiday_date_issues$consistent_with_day_month_swap <-
  format(holiday_date_issues$original_date, "%d") ==
  format(holiday_date_issues$proposed_date, "%m") &
  format(holiday_date_issues$original_date, "%m") ==
  format(holiday_date_issues$proposed_date, "%d")

print(holiday_date_issues)

# ------------------------------------------------------------
# B. Identification of missing calendar years
# ------------------------------------------------------------
# Identify years represented in the consumption dataset
study_years <- unique(
  format(expected_dates, "%Y")
)

# Identify years represented in the holiday dataset
holiday_years <- unique(
  format(holiday_dates, "%Y")
)

# Identify study years without holiday information
setdiff(study_years, holiday_years)

# The proposed corrections must be validated against
# an official England and Wales bank holiday calendar.
#
# The original holiday dataset remains unchanged.
# No final calendar classification is established.

# Findings:
#
# Eight potentially incorrect holiday dates are
# identified, corresponding to 32% of the original
# bank holiday dataset.
#
# All eight inconsistencies are compatible with
# an inversion of the original day and month.
#
# The proposed corrections restore consistency
# between holiday dates, holiday descriptions
# and their expected weekdays.
#
# Six potentially incorrect dates are identified
# in 2012 and two in 2013.
#
# The observed pattern suggests a systematic
# date-format conversion error during the original
# preparation of the dataset.
#
# However, the exact mechanism responsible for
# the original error cannot be established.
#
# The proposed corrections should be documented
# against an official England and Wales bank
# holiday calendar before implementation.
#
# The original dataset also lacks holiday
# information for 2011.
#
# However, since the analytical comparison focuses
# on 2012 and 2013, extending the holiday dataset
# to include 2011 is not considered necessary.
#
# Missing holiday information for 2011 should
# not be interpreted as the absence of holidays.
#
# The eight inconsistent dates will be corrected
# during the Data Cleaning stage, following
# documented external validation that will be explicited.
#
# No additional holiday records will be introduced.
#
# The provisional calendar classifications and
# tariff distributions obtained in Section 7
# will be recalculated using the corrected dates.
#
# The original holiday dataset will be preserved
# to ensure transparency and reproducibility.
#
# No original observations are removed or modified
# during the Data Understanding stage.

# ============================================================
# 8. FINAL DATA QUALITY ASSESSMENT
# ============================================================

# ------------------------------------------------------------
# A. Summary of the main data quality issues
# ------------------------------------------------------------
# Identify households without valid socioeconomic information
invalid_acorn_ids <- household_legend$LCLid[
  !household_legend$Acorn_grouped %in% valid_acorn_groups
]

# Identify households without complete daily observations
no_complete_profile_ids <- setdiff(
  household_legend$LCLid,
  unique(complete_daily$LCLid)
)

# Identify households affected by both problems
overlapping_household_issues <- intersect(
  invalid_acorn_ids,
  no_complete_profile_ids
)

# Count households affected by both problems
length(overlapping_household_issues)

# Inspect overlapping household identifiers
print(overlapping_household_issues)

# Construct a household-level data quality summary
household_quality_summary <- data.frame(
  issue = c(
    "Original households",
    "Invalid ACORN classification",
    "No complete daily observations",
    "Both invalid ACORN and no complete observations",
    "At least one complete zero-consumption profile"
  ),
  n_households = c(
    nrow(household_legend),
    length(invalid_acorn_ids),
    length(no_complete_profile_ids),
    length(overlapping_household_issues),
    length(unique(
      hh_daily_quality$LCLid[
        hh_daily_quality$hh_complete_zero
      ]
    ))
  )
)

# Calculate percentages relative to the original sample
household_quality_summary$percentage <-
  household_quality_summary$n_households /
  nrow(household_legend) * 100

print(household_quality_summary)

# Construct a daily observation quality summary
daily_quality_summary <- data.frame(
  issue = c(
    "Original daily observations",
    "Complete daily observations",
    "Partially observed days",
    "Days without measurements",
    "Original half-hourly profiles",
    "Complete half-hourly profiles",
    "Incomplete half-hourly profiles",
    "Validated reconstructable profiles",
    "Complete zero-consumption profiles"
  ),
  n_observations = c(
    nrow(daily_consumption),
    sum(daily_consumption$energy_count == 48),
    sum(
      daily_consumption$energy_count > 0 &
        daily_consumption$energy_count < 48
    ),
    sum(daily_consumption$energy_count == 0),
    nrow(hh_daily_quality),
    sum(hh_daily_quality$hh_complete),
    sum(!hh_daily_quality$hh_complete),
    sum(reconstruction_results$validation_passed),
    sum(hh_daily_quality$hh_complete_zero)
  )
)

print(daily_quality_summary)

# Verify that the daily completeness categories
# account for all original daily observations
stopifnot(
  sum(daily_consumption$energy_count == 48) +
    sum(
      daily_consumption$energy_count > 0 &
        daily_consumption$energy_count < 48
    ) +
    sum(daily_consumption$energy_count == 0) ==
    nrow(daily_consumption)
)

# Verify that complete and incomplete half-hourly
# profiles account for all available profiles
stopifnot(
  sum(hh_daily_quality$hh_complete) +
    sum(!hh_daily_quality$hh_complete) ==
    nrow(hh_daily_quality)
)

# Verify that all incomplete half-hourly profiles
# have a corresponding validated reconstruction
sum(reconstruction_results$validation_passed) ==
  sum(!hh_daily_quality$hh_complete)

# Construct a calendar quality summary
calendar_quality_summary <- data.frame(
  issue = c(
    "Original holiday records",
    "Potentially incorrect holiday dates",
    "Missing holiday information for 2011",
    "Missing tariff timestamps",
    "Duplicated tariff timestamps"
  ),
  n = c(
    nrow(bank_holidays),
    nrow(holiday_date_issues),
    length(setdiff(study_years, holiday_years)),
    length(missing_tariff_timestamps),
    sum(duplicated(tariff_schedule$TariffDateTime))
  ),
  unit = c(
    "Records",
    "Dates",
    "Years",
    "Timestamps",
    "Timestamps"
  )
)

print(calendar_quality_summary)

# ------------------------------------------------------------
# B. Preliminary household eligibility
# ------------------------------------------------------------
# Combine households with invalid ACORN information
# and households without complete daily observations
initial_ineligible_ids <- union(
  invalid_acorn_ids,
  no_complete_profile_ids
)

# Identify households remaining after these two
# preliminary eligibility requirements
initial_eligible_ids <- setdiff(
  household_legend$LCLid,
  initial_ineligible_ids
)

# Inspect preliminary eligibility counts
length(initial_ineligible_ids)

length(initial_eligible_ids)

# Construct a preliminary eligibility summary
initial_eligibility_summary <- data.frame(
  stage = c(
    "Original household sample",
    "Valid ACORN classification",
    "Valid ACORN and at least one complete day"
  ),
  n_households = c(
    nrow(household_legend),
    nrow(household_legend) - length(invalid_acorn_ids),
    length(initial_eligible_ids)
  )
)

# Calculate retention relative to the original sample
initial_eligibility_summary$retention_pct <-
  initial_eligibility_summary$n_households /
  nrow(household_legend) * 100

print(initial_eligibility_summary)

# Initialise a list for candidate sample summaries
final_candidate_results <- list()

# Compare the three preliminary candidate samples
for (current_window in names(candidate_samples)) {

  # Retrieve the current candidate sample
  current_sample <- candidate_samples[[current_window]]

  # Verify that all candidate households satisfy
  # the initial eligibility requirements
  stopifnot(
    all(current_sample$LCLid %in% initial_eligible_ids)
  )

  # Count households by tariff group
  n_std <- sum(current_sample$stdorToU == "Std")

  n_tou <- sum(current_sample$stdorToU == "ToU")

  # Construct the candidate sample summary
  final_candidate_results[[current_window]] <-
    data.frame(
      window = current_window,
      n_households = nrow(current_sample),
      n_std = n_std,
      n_tou = n_tou,
      original_sample_retained =
        nrow(current_sample) /
        nrow(household_legend) * 100,
      eligible_sample_retained =
        nrow(current_sample) /
        length(initial_eligible_ids) * 100
    )
}

# Combine candidate sample summaries
final_candidate_comparison <- do.call(
  rbind,
  final_candidate_results
)

rownames(final_candidate_comparison) <- NULL

print(final_candidate_comparison)

# Select the preferred preliminary analytical window
# This choice remains subject to final data cleaning
preferred_window <- "Jul-Dec"

preferred_sample <- candidate_samples[[preferred_window]]

preferred_ids <- preferred_sample$LCLid

# Inspect the socioeconomic composition
preferred_acorn_counts <- table(
  preferred_sample$stdorToU,
  preferred_sample$Acorn_grouped
)

print(preferred_acorn_counts)

# Calculate socioeconomic proportions within tariff groups
preferred_acorn_pct <- prop.table(
  preferred_acorn_counts,
  margin = 1
) * 100

print(preferred_acorn_pct)

# Calculate the original socioeconomic composition
# among households with valid ACORN information
original_acorn_counts <- table(
  original_valid_households$stdorToU,
  original_valid_households$Acorn_grouped
)

original_acorn_pct <- prop.table(
  original_acorn_counts,
  margin = 1
) * 100

print(original_acorn_pct)

# Calculate changes in socioeconomic composition
# expressed in percentage points
preferred_composition_change_pp <-
  preferred_acorn_pct - original_acorn_pct

print(preferred_composition_change_pp)

# Calculate retention within each tariff and ACORN group
preferred_group_retention_pct <-
  preferred_acorn_counts /
  original_acorn_counts * 100

print(preferred_group_retention_pct)

# ------------------------------------------------------------
# C. Remaining issues within the preferred analytical window
# ------------------------------------------------------------
# Convert half-hourly profile dates into Date format
hh_quality_dates <- as.Date(hh_daily_quality$day)

# Identify observations within July-December
# of both 2012 and 2013 for the preferred sample
preferred_profile_index <-
  hh_daily_quality$LCLid %in% preferred_ids &
  format(hh_quality_dates, "%Y") %in% c("2012", "2013") &
  as.integer(format(hh_quality_dates, "%m")) >= 7

# Extract profile quality information
preferred_profile_quality <- hh_daily_quality[
  preferred_profile_index,
]

# Attach calendar year
preferred_profile_quality$year <- as.integer(
  format(
    as.Date(preferred_profile_quality$day),
    "%Y"
  )
)

# Match household socioeconomic and tariff information
preferred_profile_match <- match(
  preferred_profile_quality$LCLid,
  household_legend$LCLid
)

stopifnot(!anyNA(preferred_profile_match))

preferred_profile_quality$stdorToU <-
  household_legend$stdorToU[preferred_profile_match]

preferred_profile_quality$Acorn_grouped <-
  household_legend$Acorn_grouped[preferred_profile_match]

# Inspect the number of available profiles
nrow(preferred_profile_quality)

# Count complete and incomplete profiles by year
print(
  table(
    preferred_profile_quality$year,
    preferred_profile_quality$hh_complete
  )
)

# Count complete zero-consumption profiles by year
print(
  table(
    preferred_profile_quality$year,
    preferred_profile_quality$hh_complete_zero
  )
)

# Identify validated reconstruction records
validated_reconstruction_keys <- paste(
  reconstruction_results$LCLid[
    reconstruction_results$validation_passed
  ],
  reconstruction_results$day[
    reconstruction_results$validation_passed
  ],
  sep = "_"
)

# Construct household-day keys for the preferred sample
preferred_profile_keys <- paste(
  preferred_profile_quality$LCLid,
  preferred_profile_quality$day,
  sep = "_"
)

# Identify profiles with validated reconstructions
preferred_profile_quality$is_reconstructable <-
  preferred_profile_keys %in%
  validated_reconstruction_keys

# Verify that reconstructable profiles are incomplete
sum(
  preferred_profile_quality$is_reconstructable &
    preferred_profile_quality$hh_complete
)

# Identify profiles potentially usable after reconstruction
preferred_profile_quality$is_usable <-
  preferred_profile_quality$hh_complete |
  preferred_profile_quality$is_reconstructable

# Identify complete zero-consumption profiles
# including profiles whose missing value is recoverable
preferred_profile_quality$is_zero_after_reconstruction <-
  preferred_profile_quality$hh_complete_zero |
  (
    preferred_profile_quality$is_reconstructable &
      preferred_profile_quality$hh_zero == 47 &
      preferred_profile_quality$hh_sum == 0
  )

# Verify the reconstructed values for potentially
# all-zero incomplete profiles
preferred_zero_reconstruction_index <-
  preferred_profile_quality$is_reconstructable &
  preferred_profile_quality$hh_zero == 47 &
  preferred_profile_quality$hh_sum == 0

preferred_zero_reconstruction_match <- match(
  preferred_profile_keys[
    preferred_zero_reconstruction_index
  ],
  paste(
    reconstruction_results$LCLid,
    reconstruction_results$day,
    sep = "_"
  )
)

# Retain the zero classification only when the
# reconstructed missing value is also effectively zero
preferred_profile_quality$is_zero_after_reconstruction[
  preferred_zero_reconstruction_index
] <- abs(
  reconstruction_results$reconstructed_value[
    preferred_zero_reconstruction_match
  ]
) <= comparison_tolerance

# Summarise profile quality by year and tariff group
preferred_quality_by_group <- aggregate(
  cbind(
    available_profiles = rep(
      1L,
      nrow(preferred_profile_quality)
    ),
    complete_profiles = as.integer(
      preferred_profile_quality$hh_complete
    ),
    reconstructable_profiles = as.integer(
      preferred_profile_quality$is_reconstructable
    ),
    usable_profiles = as.integer(
      preferred_profile_quality$is_usable
    ),
    zero_profiles = as.integer(
      preferred_profile_quality$is_zero_after_reconstruction
    )
  ),
  by = list(
    year = preferred_profile_quality$year,
    tariff_group = preferred_profile_quality$stdorToU
  ),
  FUN = sum
)

# Attach the number of households in each tariff group
preferred_tariff_counts <- table(
  preferred_sample$stdorToU
)

preferred_quality_by_group$n_households <- as.integer(
  preferred_tariff_counts[
    preferred_quality_by_group$tariff_group
  ]
)

# Calculate the expected number of household-day profiles
# July-December contains 184 days in both years
preferred_quality_by_group$expected_profiles <-
  preferred_quality_by_group$n_households * 184

# Calculate coverage before reconstruction
preferred_quality_by_group$raw_coverage_pct <-
  preferred_quality_by_group$complete_profiles /
  preferred_quality_by_group$expected_profiles * 100

# Calculate potential coverage after reconstruction
preferred_quality_by_group$potential_coverage_pct <-
  preferred_quality_by_group$usable_profiles /
  preferred_quality_by_group$expected_profiles * 100

# Calculate zero-consumption frequency among usable profiles
preferred_quality_by_group$zero_profile_pct <-
  preferred_quality_by_group$zero_profiles /
  preferred_quality_by_group$usable_profiles * 100

print(preferred_quality_by_group)

# Reassess zero-consumption frequency at household level
# separately for each study year
preferred_household_quality <- aggregate(
  cbind(
    usable_profiles = as.integer(
      preferred_profile_quality$is_usable
    ),
    zero_profiles = as.integer(
      preferred_profile_quality$is_zero_after_reconstruction
    )
  ),
  by = list(
    LCLid = preferred_profile_quality$LCLid,
    year = preferred_profile_quality$year
  ),
  FUN = sum
)

# Calculate household-specific zero-consumption percentages
preferred_household_quality$zero_pct <-
  preferred_household_quality$zero_profiles /
  preferred_household_quality$usable_profiles * 100

# Attach tariff and socioeconomic information
preferred_household_match <- match(
  preferred_household_quality$LCLid,
  household_legend$LCLid
)

preferred_household_quality$stdorToU <-
  household_legend$stdorToU[preferred_household_match]

preferred_household_quality$Acorn_grouped <-
  household_legend$Acorn_grouped[preferred_household_match]

# Count household-year combinations with zero consumption
sum(preferred_household_quality$zero_pct > 0)

# Count distinct affected households
length(unique(
  preferred_household_quality$LCLid[
    preferred_household_quality$zero_pct > 0
  ]
))

# Inspect zero-consumption percentages among affected
# household-year combinations
summary(
  preferred_household_quality$zero_pct[
    preferred_household_quality$zero_pct > 0
  ]
)

# Count household-year combinations exceeding
# exploratory zero-consumption thresholds
zero_threshold_comparison <- data.frame(
  threshold = c(0, 10, 25, 50, 90, 100),
  n_household_years = sapply(
    c(0, 10, 25, 50, 90, 100),
    function(threshold) {
      if (threshold == 100) {
        sum(preferred_household_quality$zero_pct == 100)
      } else {
        sum(preferred_household_quality$zero_pct > threshold)
      }
    }
  )
)

print(zero_threshold_comparison)

# Identify household-year combinations with more
# than 50% zero-consumption profiles
preferred_high_zero_records <- preferred_household_quality[
  preferred_household_quality$zero_pct > 50,
]

# Sort potentially problematic household-year records
preferred_high_zero_records <- preferred_high_zero_records[
  order(
    preferred_high_zero_records$zero_pct,
    decreasing = TRUE
  ),
]

print(preferred_high_zero_records)

# Count distinct households with high zero-consumption frequency
length(unique(preferred_high_zero_records$LCLid))

# Inspect their distribution across years and tariff groups
print(
  table(
    preferred_high_zero_records$year,
    preferred_high_zero_records$stdorToU
  )
)

# Inspect their socioeconomic distribution
print(
  table(
    preferred_high_zero_records$stdorToU,
    preferred_high_zero_records$Acorn_grouped
  )
)

# Zero-consumption thresholds are exploratory.
# They are not automatic household exclusion criteria.

# ------------------------------------------------------------
# D. Proposed data cleaning strategy
# ------------------------------------------------------------
# Document the proposed cleaning actions without
# modifying the original datasets
cleaning_decision_log <- data.frame(
  issue = c(
    "Invalid ACORN classification",
    "No complete daily observations",
    "Partial daily observations",
    "Incomplete half-hourly profiles",
    "Systematic recording anomalies",
    "Zero-consumption profiles",
    "Extreme consumption values",
    "Staggered household entry and exit",
    "Unequal socioeconomic composition",
    "Calendar composition",
    "Incorrect bank holiday dates",
    "Missing 2011 holiday information",
    "Tariff timestamp convention",
    "Numerical tariff prices",
    "Repeated household observations"
  ),
  proposed_action = c(
    "Exclude from the main socioeconomic analytical sample",
    "Exclude if no usable profiles can be obtained",
    "Exclude from complete-profile analyses",
    "Recover missing values using validated daily totals",
    "Assess individually rather than remove entire dates",
    "Investigate persistence and perform sensitivity analyses",
    "Retain unless evidence supports a recording error",
    "Use comparable months and households in both years",
    "Report group-specific retention and composition changes",
    "Retain calendar information for subsequent analyses",
    "Correct dates after documented external validation",
    "Do not add records outside the analytical years",
    "Confirm exact temporal alignment before tariff analyses",
    "Confirm official prices before economic analyses",
    "Retain the household as the independent sampling unit"
  ),
  status = c(
    "Proposed",
    "Proposed",
    "Proposed",
    "Validated reconstruction method",
    "Requires final assessment",
    "Requires final assessment",
    "Proposed",
    "Preliminary selection",
    "Documented",
    "Proposed",
    "External validation required",
    "Agreed",
    "External validation required",
    "External validation required",
    "Agreed"
  )
)

print(cleaning_decision_log)

# Preliminary analytical design:
#
# Main comparison: July-December 2012 versus
# July-December 2013.
#
# Alternative window: September-December.
#
# Preliminary minimum coverage requirements:
# 95% overall coverage in each year and
# 80% coverage in every selected month.
#
# The final eligibility assessment will be repeated
# after reconstructing recoverable measurements and
# resolving the remaining data quality issues.
#
# Household eligibility will be evaluated jointly
# across both study years.
#
# Original data files will remain unchanged.
#
# No final analytical dataset is created during
# the Data Understanding stage.

# Findings:
#
# The final data quality assessment consolidates
# the main issues identified throughout the
# Data Understanding stage.
#
# The original dataset contains 5,566 households,
# of which 51 lack a valid ACORN classification
# and six have no complete daily observations.
#
# No overlap is identified between these two
# categories of households.
#
# Consequently, 57 households do not satisfy
# the preliminary eligibility requirements.
#
# A total of 5,509 households remain initially
# eligible, corresponding to 98.98% of the
# original household sample.
#
# The daily consumption dataset contains
# 3,510,433 household-day observations.
#
# Among these, 3,469,352 contain 48 measurements,
# 41,051 are partially observed and 30 contain
# no measurements.
#
# The half-hourly dataset contains 3,469,352
# daily consumption profiles, of which
# 3,463,866 are complete and 5,486 contain
# one missing half-hourly measurement.
#
# All 5,486 incomplete half-hourly profiles
# have a corresponding validated reconstruction.
#
# A total of 14,853 complete zero-consumption
# profiles are identified, affecting 225 households.
#
# Eight potentially incorrect bank holiday dates
# require documented external validation.
#
# Holiday information for 2011 is unavailable,
# but no additional holiday records will be
# introduced outside the analytical years.
#
# No missing or duplicated tariff timestamps
# are identified.
#
# The July-December candidate window retains
# 3,930 households, including 3,135 Standard
# and 795 ToU households.
#
# This corresponds to 70.61% of the original
# household sample and 71.34% of the initially
# eligible households.
#
# The September-December candidate window retains
# 4,239 households, while the October-December
# window retains 4,511 households.
#
# July-December remains the preferred preliminary
# analytical window because it preserves a longer
# observation period, greater seasonal variability
# and more tariff signals.
#
# The preferred sample contains 1,087 Adversity,
# 1,251 Affluent and 797 Comfortable households
# within the Standard group.
#
# The ToU group contains 210 Adversity,
# 381 Affluent and 204 Comfortable households.
#
# Temporal eligibility requirements modify the
# socioeconomic composition of both tariff groups.
#
# Within the Standard group, the Affluent
# proportion increases by 1.26 percentage points,
# while the Comfortable proportion decreases
# by 1.46 percentage points.
#
# Within the ToU group, the Affluent proportion
# increases by 3.82 percentage points, while
# the Comfortable proportion decreases by
# 3.41 percentage points.
#
# Affluent households exhibit the highest
# retention rates within both tariff groups.
#
# Comfortable households exhibit the lowest
# retention rates, particularly within the
# ToU group.
#
# These differences indicate that temporal
# eligibility is not uniform across socioeconomic
# categories and may affect the generalisability
# of subsequent results.
#
# The preferred analytical sample contains
# 1,437,082 available half-hourly daily profiles
# across the two study years.
#
# Among these, 3,908 profiles contain a missing
# measurement that can be reconstructed using
# the previously validated procedure.
#
# All reconstructable profiles within the
# preferred sample belong to 2012.
#
# Of these, 3,118 belong to Standard households
# and 790 belong to ToU households.
#
# Potential reconstruction increases 2012
# profile coverage from 98.74% to 99.28%
# within the Standard group and from 98.79%
# to 99.33% within the ToU group.
#
# Profile coverage in 2013 is already equal
# to 99.44% and 99.45% for Standard and ToU
# households, respectively.
#
# Reconstruction therefore improves overall
# data availability and reduces differences
# in coverage between the two study years.
#
# After accounting for validated reconstructions,
# 4,783 zero-consumption profiles are identified
# within the preferred analytical sample.
#
# These correspond to 1,877 profiles in 2012
# and 2,906 profiles in 2013.
#
# Zero-consumption profiles remain relatively
# infrequent at the aggregate level, accounting
# for less than 0.5% of usable profiles within
# each year and tariff group.
#
# However, zero-consumption observations are
# concentrated within a limited number of households.
#
# A total of 82 households exhibit at least
# one zero-consumption profile within the
# preferred analytical window.
#
# These households account for 107 affected
# household-year combinations.
#
# Among affected household-year combinations,
# the median proportion of zero-consumption
# profiles is 16.39%.
#
# Fifteen household-year combinations exhibit
# more than 50% zero-consumption profiles,
# corresponding to 11 distinct households.
#
# All 11 households belong to the Standard
# tariff group.
#
# Six household-year combinations exhibit
# more than 90% zero-consumption profiles.
#
# Household MAC004735 exhibits exclusively
# zero-consumption profiles during its
# available observations in 2012.
#
# The concentration of persistent zero consumption
# within Standard households requires particular
# attention before estimating tariff effects.
#
# Automatically excluding these households
# would modify only the control group and
# could affect the estimated treatment effect.
#
# Persistent zero consumption may reflect
# genuine household behaviour, prolonged absence
# or metering problems.
#
# The available information does not allow
# these explanations to be conclusively separated.
#
# Zero-consumption thresholds therefore remain
# exploratory rather than automatic exclusion
# criteria.
#
# Extreme consumption values will also be
# retained unless evidence supports their
# classification as recording errors.
#
# A cleaning decision log is constructed to
# document the identified issues, proposed
# cleaning actions and unresolved decisions.
#
# The preliminary analytical design compares
# July-December 2012 with July-December 2013,
# using September-December as an alternative
# analytical window.
#
# Preliminary eligibility requirements include
# valid ACORN information, at least 95% overall
# coverage in each study year and at least
# 80% coverage in every selected month.
#
# Final household eligibility will be reassessed
# after reconstructing recoverable measurements
# and resolving the remaining data quality issues.
#
# Household eligibility will be evaluated jointly
# across both study years.
#
# The household remains the independent
# sampling unit for subsequent statistical
# analyses.
#
# Official tariff prices, exact temporal alignment
# and the identified holiday date corrections
# require further external validation.
#
# The Data Understanding stage is now complete.
#
# No original observations have been removed
# or permanently modified.
#
# No final analytical dataset has been created.
#
# The identified issues and proposed decisions
# will guide the subsequent Data Cleaning stage.

# ============================================================
# 9. SAVE INTERMEDIATE OBJECTS
# ============================================================

# ------------------------------------------------------------
# A. Create an intermediate data directory
# ------------------------------------------------------------
# Define the directory for intermediate objects
intermediate_dir <- file.path(data_dir, "Intermediate")

# Create the directory if it does not already exist
if (!dir.exists(intermediate_dir)) {
  dir.create(intermediate_dir, recursive = TRUE)
}

# ------------------------------------------------------------
# B. Collect relevant intermediate objects
# ------------------------------------------------------------
# Store the objects required for the Data Cleaning stage
data_understanding_objects <- list(
  household_legend = household_legend,
  acorn_details = acorn_details,
  daily_consumption = daily_consumption,
  hh_daily_quality = hh_daily_quality,
  reconstruction_results = reconstruction_results,
  candidate_samples = candidate_samples,
  preferred_window = preferred_window,
  overall_requirement = overall_requirement,
  monthly_requirement = monthly_requirement,
  valid_acorn_groups = valid_acorn_groups,
  preferred_household_quality = preferred_household_quality,
  preferred_high_zero_records = preferred_high_zero_records,
  tariff_schedule = tariff_schedule,
  bank_holidays = bank_holidays,
  holiday_date_issues = holiday_date_issues,
  cleaning_decision_log = cleaning_decision_log
)

# ------------------------------------------------------------
# C. Save intermediate objects
# ------------------------------------------------------------
# Define the output file path
intermediate_file <- file.path(
  intermediate_dir,
  "data_understanding.rds"
)

# Save the selected objects in a compressed RDS file
saveRDS(
  data_understanding_objects,
  file = intermediate_file,
  compress = TRUE
)

# ------------------------------------------------------------
# D. Verify successful storage
# ------------------------------------------------------------
# Verify that the intermediate file exists
stopifnot(file.exists(intermediate_file))

# Inspect the file size in MiB
file.info(intermediate_file)$size / 1024^2

# Inspect the names of the saved objects
names(data_understanding_objects)

# Verify that the saved file can be read correctly
stopifnot(
  identical(
    readRDS(intermediate_file),
    data_understanding_objects
  )
)

# Confirm successful storage and validation
message("Intermediate objects successfully saved and validated.")