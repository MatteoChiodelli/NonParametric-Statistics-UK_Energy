# ============================================================
# NONPARAMETRIC STATISTICS - PROJECT ON THE ENERGY MARKET
# 02. DATA CLEANING
# ============================================================
# This script implements the cleaning strategies
# identified during the Data Understanding stage.
#
# Each section documents the identified problem,
# the corresponding Data Understanding reference,
# the supporting evidence and the cleaning strategy.
#
# Original data files are preserved unchanged.

# ============================================================
# 0. SETUP AND INTERMEDIATE OBJECTS
# ============================================================
# Problem:
# Repeating the entire Data Understanding stage
# would require unnecessary computational effort.

# Reference:
# Data Understanding - Section 9.

# Evidence:
# Relevant intermediate objects have already been
# saved and validated in a compressed RDS file.

# Cleaning strategy:
# Load the saved intermediate objects and verify
# their availability before implementing the
# proposed cleaning operations.

# ------------------------------------------------------------
# A. Initialise the working environment
# ------------------------------------------------------------
# Run the project setup script
source("R/00_setup.R")

# Define the intermediate data directory
intermediate_dir <- file.path(data_dir, "Intermediate")

# Define the path to the saved intermediate objects
intermediate_file <- file.path(
  intermediate_dir,
  "data_understanding.rds"
)

# Verify that the intermediate file exists
stopifnot(file.exists(intermediate_file))

# ------------------------------------------------------------
# B. Load intermediate objects
# ------------------------------------------------------------
# Read the saved intermediate objects
data_understanding_objects <- readRDS(intermediate_file)

# Inspect the available objects
print(names(data_understanding_objects))

# Restore the saved objects into the working environment
list2env(
  data_understanding_objects,
  envir = environment()
)

# Remove the redundant list
rm(data_understanding_objects)

# ------------------------------------------------------------
# C. Define the cleaned data directory
# ------------------------------------------------------------
# Define a separate directory for cleaned datasets
cleaned_dir <- file.path(data_dir, "Cleaned")

# Create the directory if it does not already exist
if (!dir.exists(cleaned_dir)) {
  dir.create(cleaned_dir, recursive = TRUE)
}

# ------------------------------------------------------------
# D. Validate the restored objects
# ------------------------------------------------------------
# Define the objects required for Data Cleaning
required_objects <- c(
  "household_legend",
  "acorn_details",
  "daily_consumption",
  "hh_daily_quality",
  "reconstruction_results",
  "candidate_samples",
  "preferred_window",
  "overall_requirement",
  "monthly_requirement",
  "valid_acorn_groups",
  "preferred_household_quality",
  "preferred_high_zero_records",
  "tariff_schedule",
  "bank_holidays",
  "holiday_date_issues",
  "cleaning_decision_log"
)

# Verify that all required objects are available
object_availability <- sapply(
  required_objects,
  exists,
  envir = .GlobalEnv,
  inherits = FALSE
)

print(object_availability)

stopifnot(all(object_availability))

# Verify the main dataset dimensions
print(dim(household_legend))
print(dim(daily_consumption))
print(dim(hh_daily_quality))
print(dim(reconstruction_results))

# Inspect the preliminary analytical parameters
print(preferred_window)
print(overall_requirement)
print(monthly_requirement)
print(valid_acorn_groups)

# Verify the availability of the output directory
stopifnot(dir.exists(cleaned_dir))

# Confirm successful initialisation
message("Data Cleaning environment successfully initialised.")

# Findings:
#
# All 16 intermediate objects are successfully
# restored from the saved RDS file.
#
# The dimensions of the restored datasets are
# consistent with the Data Understanding results.
#
# The preliminary analytical window and coverage
# requirements are successfully retrieved.
#
# A separate directory is available for storing
# the cleaned analytical datasets.
#
# The Data Cleaning environment is successfully
# initialised without repeating the previous
# computationally intensive analyses.

# ============================================================
# 1. HOUSEHOLD ELIGIBILITY AND ACORN CLASSIFICATION
# ============================================================
# Problem:
# Some households lack a valid socioeconomic
# classification.

# Reference:
# Data Understanding - Sections 1 and 8.

# Evidence:
# 51 out of 5,566 households do not belong to
# any of the three valid ACORN macro-groups.

# Cleaning strategy:
# Exclude households without valid ACORN information
# from the main socioeconomic analytical sample.
#
# Preserve their identifiers and original information
# to document the sample selection process.

# ------------------------------------------------------------
# A. Identify households with invalid ACORN information
# ------------------------------------------------------------
# Identify households with valid socioeconomic information
valid_acorn_index <-
  household_legend$Acorn_grouped %in% valid_acorn_groups

# Store households with invalid ACORN information
excluded_acorn_households <- household_legend[
  !valid_acorn_index,
]

# Count households with invalid ACORN information
print(nrow(excluded_acorn_households))

# Inspect exclusions by tariff group and ACORN category
print(
  table(
    excluded_acorn_households$stdorToU,
    excluded_acorn_households$Acorn
  )
)

# ------------------------------------------------------------
# B. Create the preliminary cleaned household dataset
# ------------------------------------------------------------
# Retain households with valid socioeconomic information
household_clean <- household_legend[
  valid_acorn_index,
]

# Reset row names
rownames(household_clean) <- NULL

# Store eligible household identifiers
eligible_acorn_ids <- household_clean$LCLid

# Inspect the cleaned household dataset
print(dim(household_clean))

# Inspect household counts by tariff and ACORN group
print(
  table(
    household_clean$stdorToU,
    household_clean$Acorn_grouped
  )
)

# Calculate retention within each tariff group
acorn_retention_pct <-
  table(household_clean$stdorToU) /
  table(household_legend$stdorToU) * 100

print(acorn_retention_pct)

# ------------------------------------------------------------
# C. Document household exclusions
# ------------------------------------------------------------
# Initialise the household exclusion log
household_exclusion_log <- data.frame(
  LCLid = excluded_acorn_households$LCLid,
  stdorToU = excluded_acorn_households$stdorToU,
  Acorn = excluded_acorn_households$Acorn,
  Acorn_grouped = excluded_acorn_households$Acorn_grouped,
  exclusion_reason = "Invalid ACORN classification",
  cleaning_section = "Section 1"
)

# Inspect the exclusion log
print(head(household_exclusion_log))

# ------------------------------------------------------------
# D. Validate the cleaning operation
# ------------------------------------------------------------
# Verify that all retained households have valid ACORN
stopifnot(
  all(household_clean$Acorn_grouped %in% valid_acorn_groups)
)

# Verify that retained household identifiers are unique
stopifnot(!anyDuplicated(household_clean$LCLid))

# Verify that retained and excluded households do not overlap
stopifnot(
  length(intersect(
    household_clean$LCLid,
    excluded_acorn_households$LCLid
  )) == 0
)

# Verify that all original households are accounted for
stopifnot(
  nrow(household_clean) +
    nrow(excluded_acorn_households) ==
    nrow(household_legend)
)

# Construct a household selection summary
acorn_cleaning_summary <- data.frame(
  stage = c(
    "Original households",
    "Excluded households",
    "Retained households"
  ),
  n_households = c(
    nrow(household_legend),
    nrow(excluded_acorn_households),
    nrow(household_clean)
  )
)

# Calculate percentages relative to the original sample
acorn_cleaning_summary$percentage <-
  acorn_cleaning_summary$n_households /
  nrow(household_legend) * 100

print(acorn_cleaning_summary)

# Confirm successful validation
message("Household ACORN cleaning successfully validated.")

# Findings:
#
# A total of 51 households are excluded due to
# invalid ACORN classifications, including 49
# classified as ACORN-U and 2 as ACORN-.
#
# The preliminary cleaned household dataset
# contains 5,515 households, corresponding to
# 99.08% of the original sample.
#
# Among the excluded households, 39 belong to
# the Standard group and 12 to the ToU group.
# Retention rates are similar across tariff
# groups: 99.12% for Standard and 98.93% for ToU.
#
# All retained households have a valid ACORN
# classification and a unique household identifier.
#
# All exclusions are documented in the household
# exclusion log, ensuring traceability throughout
# the sample selection process.
#
# The original household dataset remains unchanged.
# All validation checks are successfully passed.

# ============================================================
# 2. ACORN INFORMATION VALIDATION
# ============================================================
# Problem:
# No structural data quality issues were identified.
# However, the detailed ACORN information must be
# consistent with the retained household categories.

# Reference:
# Data Understanding - Section 2.

# Evidence:
# The ACORN dataset contains 826 rows and 20
# variables, with no missing values.
#
# The numerical information describes socioeconomic
# characteristics at the ACORN category level,
# rather than at the individual household level.

# Cleaning strategy:
# Preserve the detailed ACORN dataset without
# modifying its original values.
#
# Verify its correspondence with the retained
# household classifications and use it only
# for contextual socioeconomic interpretation.

# ------------------------------------------------------------
# A. Preserve the detailed ACORN information
# ------------------------------------------------------------
# Retain the original detailed ACORN dataset
acorn_details_clean <- acorn_details

# Inspect the retained dataset dimensions
print(dim(acorn_details_clean))

# Verify that the original values are preserved
stopifnot(identical(acorn_details_clean, acorn_details))

# ------------------------------------------------------------
# B. Verify ACORN category correspondence
# ------------------------------------------------------------
# Extract detailed ACORN categories from household data
household_acorn_categories <- sort(
  unique(household_clean$Acorn)
)

# Identify category columns in the ACORN details dataset
acorn_category_columns <- grep(
  "^ACORN\\.[A-Q]$",
  names(acorn_details_clean),
  value = TRUE
)

# Convert column names to household category notation
available_acorn_categories <- sort(
  sub("\\.", "-", acorn_category_columns)
)

# Identify household categories without descriptive information
unmatched_acorn_categories <- setdiff(
  household_acorn_categories,
  available_acorn_categories
)

# Inspect category correspondence
print(household_acorn_categories)
print(available_acorn_categories)
print(unmatched_acorn_categories)

# ------------------------------------------------------------
# C. Validate the retained ACORN information
# ------------------------------------------------------------
# Verify that all household categories are represented
stopifnot(length(unmatched_acorn_categories) == 0)

# Verify that no missing values are present
stopifnot(!anyNA(acorn_details_clean))

# Verify that all 17 detailed categories are available
stopifnot(length(available_acorn_categories) == 17)

# Confirm successful validation
message("Detailed ACORN information successfully validated.")

# Findings:
#
# The detailed ACORN dataset is preserved without
# modifications, retaining its original dimensions
# of 826 rows and 20 variables.
#
# All 17 detailed ACORN categories, from ACORN-A
# to ACORN-Q, are represented in both datasets.
# No unmatched categories or missing values
# are identified.
#
# The detailed ACORN information is retained for
# contextual socioeconomic interpretation rather
# than as individual household-level information.
#
# All validation checks are successfully passed.

# ============================================================
# 3. DAILY CONSUMPTION CLEANING
# ============================================================
# Problem:
# The daily consumption dataset contains incomplete
# and empty daily records. Some households have
# no complete daily observations.

# Reference:
# Data Understanding - Sections 3, 4.5, 5.4 and 8.

# Evidence:
# Among 3,510,433 daily records, 41,051 are partial
# and 30 contain no consumption measurements.
#
# Six households have no complete daily records
# and are absent from the half-hourly dataset.

# Cleaning strategy:
# Retain daily records containing 48 measurements.
#
# Exclude households that do not have a single
# complete daily record (48 measurements) throughout
# their entire observation period.
#
# Preserve complete daily summaries for the
# subsequent half-hourly reconstruction.
#
# Defer decisions concerning zero consumption
# and extreme values to Section 5.

# ------------------------------------------------------------
# A. Remove incomplete daily records
# ------------------------------------------------------------
# Identify complete daily observations
complete_daily_index <- daily_consumption$energy_count == 48

# Count excluded partial and empty records
print(
  table(
    daily_consumption$energy_count[!complete_daily_index]
  )
)

# Retain complete daily records
daily_complete_reference <- daily_consumption[
  complete_daily_index,
]

# Reset row names
rownames(daily_complete_reference) <- NULL

# Construct a daily record cleaning summary
daily_record_cleaning_summary <- data.frame(
  stage = c(
    "Original daily records",
    "Excluded partial records",
    "Excluded empty records",
    "Retained complete records"
  ),
  n_records = c(
    nrow(daily_consumption),
    sum(daily_consumption$energy_count > 0 &
          daily_consumption$energy_count < 48),
    sum(daily_consumption$energy_count == 0),
    nrow(daily_complete_reference)
  )
)

# Calculate percentages relative to original records
daily_record_cleaning_summary$percentage <-
  daily_record_cleaning_summary$n_records /
  nrow(daily_consumption) * 100

print(daily_record_cleaning_summary)

# ------------------------------------------------------------
# B. Identify households without complete daily records
# ------------------------------------------------------------
# Identify households represented in complete daily data
complete_daily_ids <- unique(
  daily_complete_reference$LCLid
)

# Identify eligible households without complete records
no_complete_daily_ids <- setdiff(
  household_clean$LCLid,
  complete_daily_ids
)

# Extract household information for additional exclusions
excluded_daily_households <- household_clean[
  household_clean$LCLid %in% no_complete_daily_ids,
]

# Inspect households without complete daily records
print(excluded_daily_households)

# Inspect additional exclusions by tariff and ACORN group
print(
  table(
    excluded_daily_households$stdorToU,
    excluded_daily_households$Acorn_grouped
  )
)

# ------------------------------------------------------------
# C. Update household eligibility and exclusion log
# ------------------------------------------------------------
# Document the additional household exclusions
daily_household_exclusions <- data.frame(
  LCLid = excluded_daily_households$LCLid,
  stdorToU = excluded_daily_households$stdorToU,
  Acorn = excluded_daily_households$Acorn,
  Acorn_grouped = excluded_daily_households$Acorn_grouped,
  exclusion_reason = "No complete daily records",
  cleaning_section = "Section 3"
)

# Append additional exclusions to the existing log
household_exclusion_log <- rbind(
  household_exclusion_log,
  daily_household_exclusions
)

# Remove households without complete daily observations
household_clean <- household_clean[
  !household_clean$LCLid %in% no_complete_daily_ids,
]

# Reset row names
rownames(household_clean) <- NULL

# Store updated eligible household identifiers
eligible_household_ids <- household_clean$LCLid

# Inspect updated household counts
print(dim(household_clean))

print(
  table(
    household_clean$stdorToU,
    household_clean$Acorn_grouped
  )
)

# Inspect cumulative exclusions by reason
print(
  table(household_exclusion_log$exclusion_reason)
)

# ------------------------------------------------------------
# D. Validate the cleaning operation
# ------------------------------------------------------------
# Verify that all retained daily records are complete
stopifnot(
  all(daily_complete_reference$energy_count == 48)
)

# Verify that retained daily summaries contain no missing values
stopifnot(!anyNA(daily_complete_reference))

# Verify that all eligible households have complete records
stopifnot(
  all(eligible_household_ids %in% complete_daily_ids)
)

# Verify that daily records are fully accounted for
stopifnot(
  sum(daily_record_cleaning_summary$n_records[2:4]) ==
    nrow(daily_consumption)
)

# Verify that household exclusions are unique
stopifnot(!anyDuplicated(household_exclusion_log$LCLid))

# Verify that retained and excluded households do not overlap
stopifnot(
  length(intersect(
    eligible_household_ids,
    household_exclusion_log$LCLid
  )) == 0
)

# Verify that all original households are accounted for
stopifnot(
  nrow(household_clean) +
    nrow(household_exclusion_log) ==
    nrow(household_legend)
)

# Construct a cumulative household selection summary
household_cleaning_summary <- data.frame(
  stage = c(
    "Original households",
    "Excluded: invalid ACORN",
    "Excluded: no complete daily records",
    "Currently eligible households"
  ),
  n_households = c(
    nrow(household_legend),
    nrow(excluded_acorn_households),
    nrow(excluded_daily_households),
    nrow(household_clean)
  )
)

# Calculate percentages relative to the original sample
household_cleaning_summary$percentage <-
  household_cleaning_summary$n_households /
  nrow(household_legend) * 100

print(household_cleaning_summary)

# Confirm successful validation
message("Daily consumption cleaning successfully validated.")

# Findings:
#
# A total of 41,081 incomplete daily records
# are excluded, including 41,051 partial records
# and 30 records without consumption measurements.
#
# The complete daily reference dataset contains
# 3,469,352 records, corresponding to 98.83%
# of the original daily observations.
#
# All retained daily records contain exactly
# 48 measurements and no missing summary values.
#
# Six additional households are excluded because
# they do not have a single complete daily record
# throughout their entire observation period.
# Five belong to the Standard group and one
# belongs to the ToU group.
#
# Following the ACORN and daily completeness
# exclusions, 5,509 households remain eligible,
# corresponding to 98.98% of the original sample.
#
# All 57 household exclusions are documented
# in the household exclusion log.
#
# Complete daily summaries are preserved for
# subsequent half-hourly profile reconstruction.
# Zero consumption and extreme values are retained
# pending further assessment in Section 5.
#
# All validation checks are successfully passed.

# ============================================================
# 4. TEMPORAL ALIGNMENT AND PRELIMINARY SAMPLE SELECTION
# ============================================================
# Problem:
# Households enter and leave the study at different
# times, resulting in unequal observation periods
# and heterogeneous temporal coverage.

# Reference:
# Data Understanding - Sections 4.1-4.6 and 8.

# Evidence:
# The number of observed households increases
# substantially during the first half of 2012.
#
# Comparing entire calendar years would result
# in a considerable reduction of the sample.
#
# The July-December window provides a compromise
# between sample size, temporal coverage and
# the availability of dynamic tariff signals.

# Cleaning strategy:
# Compare the same calendar months in 2012
# and 2013 using the same households.
#
# Require at least 95% overall coverage within
# each yearly window and at least 80% coverage
# within every individual month.
#
# Retain alternative temporal windows for
# subsequent sensitivity analyses.
#
# Finalise household selection only after
# half-hourly profile cleaning and reconstruction.

# ------------------------------------------------------------
# A. Define the analytical periods
# ------------------------------------------------------------
# Define the years included in the main analysis
analysis_years <- c(2012, 2013)

# Define the months included in the preferred window
analysis_months <- 7:12

# Define alternative temporal windows
alternative_windows <- c("Sep-Dec", "Oct-Dec")

# Construct the expected daily calendar for 2012
expected_dates_2012 <- seq(
  as.Date("2012-07-01"),
  as.Date("2012-12-31"),
  by = "day"
)

# Construct the expected daily calendar for 2013
expected_dates_2013 <- seq(
  as.Date("2013-07-01"),
  as.Date("2013-12-31"),
  by = "day"
)

# Combine the two analytical calendars
analysis_dates <- c(
  expected_dates_2012,
  expected_dates_2013
)

# Inspect the number of expected days per year
print(length(expected_dates_2012))
print(length(expected_dates_2013))

# ------------------------------------------------------------
# B. Formalise the coverage requirements
# ------------------------------------------------------------
# Calculate the minimum number of complete days per year
minimum_complete_days <- ceiling(
  length(expected_dates_2012) *
    overall_requirement / 100
)

# Calculate the number of expected days per month
expected_days_by_month <- table(
  format(expected_dates_2012, "%m")
)

# Calculate the minimum number of complete days per month
minimum_monthly_days <- ceiling(
  expected_days_by_month *
    monthly_requirement / 100
)

# Construct the monthly coverage requirements
monthly_coverage_requirements <- data.frame(
  month = month.name[analysis_months],
  expected_days = as.integer(expected_days_by_month),
  minimum_complete_days = as.integer(minimum_monthly_days)
)

# Inspect the coverage requirements
print(minimum_complete_days)
print(monthly_coverage_requirements)

# ------------------------------------------------------------
# C. Retrieve preliminary analytical samples
# ------------------------------------------------------------
# Retrieve the preferred preliminary sample
preliminary_sample <- candidate_samples[[preferred_window]]

# Store preliminary household identifiers
preliminary_ids <- preliminary_sample$LCLid

# Inspect the preliminary sample size
print(nrow(preliminary_sample))

# Inspect its composition by tariff and ACORN group
print(
  table(
    preliminary_sample$stdorToU,
    preliminary_sample$Acorn_grouped
  )
)

# Retrieve the alternative preliminary sample sizes
preliminary_window_sizes <- sapply(
  candidate_samples,
  nrow
)

print(preliminary_window_sizes)

# Calculate retention relative to eligible households
preliminary_retention_pct <-
  length(preliminary_ids) /
  length(eligible_household_ids) * 100

print(preliminary_retention_pct)

# ------------------------------------------------------------
# D. Validate the preliminary analytical design
# ------------------------------------------------------------
# Verify that both yearly windows have equal duration
stopifnot(
  length(expected_dates_2012) ==
    length(expected_dates_2013)
)

# Verify that all preliminary households are eligible
stopifnot(
  all(preliminary_ids %in% eligible_household_ids)
)

# Verify that preliminary household identifiers are unique
stopifnot(!anyDuplicated(preliminary_ids))

# Verify the preferred analytical window
stopifnot(preferred_window == "Jul-Dec")

# Verify the selected coverage requirements
stopifnot(
  overall_requirement == 95,
  monthly_requirement == 80
)

# Confirm successful validation
message("Preliminary temporal alignment successfully validated.")

# Findings:
#
# The preferred analytical window is defined as
# July-December in both 2012 and 2013, with
# 184 expected days in each yearly period.
#
# The overall coverage requirement corresponds
# to at least 175 complete days per yearly window.
# The monthly requirement corresponds to at least
# 24 or 25 complete days, depending on the month.
#
# The preferred preliminary sample contains
# 3,930 households, including 3,135 Standard
# households and 795 ToU households.
#
# This sample represents 71.34% of the currently
# eligible households.
#
# The alternative September-December and
# October-December windows contain 4,239 and
# 4,511 households, respectively.
#
# All three socioeconomic macro-groups are
# represented within both tariff groups.
#
# No additional households are permanently
# excluded at this stage. Final eligibility
# will be reassessed after half-hourly cleaning.
#
# All validation checks are successfully passed.

# ============================================================
# 5. HALF-HOURLY PROFILE CLEANING AND RECONSTRUCTION
# ============================================================

# ============================================================
# 5.1. HALF-HOURLY PROFILE RECONSTRUCTION
# ============================================================
# Problem:
# Some half-hourly profiles contain only 47
# measurements despite being classified as
# complete in the daily consumption dataset.

# Reference:
# Data Understanding - Sections 5.2-5.6 and 8.

# Evidence:
# A total of 5,486 half-hourly profiles contain
# exactly one missing measurement.
#
# All missing measurements were successfully
# reconstructed using the corresponding daily
# consumption totals and validated against
# the available daily summary statistics.

# Cleaning strategy:
# Apply the previously validated reconstruction
# values to the original half-hourly profiles.
#
# Preserve a reconstruction flag for each
# affected daily profile.
#
# Retain all currently eligible households
# within the selected analytical periods,
# without applying the final coverage filter.

# ------------------------------------------------------------
# A. Prepare reconstruction information
# ------------------------------------------------------------
# Define the half-hourly consumption columns
hh_columns <- paste0("hh_", 0:47)

# Define the numerical comparison tolerance
comparison_tolerance <- 1e-6

# Verify that all reconstruction values were validated
stopifnot(
  all(reconstruction_results$validation_passed)
)

# Construct unique reconstruction identifiers
reconstruction_keys <- paste(
  reconstruction_results$LCLid,
  reconstruction_results$day,
  sep = "_"
)

# Verify that reconstruction identifiers are unique
stopifnot(!anyDuplicated(reconstruction_keys))

# Verify that reconstructed values are finite
stopifnot(
  all(is.finite(reconstruction_results$reconstructed_value))
)

# Verify that negative values are within numerical tolerance
stopifnot(
  all(
    reconstruction_results$reconstructed_value >=
      -comparison_tolerance
  )
)

# Identify negligible negative reconstruction values
numerical_zero_index <-
  reconstruction_results$reconstructed_value < 0

# Report the number of numerical corrections
print(sum(numerical_zero_index))

# Correct negligible negative values caused by
# floating-point arithmetic
reconstruction_results$reconstructed_value[
  numerical_zero_index
] <- 0

# Verify non-negativity after numerical correction
stopifnot(
  all(reconstruction_results$reconstructed_value >= 0)
)

# Verify that all missing columns are valid
stopifnot(
  all(reconstruction_results$missing_column %in% hh_columns)
)

# Inspect the number of validated reconstructions
print(nrow(reconstruction_results))

# ------------------------------------------------------------
# B. Prepare the half-hourly input files
# ------------------------------------------------------------
# Define the half-hourly dataset directory
hhblock_dir <- file.path(data_dir, "hhblock_dataset")

# Identify the original half-hourly files
hhblock_files <- list.files(
  hhblock_dir,
  pattern = "^block_[0-9]+\\.csv$",
  full.names = TRUE
)

# Extract block numbers
block_numbers <- as.integer(
  sub(
    "^block_([0-9]+)\\.csv$",
    "\\1",
    basename(hhblock_files)
  )
)

# Order files by block number
hhblock_files <- hhblock_files[order(block_numbers)]

# Verify that all expected blocks are available
stopifnot(
  length(hhblock_files) == 112,
  setequal(block_numbers, 0:111)
)

# Inspect the number of available blocks
print(length(hhblock_files))

# ------------------------------------------------------------
# C. Reconstruct and retain analytical profiles
# ------------------------------------------------------------
# Initialise storage for cleaned blocks
cleaned_hh_blocks <- vector(
  "list",
  length(hhblock_files)
)

# Initialise storage for block-level cleaning summaries
hh_cleaning_log <- vector(
  "list",
  length(hhblock_files)
)

# Process one half-hourly block at a time
for (i in seq_along(hhblock_files)) {
  
  # Read the original half-hourly block
  block_data <- read.csv(
    hhblock_files[i],
    stringsAsFactors = FALSE
  )
  
  # Store the original number of profiles
  original_n <- nrow(block_data)
  
  # Verify the expected half-hourly columns
  stopifnot(all(hh_columns %in% names(block_data)))
  
  # Construct unique household-day identifiers
  block_keys <- paste(
    block_data$LCLid,
    block_data$day,
    sep = "_"
  )
  
  # Match profiles to validated reconstruction records
  reconstruction_match <- match(
    block_keys,
    reconstruction_keys
  )
  
  # Identify profiles requiring reconstruction
  reconstructed_rows <- which(
    !is.na(reconstruction_match)
  )
  
  # Extract the half-hourly consumption matrix
  block_matrix <- as.matrix(
    block_data[, hh_columns]
  )
  
  # Initialise the reconstruction flag
  block_data$is_reconstructed <- FALSE
  
  # Apply validated reconstruction values
  if (length(reconstructed_rows) > 0) {
    
    # Identify the corresponding reconstruction records
    reconstruction_index <-
      reconstruction_match[reconstructed_rows]
    
    # Identify the missing half-hourly columns
    reconstructed_columns <- match(
      reconstruction_results$missing_column[
        reconstruction_index
      ],
      hh_columns
    )
    
    # Construct matrix positions for reconstruction
    reconstruction_positions <- cbind(
      reconstructed_rows,
      reconstructed_columns
    )
    
    # Verify that reconstructed positions are missing
    stopifnot(
      all(is.na(block_matrix[reconstruction_positions]))
    )
    
    # Insert the previously validated consumption values
    block_matrix[reconstruction_positions] <-
      reconstruction_results$reconstructed_value[
        reconstruction_index
      ]
    
    # Validate reconstructed daily consumption totals
    stopifnot(
      all(
        abs(
          rowSums(
            block_matrix[reconstructed_rows, , drop = FALSE]
          ) -
            reconstruction_results$daily_consumption[
              reconstruction_index
            ]
        ) <= comparison_tolerance
      )
    )
    
    # Flag reconstructed daily profiles
    block_data$is_reconstructed[
      reconstructed_rows
    ] <- TRUE
  }
  
  # Verify that all profiles are complete and valid
  stopifnot(
    all(is.finite(block_matrix)),
    all(block_matrix >= 0)
  )
  
  # Update the half-hourly consumption columns
  block_data[, hh_columns] <- block_matrix
  
  # Convert daily dates to Date format
  block_data$day <- as.Date(block_data$day)
  
  # Identify profiles within the analytical periods
  temporal_index <- block_data$day %in% analysis_dates
  
  # Identify profiles belonging to eligible households
  household_index <-
    block_data$LCLid %in% eligible_household_ids
  
  # Combine temporal and household eligibility criteria
  retained_index <- temporal_index & household_index
  
  # Retain profiles satisfying the preliminary criteria
  cleaned_hh_blocks[[i]] <- block_data[
    retained_index,
  ]
  
  # Document the block-level cleaning operation
  hh_cleaning_log[[i]] <- data.frame(
    block = basename(hhblock_files[i]),
    original_profiles = original_n,
    reconstructed_profiles = length(reconstructed_rows),
    retained_profiles = sum(retained_index),
    retained_reconstructed_profiles = sum(
      block_data$is_reconstructed[retained_index]
    )
  )
  
  # Report processing progress
  message(
    "Processed block ", i, "/", length(hhblock_files)
  )
}

# ------------------------------------------------------------
# D. Combine and validate cleaned profiles
# ------------------------------------------------------------
# Combine all retained half-hourly profiles
hh_clean <- do.call(rbind, cleaned_hh_blocks)

# Combine the block-level cleaning summaries
hh_cleaning_summary <- do.call(rbind, hh_cleaning_log)

# Reset row names
rownames(hh_clean) <- NULL
rownames(hh_cleaning_summary) <- NULL

# Remove temporary block-level objects
rm(
  cleaned_hh_blocks,
  hh_cleaning_log,
  block_data,
  block_matrix
)

# Release unused memory
gc()

# Inspect the cleaned half-hourly dataset
print(dim(hh_clean))

# Summarise the reconstruction and filtering operations
print(
  colSums(
    hh_cleaning_summary[, -1]
  )
)

# Inspect retained reconstructed profiles
print(table(hh_clean$is_reconstructed))

# Inspect retained profiles by year
print(table(format(hh_clean$day, "%Y")))

# Verify that all original reconstructions were applied
stopifnot(
  sum(hh_cleaning_summary$reconstructed_profiles) ==
    nrow(reconstruction_results)
)

# Verify that retained profile counts are consistent
stopifnot(
  nrow(hh_clean) ==
    sum(hh_cleaning_summary$retained_profiles)
)

# Verify household and temporal eligibility
stopifnot(
  all(hh_clean$LCLid %in% eligible_household_ids),
  all(hh_clean$day %in% analysis_dates)
)

# Verify unique household-day identifiers
stopifnot(
  !anyDuplicated(
    paste(hh_clean$LCLid, hh_clean$day, sep = "_")
  )
)

# Verify that no half-hourly measurements are missing
stopifnot(!anyNA(hh_clean[, hh_columns]))

# Confirm successful reconstruction and validation
message("Half-hourly reconstruction successfully validated.")

# Findings:
#
# All 112 original half-hourly blocks are
# successfully processed.
#
# All 5,486 missing half-hourly measurements
# are recovered using the deterministic
# algebraic reconstruction strategy validated
# during the Data Understanding stage.
#
# Five negligible negative reconstruction
# values caused by floating-point arithmetic
# are corrected to zero after verifying that
# they fall within the numerical tolerance.
#
# All reconstructed daily consumption totals
# agree with the corresponding daily reference
# values within the specified tolerance.
#
# After temporal and household eligibility
# filtering, the cleaned dataset contains
# 1,865,791 daily profiles and 51 variables.
#
# The retained dataset includes 921,581
# profiles in 2012 and 944,210 in 2013.
#
# A total of 5,435 reconstructed profiles
# remain within the retained dataset and
# are identified by the reconstruction flag.
#
# All retained profiles contain 48 finite,
# non-negative consumption measurements.
# No missing measurements or duplicate
# household-day identifiers remain.
#
# The original data files remain unchanged.
# Final household coverage requirements
# have not yet been applied.
#
# All validation checks are successfully passed.

# ============================================================
# 5.2. ZERO CONSUMPTION HANDLING
# ============================================================
# Problem:
# Zero consumption may represent genuine household
# behaviour, temporary absence or recording problems.
# Its presence alone does not establish a data error.

# Reference:
# Data Understanding - Sections 3, 4.5, 5.3 and 8.

# Evidence:
# Zero consumption is observed both in individual
# half-hourly measurements and in entire daily
# profiles.
#
# Some households exhibit persistent periods
# of zero consumption.
#
# Within the preliminary analytical sample,
# households with more than 50% zero-consumption
# days in at least one year belong exclusively
# to the Standard tariff group.

# Cleaning strategy:
# Retain zero-consumption measurements and profiles
# unless independent evidence establishes an error.
#
# Introduce daily and household-level quality flags.
#
# Identify households with a high proportion
# of zero-consumption days for sensitivity analyses.
#
# Flag all-zero daily profiles as unsuitable
# for daily-total normalisation.

# ------------------------------------------------------------
# A. Identify zero-consumption daily profiles
# ------------------------------------------------------------
# Initialise the number of zero measurements per day
hh_clean$n_zero_intervals <- integer(nrow(hh_clean))

# Count zero measurements across the 48 intervals
for (column in hh_columns) {
  hh_clean$n_zero_intervals <-
    hh_clean$n_zero_intervals +
    (hh_clean[[column]] == 0)
}

# Identify profiles containing at least one zero
hh_clean$has_zero <-
  hh_clean$n_zero_intervals > 0

# Identify entirely zero-consumption profiles
hh_clean$is_zero_day <-
  hh_clean$n_zero_intervals == 48

# Identify profiles with both zero and positive values
hh_clean$is_partial_zero <-
  hh_clean$has_zero & !hh_clean$is_zero_day

# Construct a daily zero-consumption summary
zero_profile_summary <- data.frame(
  profile_type = c(
    "No zero measurements",
    "Partial zero consumption",
    "Entirely zero consumption"
  ),
  n_profiles = c(
    sum(!hh_clean$has_zero),
    sum(hh_clean$is_partial_zero),
    sum(hh_clean$is_zero_day)
  )
)

# Calculate percentages relative to retained profiles
zero_profile_summary$percentage <-
  zero_profile_summary$n_profiles /
  nrow(hh_clean) * 100

print(zero_profile_summary)

# Inspect zero-consumption days by year
print(
  table(
    format(hh_clean$day, "%Y"),
    hh_clean$is_zero_day
  )
)

# ------------------------------------------------------------
# B. Identify persistent zero-consumption households
# ------------------------------------------------------------
# Extract the observation year
hh_clean$year <- as.integer(
  format(hh_clean$day, "%Y")
)

# Construct household-year zero-consumption summaries
household_year_zero <- aggregate(
  cbind(
    observed_days = rep(1L, nrow(hh_clean)),
    zero_days = as.integer(hh_clean$is_zero_day)
  ),
  by = list(
    LCLid = hh_clean$LCLid,
    year = hh_clean$year
  ),
  FUN = sum
)

# Calculate the percentage of zero-consumption days
household_year_zero$zero_pct <-
  household_year_zero$zero_days /
  household_year_zero$observed_days * 100

# Define the high zero-consumption threshold
high_zero_threshold <- 50

# Flag household-years exceeding the threshold
household_year_zero$high_zero <-
  household_year_zero$zero_pct > high_zero_threshold

# Identify entirely zero-consumption household-years
household_year_zero$all_zero <-
  household_year_zero$zero_pct == 100

# Match household characteristics
zero_household_match <- match(
  household_year_zero$LCLid,
  household_clean$LCLid
)

# Attach tariff group
household_year_zero$stdorToU <-
  household_clean$stdorToU[zero_household_match]

# Attach socioeconomic group
household_year_zero$Acorn_grouped <-
  household_clean$Acorn_grouped[zero_household_match]

# Extract high zero-consumption household-years
high_zero_records <- household_year_zero[
  household_year_zero$high_zero,
]

# Order records by decreasing zero-consumption percentage
high_zero_records <- high_zero_records[
  order(high_zero_records$zero_pct, decreasing = TRUE),
]

# Inspect potentially problematic household-years
print(high_zero_records)

# Identify distinct high zero-consumption households
high_zero_ids <- unique(high_zero_records$LCLid)

# Count affected household-years and households
print(nrow(high_zero_records))
print(length(high_zero_ids))

# ------------------------------------------------------------
# C. Create quality flags for subsequent analyses
# ------------------------------------------------------------
# Flag profiles belonging to high zero-consumption
# household-years
household_year_keys <- paste(
  household_year_zero$LCLid,
  household_year_zero$year,
  sep = "_"
)

# Construct corresponding profile identifiers
profile_year_keys <- paste(
  hh_clean$LCLid,
  hh_clean$year,
  sep = "_"
)

# Match daily profiles to household-year summaries
profile_year_match <- match(
  profile_year_keys,
  household_year_keys
)

# Attach the household-year quality flag
hh_clean$is_high_zero_year <-
  household_year_zero$high_zero[profile_year_match]

# Flag households exceeding the threshold in either year
hh_clean$is_high_zero_household <-
  hh_clean$LCLid %in% high_zero_ids

# Identify profiles suitable for daily-total normalisation
hh_clean$can_normalise <- !hh_clean$is_zero_day

# Identify high zero-consumption households
# within the preliminary analytical sample
preliminary_high_zero_ids <- intersect(
  high_zero_ids,
  preliminary_ids
)

# Extract their household characteristics
preliminary_high_zero_households <- household_clean[
  household_clean$LCLid %in% preliminary_high_zero_ids,
]

# Inspect affected preliminary households
print(length(preliminary_high_zero_ids))

print(
  table(
    preliminary_high_zero_households$stdorToU,
    preliminary_high_zero_households$Acorn_grouped
  )
)

# Inspect profiles unsuitable for normalisation
print(table(hh_clean$can_normalise))

# ------------------------------------------------------------
# D. Validate zero-consumption handling
# ------------------------------------------------------------
# Verify that zero measurement counts are valid
stopifnot(
  all(hh_clean$n_zero_intervals >= 0),
  all(hh_clean$n_zero_intervals <= 48)
)

# Verify that all daily profiles are accounted for
stopifnot(
  sum(zero_profile_summary$n_profiles) ==
    nrow(hh_clean)
)

# Verify consistency of household-year summaries
stopifnot(
  sum(household_year_zero$observed_days) ==
    nrow(hh_clean),
  sum(household_year_zero$zero_days) ==
    sum(hh_clean$is_zero_day)
)

# Verify that all household-year matches are valid
stopifnot(
  !anyNA(zero_household_match),
  !anyNA(profile_year_match)
)

# Verify that zero-consumption percentages are valid

# Findings:
#
# Among the 1,865,791 retained daily profiles,
# 95.71% contain no zero measurements, 3.89%
# contain both zero and positive measurements,
# and 0.40% are entirely zero.
#
# A total of 7,430 entirely zero daily profiles
# are identified, including 3,159 in 2012
# and 4,271 in 2013.
#
# Using the operational threshold of 50%,
# 29 household-years corresponding to
# 23 distinct households are flagged.
#
# Within the preliminary analytical sample,
# 11 households exceed the threshold in at
# least one year. All belong to the Standard
# tariff group.
#
# Zero-consumption percentages are calculated
# relative to available daily profiles and
# should be interpreted alongside temporal
# coverage.
#
# No zero-consumption measurements, daily
# profiles or households are removed.
#
# Quality flags are introduced to support
# subsequent sensitivity analyses while
# preserving the paired household structure.
#
# A total of 7,430 entirely zero daily profiles
# are flagged as unsuitable for daily-total
# normalisation.
#
# All validation checks are successfully passed.

# ============================================================
# 5.3. EXTREME CONSUMPTION HANDLING
# ============================================================
# Problem:
# Extremely high consumption values may represent
# recording errors or genuine household behaviour.
# Their magnitude alone does not establish an error.

# Reference:
# Data Understanding - Sections 3 and 5.3.

# Evidence:
# Some households exhibit repeatedly high daily
# consumption values.
#
# Extreme daily consumption values are consistent
# across the daily and half-hourly datasets.
#
# No clear evidence of recording errors was
# identified for these observations.

# Cleaning strategy:
# Calculate daily consumption summaries from
# the cleaned half-hourly profiles.
#
# Verify consistency with the daily reference
# dataset.
#
# Flag unusually high consumption values using
# descriptive percentile thresholds.
#
# Preserve extreme observations for subsequent
# functional outlier detection and sensitivity
# analyses.

# ------------------------------------------------------------
# A. Calculate daily consumption summaries
# ------------------------------------------------------------
# Initialise daily total consumption
hh_clean$daily_total <- numeric(nrow(hh_clean))

# Initialise maximum half-hourly consumption
hh_clean$daily_peak <- numeric(nrow(hh_clean))

# Calculate daily totals and maximum consumption
# without constructing a large temporary matrix
for (column in hh_columns) {
  
  hh_clean$daily_total <-
    hh_clean$daily_total + hh_clean[[column]]
  
  hh_clean$daily_peak <- pmax(
    hh_clean$daily_peak,
    hh_clean[[column]]
  )
}

# Inspect daily total consumption
print(summary(hh_clean$daily_total))

# Inspect maximum half-hourly consumption
print(summary(hh_clean$daily_peak))

# ------------------------------------------------------------
# B. Verify consistency with daily reference data
# ------------------------------------------------------------
# Construct cleaned household-day identifiers
cleaned_profile_keys <- paste(
  hh_clean$LCLid,
  hh_clean$day,
  sep = "_"
)

# Construct daily reference identifiers
daily_reference_keys <- paste(
  daily_complete_reference$LCLid,
  daily_complete_reference$day,
  sep = "_"
)

# Match cleaned profiles to daily reference records
daily_reference_match <- match(
  cleaned_profile_keys,
  daily_reference_keys
)

# Verify that every profile has a daily reference
stopifnot(!anyNA(daily_reference_match))

# Calculate differences in daily total consumption
daily_total_difference <-
  hh_clean$daily_total -
  daily_complete_reference$energy_sum[
    daily_reference_match
  ]

# Calculate differences in maximum consumption
daily_peak_difference <-
  hh_clean$daily_peak -
  daily_complete_reference$energy_max[
    daily_reference_match
  ]

# Inspect maximum absolute differences
print(max(abs(daily_total_difference)))
print(max(abs(daily_peak_difference)))

# Verify consistency within numerical tolerance
stopifnot(
  all(abs(daily_total_difference) <= comparison_tolerance),
  all(abs(daily_peak_difference) <= comparison_tolerance)
)

# ------------------------------------------------------------
# C. Identify unusually high consumption profiles
# ------------------------------------------------------------
# Define descriptive percentile levels
extreme_percentiles <- c(0.95, 0.99, 0.999, 1)

# Calculate daily consumption thresholds
daily_total_quantiles <- quantile(
  hh_clean$daily_total,
  probs = extreme_percentiles
)

# Calculate daily peak thresholds
daily_peak_quantiles <- quantile(
  hh_clean$daily_peak,
  probs = extreme_percentiles
)

# Inspect the consumption thresholds
print(daily_total_quantiles)
print(daily_peak_quantiles)

# Define the extreme daily consumption threshold
extreme_total_threshold <- unname(
  daily_total_quantiles["99.9%"]
)

# Define the extreme daily peak threshold
extreme_peak_threshold <- unname(
  daily_peak_quantiles["99.9%"]
)

# Flag profiles with extremely high daily totals
hh_clean$is_extreme_total <-
  hh_clean$daily_total > extreme_total_threshold

# Flag profiles with extremely high daily peaks
hh_clean$is_extreme_peak <-
  hh_clean$daily_peak > extreme_peak_threshold

# Inspect the number of flagged profiles
print(
  table(
    hh_clean$is_extreme_total,
    hh_clean$is_extreme_peak
  )
)

# Identify households with extreme daily totals
extreme_total_ids <- unique(
  hh_clean$LCLid[hh_clean$is_extreme_total]
)

# Identify households with extreme daily peaks
extreme_peak_ids <- unique(
  hh_clean$LCLid[hh_clean$is_extreme_peak]
)

# Inspect the number of affected households
print(length(extreme_total_ids))
print(length(extreme_peak_ids))

# Extract the 20 highest daily consumption profiles
highest_total_index <- head(
  order(hh_clean$daily_total, decreasing = TRUE),
  20
)

highest_daily_profiles <- hh_clean[
  highest_total_index,
  c(
    "LCLid",
    "day",
    "daily_total",
    "daily_peak",
    "is_reconstructed"
  )
]

# Match household characteristics
extreme_household_match <- match(
  highest_daily_profiles$LCLid,
  household_clean$LCLid
)

# Attach tariff and socioeconomic information
highest_daily_profiles$stdorToU <-
  household_clean$stdorToU[extreme_household_match]

highest_daily_profiles$Acorn_grouped <-
  household_clean$Acorn_grouped[extreme_household_match]

# Inspect the highest consumption profiles
print(highest_daily_profiles)

# ------------------------------------------------------------
# D. Validate extreme consumption handling
# ------------------------------------------------------------
# Verify that daily consumption summaries are valid
stopifnot(
  all(is.finite(hh_clean$daily_total)),
  all(is.finite(hh_clean$daily_peak)),
  all(hh_clean$daily_total >= 0),
  all(hh_clean$daily_peak >= 0)
)

# Verify that daily peaks do not exceed daily totals
stopifnot(
  all(
    hh_clean$daily_peak <=
      hh_clean$daily_total + comparison_tolerance
  )
)

# Verify consistency with zero-consumption flags
stopifnot(
  all(
    (hh_clean$daily_total == 0) ==
      hh_clean$is_zero_day
  )
)

# Verify that no daily profiles have been removed
stopifnot(
  nrow(hh_clean) ==
    sum(hh_cleaning_summary$retained_profiles)
)

# Remove temporary matching objects
rm(
  cleaned_profile_keys,
  daily_reference_keys,
  daily_reference_match,
  daily_total_difference,
  daily_peak_difference,
  extreme_household_match
)

# Release unused memory
gc()

# Confirm successful validation
message("Extreme consumption handling successfully validated.")
stopifnot(
  all(household_year_zero$zero_pct >= 0),
  all(household_year_zero$zero_pct <= 100)
)

# Verify that normalisation flags are consistent
stopifnot(
  all(hh_clean$can_normalise == !hh_clean$is_zero_day)
)

# Verify that no daily profiles have been removed
stopifnot(
  nrow(hh_clean) ==
    sum(hh_cleaning_summary$retained_profiles)
)

# Remove temporary matching objects
rm(
  household_year_keys,
  profile_year_keys,
  profile_year_match,
  zero_household_match
)

# Release unused memory
gc()

# Confirm successful validation
message("Zero consumption handling successfully validated.")

# Findings:
#
# Daily total and maximum half-hourly consumption
# are calculated for all 1,865,791 retained
# daily profiles.
#
# Median daily consumption is 7.626 kWh,
# while mean daily consumption is 9.719 kWh.
# The maximum daily consumption is 332.556 kWh.
#
# All daily totals and maximum half-hourly
# consumption values agree with the corresponding
# daily reference statistics within the specified
# numerical tolerance.
#
# The 99.9th percentile thresholds are approximately
# 82.381 kWh for daily total consumption and
# 4.740 kWh for maximum half-hourly consumption.
#
# A total of 1,866 profiles from 101 households
# exceed the daily total threshold, while
# 1,864 profiles from 153 households exceed
# the daily peak threshold.
#
# Only 398 profiles exceed both thresholds,
# highlighting the distinction between extreme
# daily consumption and extreme consumption peaks.
#
# The 20 highest daily consumption profiles
# belong to three Standard Affluent households.
# None of these profiles has been reconstructed.
#
# Extreme observations are flagged but retained
# because their magnitude alone does not establish
# a recording error.
#
# No trimming, winsorisation or additional
# household exclusions are applied.
#
# All validation checks are successfully passed.

# ============================================================
# 5.4. FINAL HALF-HOURLY DATA VALIDATION
# ============================================================
# Problem:
# Multiple cleaning operations and quality flags
# must be jointly validated before subsequent
# analytical steps.

# Reference:
# Data Cleaning - Sections 5.1-5.3.
# Data Understanding - Section 5.5.

# Evidence:
# Missing measurements have been reconstructed,
# while zero and extreme consumption observations
# have been flagged and retained.

# Cleaning strategy:
# Verify the overall integrity of the cleaned
# half-hourly dataset and its quality indicators.
#
# Preserve the original 48-interval daily grid.
#
# Document the cleaning outcome without applying
# additional household or profile exclusions.

# ------------------------------------------------------------
# A. Validate dataset structure
# ------------------------------------------------------------
# Inspect the final half-hourly dataset dimensions
print(dim(hh_clean))

# Inspect the available variables
print(names(hh_clean))

# Verify the presence of all half-hourly columns
stopifnot(
  all(hh_columns %in% names(hh_clean))
)

# Verify that all half-hourly columns are numeric
stopifnot(
  all(sapply(hh_clean[, hh_columns], is.numeric))
)

# Verify that no missing values remain
stopifnot(!anyNA(hh_clean))

# Verify that household-day identifiers are unique
stopifnot(
  !anyDuplicated(
    paste(hh_clean$LCLid, hh_clean$day, sep = "_")
  )
)

# Verify household and temporal eligibility
stopifnot(
  all(hh_clean$LCLid %in% eligible_household_ids),
  all(hh_clean$day %in% analysis_dates)
)

# ------------------------------------------------------------
# B. Validate consumption measurements and quality flags
# ------------------------------------------------------------
# Verify finite and non-negative consumption values
# without constructing a large temporary matrix
for (column in hh_columns) {
  stopifnot(
    all(is.finite(hh_clean[[column]])),
    all(hh_clean[[column]] >= 0)
  )
}

# Verify the consistency of zero-consumption flags
stopifnot(
  all(hh_clean$has_zero ==
        (hh_clean$n_zero_intervals > 0)),
  all(hh_clean$is_zero_day ==
        (hh_clean$n_zero_intervals == 48)),
  all(hh_clean$is_partial_zero ==
        (hh_clean$has_zero & !hh_clean$is_zero_day)),
  all(hh_clean$can_normalise ==
        (hh_clean$daily_total > 0))
)

# Verify the consistency of extreme consumption flags
stopifnot(
  all(hh_clean$is_extreme_total ==
        (hh_clean$daily_total > extreme_total_threshold)),
  all(hh_clean$is_extreme_peak ==
        (hh_clean$daily_peak > extreme_peak_threshold))
)

# Verify the number of retained reconstructed profiles
stopifnot(
  sum(hh_clean$is_reconstructed) ==
    sum(hh_cleaning_summary$retained_reconstructed_profiles)
)

# ------------------------------------------------------------
# C. Summarise the cleaned half-hourly dataset
# ------------------------------------------------------------
# Match household characteristics
hh_household_match <- match(
  hh_clean$LCLid,
  household_clean$LCLid
)

# Verify that all household matches are valid
stopifnot(!anyNA(hh_household_match))

# Attach tariff group
hh_clean$stdorToU <-
  household_clean$stdorToU[hh_household_match]

# Attach socioeconomic macro-group
hh_clean$Acorn_grouped <-
  household_clean$Acorn_grouped[hh_household_match]

# Inspect daily profile counts by year and tariff group
print(
  table(
    hh_clean$year,
    hh_clean$stdorToU
  )
)

# Inspect daily profile counts by year and ACORN group
print(
  table(
    hh_clean$year,
    hh_clean$Acorn_grouped
  )
)

# Count distinct households represented in each year
print(
  tapply(
    hh_clean$LCLid,
    hh_clean$year,
    function(x) length(unique(x))
  )
)

# Construct a final half-hourly quality summary
half_hourly_quality_summary <- data.frame(
  indicator = c(
    "Retained daily profiles",
    "Distinct households",
    "Reconstructed profiles",
    "Profiles containing zero measurements",
    "Entirely zero profiles",
    "High zero-consumption households",
    "Extreme daily total profiles",
    "Extreme daily peak profiles",
    "Profiles exceeding either extreme threshold",
    "Profiles suitable for normalisation"
  ),
  count = c(
    nrow(hh_clean),
    length(unique(hh_clean$LCLid)),
    sum(hh_clean$is_reconstructed),
    sum(hh_clean$has_zero),
    sum(hh_clean$is_zero_day),
    length(high_zero_ids),
    sum(hh_clean$is_extreme_total),
    sum(hh_clean$is_extreme_peak),
    sum(
      hh_clean$is_extreme_total |
        hh_clean$is_extreme_peak
    ),
    sum(hh_clean$can_normalise)
  )
)

print(half_hourly_quality_summary)

# ------------------------------------------------------------
# D. Confirm final half-hourly data integrity
# ------------------------------------------------------------
# Verify that zero and extreme consumption handling
# did not remove any daily profiles
stopifnot(
  nrow(hh_clean) ==
    sum(hh_cleaning_summary$retained_profiles)
)

# Verify valid tariff classifications
stopifnot(
  all(hh_clean$stdorToU %in% c("Std", "ToU"))
)

# Verify valid socioeconomic classifications
stopifnot(
  all(hh_clean$Acorn_grouped %in% valid_acorn_groups)
)

# Inspect the updated dataset dimensions
print(dim(hh_clean))

# Inspect the memory occupied by the cleaned dataset
print(
  format(object.size(hh_clean), units = "Mb")
)

# Remove temporary matching information
rm(hh_household_match)

# Release unused memory
gc()

# Confirm successful validation
message("Final half-hourly data validation successfully completed.")

# Findings:
#
# The cleaned half-hourly dataset contains
# 1,865,791 daily profiles from 5,505 distinct
# households within the analytical periods.
#
# A total of 5,493 households are represented
# in 2012 and 5,298 in 2013, with 5,286
# households represented in both years.
#
# All retained profiles contain 48 finite,
# non-negative consumption measurements.
# No missing values or duplicate household-day
# identifiers remain.
#
# All reconstruction, zero-consumption and
# extreme consumption flags are consistent
# with the corresponding consumption values.
#
# Tariff and socioeconomic classifications
# are successfully attached to all profiles.
#
# The final dataset contains 65 variables
# and occupies approximately 847.3 MB
# of memory.
#
# No additional profiles are removed during
# zero and extreme consumption handling.
#
# The original 48-interval daily grid is
# preserved, including daylight saving
# transition dates.
#
# Final household coverage requirements
# have not yet been applied.
#
# All validation checks are successfully passed.

# ============================================================
# 6. TARIFF PREPARATION AND ALIGNMENT
# ============================================================

# ============================================================
# 6.1. TARIFF SCHEDULE PREPARATION
# ============================================================
# Problem:
# The original tariff schedule contains categorical
# price signals but does not include the corresponding
# numerical electricity prices.

# Reference:
# Data Understanding - Sections 6.1-6.4.
#
# Original tariff schedule:
# Data/Tariffs.xlsx
#
# Official numerical tariff prices:
# London Datastore - UK Power Networks.
# SmartMeter Energy Consumption Data in London Households.
# https://data.london.gov.uk/dataset/smartmeter-energy-consumption-data-in-london-households-vqm0d
#
# The numerical prices are explicitly reported in
# the official dataset description.

# Evidence:
# The original tariff schedule contains 17,520
# half-hourly observations covering the year 2013.
#
# Three dynamic tariff categories are available:
# High, Normal and Low.
#
# The corresponding numerical prices and the
# Standard tariff price are provided in the
# official London Datastore dataset description.

# Cleaning strategy:
# Preserve the original tariff schedule obtained
# from Data/Tariffs.xlsx.
#
# Validate the complete 48-interval daily grid.
#
# Associate each tariff category with its numerical
# price using the official London Datastore
# documentation.
#
# Retain the nominal timestamp convention until
# temporal alignment is fully verified.

# ------------------------------------------------------------
# A. Prepare and validate the tariff schedule
# ------------------------------------------------------------
# Create a working copy of the original tariff schedule
tariff_clean <- tariff_schedule

# Define the valid tariff categories
valid_tariff_categories <- c(
  "High",
  "Normal",
  "Low"
)

# Verify the required tariff variables
stopifnot(
  all(
    c("TariffDateTime", "Tariff") %in%
      names(tariff_clean)
  )
)

# Verify that all tariff categories are valid
stopifnot(
  all(tariff_clean$Tariff %in% valid_tariff_categories)
)

# Verify that timestamps are complete and unique
stopifnot(
  !anyNA(tariff_clean$TariffDateTime),
  !anyDuplicated(tariff_clean$TariffDateTime)
)

# Order tariff observations chronologically
tariff_clean <- tariff_clean[
  order(tariff_clean$TariffDateTime),
]

# Reset row names
rownames(tariff_clean) <- NULL

# Verify the expected number of observations
stopifnot(nrow(tariff_clean) == 365 * 48)

# Inspect the tariff schedule
print(head(tariff_clean))
print(tail(tariff_clean))

# ------------------------------------------------------------
# B. Construct the nominal daily tariff grid
# ------------------------------------------------------------
# Extract nominal calendar dates
# UTC is used as a computational convention only
tariff_clean$day <- as.Date(
  tariff_clean$TariffDateTime,
  tz = "UTC"
)

# Extract nominal hours
tariff_hour <- as.integer(
  format(
    tariff_clean$TariffDateTime,
    "%H",
    tz = "UTC"
  )
)

# Extract nominal minutes
tariff_minute <- as.integer(
  format(
    tariff_clean$TariffDateTime,
    "%M",
    tz = "UTC"
  )
)

# Verify half-hourly timestamp positions
stopifnot(
  all(tariff_minute %in% c(0, 30))
)

# Construct half-hourly indices from 0 to 47
tariff_clean$hh_index <-
  tariff_hour * 2 + tariff_minute / 30

# Construct matching consumption column names
tariff_clean$hh_column <- paste0(
  "hh_",
  tariff_clean$hh_index
)

# Define the expected calendar dates
expected_tariff_dates <- seq(
  as.Date("2013-01-01"),
  as.Date("2013-12-31"),
  by = "day"
)

# Verify complete calendar coverage
stopifnot(
  setequal(tariff_clean$day, expected_tariff_dates)
)

# Construct the daily tariff grid
tariff_grid_check <- table(
  tariff_clean$day,
  tariff_clean$hh_index
)

# Verify exactly one signal per daily interval
stopifnot(
  identical(dim(tariff_grid_check), c(365L, 48L)),
  all(tariff_grid_check == 1)
)

# Verify compatibility with consumption columns
stopifnot(
  setequal(tariff_clean$hh_column, hh_columns)
)

# Inspect the nominal tariff mapping
print(
  head(
    tariff_clean[
      c("day", "hh_index", "hh_column", "Tariff")
    ]
  )
)

# ------------------------------------------------------------
# C. Attach officially documented tariff prices
# ------------------------------------------------------------
# Source: London Datastore.
# Author and maintainer: UK Power Networks.
# Dataset: SmartMeter Energy Consumption Data
# in London Households.
#
# https://data.london.gov.uk/dataset/smartmeter-energy-consumption-data-in-london-households-vqm0d
#
# The official dataset description reports the
# electricity prices used in the Low Carbon London
# dynamic Time-of-Use trial in 2013.
#
# Dynamic tariff:
# High:   67.20 pence/kWh
# Normal: 11.76 pence/kWh
# Low:     3.99 pence/kWh
#
# Standard tariff:
# Flat:   14.228 pence/kWh
#
# These numerical prices complement the categorical
# tariff signals contained in Data/Tariffs.xlsx.
#
# No external consumption data or alternative
# tariff schedules are introduced.

# Store the official price source for reproducibility
tariff_price_source <- paste0(
  "https://data.london.gov.uk/dataset/",
  "smartmeter-energy-consumption-data-in-london-",
  "households-vqm0d"
)

# Define dynamic tariff prices in pence per kWh
official_tariff_prices <- c(
  High = 67.20,
  Normal = 11.76,
  Low = 3.99
)

# Define the official Standard tariff price
official_standard_price <- 14.228

# Attach scheduled dynamic tariff prices
tariff_clean$scheduled_price_pence <- unname(
  official_tariff_prices[tariff_clean$Tariff]
)

# Convert prices from pence to pounds per kWh
tariff_clean$scheduled_price_gbp <-
  tariff_clean$scheduled_price_pence / 100

# Construct an official tariff price reference table
tariff_price_reference <- data.frame(
  tariff = c("High", "Normal", "Low", "Standard"),
  price_pence = c(
    unname(official_tariff_prices),
    official_standard_price
  )
)

# Convert reference prices to pounds per kWh
tariff_price_reference$price_gbp <-
  tariff_price_reference$price_pence / 100

# Calculate price differences relative to Standard
tariff_price_reference$difference_pct <-
  (
    tariff_price_reference$price_pence /
      official_standard_price - 1
  ) * 100

# Document the source of each numerical price
tariff_price_reference$source <-
  "London Datastore - UK Power Networks"

# Attach the official source URL
tariff_price_reference$source_url <-
  tariff_price_source

# Inspect official tariff prices
print(tariff_price_reference)

# ------------------------------------------------------------
# D. Validate the prepared tariff schedule
# ------------------------------------------------------------
# Verify that scheduled prices are valid
stopifnot(
  all(is.finite(tariff_clean$scheduled_price_pence)),
  all(tariff_clean$scheduled_price_pence > 0),
  all(is.finite(tariff_clean$scheduled_price_gbp))
)

# Verify the tariff-price correspondence
stopifnot(
  all(
    tariff_clean$scheduled_price_pence ==
      unname(official_tariff_prices[tariff_clean$Tariff])
  )
)

# Verify that the original schedule is preserved
stopifnot(
  identical(
    tariff_clean$TariffDateTime,
    sort(tariff_schedule$TariffDateTime)
  ),
  identical(
    tariff_clean$Tariff,
    tariff_schedule$Tariff[
      order(tariff_schedule$TariffDateTime)
    ]
  )
)

# Verify that all timestamps are 30 minutes apart
stopifnot(
  all(
    as.numeric(
      diff(tariff_clean$TariffDateTime),
      units = "mins"
    ) == 30
  )
)

# Summarise the prepared tariff schedule
tariff_preparation_summary <- data.frame(
  tariff = valid_tariff_categories,
  n_intervals = as.integer(
    table(
      factor(
        tariff_clean$Tariff,
        levels = valid_tariff_categories
      )
    )
  )
)

# Calculate the duration of each tariff category
tariff_preparation_summary$n_hours <-
  tariff_preparation_summary$n_intervals / 2

# Calculate the percentage of annual intervals
tariff_preparation_summary$percentage <-
  tariff_preparation_summary$n_intervals /
  nrow(tariff_clean) * 100

# Attach official prices
tariff_preparation_summary$price_pence <- unname(
  official_tariff_prices[
    tariff_preparation_summary$tariff
  ]
)

# Inspect the final tariff preparation summary
print(tariff_preparation_summary)

# Inspect the prepared tariff dataset
print(dim(tariff_clean))
print(names(tariff_clean))

# Confirm successful validation
message("Tariff schedule preparation successfully validated.")

# Findings:
#
# The original tariff schedule is successfully
# preserved and contains 17,520 half-hourly
# intervals covering the entire year 2013.
#
# Each calendar day contains exactly 48 tariff
# intervals, with no missing or duplicated
# timestamps.
#
# The nominal tariff grid is compatible with
# the 48 half-hourly consumption columns.
#
# Numerical electricity prices are obtained
# from the official London Datastore dataset
# description provided by UK Power Networks.
#
# The High, Normal and Low tariff prices are
# 67.20, 11.76 and 3.99 pence per kWh,
# respectively.
#
# The Standard tariff price is 14.228 pence
# per kWh.
#
# High and Low tariff signals account for
# approximately 4.50% and 9.47% of annual
# half-hourly intervals, respectively.
#
# The numerical price source and its URL
# are explicitly stored in the tariff price
# reference table for reproducibility.
#
# The prepared tariff dataset contains
# 17,520 observations and 12 variables.
#
# No original tariff observations are removed
# or modified.
#
# All validation checks are successfully passed.
#
# The exact temporal convention remains to be
# verified before definitive tariff-consumption
# alignment.

# ============================================================
# 6.2. TEMPORAL CONVENTION AND TREATMENT DEFINITION
# ============================================================
# Problem:
# Consumption and tariff timestamps must refer
# to the same measurement intervals.
#
# Household tariff group membership must also
# be distinguished from actual treatment exposure.

# Reference:
# Data Understanding - Section 5.5.
# Data Cleaning - Section 6.1.
#
# London Datastore - UK Power Networks.
# https://data.london.gov.uk/dataset/smartmeter-energy-consumption-data-in-london-households-vqm0d
#
# Schofield et al. (2015).
# Low Carbon London project: Data from the dynamic
# time-of-use electricity pricing trial, 2013.
# UK Data Service, Study Number 7857.
# User Guide - Section 3.3, pages 3-4.
# https://doc.ukdataservice.ac.uk/doc/7857/mrdoc/pdf/7857_userguide.pdf
#
# Tindemans (2023).
# Low Carbon London smart meter data (refactored).
# TU Delft - 4TU.ResearchData.
# https://doi.org/10.4121/FBBE775B-48D8-469F-A39B-B64488BFD6FD

# Evidence:
# The original consumption timestamps are
# expressed in GMT and refer to the end of
# each half-hour measurement interval.
#
# The documented research data release also
# uses GMT end-of-interval tariff timestamps.
#
# Both available datasets preserve a fixed
# 48-interval daily grid.
#
# The exact timestamp transformations applied
# to the Kaggle consumption profiles remain
# unverified.
#
# The dynamic tariff was implemented during
# the 2013 calendar year.

# Cleaning strategy:
# Preserve the original nominal temporal grid.
#
# Do not apply seasonal clock adjustments.
#
# Document the remaining uncertainty concerning
# the exact tariff-consumption interval mapping.
#
# Define treatment exposure using household
# tariff group membership and calendar year.
#
# Retain the original household classifications.

# ------------------------------------------------------------
# A. Document the temporal convention
# ------------------------------------------------------------
# Define the documented original time zone
original_time_zone <- "GMT"

# Define the computational time zone
computational_time_zone <- "UTC"

# Define the original consumption timestamp convention
original_timestamp_convention <- "End of interval"

# Define the working alignment convention
working_alignment_convention <- "Nominal date and interval"

# Document whether the exact mapping has been verified
exact_interval_alignment_verified <- FALSE

# Construct a temporal convention reference table
temporal_convention_reference <- data.frame(
  aspect = c(
    "Original consumption time zone",
    "Original consumption timestamp",
    "Documented research tariff time zone",
    "Documented research tariff timestamp",
    "Computational time zone",
    "Kaggle interval mapping",
    "Local tariff file timestamp convention",
    "Working alignment convention"
  ),
  convention = c(
    original_time_zone,
    original_timestamp_convention,
    "GMT",
    "End of interval",
    computational_time_zone,
    "Not fully verified",
    "Not fully verified",
    working_alignment_convention
  ),
  status = c(
    "Documented",
    "Documented",
    "Documented",
    "Documented",
    "Computational choice",
    "Unresolved",
    "Unresolved",
    "Working assumption"
  )
)

# Inspect the temporal convention reference
print(temporal_convention_reference)

# ------------------------------------------------------------
# B. Verify the daylight saving transition grid
# ------------------------------------------------------------
# Define UK daylight saving transition dates
dst_transition_dates <- as.Date(
  c(
    "2012-03-25",
    "2012-10-28",
    "2013-03-31",
    "2013-10-27"
  )
)

# Identify transition dates within the analysis windows
analysis_dst_dates <- dst_transition_dates[
  dst_transition_dates %in% analysis_dates
]

# Inspect relevant transition dates
print(analysis_dst_dates)

# Identify consumption profiles on transition dates
dst_consumption_index <-
  hh_clean$day %in% analysis_dst_dates

# Count consumption profiles on transition dates
dst_consumption_summary <- table(
  hh_clean$day[dst_consumption_index]
)

print(dst_consumption_summary)

# Verify the presence of all 48 consumption columns
stopifnot(
  length(hh_columns) == 48,
  all(hh_columns %in% names(hh_clean))
)

# Verify complete consumption measurements
# on the retained transition dates
stopifnot(
  !anyNA(
    hh_clean[
      dst_consumption_index,
      hh_columns
    ]
  )
)

# Identify tariff intervals on 2013 transition dates
dst_tariff_index <-
  tariff_clean$day %in% dst_transition_dates

# Count tariff intervals on transition dates
dst_tariff_summary <- table(
  tariff_clean$day[dst_tariff_index]
)

print(dst_tariff_summary)

# Verify exactly 48 tariff intervals per transition day
stopifnot(
  length(dst_tariff_summary) == 2,
  all(dst_tariff_summary == 48)
)

# Inspect tariff categories on transition dates
print(
  table(
    tariff_clean$day[dst_tariff_index],
    tariff_clean$Tariff[dst_tariff_index]
  )
)

# ------------------------------------------------------------
# C. Define treatment exposure
# ------------------------------------------------------------
# Define the dynamic tariff intervention year
intervention_year <- 2013L

# Define the baseline year
baseline_year <- 2012L

# Verify the analytical years
stopifnot(
  all(
    hh_clean$year %in%
      c(baseline_year, intervention_year)
  )
)

# Identify households assigned to the dynamic tariff
hh_clean$is_treatment_group <-
  hh_clean$stdorToU == "ToU"

# Identify the intervention period
hh_clean$is_post_period <-
  hh_clean$year == intervention_year

# Identify scheduled dynamic tariff exposure
hh_clean$is_dynamic_exposure <-
  hh_clean$is_treatment_group &
  hh_clean$is_post_period

# Define the four experimental design cells
hh_clean$design_cell <- factor(
  paste(
    hh_clean$stdorToU,
    hh_clean$year,
    sep = "_"
  ),
  levels = c(
    "Std_2012",
    "Std_2013",
    "ToU_2012",
    "ToU_2013"
  )
)

# Define the assigned tariff regime
hh_clean$tariff_regime <- factor(
  ifelse(
    hh_clean$is_dynamic_exposure,
    "Dynamic",
    "Non-dynamic"
  ),
  levels = c("Non-dynamic", "Dynamic")
)

# Inspect treatment exposure by year and group
print(
  table(
    hh_clean$year,
    hh_clean$stdorToU,
    hh_clean$is_dynamic_exposure
  )
)

# Inspect the four experimental design cells
print(table(hh_clean$design_cell))

# Inspect the assigned tariff regimes
print(
  table(
    hh_clean$year,
    hh_clean$tariff_regime
  )
)

# ------------------------------------------------------------
# D. Validate treatment and temporal definitions
# ------------------------------------------------------------
# Verify that no baseline profiles are exposed
# to the dynamic tariff
stopifnot(
  !any(
    hh_clean$is_dynamic_exposure[
      hh_clean$year == baseline_year
    ]
  )
)

# Verify that Standard households are never
# classified as dynamically exposed
stopifnot(
  !any(
    hh_clean$is_dynamic_exposure[
      hh_clean$stdorToU == "Std"
    ]
  )
)

# Verify that all ToU profiles in 2013 are
# classified as dynamically exposed
stopifnot(
  all(
    hh_clean$is_dynamic_exposure[
      hh_clean$stdorToU == "ToU" &
        hh_clean$year == intervention_year
    ]
  )
)

# Verify consistency of the experimental design cells
stopifnot(
  !anyNA(hh_clean$design_cell),
  all(
    hh_clean$is_dynamic_exposure ==
      (hh_clean$design_cell == "ToU_2013")
  )
)

# Verify consistency of the assigned tariff regime
stopifnot(
  all(
    hh_clean$is_dynamic_exposure ==
      (hh_clean$tariff_regime == "Dynamic")
  )
)

# Verify that no daily profiles have been removed
stopifnot(
  nrow(hh_clean) ==
    sum(hh_cleaning_summary$retained_profiles)
)

# Construct a treatment definition summary
treatment_definition_summary <- data.frame(
  design_cell = levels(hh_clean$design_cell),
  treatment_group = c(FALSE, FALSE, TRUE, TRUE),
  post_period = c(FALSE, TRUE, FALSE, TRUE),
  dynamic_exposure = c(FALSE, FALSE, FALSE, TRUE),
  n_profiles = as.integer(
    table(hh_clean$design_cell)
  )
)

# Inspect the treatment definition summary
print(treatment_definition_summary)

# Inspect the updated consumption dataset
print(dim(hh_clean))

# Remove temporary logical indices
rm(
  dst_consumption_index,
  dst_tariff_index
)

# Release unused memory
gc()

# Confirm successful structural validation
message(
  "Temporal and treatment definitions successfully validated."
)

# Report the remaining alignment uncertainty
message(
  "Exact tariff-consumption interval alignment remains unverified."
)

# Findings:
#
# The temporal convention and the remaining
# alignment uncertainty are explicitly documented
# in a dedicated reference table.
#
# The original nominal 48-interval daily grid
# is preserved without seasonal clock adjustments.
#
# A total of 5,453 and 5,131 complete consumption
# profiles are available on the autumn daylight
# saving transition dates of 2012 and 2013,
# respectively.
#
# Both daylight saving transition dates in 2013
# contain exactly 48 tariff intervals, all
# classified as Normal.
#
# Treatment group membership is successfully
# distinguished from intervention-period exposure.
#
# Only ToU households observed in 2013 are
# classified as exposed to the dynamic tariff
# according to the experimental design.
#
# The four design cells contain 735,698,
# 752,615, 185,883 and 191,595 daily profiles
# for Std_2012, Std_2013, ToU_2012 and ToU_2013,
# respectively.
#
# Five treatment-related variables are added
# to the cleaned consumption dataset.
#
# The updated dataset contains 1,865,791
# daily profiles and 70 variables.
#
# No consumption measurements or daily profiles
# are modified or removed.
#
# All structural validation checks are
# successfully passed.
#
# Exact tariff-consumption interval alignment
# remains unverified and will be addressed
# through alignment sensitivity analyses.

# ============================================================
# 6.3. TARIFF-CONSUMPTION ALIGNMENT
# ============================================================
# Problem:
# Consumption profiles and tariff signals are
# stored in different data structures.
#
# Their integration must preserve the original
# half-hourly grid and avoid unnecessary
# duplication of tariff information.

# Reference:
# Data Understanding - Section 6.4.
# Data Cleaning - Sections 6.1 and 6.2.

# Evidence:
# The prepared tariff schedule contains 365 days
# with exactly 48 intervals per day.
#
# Consumption profiles contain the corresponding
# 48 nominal half-hourly positions.
#
# Exact temporal alignment remains unverified.

# Cleaning strategy:
# Construct daily tariff and price matrices.
#
# Link consumption profiles to the corresponding
# tariff dates without expanding the dataset.
#
# Preserve the distinction between scheduled
# tariff signals and assigned tariff exposure.
#
# Prepare alternative alignments shifted by
# one half-hour in either direction.
#
# Retain the original consumption measurements.

# ------------------------------------------------------------
# A. Construct daily tariff and price matrices
# ------------------------------------------------------------
# Order the tariff schedule by date and interval
ordered_tariff_clean <- tariff_clean[
  order(
    tariff_clean$day,
    tariff_clean$hh_index
  ),
]

# Define the ordered tariff dates
tariff_matrix_dates <- sort(
  unique(ordered_tariff_clean$day)
)

# Define matrix dimension names
tariff_matrix_dimnames <- list(
  as.character(tariff_matrix_dates),
  hh_columns
)

# Construct the daily categorical tariff matrix
daily_tariff_matrix <- matrix(
  ordered_tariff_clean$Tariff,
  nrow = length(tariff_matrix_dates),
  ncol = length(hh_columns),
  byrow = TRUE,
  dimnames = tariff_matrix_dimnames
)

# Construct the daily numerical price matrix
# Prices are expressed in pounds per kWh
daily_price_matrix <- matrix(
  ordered_tariff_clean$scheduled_price_gbp,
  nrow = length(tariff_matrix_dates),
  ncol = length(hh_columns),
  byrow = TRUE,
  dimnames = tariff_matrix_dimnames
)

# Inspect matrix dimensions
print(dim(daily_tariff_matrix))
print(dim(daily_price_matrix))

# Inspect the first tariff intervals
print(daily_tariff_matrix[1:3, 1:8])

# Inspect the corresponding numerical prices
print(daily_price_matrix[1:3, 1:8])

# Construct logical matrices for each tariff category
high_tariff_matrix <- daily_tariff_matrix == "High"

normal_tariff_matrix <- daily_tariff_matrix == "Normal"

low_tariff_matrix <- daily_tariff_matrix == "Low"

# Verify that every interval belongs to one category
stopifnot(
  all(
    high_tariff_matrix +
      normal_tariff_matrix +
      low_tariff_matrix == 1
  )
)

# Verify matrix dimensions and identifiers
stopifnot(
  identical(
    dim(daily_tariff_matrix),
    c(365L, 48L)
  ),
  identical(
    dimnames(daily_tariff_matrix),
    dimnames(daily_price_matrix)
  ),
  identical(
    colnames(daily_tariff_matrix),
    hh_columns
  ),
  !anyNA(daily_tariff_matrix),
  !anyNA(daily_price_matrix)
)

# Inspect annual tariff interval counts
print(
  c(
    High = sum(high_tariff_matrix),
    Normal = sum(normal_tariff_matrix),
    Low = sum(low_tariff_matrix)
  )
)

# ------------------------------------------------------------
# B. Link consumption profiles to tariff dates
# ------------------------------------------------------------
# Identify consumption profiles observed in 2013
post_profile_index <- hh_clean$is_post_period

# Initialise the tariff matrix row identifier
# No observed tariff schedule is available for 2012
hh_clean$tariff_day_index <- rep(
  NA_integer_,
  nrow(hh_clean)
)

# Match 2013 consumption dates to tariff matrix rows
hh_clean$tariff_day_index[post_profile_index] <- match(
  as.character(hh_clean$day[post_profile_index]),
  rownames(daily_tariff_matrix)
)

# Verify that all 2013 profiles have a tariff match
stopifnot(
  !anyNA(
    hh_clean$tariff_day_index[post_profile_index]
  )
)

# Verify that no 2012 profiles have a tariff match
stopifnot(
  all(
    is.na(
      hh_clean$tariff_day_index[!post_profile_index]
    )
  )
)

# Identify profiles with an available tariff schedule
hh_clean$has_tariff_schedule <-
  !is.na(hh_clean$tariff_day_index)

# Verify that matched dates are correct
stopifnot(
  all(
    rownames(daily_tariff_matrix)[
      hh_clean$tariff_day_index[post_profile_index]
    ] ==
      as.character(
        hh_clean$day[post_profile_index]
      )
  )
)

# Inspect tariff schedule availability
print(
  table(
    hh_clean$year,
    hh_clean$stdorToU,
    hh_clean$has_tariff_schedule
  )
)

# Verify that all dynamically exposed profiles
# have an available tariff schedule
stopifnot(
  all(
    hh_clean$has_tariff_schedule[
      hh_clean$is_dynamic_exposure
    ]
  )
)

# ------------------------------------------------------------
# C. Prepare alternative temporal alignments
# ------------------------------------------------------------
# Define alternative shifts in half-hour intervals
alignment_shifts <- c(
  Minus30 = -1L,
  Nominal = 0L,
  Plus30 = 1L
)

# Construct a function to shift the tariff schedule
# Positive shifts assign a later scheduled signal
# to the current consumption interval.
#
# Negative shifts assign an earlier scheduled
# signal to the current consumption interval.
#
# Shifts are applied across the complete annual
# sequence, preserving continuity across midnight.
#
# Unavailable boundary intervals remain missing.

shift_tariff_schedule <- function(values, shift) {
  
  # Construct shifted interval positions
  shifted_positions <- seq_along(values) + shift
  
  # Identify positions within the available schedule
  valid_positions <-
    shifted_positions >= 1 &
    shifted_positions <= length(values)
  
  # Initialise the shifted sequence
  shifted_values <- values
  
  # Set unavailable boundary intervals to missing
  shifted_values[] <- NA
  
  # Assign values from the shifted positions
  shifted_values[valid_positions] <-
    values[shifted_positions[valid_positions]]
  
  return(shifted_values)
}

# Initialise alternative tariff and price matrices
tariff_alignment_matrices <- list()

price_alignment_matrices <- list()

# Construct matrices for each alignment scenario
for (scenario in names(alignment_shifts)) {
  
  # Extract the current alignment shift
  current_shift <- alignment_shifts[[scenario]]
  
  # Shift the chronological tariff sequence
  shifted_tariffs <- shift_tariff_schedule(
    ordered_tariff_clean$Tariff,
    current_shift
  )
  
  # Shift the corresponding numerical prices
  shifted_prices <- shift_tariff_schedule(
    ordered_tariff_clean$scheduled_price_gbp,
    current_shift
  )
  
  # Construct the alternative tariff matrix
  tariff_alignment_matrices[[scenario]] <- matrix(
    shifted_tariffs,
    nrow = length(tariff_matrix_dates),
    ncol = length(hh_columns),
    byrow = TRUE,
    dimnames = tariff_matrix_dimnames
  )
  
  # Construct the alternative price matrix
  price_alignment_matrices[[scenario]] <- matrix(
    shifted_prices,
    nrow = length(tariff_matrix_dates),
    ncol = length(hh_columns),
    byrow = TRUE,
    dimnames = tariff_matrix_dimnames
  )
}

# Verify that the nominal alignment is unchanged
stopifnot(
  identical(
    tariff_alignment_matrices[["Nominal"]],
    daily_tariff_matrix
  ),
  identical(
    price_alignment_matrices[["Nominal"]],
    daily_price_matrix
  )
)

# Verify that alternative alignments contain
# only the expected annual boundary missing values
stopifnot(
  sum(is.na(
    tariff_alignment_matrices[["Minus30"]]
  )) == 1,
  sum(is.na(
    tariff_alignment_matrices[["Plus30"]]
  )) == 1,
  is.na(
    tariff_alignment_matrices[["Minus30"]][1, 1]
  ),
  is.na(
    tariff_alignment_matrices[["Plus30"]][365, 48]
  )
)

# Verify continuity across midnight
stopifnot(
  all(
    tariff_alignment_matrices[["Minus30"]][2:365, 1] ==
      daily_tariff_matrix[1:364, 48]
  ),
  all(
    tariff_alignment_matrices[["Plus30"]][1:364, 48] ==
      daily_tariff_matrix[2:365, 1]
  )
)

# Identify the tariff dates within the analysis window
analysis_tariff_rows <- which(
  tariff_matrix_dates %in% analysis_dates
)

# Construct an alignment comparison summary
alignment_comparison_summary <- do.call(
  rbind,
  lapply(
    names(alignment_shifts),
    function(scenario) {
      
      # Extract the alternative tariff matrix
      current_matrix <-
        tariff_alignment_matrices[[scenario]]
      
      # Identify comparable annual intervals
      comparable_index <- !is.na(current_matrix)
      
      # Count differences relative to nominal alignment
      changed_intervals <- sum(
        current_matrix[comparable_index] !=
          daily_tariff_matrix[comparable_index]
      )
      
      # Extract intervals within the analysis window
      current_window <- current_matrix[
        analysis_tariff_rows,
        ,
        drop = FALSE
      ]
      
      nominal_window <- daily_tariff_matrix[
        analysis_tariff_rows,
        ,
        drop = FALSE
      ]
      
      # Identify comparable analysis-window intervals
      comparable_window <- !is.na(current_window)
      
      # Count differences within the analysis window
      changed_window_intervals <- sum(
        current_window[comparable_window] !=
          nominal_window[comparable_window]
      )
      
      # Return scenario-specific summary statistics
      data.frame(
        scenario = scenario,
        shift_minutes = alignment_shifts[[scenario]] * 30,
        missing_annual_intervals = sum(
          is.na(current_matrix)
        ),
        changed_annual_intervals = changed_intervals,
        changed_annual_pct =
          changed_intervals / sum(comparable_index) * 100,
        missing_window_intervals = sum(
          is.na(current_window)
        ),
        changed_window_intervals =
          changed_window_intervals,
        changed_window_pct =
          changed_window_intervals /
          sum(comparable_window) * 100
      )
    }
  )
)

# Reset summary row names
rownames(alignment_comparison_summary) <- NULL

# Inspect the alternative alignment scenarios
print(alignment_comparison_summary)

# ------------------------------------------------------------
# D. Validate tariff-consumption alignment
# ------------------------------------------------------------
# Verify that tariff matrix counts agree with
# the original prepared tariff schedule
stopifnot(
  sum(high_tariff_matrix) ==
    sum(tariff_clean$Tariff == "High"),
  sum(normal_tariff_matrix) ==
    sum(tariff_clean$Tariff == "Normal"),
  sum(low_tariff_matrix) ==
    sum(tariff_clean$Tariff == "Low")
)

# Verify the price-category correspondence
# under every alignment scenario
for (scenario in names(alignment_shifts)) {
  
  # Extract corresponding tariff and price matrices
  current_tariffs <- tariff_alignment_matrices[[scenario]]
  
  current_prices <- price_alignment_matrices[[scenario]]
  
  # Verify identical matrix identifiers
  stopifnot(
    identical(
      dimnames(current_tariffs),
      dimnames(current_prices)
    )
  )
  
  # Verify consistent missing boundary positions
  stopifnot(
    identical(
      is.na(current_tariffs),
      is.na(current_prices)
    )
  )
  
  # Identify available tariff intervals
  valid_intervals <- !is.na(current_tariffs)
  
  # Verify numerical prices for all available intervals
  stopifnot(
    all(
      current_prices[valid_intervals] ==
        unname(
          official_tariff_prices[
            current_tariffs[valid_intervals]
          ]
        ) / 100
    )
  )
}

# Verify that schedule availability corresponds
# to the intervention calendar year
stopifnot(
  all(
    hh_clean$has_tariff_schedule ==
      hh_clean$is_post_period
  )
)

# Verify that no consumption profiles are removed
stopifnot(
  nrow(hh_clean) ==
    sum(hh_cleaning_summary$retained_profiles)
)

# Construct a tariff alignment summary
tariff_alignment_summary <- data.frame(
  indicator = c(
    "Annual tariff dates",
    "Intervals per tariff date",
    "Annual tariff intervals",
    "Analysis-window tariff dates",
    "Profiles with tariff schedule",
    "Profiles without tariff schedule",
    "Dynamically exposed profiles",
    "Standard profiles with reference schedule",
    "Alternative alignment scenarios"
  ),
  count = c(
    nrow(daily_tariff_matrix),
    ncol(daily_tariff_matrix),
    length(daily_tariff_matrix),
    length(analysis_tariff_rows),
    sum(hh_clean$has_tariff_schedule),
    sum(!hh_clean$has_tariff_schedule),
    sum(hh_clean$is_dynamic_exposure),
    sum(
      hh_clean$has_tariff_schedule &
        hh_clean$stdorToU == "Std"
    ),
    length(alignment_shifts)
  )
)

# Inspect the final alignment summary
print(tariff_alignment_summary)

# Inspect the updated consumption dataset
print(dim(hh_clean))

# Remove temporary alignment objects
rm(
  post_profile_index,
  current_shift,
  shifted_tariffs,
  shifted_prices,
  current_tariffs,
  current_prices,
  valid_intervals
)

# Release unused memory
gc()

# Confirm successful structural alignment
message(
  "Nominal tariff-consumption alignment successfully validated."
)

# Report the remaining temporal uncertainty
message(
  "Alternative alignments prepared for sensitivity analyses."
)

# Findings:
#
# Daily tariff and price matrices are successfully
# constructed with dimensions of 365 by 48.
#
# The original tariff frequencies are preserved,
# and each interval belongs to exactly one
# tariff category.
#
# All 944,210 consumption profiles observed in
# 2013 are successfully linked to the corresponding
# nominal tariff dates.
#
# Among these profiles, 191,595 are classified
# as dynamically exposed, while 752,615 Standard
# profiles use the tariff schedule as a reference.
#
# The 921,581 baseline profiles observed in 2012
# remain intentionally unmatched.
#
# Three temporal alignment scenarios are prepared:
# nominal alignment and shifts of minus and plus
# 30 minutes.
#
# Each alternative alignment changes 271 annual
# tariff intervals, corresponding to approximately
# 1.55% of comparable intervals.
#
# Within the July-December analysis window,
# each alternative alignment changes 133 tariff
# intervals, corresponding to approximately 1.51%.
#
# These differences mainly occur around tariff
# transitions and do not necessarily imply
# negligible effects on behavioural estimates.
#
# Temporal continuity across midnight is preserved.
# Unavailable annual boundary intervals remain
# missing rather than being artificially imputed.
#
# The updated consumption dataset contains
# 1,865,791 daily profiles and 72 variables.
#
# No consumption profiles are removed, and no
# original consumption measurements are modified.
#
# All structural validation checks are
# successfully passed.
#
# Nominal alignment is retained as the working
# assumption, while alternative alignments are
# available for subsequent sensitivity analyses.

# ============================================================
# 6.4. FINAL TARIFF DATA VALIDATION
# ============================================================
# Problem:
# The prepared tariff objects must remain
# consistent with the cleaned consumption data.
#
# Alternative temporal alignments must be
# compared over common available intervals.

# Reference:
# Data Cleaning - Sections 6.1-6.3.

# Evidence:
# All consumption profiles observed in 2013
# are linked to the nominal tariff schedule.
#
# Alternative temporal alignments introduce
# missing intervals at the annual boundaries.

# Cleaning strategy:
# Define common available intervals across
# all temporal alignment scenarios.
#
# Validate the consistency of tariff prices,
# consumption profiles and treatment definitions.
#
# Consolidate the prepared tariff objects.
#
# Preserve all original consumption profiles.

# ------------------------------------------------------------
# A. Define common alignment intervals
# ------------------------------------------------------------
# Identify intervals available in all tariff scenarios
common_alignment_mask <- Reduce(
  "&",
  lapply(
    tariff_alignment_matrices,
    function(x) !is.na(x)
  )
)

# Identify intervals available in all price scenarios
common_price_mask <- Reduce(
  "&",
  lapply(
    price_alignment_matrices,
    function(x) !is.na(x)
  )
)

# Verify consistent tariff and price availability
stopifnot(
  identical(
    common_alignment_mask,
    common_price_mask
  )
)

# Verify the common alignment matrix dimensions
stopifnot(
  identical(
    dim(common_alignment_mask),
    c(365L, 48L)
  ),
  identical(
    dimnames(common_alignment_mask),
    dimnames(daily_tariff_matrix)
  )
)

# Identify common intervals within the analysis window
analysis_common_alignment_mask <-
  common_alignment_mask[
    analysis_tariff_rows,
    ,
    drop = FALSE
  ]

# Construct a common interval summary
common_alignment_summary <- data.frame(
  period = c(
    "Full year",
    "July-December"
  ),
  total_intervals = c(
    length(common_alignment_mask),
    length(analysis_common_alignment_mask)
  ),
  common_intervals = c(
    sum(common_alignment_mask),
    sum(analysis_common_alignment_mask)
  )
)

# Count unavailable common intervals
common_alignment_summary$excluded_intervals <-
  common_alignment_summary$total_intervals -
  common_alignment_summary$common_intervals

# Calculate common interval availability
common_alignment_summary$availability_pct <-
  common_alignment_summary$common_intervals /
  common_alignment_summary$total_intervals * 100

# Inspect common interval availability
print(common_alignment_summary)

# Identify intervals unavailable in at least one scenario
unavailable_alignment_positions <- which(
  !common_alignment_mask,
  arr.ind = TRUE
)

# Document unavailable interval positions
unavailable_alignment_intervals <- data.frame(
  day = rownames(common_alignment_mask)[
    unavailable_alignment_positions[, 1]
  ],
  hh_column = colnames(common_alignment_mask)[
    unavailable_alignment_positions[, 2]
  ]
)

# Inspect unavailable intervals
print(unavailable_alignment_intervals)

# Verify the expected annual boundary exclusions
stopifnot(
  sum(!common_alignment_mask) == 2,
  !common_alignment_mask[1, 1],
  !common_alignment_mask[365, 48],
  sum(!analysis_common_alignment_mask) == 1
)

# ------------------------------------------------------------
# B. Validate tariff and consumption consistency
# ------------------------------------------------------------
# Identify profiles with a tariff schedule
scheduled_profile_index <-
  hh_clean$has_tariff_schedule

# Verify valid tariff matrix row identifiers
stopifnot(
  all(
    hh_clean$tariff_day_index[
      scheduled_profile_index
    ] %in% seq_len(nrow(daily_tariff_matrix))
  )
)

# Verify the correspondence between profile dates
# and tariff matrix dates
stopifnot(
  all(
    as.character(
      hh_clean$day[scheduled_profile_index]
    ) ==
      rownames(daily_tariff_matrix)[
        hh_clean$tariff_day_index[
          scheduled_profile_index
        ]
      ]
  )
)

# Verify that all dynamically exposed profiles
# have a corresponding tariff schedule
stopifnot(
  all(
    hh_clean$has_tariff_schedule[
      hh_clean$is_dynamic_exposure
    ]
  )
)

# Verify that Standard households are not exposed
# to the dynamic tariff
stopifnot(
  !any(
    hh_clean$is_dynamic_exposure[
      hh_clean$stdorToU == "Std"
    ]
  )
)

# Verify that baseline profiles remain unmatched
stopifnot(
  all(
    is.na(
      hh_clean$tariff_day_index[
        hh_clean$year == baseline_year
      ]
    )
  )
)

# Verify the nominal price-category correspondence
stopifnot(
  all(
    as.vector(daily_price_matrix) ==
      unname(
        official_tariff_prices[
          as.vector(daily_tariff_matrix)
        ]
      ) / 100
  )
)

# Verify that all original cleaned profiles remain
stopifnot(
  nrow(hh_clean) ==
    sum(hh_cleaning_summary$retained_profiles)
)

# ------------------------------------------------------------
# C. Consolidate the prepared tariff objects
# ------------------------------------------------------------
# Store the prepared tariff objects in a dedicated list
tariff_analysis_objects <- list(
  tariff_schedule = tariff_clean,
  tariff_price_reference = tariff_price_reference,
  tariff_price_source = tariff_price_source,
  official_tariff_prices = official_tariff_prices,
  official_standard_price = official_standard_price,
  tariff_matrix_dates = tariff_matrix_dates,
  daily_tariff_matrix = daily_tariff_matrix,
  daily_price_matrix = daily_price_matrix,
  high_tariff_matrix = high_tariff_matrix,
  normal_tariff_matrix = normal_tariff_matrix,
  low_tariff_matrix = low_tariff_matrix,
  alignment_shifts = alignment_shifts,
  tariff_alignment_matrices = tariff_alignment_matrices,
  price_alignment_matrices = price_alignment_matrices,
  common_alignment_mask = common_alignment_mask,
  analysis_tariff_rows = analysis_tariff_rows,
  analysis_common_alignment_mask =
    analysis_common_alignment_mask,
  temporal_convention_reference =
    temporal_convention_reference,
  working_alignment_convention =
    working_alignment_convention,
  exact_interval_alignment_verified =
    exact_interval_alignment_verified,
  baseline_year = baseline_year,
  intervention_year = intervention_year,
  tariff_preparation_summary =
    tariff_preparation_summary,
  treatment_definition_summary =
    treatment_definition_summary,
  tariff_alignment_summary =
    tariff_alignment_summary,
  alignment_comparison_summary =
    alignment_comparison_summary,
  common_alignment_summary =
    common_alignment_summary,
  unavailable_alignment_intervals =
    unavailable_alignment_intervals
)

# Inspect the consolidated tariff objects
print(names(tariff_analysis_objects))

# Inspect the number of stored objects
print(length(tariff_analysis_objects))

# Inspect the memory required by the tariff objects
print(
  format(
    object.size(tariff_analysis_objects),
    units = "MB"
  )
)

# Verify that the consolidated objects are consistent
stopifnot(
  identical(
    tariff_analysis_objects$daily_tariff_matrix,
    daily_tariff_matrix
  ),
  identical(
    tariff_analysis_objects$daily_price_matrix,
    daily_price_matrix
  ),
  identical(
    tariff_analysis_objects$common_alignment_mask,
    common_alignment_mask
  )
)

# ------------------------------------------------------------
# D. Construct the final tariff validation summary
# ------------------------------------------------------------
# Summarise the final tariff preparation outcome
final_tariff_validation_summary <- data.frame(
  indicator = c(
    "Annual tariff intervals",
    "Analysis-window tariff intervals",
    "Annual common alignment intervals",
    "Analysis-window common intervals",
    "Consumption profiles retained",
    "Profiles with tariff schedule",
    "Baseline profiles without schedule",
    "Dynamically exposed profiles",
    "Standard profiles with reference schedule",
    "Temporal alignment scenarios"
  ),
  count = c(
    length(daily_tariff_matrix),
    length(analysis_common_alignment_mask),
    sum(common_alignment_mask),
    sum(analysis_common_alignment_mask),
    nrow(hh_clean),
    sum(hh_clean$has_tariff_schedule),
    sum(!hh_clean$has_tariff_schedule),
    sum(hh_clean$is_dynamic_exposure),
    sum(
      hh_clean$has_tariff_schedule &
        hh_clean$stdorToU == "Std"
    ),
    length(alignment_shifts)
  )
)

# Inspect the final tariff validation summary
print(final_tariff_validation_summary)

# Include the final summary in the consolidated list
tariff_analysis_objects$final_validation_summary <-
  final_tariff_validation_summary

# Inspect the final consumption dataset dimensions
print(dim(hh_clean))

# Remove temporary validation objects
rm(
  scheduled_profile_index,
  common_price_mask,
  unavailable_alignment_positions
)

# Release unused memory
gc()

# Confirm successful structural validation
message(
  "Final tariff data validation successfully completed."
)

# Document the remaining temporal limitation
message(
  "Nominal alignment retained as a working assumption."
)

message(
  "Exact interval alignment remains unverified."
)

# Findings:
#
# Common alignment masks are successfully
# constructed for the annual tariff schedule
# and the July-December analysis window.
#
# A total of 17,518 annual intervals and
# 8,831 analysis-window intervals are available
# across all three temporal alignment scenarios.
#
# Only two annual boundary intervals are
# unavailable in at least one scenario.
# One belongs to the selected analysis window.
#
# Tariff categories, numerical prices,
# consumption dates and treatment definitions
# are internally consistent.
#
# All prepared tariff objects are consolidated
# into a dedicated list containing 29 elements.
#
# The cleaned consumption dataset retains
# 1,865,791 daily profiles and 72 variables.
#
# All 944,210 profiles observed in 2013 are
# linked to the corresponding nominal tariff
# schedule.
#
# No original consumption measurements or
# daily profiles are modified or removed.
#
# All structural validation checks are
# successfully passed.
#
# Nominal temporal alignment remains the
# working assumption, with alternative
# alignments available for sensitivity analyses.
#
# Exact tariff-consumption interval alignment
# remains unverified.

# ============================================================
# 7. CALENDAR CORRECTION
# ============================================================

# ============================================================
# 7.1. BANK HOLIDAY DATE CORRECTION
# ============================================================
# Problem:
# Eight bank holiday dates appear to contain
# day-month inversion errors.

# Reference:
# Data Understanding - Sections 7 and 7.1.
#
# Original data:
# Data/uk_bank_holidays.csv
#
# External validation sources:
#
# London Borough of Hounslow.
# Calendar 2012-2013, page 16.
# https://democraticservices.hounslow.gov.uk/%28S%28ibvnynehqxks4m3syovy5rmd%29%29/documents/s68900/FINAL%20CALENDAR%202012-13%20Report.pdf
#
# Bolsover District Council.
# Bank and Public Holidays in England and Wales,
# 2011-2015.
# https://committees.bolsover.gov.uk/Data/Joint%20ICT%20Committee/20150622/Agenda/report17196.pdf

# Evidence:
# Eight of the 25 original holiday records
# contain incorrect dates.
#
# All eight proposed corrections are confirmed
# by official historical calendars for England
# and Wales.

# Cleaning strategy:
# Preserve the original bank holiday dataset.
#
# Apply only externally verified corrections.
#
# Retain the original dates for traceability.
#
# Document the source of each correction.
#
# Do not introduce additional holiday records.

# ------------------------------------------------------------
# A. Prepare the bank holiday correction table
# ------------------------------------------------------------
# Create a working copy of the original dataset
bank_holidays_clean <- bank_holidays

# Preserve the original date values
bank_holidays_clean$original_date <- as.Date(
  bank_holidays$Bank.holidays,
  format = "%Y-%m-%d"
)

# Verify successful date conversion
stopifnot(
  !anyNA(bank_holidays_clean$original_date),
  !anyDuplicated(bank_holidays_clean$original_date)
)

# Define the externally verified corrections
holiday_correction_log <- data.frame(
  original_date = as.Date(
    c(
      "2012-02-01",
      "2012-06-04",
      "2012-09-04",
      "2012-07-05",
      "2012-04-06",
      "2012-05-06",
      "2013-01-04",
      "2013-06-05"
    )
  ),
  corrected_date = as.Date(
    c(
      "2012-01-02",
      "2012-04-06",
      "2012-04-09",
      "2012-05-07",
      "2012-06-04",
      "2012-06-05",
      "2013-04-01",
      "2013-05-06"
    )
  )
)

# Verify consistency with the Data Understanding
stopifnot(
  identical(
    holiday_correction_log$original_date,
    holiday_date_issues$original_date
  ),
  identical(
    holiday_correction_log$corrected_date,
    holiday_date_issues$proposed_date
  )
)

# Identify the original records requiring correction
holiday_correction_index <- match(
  holiday_correction_log$original_date,
  bank_holidays_clean$original_date
)

# Verify that all correction records are identified
stopifnot(
  !anyNA(holiday_correction_index),
  !anyDuplicated(holiday_correction_index)
)

# Attach the original holiday descriptions
holiday_correction_log$holiday_type <-
  bank_holidays_clean$Type[
    holiday_correction_index
  ]

# Document the correction mechanism
holiday_correction_log$correction_reason <-
  "Day-month inversion"

# Document the external validation status
holiday_correction_log$externally_verified <- TRUE

# Document the validation sources
holiday_correction_log$source <-
  "Hounslow and Bolsover historical calendars"

# Store the historical calendar source URLs
holiday_validation_sources <- data.frame(
  authority = c(
    "London Borough of Hounslow",
    "Bolsover District Council"
  ),
  coverage = c(
    "2012-2013",
    "2011-2015"
  ),
  source_url = c(
    paste0(
      "https://democraticservices.hounslow.gov.uk/",
      "%28S%28ibvnynehqxks4m3syovy5rmd%29%29/",
      "documents/s68900/",
      "FINAL%20CALENDAR%202012-13%20Report.pdf"
    ),
    paste0(
      "https://committees.bolsover.gov.uk/",
      "Data/Joint%20ICT%20Committee/",
      "20150622/Agenda/report17196.pdf"
    )
  )
)

# Inspect the verified correction table
print(holiday_correction_log)

# Inspect the external validation sources
print(holiday_validation_sources)

# ------------------------------------------------------------
# B. Apply the verified date corrections
# ------------------------------------------------------------
# Initialise corrected dates using original dates
bank_holidays_clean$day <-
  bank_holidays_clean$original_date

# Apply all corrections simultaneously
bank_holidays_clean$day[
  holiday_correction_index
] <- holiday_correction_log$corrected_date

# Identify corrected holiday records
bank_holidays_clean$is_date_corrected <-
  bank_holidays_clean$day !=
  bank_holidays_clean$original_date

# Verify the number of corrected records
stopifnot(
  sum(bank_holidays_clean$is_date_corrected) == 8
)

# Verify that the holiday descriptions are preserved
stopifnot(
  identical(
    bank_holidays_clean$Type,
    bank_holidays$Type
  )
)

# Order the corrected calendar chronologically
bank_holidays_clean <- bank_holidays_clean[
  order(bank_holidays_clean$day),
]

# Reset row names
rownames(bank_holidays_clean) <- NULL

# Inspect the corrected holiday dataset
print(bank_holidays_clean)

# ------------------------------------------------------------
# C. Validate against the historical calendar
# ------------------------------------------------------------
# Define verified holiday dates for 2012-2014
# Source: Bolsover District Council historical calendar
official_holiday_dates <- as.Date(
  c(
    "2012-01-02",
    "2012-04-06",
    "2012-04-09",
    "2012-05-07",
    "2012-06-04",
    "2012-06-05",
    "2012-08-27",
    "2012-12-25",
    "2012-12-26",
    "2013-01-01",
    "2013-03-29",
    "2013-04-01",
    "2013-05-06",
    "2013-05-27",
    "2013-08-26",
    "2013-12-25",
    "2013-12-26",
    "2014-01-01",
    "2014-04-18",
    "2014-04-21",
    "2014-05-05",
    "2014-05-26",
    "2014-08-25",
    "2014-12-25",
    "2014-12-26"
  )
)

# Identify dates missing from the corrected calendar
missing_official_holidays <- setdiff(
  as.character(official_holiday_dates),
  as.character(bank_holidays_clean$day)
)

# Identify unexpected dates in the corrected calendar
unexpected_holiday_dates <- setdiff(
  as.character(bank_holidays_clean$day),
  as.character(official_holiday_dates)
)

# Inspect discrepancies with the historical calendar
print(missing_official_holidays)
print(unexpected_holiday_dates)

# Verify exact agreement with official holiday dates
stopifnot(
  length(missing_official_holidays) == 0,
  length(unexpected_holiday_dates) == 0,
  !anyNA(bank_holidays_clean$day),
  !anyDuplicated(bank_holidays_clean$day)
)

# Verify that no holiday records are added or removed
stopifnot(
  nrow(bank_holidays_clean) == nrow(bank_holidays)
)

# Verify that all corrected dates are weekdays
stopifnot(
  all(
    as.integer(
      format(bank_holidays_clean$day, "%u")
    ) %in% 1:5
  )
)

# Inspect corrected holiday counts by year
print(
  table(
    format(bank_holidays_clean$day, "%Y")
  )
)

# ------------------------------------------------------------
# D. Summarise the calendar correction outcome
# ------------------------------------------------------------
# Identify holidays within the analytical window
analysis_holiday_index <-
  bank_holidays_clean$day %in% analysis_dates

# Inspect holidays within the analytical window
print(
  bank_holidays_clean[
    analysis_holiday_index,
    c(
      "day",
      "Type",
      "is_date_corrected"
    )
  ]
)

# Construct the holiday correction summary
holiday_correction_summary <- data.frame(
  indicator = c(
    "Original holiday records",
    "Corrected holiday records",
    "Unchanged holiday records",
    "Final holiday records",
    "Missing official holiday dates",
    "Unexpected holiday dates",
    "Holidays within the analysis window"
  ),
  count = c(
    nrow(bank_holidays),
    sum(bank_holidays_clean$is_date_corrected),
    sum(!bank_holidays_clean$is_date_corrected),
    nrow(bank_holidays_clean),
    length(missing_official_holidays),
    length(unexpected_holiday_dates),
    sum(analysis_holiday_index)
  )
)

# Inspect the final correction summary
print(holiday_correction_summary)

# Inspect the proportion of corrected records
print(
  mean(bank_holidays_clean$is_date_corrected) * 100
)

# Confirm successful calendar correction
message(
  "Bank holiday date correction successfully validated."
)

# Findings:
#
# Eight incorrect bank holiday dates are
# successfully corrected, corresponding to
# 32% of the original holiday records.
#
# All corrections are consistent with the
# identified day-month inversion errors.
#
# The original dates, holiday descriptions
# and correction sources are preserved
# for reproducibility.
#
# The corrected calendar contains 25 holiday
# records, with no missing or duplicated dates.
#
# All corrected dates agree with the historical
# reference calendar for England and Wales
# included in the validation code.
#
# The corrected calendar contains nine bank
# holidays in 2012 and eight in both 2013
# and 2014.
#
# Within the July-December analysis window,
# both 2012 and 2013 contain exactly three
# bank holidays: Summer bank holiday,
# Christmas Day and Boxing Day.
#
# The corrections improve calendar comparability
# between the baseline and intervention periods.
#
# No holiday records are added or removed,
# and the original dataset remains unchanged.
#
# All structural validation checks are
# successfully passed.

# ============================================================
# 7.2. CALENDAR RECONSTRUCTION
# ============================================================
# Problem:
# The calendar constructed during Data Understanding
# contains incorrect bank holiday classifications.

# Reference:
# Data Understanding - Section 7.
# Data Cleaning - Sections 4 and 7.1.

# Evidence:
# Eight bank holiday dates have been corrected.
#
# Both analytical years contain three bank
# holidays within the July-December window.

# Cleaning strategy:
# Reconstruct the calendar using corrected dates.
#
# Define mutually exclusive day categories.
#
# Compare calendar composition across years
# and alternative analytical windows.
#
# Retain all calendar dates.

# ------------------------------------------------------------
# A. Reconstruct the analytical calendar
# ------------------------------------------------------------
# Create one record for each analytical date
calendar_clean <- data.frame(
  day = sort(unique(analysis_dates))
)

# Extract the calendar year
calendar_clean$year <- as.integer(
  format(calendar_clean$day, "%Y")
)

# Extract the calendar month
calendar_clean$month <- as.integer(
  format(calendar_clean$day, "%m")
)

# Extract the day of the month
calendar_clean$day_of_month <- as.integer(
  format(calendar_clean$day, "%d")
)

# Define weekday numbers from Monday to Sunday
calendar_clean$weekday_number <- as.integer(
  format(calendar_clean$day, "%u")
)

# Define English weekday labels
weekday_labels <- c(
  "Monday",
  "Tuesday",
  "Wednesday",
  "Thursday",
  "Friday",
  "Saturday",
  "Sunday"
)

# Assign ordered weekday labels
calendar_clean$weekday <- factor(
  weekday_labels[calendar_clean$weekday_number],
  levels = weekday_labels
)

# Identify weekend dates
calendar_clean$is_weekend <-
  calendar_clean$weekday_number %in% c(6, 7)

# Inspect the reconstructed calendar
print(head(calendar_clean))
print(tail(calendar_clean))

# Verify the analytical calendar dimensions
stopifnot(
  nrow(calendar_clean) == 368,
  !anyDuplicated(calendar_clean$day),
  setequal(calendar_clean$day, analysis_dates),
  all(table(calendar_clean$year) == 184)
)

# ------------------------------------------------------------
# B. Incorporate corrected bank holidays
# ------------------------------------------------------------
# Match calendar dates to corrected holiday dates
calendar_holiday_match <- match(
  calendar_clean$day,
  bank_holidays_clean$day
)

# Identify bank holiday dates
calendar_clean$is_bank_holiday <-
  !is.na(calendar_holiday_match)

# Attach the corresponding holiday descriptions
calendar_clean$holiday_type <-
  bank_holidays_clean$Type[calendar_holiday_match]

# Define mutually exclusive day categories
# Bank holidays take precedence over weekends
calendar_clean$day_type <- factor(
  ifelse(
    calendar_clean$is_bank_holiday,
    "Bank holiday",
    ifelse(
      calendar_clean$is_weekend,
      "Weekend",
      "Regular weekday"
    )
  ),
  levels = c(
    "Regular weekday",
    "Weekend",
    "Bank holiday"
  )
)

# Inspect corrected bank holiday classifications
print(
  calendar_clean[
    calendar_clean$is_bank_holiday,
    c(
      "day",
      "weekday",
      "holiday_type",
      "day_type"
    )
  ]
)

# Verify the number of bank holidays
stopifnot(
  sum(calendar_clean$is_bank_holiday) == 6,
  all(
    table(
      calendar_clean$year[
        calendar_clean$is_bank_holiday
      ]
    ) == 3
  )
)

# Verify holiday description availability
stopifnot(
  all(
    !is.na(
      calendar_clean$holiday_type[
        calendar_clean$is_bank_holiday
      ]
    )
  ),
  all(
    is.na(
      calendar_clean$holiday_type[
        !calendar_clean$is_bank_holiday
      ]
    )
  )
)

# ------------------------------------------------------------
# C. Compare calendar composition across windows
# ------------------------------------------------------------
# Define the candidate analytical windows
calendar_candidate_windows <- list(
  "Jul-Dec" = 7:12,
  "Sep-Dec" = 9:12,
  "Oct-Dec" = 10:12
)

# Initialise calendar comparison results
calendar_window_results <- list()

# Compare calendar composition within each window
for (window in names(calendar_candidate_windows)) {
  
  # Select the corresponding calendar months
  window_calendar <- calendar_clean[
    calendar_clean$month %in%
      calendar_candidate_windows[[window]],
  ]
  
  # Count day categories by year
  window_day_counts <- table(
    window_calendar$year,
    window_calendar$day_type
  )
  
  # Calculate within-year percentages
  window_day_pct <- prop.table(
    window_day_counts,
    margin = 1
  ) * 100
  
  # Construct the window-specific comparison
  window_summary <- as.data.frame(
    window_day_counts,
    stringsAsFactors = FALSE
  )
  
  # Assign informative column names
  names(window_summary) <- c(
    "year",
    "day_type",
    "n_days"
  )
  
  # Attach the analytical window identifier
  window_summary$window <- window
  
  # Attach the within-year percentages
  window_summary$percentage <- as.vector(
    window_day_pct
  )
  
  # Store the window-specific results
  calendar_window_results[[window]] <-
    window_summary
}

# Combine the window-specific results
calendar_window_comparison_clean <- do.call(
  rbind,
  calendar_window_results
)

# Reset row names
rownames(calendar_window_comparison_clean) <- NULL

# Reorder the comparison columns
calendar_window_comparison_clean <-
  calendar_window_comparison_clean[
    ,
    c(
      "window",
      "year",
      "day_type",
      "n_days",
      "percentage"
    )
  ]

# Inspect calendar composition across windows
print(calendar_window_comparison_clean)

# Calculate differences between analytical years
calendar_difference_results <- lapply(
  names(calendar_window_results),
  function(window) {
    
    # Extract the current window comparison
    current_summary <-
      calendar_window_results[[window]]
    
    # Extract baseline calendar percentages
    baseline_summary <- current_summary[
      current_summary$year == "2012",
    ]
    
    # Extract intervention calendar percentages
    intervention_summary <- current_summary[
      current_summary$year == "2013",
    ]
    
    # Match the corresponding day categories
    category_match <- match(
      baseline_summary$day_type,
      intervention_summary$day_type
    )
    
    # Return differences in percentage points
    data.frame(
      window = window,
      day_type = baseline_summary$day_type,
      percentage_2012 =
        baseline_summary$percentage,
      percentage_2013 =
        intervention_summary$percentage[
          category_match
        ],
      difference_pp =
        intervention_summary$percentage[
          category_match
        ] -
        baseline_summary$percentage
    )
  }
)

# Combine calendar composition differences
calendar_difference_comparison_clean <- do.call(
  rbind,
  calendar_difference_results
)

# Reset row names
rownames(calendar_difference_comparison_clean) <- NULL

# Inspect calendar composition differences
print(calendar_difference_comparison_clean)

# ------------------------------------------------------------
# D. Validate the reconstructed calendar
# ------------------------------------------------------------
# Verify calendar completeness
# Holiday descriptions are intentionally excluded
required_calendar_columns <- setdiff(
  names(calendar_clean),
  "holiday_type"
)

stopifnot(
  !anyNA(
    calendar_clean[required_calendar_columns]
  ),
  !anyDuplicated(calendar_clean$day)
)

# Verify consistency of day categories
stopifnot(
  all(
    (calendar_clean$day_type == "Bank holiday") ==
      calendar_clean$is_bank_holiday
  ),
  all(
    (calendar_clean$day_type == "Weekend") ==
      (
        calendar_clean$is_weekend &
          !calendar_clean$is_bank_holiday
      )
  ),
  all(
    (calendar_clean$day_type == "Regular weekday") ==
      (
        !calendar_clean$is_weekend &
          !calendar_clean$is_bank_holiday
      )
  )
)

# Verify that all consumption dates are covered
stopifnot(
  all(hh_clean$day %in% calendar_clean$day)
)

# Verify the expected number of dates per window
expected_window_days <- c(
  "Jul-Dec" = 184L,
  "Sep-Dec" = 122L,
  "Oct-Dec" = 92L
)

for (window in names(expected_window_days)) {
  
  # Extract the current window results
  current_summary <- calendar_window_results[[window]]
  
  # Verify annual calendar counts
  stopifnot(
    all(
      tapply(
        current_summary$n_days,
        current_summary$year,
        sum
      ) == expected_window_days[[window]]
    )
  )
  
  # Verify that annual percentages sum to 100
  stopifnot(
    all(
      abs(
        tapply(
          current_summary$percentage,
          current_summary$year,
          sum
        ) - 100
      ) < 1e-6
    )
  )
}

# Construct the final calendar summary
calendar_reconstruction_summary <- data.frame(
  indicator = c(
    "Analytical calendar dates",
    "Baseline calendar dates",
    "Intervention calendar dates",
    "Regular weekdays",
    "Weekend dates",
    "Bank holidays",
    "Consumption dates without calendar match"
  ),
  count = c(
    nrow(calendar_clean),
    sum(calendar_clean$year == 2012),
    sum(calendar_clean$year == 2013),
    sum(calendar_clean$day_type == "Regular weekday"),
    sum(calendar_clean$day_type == "Weekend"),
    sum(calendar_clean$day_type == "Bank holiday"),
    length(
      setdiff(
        hh_clean$day,
        calendar_clean$day
      )
    )
  )
)

# Inspect the final calendar summary
print(calendar_reconstruction_summary)

# Inspect the reconstructed calendar dimensions
print(dim(calendar_clean))

# Confirm successful calendar reconstruction
message(
  "Analytical calendar reconstruction successfully validated."
)

# Findings:
#
# The analytical calendar is successfully
# reconstructed using the corrected bank
# holiday dates.
#
# The resulting dataset contains 368 dates
# and 10 variables, with 184 dates in each
# analytical year.
#
# The calendar includes 257 regular weekdays,
# 105 weekend dates and six bank holidays.
#
# All dates are classified into mutually
# exclusive and exhaustive day categories.
#
# Calendar composition is highly comparable
# between the baseline and intervention periods.
#
# Within the July-December window, differences
# in regular weekday and weekend proportions
# amount to approximately 0.54 percentage points.
#
# Both analytical years contain exactly three
# bank holidays within the selected window.
#
# The September-December window also presents
# limited differences in calendar composition,
# while the October-December window presents
# identical proportions across day categories.
#
# These results support retaining July-December
# as the primary analytical window.
#
# All consumption dates are covered by the
# reconstructed calendar.
#
# No calendar dates are removed, and all
# structural validation checks are passed.

# ============================================================
# 7.3. CALENDAR-CONSUMPTION INTEGRATION
# ============================================================
# Problem:
# Comparable theoretical calendars do not
# necessarily imply comparable observed
# consumption profiles.
#
# Missing daily profiles may alter the
# representation of different day categories.

# Reference:
# Data Understanding - Sections 4.6 and 7.
# Data Cleaning - Sections 4 and 7.2.

# Evidence:
# The reconstructed calendar covers all
# consumption dates.
#
# Calendar composition is highly comparable
# between the baseline and intervention years.

# Cleaning strategy:
# Attach corrected calendar variables to
# the cleaned consumption dataset.
#
# Compare observed calendar composition across
# treatment groups and analytical years.
#
# Repeat the comparison for the preliminary
# household sample.
#
# Retain all available consumption profiles.

# ------------------------------------------------------------
# A. Integrate calendar variables
# ------------------------------------------------------------
# Record the number of profiles before integration
n_profiles_before_calendar <- nrow(hh_clean)

# Match consumption dates to calendar dates
consumption_calendar_match <- match(
  hh_clean$day,
  calendar_clean$day
)

# Verify that all consumption dates are matched
stopifnot(
  !anyNA(consumption_calendar_match)
)

# Verify consistency of the existing year variable
stopifnot(
  all(
    hh_clean$year ==
      calendar_clean$year[
        consumption_calendar_match
      ]
  )
)

# Identify calendar variables to be integrated
calendar_variables <- setdiff(
  names(calendar_clean),
  c("day", "year")
)

# Attach the calendar variables
for (variable in calendar_variables) {
  
  hh_clean[[variable]] <-
    calendar_clean[[variable]][
      consumption_calendar_match
    ]
}

# Inspect the integrated calendar variables
print(
  head(
    hh_clean[
      ,
      c(
        "LCLid",
        "day",
        "year",
        calendar_variables
      )
    ]
  )
)

# Verify that the number of profiles is unchanged
stopifnot(
  nrow(hh_clean) == n_profiles_before_calendar
)

# Inspect the updated dataset dimensions
print(dim(hh_clean))

# ------------------------------------------------------------
# B. Compare observed calendar composition
# ------------------------------------------------------------
# Define the two household samples
calendar_sample_indices <- list(
  "All eligible households" =
    rep(TRUE, nrow(hh_clean)),
  "Preliminary sample" =
    hh_clean$LCLid %in% preliminary_ids
)

# Initialise sample-specific comparison results
observed_calendar_results <- list()

# Compare observed day categories within each sample
for (sample_name in names(calendar_sample_indices)) {
  
  # Identify profiles belonging to the current sample
  sample_index <- calendar_sample_indices[[sample_name]]
  
  # Count observed profiles by design cell and day type
  observed_day_counts <- table(
    hh_clean$design_cell[sample_index],
    hh_clean$day_type[sample_index]
  )
  
  # Calculate within-cell percentages
  observed_day_pct <- prop.table(
    observed_day_counts,
    margin = 1
  ) * 100
  
  # Construct the sample-specific summary
  observed_summary <- as.data.frame(
    observed_day_counts,
    stringsAsFactors = FALSE
  )
  
  # Assign informative column names
  names(observed_summary) <- c(
    "design_cell",
    "day_type",
    "n_profiles"
  )
  
  # Attach observed calendar percentages
  observed_summary$observed_pct <- as.vector(
    observed_day_pct
  )
  
  # Attach the sample identifier
  observed_summary$sample <- sample_name
  
  # Store the sample-specific results
  observed_calendar_results[[sample_name]] <-
    observed_summary
}

# Combine the observed calendar comparisons
observed_calendar_comparison <- do.call(
  rbind,
  observed_calendar_results
)

# Reset row names
rownames(observed_calendar_comparison) <- NULL

# Reorder the comparison columns
observed_calendar_comparison <-
  observed_calendar_comparison[
    ,
    c(
      "sample",
      "design_cell",
      "day_type",
      "n_profiles",
      "observed_pct"
    )
  ]

# Inspect observed calendar composition
print(observed_calendar_comparison)

# ------------------------------------------------------------
# C. Compare observed and expected calendar composition
# ------------------------------------------------------------
# Extract theoretical calendar composition
expected_calendar_composition <-
  calendar_window_comparison_clean[
    calendar_window_comparison_clean$window ==
      preferred_window,
    c(
      "year",
      "day_type",
      "percentage"
    )
  ]

# Extract the year from each design cell
observed_calendar_comparison$year <- as.integer(
  sub(
    ".*_",
    "",
    observed_calendar_comparison$design_cell
  )
)

# Extract the tariff group from each design cell
observed_calendar_comparison$stdorToU <- sub(
  "_.*",
  "",
  observed_calendar_comparison$design_cell
)

# Construct theoretical calendar matching keys
expected_calendar_keys <- paste(
  expected_calendar_composition$year,
  expected_calendar_composition$day_type,
  sep = "_"
)

# Construct observed calendar matching keys
observed_calendar_keys <- paste(
  observed_calendar_comparison$year,
  observed_calendar_comparison$day_type,
  sep = "_"
)

# Match observed and theoretical calendar categories
expected_calendar_match <- match(
  observed_calendar_keys,
  expected_calendar_keys
)

# Verify successful calendar matching
stopifnot(
  !anyNA(expected_calendar_match)
)

# Attach theoretical calendar percentages
observed_calendar_comparison$expected_pct <-
  expected_calendar_composition$percentage[
    expected_calendar_match
  ]

# Calculate observed minus expected differences
# Differences are expressed in percentage points
observed_calendar_comparison$difference_pp <-
  observed_calendar_comparison$observed_pct -
  observed_calendar_comparison$expected_pct

# Calculate absolute calendar deviations
observed_calendar_comparison$absolute_difference_pp <-
  abs(
    observed_calendar_comparison$difference_pp
  )

# Inspect observed and expected calendar composition
print(observed_calendar_comparison)

# Summarise the maximum deviation within each cell
calendar_deviation_summary <- aggregate(
  absolute_difference_pp ~ sample + design_cell,
  data = observed_calendar_comparison,
  FUN = max
)

# Rename the maximum deviation variable
names(calendar_deviation_summary)[3] <-
  "max_absolute_difference_pp"

# Inspect maximum calendar deviations
print(calendar_deviation_summary)

# Initialise between-group comparison results
calendar_group_results <- list()

# Compare Standard and ToU calendar composition
# separately within each year and sample
for (sample_name in names(calendar_sample_indices)) {
  
  for (current_year in analysis_years) {
    
    # Select the current sample and year
    current_comparison <-
      observed_calendar_comparison[
        observed_calendar_comparison$sample ==
          sample_name &
          observed_calendar_comparison$year ==
          current_year,
      ]
    
    # Extract Standard calendar composition
    standard_comparison <- current_comparison[
      current_comparison$stdorToU == "Std",
    ]
    
    # Extract ToU calendar composition
    tou_comparison <- current_comparison[
      current_comparison$stdorToU == "ToU",
    ]
    
    # Match the corresponding day categories
    day_type_match <- match(
      standard_comparison$day_type,
      tou_comparison$day_type
    )
    
    # Verify successful category matching
    stopifnot(
      !anyNA(day_type_match)
    )
    
    # Construct the between-group comparison
    group_summary <- data.frame(
      sample = sample_name,
      year = current_year,
      day_type = standard_comparison$day_type,
      standard_pct =
        standard_comparison$observed_pct,
      tou_pct =
        tou_comparison$observed_pct[
          day_type_match
        ]
    )
    
    # Calculate ToU minus Standard differences
    group_summary$difference_pp <-
      group_summary$tou_pct -
      group_summary$standard_pct
    
    # Store the between-group comparison
    calendar_group_results[[
      paste(sample_name, current_year, sep = "_")
    ]] <- group_summary
  }
}

# Combine the between-group comparisons
calendar_group_comparison <- do.call(
  rbind,
  calendar_group_results
)

# Reset row names
rownames(calendar_group_comparison) <- NULL

# Inspect calendar differences between tariff groups
print(calendar_group_comparison)

# ------------------------------------------------------------
# D. Validate the integrated consumption dataset
# ------------------------------------------------------------
# Identify required calendar variables
required_integrated_variables <- setdiff(
  calendar_variables,
  "holiday_type"
)

# Verify completeness of integrated calendar variables
stopifnot(
  !anyNA(
    hh_clean[required_integrated_variables]
  )
)

# Verify holiday description availability
stopifnot(
  all(
    !is.na(
      hh_clean$holiday_type[
        hh_clean$is_bank_holiday
      ]
    )
  ),
  all(
    is.na(
      hh_clean$holiday_type[
        !hh_clean$is_bank_holiday
      ]
    )
  )
)

# Verify consistency of calendar classifications
stopifnot(
  all(
    (hh_clean$day_type == "Bank holiday") ==
      hh_clean$is_bank_holiday
  ),
  all(
    (hh_clean$day_type == "Weekend") ==
      (
        hh_clean$is_weekend &
          !hh_clean$is_bank_holiday
      )
  ),
  all(
    (hh_clean$day_type == "Regular weekday") ==
      (
        !hh_clean$is_weekend &
          !hh_clean$is_bank_holiday
      )
  )
)

# Verify calendar percentages within each design cell
calendar_percentage_check <- aggregate(
  observed_pct ~ sample + design_cell,
  data = observed_calendar_comparison,
  FUN = sum
)

stopifnot(
  all(
    abs(
      calendar_percentage_check$observed_pct - 100
    ) < 1e-6
  )
)

# Verify that no consumption profiles are removed
stopifnot(
  nrow(hh_clean) == n_profiles_before_calendar
)

# Verify that household-date identifiers remain unique
stopifnot(
  !anyDuplicated(
    hh_clean[c("LCLid", "day")]
  )
)

# Construct the calendar integration summary
calendar_integration_summary <- data.frame(
  indicator = c(
    "Consumption profiles retained",
    "Calendar variables integrated",
    "Profiles without calendar match",
    "Regular weekday profiles",
    "Weekend profiles",
    "Bank holiday profiles",
    "Preliminary sample households",
    "Preliminary sample profiles"
  ),
  count = c(
    nrow(hh_clean),
    length(calendar_variables),
    sum(is.na(consumption_calendar_match)),
    sum(hh_clean$day_type == "Regular weekday"),
    sum(hh_clean$day_type == "Weekend"),
    sum(hh_clean$day_type == "Bank holiday"),
    length(
      unique(
        hh_clean$LCLid[
          calendar_sample_indices[["Preliminary sample"]]
        ]
      )
    ),
    sum(
      calendar_sample_indices[["Preliminary sample"]]
    )
  )
)

# Inspect the final integration summary
print(calendar_integration_summary)

# Inspect the updated consumption dataset dimensions
print(dim(hh_clean))

# Remove temporary integration objects
rm(
  consumption_calendar_match,
  expected_calendar_keys,
  observed_calendar_keys,
  expected_calendar_match,
  sample_index,
  calendar_sample_indices
)

# Release unused memory
gc()

# Confirm successful calendar integration
message(
  "Calendar-consumption integration successfully validated."
)

# Findings:
#
# All eight calendar variables are successfully
# integrated into the cleaned consumption dataset.
#
# The updated dataset contains 1,865,791 daily
# profiles and 80 variables, with no unmatched
# consumption dates.
#
# Observed calendar composition closely reflects
# the theoretical calendar in both analytical
# years and tariff groups.
#
# Across all eligible households, the maximum
# deviation from the theoretical calendar is
# approximately 0.197 percentage points.
#
# Within the preliminary sample, this maximum
# deviation decreases to approximately 0.093
# percentage points.
#
# Preliminary household selection improves
# calendar correspondence in 2012, while
# deviations remain limited in 2013.
#
# Differences in observed calendar composition
# between Standard and ToU households are
# particularly small.
#
# The maximum absolute between-group difference
# decreases from approximately 0.0162 to
# 0.0059 percentage points after preliminary
# household selection.
#
# These results support calendar comparability
# between treatment and control groups.
#
# No additional calendar-based exclusions or
# weighting adjustments appear necessary
# based on these descriptive comparisons.
#
# The preliminary sample contains 3,930
# households and 1,437,082 daily profiles,
# consistently with Data Understanding.
#
# No consumption profiles are removed, and
# all structural validation checks are passed.

# ============================================================
# 7.4. FINAL CALENDAR VALIDATION
# ============================================================
# Problem:
# Calendar classifications must remain consistent
# across consumption and tariff datasets.

# Reference:
# Data Cleaning - Sections 6 and 7.1-7.3.

# Evidence:
# All consumption profiles are successfully
# matched to the corrected analytical calendar.
#
# Observed calendar composition is highly
# comparable across tariff groups.
#
# The tariff schedule still requires corrected
# bank holiday classifications.

# Cleaning strategy:
# Extend corrected calendar classifications
# to the annual tariff schedule.
#
# Preserve existing tariff categories,
# prices and temporal alignment objects.
#
# Consolidate the prepared calendar objects.
#
# Retain all consumption profiles.

# ------------------------------------------------------------
# A. Integrate calendar information into tariffs
# ------------------------------------------------------------
# Record the original number of tariff intervals
n_tariff_intervals_before_calendar <- nrow(tariff_clean)

# Match tariff dates to corrected holiday dates
tariff_holiday_match <- match(
  tariff_clean$day,
  bank_holidays_clean$day
)

# Identify bank holiday intervals
tariff_clean$is_bank_holiday <-
  !is.na(tariff_holiday_match)

# Attach the corresponding holiday descriptions
tariff_clean$holiday_type <-
  bank_holidays_clean$Type[tariff_holiday_match]

# Identify weekend intervals
tariff_clean$is_weekend <-
  tariff_clean$weekday_number %in% c(6, 7)

# Define corrected calendar day categories
tariff_clean$calendar_day_type <- factor(
  ifelse(
    tariff_clean$is_bank_holiday,
    "Bank holiday",
    ifelse(
      tariff_clean$is_weekend,
      "Weekend",
      "Regular weekday"
    )
  ),
  levels = levels(calendar_clean$day_type)
)

# Inspect tariff intervals by calendar category
print(
  table(
    tariff_clean$calendar_day_type
  )
)

# Verify the annual number of holiday intervals
stopifnot(
  sum(tariff_clean$is_bank_holiday) == 8 * 48
)

# Verify the number of tariff intervals is unchanged
stopifnot(
  nrow(tariff_clean) ==
    n_tariff_intervals_before_calendar
)

# Verify that original tariff information is preserved
stopifnot(
  identical(
    tariff_clean$TariffDateTime,
    tariff_analysis_objects$tariff_schedule$TariffDateTime
  ),
  identical(
    tariff_clean$Tariff,
    tariff_analysis_objects$tariff_schedule$Tariff
  ),
  identical(
    tariff_clean$scheduled_price_gbp,
    tariff_analysis_objects$tariff_schedule$scheduled_price_gbp
  )
)

# Update the consolidated tariff schedule
tariff_analysis_objects$tariff_schedule <- tariff_clean

# ------------------------------------------------------------
# B. Validate calendar consistency across datasets
# ------------------------------------------------------------
# Match consumption dates to the analytical calendar
final_consumption_calendar_match <- match(
  hh_clean$day,
  calendar_clean$day
)

# Verify successful consumption date matching
stopifnot(
  !anyNA(final_consumption_calendar_match)
)

# Verify all integrated consumption calendar variables
for (variable in calendar_variables) {
  
  stopifnot(
    identical(
      hh_clean[[variable]],
      calendar_clean[[variable]][
        final_consumption_calendar_match
      ]
    )
  )
}

# Identify tariff intervals within the analysis window
analysis_tariff_index <-
  tariff_clean$day %in% calendar_clean$day

# Match analytical tariff dates to the calendar
final_tariff_calendar_match <- match(
  tariff_clean$day[analysis_tariff_index],
  calendar_clean$day
)

# Verify successful tariff date matching
stopifnot(
  !anyNA(final_tariff_calendar_match)
)

# Verify consistent calendar day classifications
stopifnot(
  identical(
    tariff_clean$calendar_day_type[
      analysis_tariff_index
    ],
    calendar_clean$day_type[
      final_tariff_calendar_match
    ]
  ),
  identical(
    tariff_clean$is_bank_holiday[
      analysis_tariff_index
    ],
    calendar_clean$is_bank_holiday[
      final_tariff_calendar_match
    ]
  ),
  identical(
    tariff_clean$is_weekend[
      analysis_tariff_index
    ],
    calendar_clean$is_weekend[
      final_tariff_calendar_match
    ]
  ),
  identical(
    tariff_clean$holiday_type[
      analysis_tariff_index
    ],
    calendar_clean$holiday_type[
      final_tariff_calendar_match
    ]
  )
)

# Verify the expected number of analytical intervals
stopifnot(
  sum(analysis_tariff_index) == 184 * 48,
  sum(
    tariff_clean$is_bank_holiday &
      analysis_tariff_index
  ) == 3 * 48
)

# Verify that all consumption profiles remain available
stopifnot(
  nrow(hh_clean) ==
    sum(hh_cleaning_summary$retained_profiles)
)

# ------------------------------------------------------------
# C. Consolidate the prepared calendar objects
# ------------------------------------------------------------
# Store the corrected calendar and validation results
calendar_analysis_objects <- list(
  bank_holidays_clean = bank_holidays_clean,
  holiday_correction_log = holiday_correction_log,
  holiday_validation_sources = holiday_validation_sources,
  official_holiday_dates = official_holiday_dates,
  calendar_clean = calendar_clean,
  calendar_variables = calendar_variables,
  calendar_candidate_windows = calendar_candidate_windows,
  calendar_window_comparison =
    calendar_window_comparison_clean,
  calendar_difference_comparison =
    calendar_difference_comparison_clean,
  observed_calendar_comparison =
    observed_calendar_comparison,
  calendar_deviation_summary =
    calendar_deviation_summary,
  calendar_group_comparison =
    calendar_group_comparison,
  holiday_correction_summary =
    holiday_correction_summary,
  calendar_reconstruction_summary =
    calendar_reconstruction_summary,
  calendar_integration_summary =
    calendar_integration_summary
)

# Inspect the consolidated calendar objects
print(names(calendar_analysis_objects))

# Inspect the number of stored objects
print(length(calendar_analysis_objects))

# Verify the consolidated calendar objects
stopifnot(
  identical(
    calendar_analysis_objects$calendar_clean,
    calendar_clean
  ),
  identical(
    calendar_analysis_objects$bank_holidays_clean,
    bank_holidays_clean
  ),
  identical(
    tariff_analysis_objects$tariff_schedule,
    tariff_clean
  )
)

# ------------------------------------------------------------
# D. Construct the final calendar validation summary
# ------------------------------------------------------------
# Summarise the final calendar preparation outcome
final_calendar_validation_summary <- data.frame(
  indicator = c(
    "Original holiday records",
    "Corrected holiday records",
    "Analytical calendar dates",
    "Analytical bank holidays",
    "Calendar variables integrated into consumption",
    "Consumption profiles retained",
    "Consumption profiles without calendar match",
    "Annual tariff intervals",
    "Annual bank holiday tariff intervals",
    "Analysis-window tariff intervals",
    "Analysis-window bank holiday tariff intervals",
    "Preliminary sample households",
    "Preliminary sample profiles"
  ),
  count = c(
    nrow(bank_holidays),
    sum(bank_holidays_clean$is_date_corrected),
    nrow(calendar_clean),
    sum(calendar_clean$is_bank_holiday),
    length(calendar_variables),
    nrow(hh_clean),
    sum(is.na(final_consumption_calendar_match)),
    nrow(tariff_clean),
    sum(tariff_clean$is_bank_holiday),
    sum(analysis_tariff_index),
    sum(
      tariff_clean$is_bank_holiday &
        analysis_tariff_index
    ),
    length(
      unique(
        hh_clean$LCLid[
          hh_clean$LCLid %in% preliminary_ids
        ]
      )
    ),
    sum(hh_clean$LCLid %in% preliminary_ids)
  )
)

# Inspect the final calendar validation summary
print(final_calendar_validation_summary)

# Include the final summary in the consolidated list
calendar_analysis_objects$final_validation_summary <-
  final_calendar_validation_summary

# Inspect the final number of calendar objects
print(length(calendar_analysis_objects))

# Inspect the memory required by the calendar objects
print(
  format(
    object.size(calendar_analysis_objects),
    units = "KB"
  )
)

# Inspect final dataset dimensions
print(dim(calendar_clean))
print(dim(tariff_clean))
print(dim(hh_clean))

# Remove temporary validation objects
rm(
  tariff_holiday_match,
  final_consumption_calendar_match,
  final_tariff_calendar_match,
  analysis_tariff_index
)

# Release unused memory
gc()

# Confirm successful calendar validation
message(
  "Final calendar validation successfully completed."
)

# Findings:
#
# Corrected calendar information is successfully
# integrated into the annual tariff schedule.
#
# The tariff dataset retains all 17,520
# half-hourly intervals and contains 16 variables.
#
# A total of 384 tariff intervals correspond
# to bank holidays in 2013, including 144
# intervals within the analytical window.
#
# Calendar classifications are consistent
# across consumption and tariff datasets
# for all shared analytical dates.
#
# Original tariff timestamps, categories
# and numerical prices remain unchanged.
#
# All prepared calendar objects are consolidated
# into a dedicated list containing 16 elements.
#
# The cleaned consumption dataset retains
# 1,865,791 daily profiles and 80 variables.
#
# The preliminary sample remains unchanged,
# containing 3,930 households and 1,437,082
# daily consumption profiles.
#
# No additional consumption profiles or
# tariff intervals are removed.
#
# All structural validation checks are
# successfully passed.

# ============================================================
# 8. FINAL SAMPLE SELECTION AND VALIDATION
# ============================================================

# ============================================================
# 8.1. FINAL TEMPORAL COVERAGE ASSESSMENT
# ============================================================
# Problem:
# Preliminary household selection was based
# on daily consumption information rather than
# the final cleaned half-hourly profiles.

# Reference:
# Data Understanding - Sections 4.6 and 8.
# Data Cleaning - Sections 4, 5 and 7.

# Evidence:
# The cleaned consumption dataset contains
# 1,865,791 complete daily profiles.
#
# Validated reconstructed profiles are now
# available for the final coverage assessment.

# Cleaning strategy:
# Recalculate temporal coverage directly
# from cleaned half-hourly profiles.
#
# Include all eligible households, including
# those without profiles in the analytical window.
#
# Apply the predefined overall and monthly
# coverage requirements in both years.
#
# Compare the resulting eligible households
# with the preliminary analytical sample.
#
# Do not remove consumption profiles yet.

# ------------------------------------------------------------
# A. Recalculate monthly household coverage
# ------------------------------------------------------------
# Verify that household-date identifiers are unique
stopifnot(
  !anyDuplicated(
    hh_clean[c("LCLid", "day")]
  )
)

# Verify that all profiles belong to eligible households
stopifnot(
  all(hh_clean$LCLid %in% eligible_household_ids),
  all(hh_clean$day %in% analysis_dates)
)

# Construct the analytical month identifiers
final_month_labels <- sort(
  unique(
    format(analysis_dates, "%Y-%m")
  )
)

# Calculate the expected number of days per month
final_expected_monthly_days <- table(
  factor(
    format(analysis_dates, "%Y-%m"),
    levels = final_month_labels
  )
)

# Count available cleaned profiles by household and month
final_monthly_counts <- table(
  factor(
    hh_clean$LCLid,
    levels = eligible_household_ids
  ),
  factor(
    format(hh_clean$day, "%Y-%m"),
    levels = final_month_labels
  )
)

# Calculate monthly household coverage percentages
final_monthly_coverage <- sweep(
  final_monthly_counts,
  MARGIN = 2,
  STATS = as.numeric(final_expected_monthly_days),
  FUN = "/"
) * 100

# Inspect the expected monthly day counts
print(final_expected_monthly_days)

# Inspect the monthly coverage matrix dimensions
print(dim(final_monthly_coverage))

# Inspect the first household coverage records
print(head(final_monthly_coverage))

# Verify the monthly coverage matrix
stopifnot(
  nrow(final_monthly_coverage) ==
    length(eligible_household_ids),
  ncol(final_monthly_coverage) == 12,
  !anyNA(final_monthly_coverage),
  all(final_monthly_coverage >= 0),
  all(final_monthly_coverage <= 100),
  sum(final_monthly_counts) == nrow(hh_clean)
)

# ------------------------------------------------------------
# B. Recalculate overall household coverage
# ------------------------------------------------------------
# Identify baseline month columns
baseline_month_index <- grepl(
  "^2012-",
  final_month_labels
)

# Identify intervention month columns
intervention_month_index <- grepl(
  "^2013-",
  final_month_labels
)

# Count available profiles in the baseline period
final_days_2012 <- rowSums(
  final_monthly_counts[
    ,
    baseline_month_index,
    drop = FALSE
  ]
)

# Count available profiles in the intervention period
final_days_2013 <- rowSums(
  final_monthly_counts[
    ,
    intervention_month_index,
    drop = FALSE
  ]
)

# Construct the household coverage dataset
final_household_coverage <- data.frame(
  LCLid = eligible_household_ids,
  complete_days_2012 = as.integer(final_days_2012),
  complete_days_2013 = as.integer(final_days_2013)
)

# Calculate overall baseline coverage
final_household_coverage$coverage_2012 <-
  final_household_coverage$complete_days_2012 /
  length(expected_dates_2012) * 100

# Calculate overall intervention coverage
final_household_coverage$coverage_2013 <-
  final_household_coverage$complete_days_2013 /
  length(expected_dates_2013) * 100

# Calculate the minimum overall coverage across years
final_household_coverage$min_coverage <- pmin(
  final_household_coverage$coverage_2012,
  final_household_coverage$coverage_2013
)

# Calculate the minimum monthly coverage in 2012
final_household_coverage$min_monthly_coverage_2012 <-
  apply(
    final_monthly_coverage[
      ,
      baseline_month_index,
      drop = FALSE
    ],
    MARGIN = 1,
    FUN = min
  )

# Calculate the minimum monthly coverage in 2013
final_household_coverage$min_monthly_coverage_2013 <-
  apply(
    final_monthly_coverage[
      ,
      intervention_month_index,
      drop = FALSE
    ],
    MARGIN = 1,
    FUN = min
  )

# Calculate the minimum monthly coverage across years
final_household_coverage$min_monthly_coverage <- pmin(
  final_household_coverage$min_monthly_coverage_2012,
  final_household_coverage$min_monthly_coverage_2013
)

# Match household socioeconomic information
final_coverage_household_match <- match(
  final_household_coverage$LCLid,
  household_clean$LCLid
)

# Verify successful household matching
stopifnot(
  !anyNA(final_coverage_household_match)
)

# Attach tariff group information
final_household_coverage$stdorToU <-
  household_clean$stdorToU[
    final_coverage_household_match
  ]

# Attach socioeconomic group information
final_household_coverage$Acorn_grouped <-
  household_clean$Acorn_grouped[
    final_coverage_household_match
  ]

# Inspect the household coverage dataset
print(head(final_household_coverage))

# Inspect overall coverage distributions
print(
  summary(
    final_household_coverage[
      ,
      c(
        "coverage_2012",
        "coverage_2013",
        "min_coverage",
        "min_monthly_coverage"
      )
    ]
  )
)

# Verify the total number of cleaned profiles
stopifnot(
  sum(final_household_coverage$complete_days_2012) ==
    sum(hh_clean$year == 2012),
  sum(final_household_coverage$complete_days_2013) ==
    sum(hh_clean$year == 2013)
)

# ------------------------------------------------------------
# C. Assess compliance with coverage requirements
# ------------------------------------------------------------
# Identify households with profiles in both years
final_household_coverage$has_both_years <-
  final_household_coverage$complete_days_2012 > 0 &
  final_household_coverage$complete_days_2013 > 0

# Identify households satisfying overall coverage
final_household_coverage$passes_overall <-
  final_household_coverage$min_coverage >=
  overall_requirement

# Identify households satisfying monthly coverage
final_household_coverage$passes_monthly <-
  final_household_coverage$min_monthly_coverage >=
  monthly_requirement

# Identify households satisfying all requirements
final_household_coverage$passes_all <-
  final_household_coverage$has_both_years &
  final_household_coverage$passes_overall &
  final_household_coverage$passes_monthly

# Construct the sequential coverage assessment
final_coverage_summary <- data.frame(
  criterion = c(
    "Initially eligible households",
    "At least one analytical profile",
    "Profiles available in both years",
    "Overall coverage requirement",
    "Overall and monthly coverage requirements"
  ),
  n_households = c(
    nrow(final_household_coverage),
    sum(
      final_household_coverage$complete_days_2012 +
        final_household_coverage$complete_days_2013 > 0
    ),
    sum(final_household_coverage$has_both_years),
    sum(final_household_coverage$passes_overall),
    sum(final_household_coverage$passes_all)
  )
)

# Calculate retention relative to eligible households
final_coverage_summary$retention_pct <-
  final_coverage_summary$n_households /
  nrow(final_household_coverage) * 100

# Calculate sequential household exclusions
final_coverage_summary$excluded_at_step <- c(
  0L,
  -diff(final_coverage_summary$n_households)
)

# Inspect the sequential coverage assessment
print(final_coverage_summary)

# Inspect overall and monthly requirement compliance
print(
  table(
    Overall = final_household_coverage$passes_overall,
    Monthly = final_household_coverage$passes_monthly
  )
)

# Inspect eligible households by tariff group
print(
  table(
    final_household_coverage$stdorToU,
    final_household_coverage$passes_all
  )
)

# ------------------------------------------------------------
# D. Compare with preliminary household selection
# ------------------------------------------------------------
# Extract households satisfying final coverage requirements
coverage_eligible_ids <-
  final_household_coverage$LCLid[
    final_household_coverage$passes_all
  ]

# Identify households retained in both selections
common_coverage_ids <- intersect(
  preliminary_ids,
  coverage_eligible_ids
)

# Identify newly eligible households
newly_eligible_ids <- setdiff(
  coverage_eligible_ids,
  preliminary_ids
)

# Identify previously selected households no longer eligible
no_longer_eligible_ids <- setdiff(
  preliminary_ids,
  coverage_eligible_ids
)

# Construct the preliminary-final comparison
coverage_selection_comparison <- data.frame(
  indicator = c(
    "Preliminary sample households",
    "Households satisfying final coverage",
    "Households retained in both selections",
    "Newly eligible households",
    "No longer eligible households"
  ),
  count = c(
    length(preliminary_ids),
    length(coverage_eligible_ids),
    length(common_coverage_ids),
    length(newly_eligible_ids),
    length(no_longer_eligible_ids)
  )
)

# Inspect preliminary and final coverage agreement
print(coverage_selection_comparison)

# Inspect any differences in household selection
print(newly_eligible_ids)
print(no_longer_eligible_ids)

# Check whether the two household selections coincide
print(
  setequal(
    preliminary_ids,
    coverage_eligible_ids
  )
)

# Verify the final coverage assessment
stopifnot(
  !anyDuplicated(final_household_coverage$LCLid),
  !anyNA(final_household_coverage),
  all(
    final_household_coverage$min_coverage >= 0 &
      final_household_coverage$min_coverage <= 100
  ),
  all(
    final_household_coverage$min_monthly_coverage >= 0 &
      final_household_coverage$min_monthly_coverage <= 100
  ),
  all(
    diff(final_coverage_summary$n_households) <= 0
  ),
  length(coverage_eligible_ids) ==
    sum(final_household_coverage$passes_all),
  nrow(hh_clean) ==
    sum(hh_cleaning_summary$retained_profiles)
)

# Inspect the final household coverage dimensions
print(dim(final_household_coverage))

# Remove temporary coverage objects
rm(
  final_days_2012,
  final_days_2013,
  final_coverage_household_match
)

# Release unused memory
gc()

# Confirm successful coverage assessment
message(
  "Final temporal coverage assessment successfully completed."
)

# Findings:
#
# Temporal coverage is successfully recalculated
# using the cleaned half-hourly consumption profiles.
#
# The monthly coverage matrix contains 5,509
# households and 12 analytical months.
#
# Among the initially eligible households,
# 5,505 have at least one analytical profile
# and 5,286 have observations in both years.
#
# A total of 3,999 households satisfy the
# overall coverage requirement of 95%
# in both analytical years.
#
# The additional monthly coverage requirement
# of 80% excludes 69 households that would
# otherwise satisfy the overall requirement.
#
# This confirms that the two coverage criteria
# capture complementary aspects of temporal
# data availability.
#
# A total of 3,930 households satisfy all
# temporal coverage requirements, corresponding
# to 71.34% of initially eligible households.
#
# The resulting sample includes 3,135 Standard
# households and 795 ToU households.
#
# Retention rates are highly comparable between
# tariff groups, amounting to approximately
# 71.27% and 71.62%, respectively.
#
# The final coverage-based selection exactly
# matches the preliminary household selection
# obtained during Data Understanding.
#
# No newly eligible or no longer eligible
# households are identified.
#
# The household coverage dataset contains
# 5,509 observations and 15 variables.
#
# No consumption profiles are removed at this
# stage, and all validation checks are passed.

# ============================================================
# 8.2. FINAL ANALYTICAL SAMPLE SELECTION
# ============================================================
# Problem:
# The cleaned consumption dataset still includes
# households that do not satisfy the predefined
# temporal coverage requirements.

# Reference:
# Data Understanding - Section 8.
# Data Cleaning - Sections 1, 3, 4 and 8.1.

# Evidence:
# A total of 3,930 households satisfy all
# eligibility and temporal coverage requirements.
#
# The final coverage-based selection exactly
# matches the preliminary household selection.

# Cleaning strategy:
# Construct the final household sample.
#
# Retain all cleaned profiles belonging
# to selected households.
#
# Document household exclusions according
# to their primary exclusion reason.
#
# Preserve reconstructed, zero-consumption
# and extreme consumption profiles.
#
# Preserve the broader cleaned dataset
# for subsequent sensitivity analyses.

# ------------------------------------------------------------
# A. Construct the final household sample
# ------------------------------------------------------------
# Extract the final household identifiers
final_household_ids <- coverage_eligible_ids

# Select eligible household information
household_final <- household_clean[
  household_clean$LCLid %in% final_household_ids,
]

# Reset row names
rownames(household_final) <- NULL

# Match the final household coverage information
final_household_match <- match(
  household_final$LCLid,
  final_household_coverage$LCLid
)

# Verify successful household matching
stopifnot(
  !anyNA(final_household_match)
)

# Identify coverage variables not already present
final_coverage_variables <- setdiff(
  names(final_household_coverage),
  names(household_final)
)

# Attach temporal coverage information
for (variable in final_coverage_variables) {
  
  household_final[[variable]] <-
    final_household_coverage[[variable]][
      final_household_match
    ]
}

# Inspect the final household dataset
print(head(household_final))
print(dim(household_final))

# Inspect household counts by tariff group
print(
  table(household_final$stdorToU)
)

# Inspect household counts by socioeconomic group
print(
  table(household_final$Acorn_grouped)
)

# Inspect the joint household composition
print(
  table(
    household_final$stdorToU,
    household_final$Acorn_grouped
  )
)

# Verify final household eligibility
stopifnot(
  !anyDuplicated(household_final$LCLid),
  setequal(
    household_final$LCLid,
    final_household_ids
  ),
  all(household_final$passes_all),
  all(
    household_final$Acorn_grouped %in%
      valid_acorn_groups
  ),
  all(
    household_final$min_coverage >=
      overall_requirement
  ),
  all(
    household_final$min_monthly_coverage >=
      monthly_requirement
  )
)

# ------------------------------------------------------------
# B. Document additional household exclusions
# ------------------------------------------------------------
# Identify households failing temporal requirements
excluded_coverage_households <-
  final_household_coverage[
    !final_household_coverage$passes_all,
  ]

# Initialise the primary exclusion reason
excluded_coverage_households$exclusion_reason <-
  NA_character_

# Identify households without analytical profiles
no_analytical_profiles <-
  excluded_coverage_households$complete_days_2012 +
  excluded_coverage_households$complete_days_2013 == 0

# Assign the first exclusion reason
excluded_coverage_households$exclusion_reason[
  no_analytical_profiles
] <- "No profiles in analytical window"

# Identify households without observations in both years
missing_analytical_year <-
  !excluded_coverage_households$has_both_years &
  is.na(excluded_coverage_households$exclusion_reason)

# Assign the second exclusion reason
excluded_coverage_households$exclusion_reason[
  missing_analytical_year
] <- "Profiles unavailable in one analytical year"

# Identify households failing overall coverage
insufficient_overall_coverage <-
  !excluded_coverage_households$passes_overall &
  is.na(excluded_coverage_households$exclusion_reason)

# Assign the third exclusion reason
excluded_coverage_households$exclusion_reason[
  insufficient_overall_coverage
] <- "Insufficient overall temporal coverage"

# Identify households failing monthly coverage
insufficient_monthly_coverage <-
  !excluded_coverage_households$passes_monthly &
  is.na(excluded_coverage_households$exclusion_reason)

# Assign the fourth exclusion reason
excluded_coverage_households$exclusion_reason[
  insufficient_monthly_coverage
] <- "Insufficient monthly temporal coverage"

# Verify that every exclusion has a documented reason
stopifnot(
  !anyNA(
    excluded_coverage_households$exclusion_reason
  )
)

# Match excluded households to household information
excluded_coverage_match <- match(
  excluded_coverage_households$LCLid,
  household_clean$LCLid
)

# Verify successful matching
stopifnot(
  !anyNA(excluded_coverage_match)
)

# Construct additional household exclusion records
coverage_household_exclusions <- data.frame(
  LCLid = excluded_coverage_households$LCLid,
  stdorToU = excluded_coverage_households$stdorToU,
  Acorn = household_clean$Acorn[
    excluded_coverage_match
  ],
  Acorn_grouped =
    excluded_coverage_households$Acorn_grouped,
  exclusion_reason =
    excluded_coverage_households$exclusion_reason,
  cleaning_section = "Section 8.2"
)

# Remove previous Section 8.2 records if rerunning
household_exclusion_log <- household_exclusion_log[
  household_exclusion_log$cleaning_section !=
    "Section 8.2",
]

# Append the additional household exclusions
household_exclusion_log <- rbind(
  household_exclusion_log,
  coverage_household_exclusions
)

# Reset row names
rownames(household_exclusion_log) <- NULL

# Inspect additional exclusions by primary reason
print(
  table(
    coverage_household_exclusions$exclusion_reason
  )
)

# Inspect cumulative exclusions by reason
print(
  table(
    household_exclusion_log$exclusion_reason
  )
)

# Inspect cumulative exclusions by tariff group
print(
  table(
    household_exclusion_log$stdorToU,
    household_exclusion_log$exclusion_reason
  )
)

# Verify exclusion log completeness
stopifnot(
  !anyDuplicated(household_exclusion_log$LCLid),
  length(
    intersect(
      household_exclusion_log$LCLid,
      final_household_ids
    )
  ) == 0,
  setequal(
    c(
      household_exclusion_log$LCLid,
      final_household_ids
    ),
    household_legend$LCLid
  )
)

# ------------------------------------------------------------
# C. Construct the final consumption dataset
# ------------------------------------------------------------
# Identify profiles belonging to selected households
final_profile_index <-
  hh_clean$LCLid %in% final_household_ids

# Construct the final analytical consumption dataset
hh_final <- hh_clean[
  final_profile_index,
]

# Reset row names
rownames(hh_final) <- NULL

# Inspect the final consumption dataset dimensions
print(dim(hh_final))

# Inspect the number of profiles by design cell
print(
  table(hh_final$design_cell)
)

# Inspect the number of profiles by socioeconomic group
print(
  table(
    hh_final$year,
    hh_final$Acorn_grouped
  )
)

# Count retained profiles by household and year
final_profile_counts <- table(
  factor(
    hh_final$LCLid,
    levels = household_final$LCLid
  ),
  factor(
    hh_final$year,
    levels = analysis_years
  )
)

# Verify agreement with the final coverage assessment
stopifnot(
  all(
    final_profile_counts[, "2012"] ==
      household_final$complete_days_2012
  ),
  all(
    final_profile_counts[, "2013"] ==
      household_final$complete_days_2013
  )
)

# Construct the retained profile quality summary
final_profile_quality_summary <- data.frame(
  indicator = c(
    "Retained daily profiles",
    "Reconstructed profiles",
    "Originally complete profiles",
    "Profiles containing zero intervals",
    "Entirely zero profiles",
    "Profiles with extreme daily totals",
    "Profiles with extreme daily peaks",
    "Profiles with either extreme flag",
    "Profiles suitable for normalisation",
    "Households flagged for persistent zeros"
  ),
  count = c(
    nrow(hh_final),
    sum(hh_final$is_reconstructed),
    sum(!hh_final$is_reconstructed),
    sum(hh_final$has_zero),
    sum(hh_final$is_zero_day),
    sum(hh_final$is_extreme_total),
    sum(hh_final$is_extreme_peak),
    sum(
      hh_final$is_extreme_total |
        hh_final$is_extreme_peak
    ),
    sum(hh_final$can_normalise),
    length(
      unique(
        hh_final$LCLid[
          hh_final$is_high_zero_household
        ]
      )
    )
  )
)

# Inspect retained profile quality information
print(final_profile_quality_summary)

# Verify that no selected household profiles are lost
stopifnot(
  nrow(hh_final) == sum(final_profile_index),
  setequal(
    unique(hh_final$LCLid),
    final_household_ids
  ),
  !anyDuplicated(
    hh_final[c("LCLid", "day")]
  ),
  identical(
    names(hh_final),
    names(hh_clean)
  )
)

# ------------------------------------------------------------
# D. Summarise the final analytical selection
# ------------------------------------------------------------
# Construct the final household selection summary
final_sample_selection_summary <- data.frame(
  indicator = c(
    "Original households",
    "Initially eligible households",
    "Households excluded during initial cleaning",
    "Households excluded during coverage selection",
    "Total excluded households",
    "Final analytical households",
    "Final Standard households",
    "Final ToU households",
    "Cleaned daily profiles before selection",
    "Daily profiles excluded during selection",
    "Final analytical daily profiles"
  ),
  count = c(
    nrow(household_legend),
    nrow(household_clean),
    nrow(household_legend) - nrow(household_clean),
    nrow(coverage_household_exclusions),
    nrow(household_exclusion_log),
    nrow(household_final),
    sum(household_final$stdorToU == "Std"),
    sum(household_final$stdorToU == "ToU"),
    nrow(hh_clean),
    sum(!final_profile_index),
    nrow(hh_final)
  )
)

# Inspect the final selection summary
print(final_sample_selection_summary)

# Calculate household retention percentages
final_sample_retention <- data.frame(
  reference = c(
    "Original households",
    "Initially eligible households"
  ),
  retention_pct = c(
    nrow(household_final) /
      nrow(household_legend) * 100,
    nrow(household_final) /
      nrow(household_clean) * 100
  )
)

# Inspect household retention percentages
print(final_sample_retention)

# Verify final household and profile accounting
stopifnot(
  nrow(household_final) +
    nrow(household_exclusion_log) ==
    nrow(household_legend),
  nrow(household_final) +
    nrow(coverage_household_exclusions) ==
    nrow(household_clean),
  nrow(hh_final) +
    sum(!final_profile_index) ==
    nrow(hh_clean),
  all(
    final_profile_counts >= minimum_complete_days
  ),
  nrow(hh_clean) ==
    sum(hh_cleaning_summary$retained_profiles)
)

# Inspect the final analytical dataset dimensions
print(dim(household_final))
print(dim(hh_final))

# Inspect the memory required by the final datasets
print(
  format(
    object.size(household_final),
    units = "MB"
  )
)

print(
  format(
    object.size(hh_final),
    units = "MB"
  )
)

# Remove temporary selection objects
rm(
  final_household_match,
  excluded_coverage_match,
  no_analytical_profiles,
  missing_analytical_year,
  insufficient_overall_coverage,
  insufficient_monthly_coverage,
  final_profile_index
)

# Release unused memory
gc()

# Confirm successful final sample selection
message(
  "Final analytical sample successfully constructed."
)

# Findings:
#
# The final analytical sample is successfully
# constructed using the validated household
# eligibility and temporal coverage requirements.
#
# The sample contains 3,930 households,
# including 3,135 Standard and 795 ToU households.
#
# All three socioeconomic groups are represented
# within both tariff groups, with at least
# 200 households in each combination.
#
# A total of 1,579 additional households are
# excluded based on temporal coverage requirements.
#
# The cumulative exclusion log documents
# 1,636 excluded households, with one primary
# exclusion reason assigned to each household.
#
# Insufficient overall temporal coverage
# represents the main reason for exclusion.
#
# The final sample retains 70.61% of the
# original households and 71.34% of the
# initially eligible households.
#
# The final consumption dataset contains
# 1,437,082 daily profiles and 80 variables.
#
# A total of 718,013 profiles belong to 2012
# and 719,069 profiles belong to 2013.
#
# Aggregate temporal coverage exceeds 99%
# in all four quasi-experimental design cells.
#
# The final sample includes 3,908 reconstructed
# profiles, representing approximately 0.27%
# of all retained daily profiles.
#
# A total of 4,783 entirely zero profiles
# and 2,669 profiles with at least one
# extreme consumption flag are retained.
#
# Eleven households flagged for persistent
# zero consumption remain in the main sample.
#
# All selected household profiles are preserved
# without additional consumption-based exclusions.
#
# The broader cleaned dataset remains available
# for subsequent sensitivity analyses.
#
# All household and profile accounting checks
# are successfully passed.

# ============================================================
# 8.3. SAMPLE COMPOSITION AND SENSITIVITY SAMPLES
# ============================================================
# Problem:
# Household selection may modify the socioeconomic
# composition of the original sample.
#
# Subsequent results may also depend on the
# selected analytical window and coverage criteria.

# Reference:
# Data Understanding - Sections 4.6 and 8.
# Data Cleaning - Sections 5.2, 8.1 and 8.2.

# Evidence:
# Overall retention rates are similar between
# Standard and ToU households.
#
# However, retention may differ across
# socioeconomic groups.
#
# Eleven households in the primary sample
# are flagged for persistent zero consumption.

# Cleaning strategy:
# Compare socioeconomic composition across
# the main household selection stages.
#
# Quantify group-specific retention rates.
#
# Recalculate alternative sample eligibility
# using cleaned half-hourly profiles.
#
# Prepare sensitivity samples without
# duplicating the consumption dataset.
#
# Preserve the primary analytical sample.

# ------------------------------------------------------------
# A. Compare socioeconomic sample composition
# ------------------------------------------------------------
# Define the household selection stages
sample_stages <- list(
  Original = household_legend,
  Initially_eligible = household_clean,
  Final = household_final
)

# Initialise the composition results
sample_composition_results <- list()

# Calculate composition within each tariff group
for (stage in names(sample_stages)) {
  
  # Extract the corresponding household dataset
  stage_households <- sample_stages[[stage]]
  
  # Standardise socioeconomic classifications
  stage_acorn <- ifelse(
    stage_households$Acorn_grouped %in%
      valid_acorn_groups,
    stage_households$Acorn_grouped,
    "Unknown"
  )
  
  # Construct the tariff-ACORN contingency table
  stage_counts <- table(
    stdorToU = factor(
      stage_households$stdorToU,
      levels = c("Std", "ToU")
    ),
    Acorn_grouped = factor(
      stage_acorn,
      levels = c(valid_acorn_groups, "Unknown")
    )
  )
  
  # Convert counts into within-tariff percentages
  stage_pct <- prop.table(
    stage_counts,
    margin = 1
  ) * 100
  
  # Convert the contingency table into a data frame
  stage_result <- as.data.frame(stage_counts)
  
  # Rename the household count variable
  names(stage_result)[3] <- "n_households"
  
  # Attach the selection stage and percentages
  stage_result$stage <- stage
  stage_result$composition_pct <- as.vector(stage_pct)
  
  # Store the composition results
  sample_composition_results[[stage]] <- stage_result
}

# Combine composition results across stages
sample_composition_comparison <- do.call(
  rbind,
  sample_composition_results
)

# Reset row names
rownames(sample_composition_comparison) <- NULL

# Inspect socioeconomic composition across stages
print(sample_composition_comparison)

# Verify that each stage accounts for all households
for (stage in names(sample_stages)) {
  
  stopifnot(
    sum(
      sample_composition_comparison$n_households[
        sample_composition_comparison$stage == stage
      ]
    ) == nrow(sample_stages[[stage]])
  )
}

# ------------------------------------------------------------
# B. Assess group-specific household retention
# ------------------------------------------------------------
# Construct original household counts by group
original_group_counts <- table(
  factor(
    household_legend$stdorToU,
    levels = c("Std", "ToU")
  ),
  factor(
    household_legend$Acorn_grouped,
    levels = valid_acorn_groups
  )
)

# Construct initially eligible household counts
eligible_group_counts <- table(
  factor(
    household_clean$stdorToU,
    levels = c("Std", "ToU")
  ),
  factor(
    household_clean$Acorn_grouped,
    levels = valid_acorn_groups
  )
)

# Construct final household counts
final_group_counts <- table(
  factor(
    household_final$stdorToU,
    levels = c("Std", "ToU")
  ),
  factor(
    household_final$Acorn_grouped,
    levels = valid_acorn_groups
  )
)

# Calculate socioeconomic composition among valid ACORN groups
original_group_pct <- prop.table(
  original_group_counts,
  margin = 1
) * 100

eligible_group_pct <- prop.table(
  eligible_group_counts,
  margin = 1
) * 100

final_group_pct <- prop.table(
  final_group_counts,
  margin = 1
) * 100

# Construct the group-specific retention dataset
group_retention_comparison <- as.data.frame(
  original_group_counts
)

# Rename the group identifiers and original counts
names(group_retention_comparison) <- c(
  "stdorToU",
  "Acorn_grouped",
  "original_households"
)

# Attach initially eligible and final household counts
group_retention_comparison$eligible_households <-
  as.vector(eligible_group_counts)

group_retention_comparison$final_households <-
  as.vector(final_group_counts)

# Calculate retention relative to original valid groups
group_retention_comparison$original_retention_pct <-
  as.vector(
    final_group_counts / original_group_counts * 100
  )

# Calculate retention during temporal selection
group_retention_comparison$coverage_retention_pct <-
  as.vector(
    final_group_counts / eligible_group_counts * 100
  )

# Attach socioeconomic composition percentages
group_retention_comparison$original_composition_pct <-
  as.vector(original_group_pct)

group_retention_comparison$eligible_composition_pct <-
  as.vector(eligible_group_pct)

group_retention_comparison$final_composition_pct <-
  as.vector(final_group_pct)

# Calculate cumulative changes in composition
group_retention_comparison$total_composition_change_pp <-
  as.vector(
    final_group_pct - original_group_pct
  )

# Calculate changes induced by temporal selection
group_retention_comparison$coverage_composition_change_pp <-
  as.vector(
    final_group_pct - eligible_group_pct
  )

# Inspect group-specific retention and composition changes
print(group_retention_comparison)

# Compare ToU and Standard socioeconomic composition
tariff_acorn_imbalance <- data.frame(
  Acorn_grouped = valid_acorn_groups,
  original_difference_pp = as.numeric(
    original_group_pct["ToU", ] -
      original_group_pct["Std", ]
  ),
  eligible_difference_pp = as.numeric(
    eligible_group_pct["ToU", ] -
      eligible_group_pct["Std", ]
  ),
  final_difference_pp = as.numeric(
    final_group_pct["ToU", ] -
      final_group_pct["Std", ]
  )
)

# Calculate changes in absolute between-group imbalance
tariff_acorn_imbalance$absolute_imbalance_change_pp <-
  abs(tariff_acorn_imbalance$final_difference_pp) -
  abs(tariff_acorn_imbalance$original_difference_pp)

# Inspect changes in socioeconomic imbalance
print(tariff_acorn_imbalance)

# Verify household retention accounting
stopifnot(
  sum(original_group_counts) ==
    sum(
      household_legend$Acorn_grouped %in%
        valid_acorn_groups
    ),
  sum(eligible_group_counts) == nrow(household_clean),
  sum(final_group_counts) == nrow(household_final),
  all(final_group_counts <= eligible_group_counts),
  all(eligible_group_counts <= original_group_counts),
  all(
    group_retention_comparison$coverage_retention_pct >= 0 &
      group_retention_comparison$coverage_retention_pct <= 100
  )
)

# ------------------------------------------------------------
# C. Construct alternative analytical samples
# ------------------------------------------------------------
# Define alternative sample specifications
sensitivity_specifications <- data.frame(
  sample = c(
    "Primary",
    "Relaxed_coverage",
    "September_December",
    "October_December",
    "Exclude_persistent_zeros"
  ),
  start_month = c(7L, 7L, 9L, 10L, 7L),
  end_month = rep(12L, 5),
  overall_requirement = c(
    overall_requirement,
    90,
    overall_requirement,
    overall_requirement,
    overall_requirement
  ),
  monthly_requirement = rep(
    monthly_requirement,
    5
  ),
  exclude_persistent_zeros = c(
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    TRUE
  ),
  stringsAsFactors = FALSE
)

# Identify households flagged for persistent zeros
final_persistent_zero_ids <- unique(
  hh_final$LCLid[
    hh_final$is_high_zero_household
  ]
)

# Extract month numbers from the cleaned coverage matrix
coverage_month_numbers <- as.integer(
  substr(final_month_labels, 6, 7)
)

# Initialise alternative sample objects
sensitivity_sample_ids <- list()
sensitivity_sample_dates <- list()
sensitivity_coverage_results <- list()
sensitivity_summary_results <- list()

# Construct each analytical sample
for (i in seq_len(nrow(sensitivity_specifications))) {
  
  # Extract the current sample specification
  specification <- sensitivity_specifications[i, ]
  
  # Identify months belonging to the current window
  selected_month_index <-
    coverage_month_numbers >= specification$start_month &
    coverage_month_numbers <= specification$end_month
  
  # Identify selected months in each analytical year
  selected_baseline_index <-
    selected_month_index & baseline_month_index
  
  selected_intervention_index <-
    selected_month_index & intervention_month_index
  
  # Calculate expected days in each analytical year
  expected_baseline_days <- sum(
    final_expected_monthly_days[
      selected_baseline_index
    ]
  )
  
  expected_intervention_days <- sum(
    final_expected_monthly_days[
      selected_intervention_index
    ]
  )
  
  # Count available cleaned profiles in each year
  available_baseline_days <- rowSums(
    final_monthly_counts[
      ,
      selected_baseline_index,
      drop = FALSE
    ]
  )
  
  available_intervention_days <- rowSums(
    final_monthly_counts[
      ,
      selected_intervention_index,
      drop = FALSE
    ]
  )
  
  # Calculate overall coverage in each year
  baseline_coverage <-
    available_baseline_days /
    expected_baseline_days * 100
  
  intervention_coverage <-
    available_intervention_days /
    expected_intervention_days * 100
  
  # Calculate minimum monthly coverage in the window
  minimum_monthly_coverage <- apply(
    final_monthly_coverage[
      ,
      selected_month_index,
      drop = FALSE
    ],
    MARGIN = 1,
    FUN = min
  )
  
  # Apply the overall and monthly requirements
  selected_households <-
    baseline_coverage >=
    specification$overall_requirement &
    intervention_coverage >=
    specification$overall_requirement &
    minimum_monthly_coverage >=
    specification$monthly_requirement
  
  # Exclude persistent-zero households when required
  if (specification$exclude_persistent_zeros) {
    
    selected_households <-
      selected_households &
      !(eligible_household_ids %in%
          final_persistent_zero_ids)
  }
  
  # Extract selected household identifiers
  selected_ids <- eligible_household_ids[
    selected_households
  ]
  
  # Extract the corresponding analytical dates
  selected_dates <- analysis_dates[
    as.integer(format(analysis_dates, "%m")) >=
      specification$start_month &
      as.integer(format(analysis_dates, "%m")) <=
      specification$end_month
  ]
  
  # Store household identifiers and analytical dates
  sensitivity_sample_ids[[specification$sample]] <-
    selected_ids
  
  sensitivity_sample_dates[[specification$sample]] <-
    selected_dates
  
  # Store the sample-specific coverage assessment
  sensitivity_coverage_results[[specification$sample]] <-
    data.frame(
      LCLid = eligible_household_ids,
      complete_days_2012 = available_baseline_days,
      complete_days_2013 = available_intervention_days,
      coverage_2012 = baseline_coverage,
      coverage_2013 = intervention_coverage,
      min_monthly_coverage = minimum_monthly_coverage,
      selected = selected_households,
      row.names = NULL
    )
  
  # Match selected households to household information
  selected_household_match <- match(
    selected_ids,
    household_clean$LCLid
  )
  
  # Verify successful household matching
  stopifnot(
    !anyNA(selected_household_match)
  )
  
  # Calculate sample-specific household and profile counts
  sensitivity_summary_results[[specification$sample]] <-
    data.frame(
      sample = specification$sample,
      expected_days_2012 = expected_baseline_days,
      expected_days_2013 = expected_intervention_days,
      n_households = length(selected_ids),
      n_standard = sum(
        household_clean$stdorToU[
          selected_household_match
        ] == "Std"
      ),
      n_tou = sum(
        household_clean$stdorToU[
          selected_household_match
        ] == "ToU"
      ),
      profiles_2012 = sum(
        available_baseline_days[selected_households]
      ),
      profiles_2013 = sum(
        available_intervention_days[selected_households]
      ),
      common_with_primary = length(
        intersect(selected_ids, final_household_ids)
      ),
      added_vs_primary = length(
        setdiff(selected_ids, final_household_ids)
      ),
      removed_vs_primary = length(
        setdiff(final_household_ids, selected_ids)
      )
    )
}

# Combine alternative sample summaries
sensitivity_sample_comparison <- do.call(
  rbind,
  sensitivity_summary_results
)

# Reset row names
rownames(sensitivity_sample_comparison) <- NULL

# Calculate total available daily profiles
sensitivity_sample_comparison$total_profiles <-
  sensitivity_sample_comparison$profiles_2012 +
  sensitivity_sample_comparison$profiles_2013

# Calculate retention relative to initially eligible households
sensitivity_sample_comparison$retention_pct <-
  sensitivity_sample_comparison$n_households /
  nrow(household_clean) * 100

# Inspect alternative sample specifications
print(sensitivity_specifications)

# Inspect alternative sample sizes and overlap
print(sensitivity_sample_comparison)

# ------------------------------------------------------------
# D. Validate and consolidate sensitivity samples
# ------------------------------------------------------------
# Initialise socioeconomic composition results
sensitivity_acorn_results <- list()

# Validate each alternative analytical sample
for (sample_name in names(sensitivity_sample_ids)) {
  
  # Extract sample identifiers and analytical dates
  sample_ids <- sensitivity_sample_ids[[sample_name]]
  sample_dates <- sensitivity_sample_dates[[sample_name]]
  
  # Extract the corresponding household information
  sample_households <- household_clean[
    household_clean$LCLid %in% sample_ids,
  ]
  
  # Identify the corresponding cleaned profiles
  sample_profile_index <-
    hh_clean$LCLid %in% sample_ids &
    hh_clean$day %in% sample_dates
  
  # Extract the corresponding sample summary
  sample_summary <- sensitivity_sample_comparison[
    sensitivity_sample_comparison$sample == sample_name,
  ]
  
  # Verify household and profile accounting
  stopifnot(
    !anyDuplicated(sample_ids),
    all(sample_ids %in% eligible_household_ids),
    all(sample_dates %in% analysis_dates),
    nrow(sample_households) ==
      sample_summary$n_households,
    sum(sample_profile_index) ==
      sample_summary$total_profiles,
    sum(sample_profile_index & hh_clean$year == 2012) ==
      sample_summary$profiles_2012,
    sum(sample_profile_index & hh_clean$year == 2013) ==
      sample_summary$profiles_2013,
    sample_summary$n_standard +
      sample_summary$n_tou ==
      sample_summary$n_households
  )
  
  # Construct sample-specific socioeconomic counts
  sample_acorn_counts <- table(
    stdorToU = factor(
      sample_households$stdorToU,
      levels = c("Std", "ToU")
    ),
    Acorn_grouped = factor(
      sample_households$Acorn_grouped,
      levels = valid_acorn_groups
    )
  )
  
  # Convert counts into within-tariff percentages
  sample_acorn_pct <- prop.table(
    sample_acorn_counts,
    margin = 1
  ) * 100
  
  # Construct the sample composition dataset
  sample_acorn_result <- as.data.frame(
    sample_acorn_counts
  )
  
  # Rename and attach sample information
  names(sample_acorn_result)[3] <- "n_households"
  
  sample_acorn_result$sample <- sample_name
  
  sample_acorn_result$composition_pct <-
    as.vector(sample_acorn_pct)
  
  # Store sample-specific socioeconomic composition
  sensitivity_acorn_results[[sample_name]] <-
    sample_acorn_result
}

# Combine socioeconomic composition across samples
sensitivity_acorn_comparison <- do.call(
  rbind,
  sensitivity_acorn_results
)

# Reset row names
rownames(sensitivity_acorn_comparison) <- NULL

# Inspect socioeconomic composition across samples
print(sensitivity_acorn_comparison)

# Verify agreement with the primary analytical sample
stopifnot(
  setequal(
    sensitivity_sample_ids[["Primary"]],
    final_household_ids
  ),
  setequal(
    sensitivity_sample_dates[["Primary"]],
    analysis_dates
  ),
  all(
    final_household_ids %in%
      sensitivity_sample_ids[["Relaxed_coverage"]]
  )
)

# Verify the persistent-zero sensitivity sample
stopifnot(
  setequal(
    sensitivity_sample_ids[["Exclude_persistent_zeros"]],
    setdiff(
      final_household_ids,
      final_persistent_zero_ids
    )
  ),
  length(
    intersect(
      sensitivity_sample_ids[["Exclude_persistent_zeros"]],
      final_persistent_zero_ids
    )
  ) == 0
)

# Consolidate sample composition and sensitivity objects
sensitivity_analysis_objects <- list(
  sample_composition_comparison =
    sample_composition_comparison,
  group_retention_comparison =
    group_retention_comparison,
  tariff_acorn_imbalance =
    tariff_acorn_imbalance,
  sensitivity_specifications =
    sensitivity_specifications,
  sensitivity_sample_ids =
    sensitivity_sample_ids,
  sensitivity_sample_dates =
    sensitivity_sample_dates,
  sensitivity_coverage_results =
    sensitivity_coverage_results,
  sensitivity_sample_comparison =
    sensitivity_sample_comparison,
  sensitivity_acorn_comparison =
    sensitivity_acorn_comparison,
  final_persistent_zero_ids =
    final_persistent_zero_ids
)

# Verify that the primary datasets remain unchanged
stopifnot(
  nrow(household_final) == length(final_household_ids),
  nrow(hh_final) == sum(final_profile_counts),
  nrow(hh_clean) ==
    sum(hh_cleaning_summary$retained_profiles)
)

# Inspect the consolidated sensitivity objects
print(names(sensitivity_analysis_objects))

# Inspect the memory required by sensitivity objects
print(
  format(
    object.size(sensitivity_analysis_objects),
    units = "MB"
  )
)

# Remove temporary profile selection objects
rm(sample_profile_index)

# Release unused memory
gc()

# Confirm successful sensitivity sample preparation
message(
  "Sample composition and sensitivity samples successfully prepared."
)

# Findings:
#
# Socioeconomic composition is successfully
# compared across the original, initially
# eligible and final household samples.
#
# Initial cleaning produces relatively small
# changes in socioeconomic composition.
#
# Temporal coverage requirements induce
# more pronounced changes, particularly
# within the ToU group.
#
# Affluent households exhibit the highest
# retention rates in both tariff groups,
# while Comfortable households exhibit
# the lowest retention rates.
#
# Within the ToU group, retention rates
# range from 63.16% for Comfortable households
# to 77.91% for Affluent households.
#
# The socioeconomic imbalance between tariff
# groups increases for Affluent and Adversity
# households and decreases for Comfortable
# households after sample selection.
#
# These findings indicate differential
# household retention across socioeconomic
# groups, despite similar overall retention
# rates between tariff groups.
#
# Five analytical sample specifications
# are successfully constructed using the
# cleaned half-hourly consumption profiles.
#
# Relaxing the overall coverage requirement
# from 95% to 90% adds only 15 households
# while preserving the monthly requirement.
#
# The September-December and October-December
# samples contain 4,239 and 4,511 households,
# respectively.
#
# Shorter analytical windows increase household
# availability but reduce the total number
# of daily consumption profiles.
#
# Alternative temporal windows modify both
# household composition and temporal coverage.
#
# The persistent-zero sensitivity sample
# contains 3,919 households and excludes
# 11 Standard households and 4,027 profiles.
#
# Socioeconomic composition remains relatively
# stable across alternative sample specifications.
#
# Affluent households remain more represented
# in the ToU group across all samples.
#
# Household identifiers, analytical dates
# and coverage assessments are preserved
# for subsequent sensitivity analyses.
#
# The consolidated sensitivity objects
# require approximately 4.5 MB of memory.
#
# The primary analytical sample is preserved
# without additional exclusions.
#
# All validation checks are successfully passed.

# ============================================================
# 8.4. FINAL ANALYTICAL DATASET VALIDATION
# ============================================================
# Problem:
# The final analytical datasets combine information
# originating from several sources and cleaning stages.
#
# Their internal consistency must be verified
# before proceeding with exploratory analysis.

# Reference:
# Data Understanding - Sections 1-8.
# Data Cleaning - Sections 1-8.3.

# Evidence:
# The primary analytical sample contains
# 3,930 households and 1,437,082 daily profiles.
#
# Five analytical sample specifications
# are available for subsequent analyses.

# Cleaning strategy:
# Perform comprehensive consistency checks
# across all final analytical objects.
#
# Verify household eligibility, consumption
# integrity and quasi-experimental structure.
#
# Validate tariff and calendar integration.
#
# Preserve documented methodological limitations.
#
# Do not introduce additional transformations
# or exclusions.

# ------------------------------------------------------------
# A. Validate household integrity
# ------------------------------------------------------------
# Verify household identifiers and eligibility
stopifnot(
  !anyDuplicated(household_final$LCLid),
  !anyNA(household_final),
  setequal(
    household_final$LCLid,
    final_household_ids
  ),
  all(
    household_final$LCLid %in%
      eligible_household_ids
  ),
  all(
    household_final$stdorToU %in%
      c("Std", "ToU")
  ),
  all(
    household_final$Acorn_grouped %in%
      valid_acorn_groups
  ),
  all(household_final$passes_all)
)

# Match consumption profiles to household information
final_metadata_match <- match(
  hh_final$LCLid,
  household_final$LCLid
)

# Verify household metadata consistency
stopifnot(
  !anyNA(final_metadata_match),
  all(
    hh_final$stdorToU ==
      household_final$stdorToU[final_metadata_match]
  ),
  all(
    hh_final$Acorn_grouped ==
      household_final$Acorn_grouped[final_metadata_match]
  )
)

# Verify complete accounting of original households
stopifnot(
  !anyDuplicated(household_exclusion_log$LCLid),
  !any(
    final_household_ids %in%
      household_exclusion_log$LCLid
  ),
  setequal(
    c(
      final_household_ids,
      household_exclusion_log$LCLid
    ),
    household_legend$LCLid
  )
)

# Construct the household integrity summary
final_household_integrity <- data.frame(
  indicator = c(
    "Original households",
    "Final analytical households",
    "Excluded households",
    "Standard households",
    "ToU households",
    "Valid ACORN households",
    "Unmatched household identifiers"
  ),
  count = c(
    nrow(household_legend),
    nrow(household_final),
    nrow(household_exclusion_log),
    sum(household_final$stdorToU == "Std"),
    sum(household_final$stdorToU == "ToU"),
    sum(
      household_final$Acorn_grouped %in%
        valid_acorn_groups
    ),
    sum(is.na(final_metadata_match))
  )
)

# Inspect household integrity results
print(final_household_integrity)

# ------------------------------------------------------------
# B. Validate consumption integrity
# ------------------------------------------------------------
# Verify the presence of all 48 half-hourly variables
stopifnot(
  length(hh_columns) == 48,
  all(hh_columns %in% names(hh_final)),
  all(
    vapply(
      hh_final[hh_columns],
      is.numeric,
      logical(1)
    )
  ),
  !anyDuplicated(
    hh_final[c("LCLid", "day")]
  )
)

# Initialise independently calculated quality indicators
validation_daily_total <- numeric(nrow(hh_final))
validation_daily_peak <- numeric(nrow(hh_final))
validation_zero_intervals <- integer(nrow(hh_final))

# Initialise interval-level validation counters
validation_missing <- 0
validation_infinite <- 0
validation_negative <- 0

# Validate each half-hourly consumption variable
for (variable in hh_columns) {
  
  # Extract consumption values for the current interval
  interval_values <- hh_final[[variable]]
  
  # Count invalid consumption measurements
  validation_missing <- validation_missing +
    sum(is.na(interval_values))
  
  validation_infinite <- validation_infinite +
    sum(is.infinite(interval_values))
  
  validation_negative <- validation_negative +
    sum(interval_values < 0, na.rm = TRUE)
  
  # Independently recalculate daily consumption totals
  validation_daily_total <-
    validation_daily_total + interval_values
  
  # Independently recalculate daily consumption peaks
  validation_daily_peak <- pmax(
    validation_daily_peak,
    interval_values
  )
  
  # Independently count zero-consumption intervals
  validation_zero_intervals <-
    validation_zero_intervals +
    as.integer(interval_values == 0)
}

# Verify the absence of invalid consumption values
stopifnot(
  validation_missing == 0,
  validation_infinite == 0,
  validation_negative == 0
)

# Calculate discrepancies in derived consumption variables
maximum_total_difference <- max(
  abs(
    validation_daily_total -
      hh_final$daily_total
  )
)

maximum_peak_difference <- max(
  abs(
    validation_daily_peak -
      hh_final$daily_peak
  )
)

# Verify consumption summaries and quality flags
stopifnot(
  maximum_total_difference <= comparison_tolerance,
  maximum_peak_difference <= comparison_tolerance,
  all(
    validation_zero_intervals ==
      hh_final$n_zero_intervals
  ),
  all(
    hh_final$has_zero ==
      (validation_zero_intervals > 0)
  ),
  all(
    hh_final$is_zero_day ==
      (validation_zero_intervals == 48)
  ),
  all(
    hh_final$is_partial_zero ==
      (
        validation_zero_intervals > 0 &
          validation_zero_intervals < 48
      )
  ),
  all(
    hh_final$can_normalise ==
      (validation_daily_total > 0)
  ),
  all(
    hh_final$is_extreme_total ==
      (hh_final$daily_total > extreme_total_threshold)
  ),
  all(
    hh_final$is_extreme_peak ==
      (hh_final$daily_peak > extreme_peak_threshold)
  )
)

# Identify reconstructed profiles in the final dataset
final_reconstructed_keys <- paste(
  hh_final$LCLid[hh_final$is_reconstructed],
  hh_final$day[hh_final$is_reconstructed],
  sep = "_"
)

# Match reconstructed profiles to reconstruction records
final_reconstruction_match <- match(
  final_reconstructed_keys,
  reconstruction_keys
)

# Verify reconstruction provenance
stopifnot(
  !anyNA(final_reconstruction_match),
  !anyDuplicated(final_reconstructed_keys),
  all(
    reconstruction_results$validation_passed[
      final_reconstruction_match
    ]
  )
)

# Construct the consumption integrity summary
final_consumption_integrity <- data.frame(
  indicator = c(
    "Daily profiles",
    "Half-hourly variables",
    "Half-hourly consumption measurements",
    "Missing consumption measurements",
    "Infinite consumption measurements",
    "Negative consumption measurements",
    "Duplicated household-date records",
    "Reconstructed profiles",
    "Entirely zero profiles",
    "Profiles suitable for normalisation"
  ),
  count = c(
    nrow(hh_final),
    length(hh_columns),
    nrow(hh_final) * length(hh_columns),
    validation_missing,
    validation_infinite,
    validation_negative,
    anyDuplicated(hh_final[c("LCLid", "day")]),
    sum(hh_final$is_reconstructed),
    sum(hh_final$is_zero_day),
    sum(hh_final$can_normalise)
  )
)

# Inspect consumption integrity results
print(final_consumption_integrity)

# Inspect numerical discrepancies
print(
  c(
    maximum_total_difference = maximum_total_difference,
    maximum_peak_difference = maximum_peak_difference
  )
)

# ------------------------------------------------------------
# C. Validate the quasi-experimental design
# ------------------------------------------------------------
# Verify the analytical years and months
stopifnot(
  all(hh_final$year %in% analysis_years),
  all(hh_final$month %in% analysis_months),
  all(hh_final$day %in% analysis_dates),
  all(
    hh_final$year ==
      as.integer(format(hh_final$day, "%Y"))
  ),
  all(
    hh_final$month ==
      as.integer(format(hh_final$day, "%m"))
  )
)

# Identify households observed in each analytical year
final_ids_2012 <- unique(
  hh_final$LCLid[hh_final$year == 2012]
)

final_ids_2013 <- unique(
  hh_final$LCLid[hh_final$year == 2013]
)

# Verify the paired household structure
stopifnot(
  setequal(final_ids_2012, final_household_ids),
  setequal(final_ids_2013, final_household_ids),
  setequal(final_ids_2012, final_ids_2013)
)

# Independently verify monthly profile availability
validation_monthly_counts <- table(
  factor(
    hh_final$LCLid,
    levels = household_final$LCLid
  ),
  factor(
    format(hh_final$day, "%Y-%m"),
    levels = final_month_labels
  )
)

# Recalculate monthly coverage percentages
validation_monthly_coverage <- sweep(
  validation_monthly_counts,
  MARGIN = 2,
  STATS = as.numeric(final_expected_monthly_days),
  FUN = "/"
) * 100

# Recalculate annual coverage within the analytical window
validation_coverage_2012 <- rowSums(
  validation_monthly_counts[
    ,
    baseline_month_index,
    drop = FALSE
  ]
) / length(expected_dates_2012) * 100

validation_coverage_2013 <- rowSums(
  validation_monthly_counts[
    ,
    intervention_month_index,
    drop = FALSE
  ]
) / length(expected_dates_2013) * 100

# Verify all temporal coverage requirements
stopifnot(
  all(
    validation_coverage_2012 >= overall_requirement
  ),
  all(
    validation_coverage_2013 >= overall_requirement
  ),
  all(
    validation_monthly_coverage >= monthly_requirement
  ),
  all(
    abs(
      validation_coverage_2012 -
        household_final$coverage_2012
    ) <= comparison_tolerance
  ),
  all(
    abs(
      validation_coverage_2013 -
        household_final$coverage_2013
    ) <= comparison_tolerance
  )
)

# Verify treatment and intervention indicators
stopifnot(
  all(
    hh_final$is_treatment_group ==
      (hh_final$stdorToU == "ToU")
  ),
  all(
    hh_final$is_post_period ==
      (hh_final$year == intervention_year)
  ),
  all(
    hh_final$is_dynamic_exposure ==
      (
        hh_final$stdorToU == "ToU" &
          hh_final$year == intervention_year
      )
  ),
  all(
    as.character(hh_final$design_cell) ==
      paste(
        hh_final$stdorToU,
        hh_final$year,
        sep = "_"
      )
  ),
  all(
    as.character(hh_final$tariff_regime) ==
      ifelse(
        hh_final$is_dynamic_exposure,
        "Dynamic",
        "Non-dynamic"
      )
  )
)

# Define the four quasi-experimental design cells
final_design_cells <- c(
  "Std_2012",
  "Std_2013",
  "ToU_2012",
  "ToU_2013"
)

# Initialise design validation results
final_design_results <- list()

# Summarise each quasi-experimental design cell
for (cell in final_design_cells) {
  
  # Identify profiles belonging to the current cell
  cell_index <- hh_final$design_cell == cell
  
  # Count distinct households in the current cell
  cell_households <- length(
    unique(hh_final$LCLid[cell_index])
  )
  
  # Calculate expected and observed profile counts
  cell_expected_profiles <-
    cell_households * length(expected_dates_2012)
  
  cell_observed_profiles <- sum(cell_index)
  
  # Store design cell validation results
  final_design_results[[cell]] <- data.frame(
    design_cell = cell,
    n_households = cell_households,
    expected_profiles = cell_expected_profiles,
    observed_profiles = cell_observed_profiles,
    missing_profiles =
      cell_expected_profiles - cell_observed_profiles,
    coverage_pct =
      cell_observed_profiles /
      cell_expected_profiles * 100,
    reconstructed_profiles =
      sum(cell_index & hh_final$is_reconstructed),
    zero_profiles =
      sum(cell_index & hh_final$is_zero_day)
  )
}

# Combine the four design cell summaries
final_design_validation <- do.call(
  rbind,
  final_design_results
)

# Reset row names
rownames(final_design_validation) <- NULL

# Verify design cell accounting
stopifnot(
  nrow(final_design_validation) == 4,
  sum(final_design_validation$observed_profiles) ==
    nrow(hh_final),
  all(
    final_design_validation$coverage_pct >=
      overall_requirement
  )
)

# Inspect the final quasi-experimental design
print(final_design_validation)

# ------------------------------------------------------------
# D. Validate tariff and calendar integrity
# ------------------------------------------------------------
# Match final consumption profiles to calendar dates
final_calendar_match <- match(
  hh_final$day,
  calendar_clean$day
)

# Verify complete calendar matching
stopifnot(
  !anyNA(final_calendar_match)
)

# Verify all integrated calendar variables
for (variable in calendar_variables) {
  
  stopifnot(
    identical(
      hh_final[[variable]],
      calendar_clean[[variable]][final_calendar_match]
    )
  )
}

# Independently match profiles to tariff schedule dates
final_tariff_match <- match(
  hh_final$day,
  tariff_matrix_dates
)

# Verify tariff schedule availability
stopifnot(
  identical(
    hh_final$tariff_day_index,
    final_tariff_match
  ),
  all(
    hh_final$has_tariff_schedule ==
      !is.na(final_tariff_match)
  ),
  all(
    hh_final$has_tariff_schedule ==
      (hh_final$year == intervention_year)
  ),
  all(
    hh_final$has_tariff_schedule[
      hh_final$is_dynamic_exposure
    ]
  )
)

# Verify tariff matrix dimensions and categories
stopifnot(
  identical(
    dim(daily_tariff_matrix),
    c(365L, 48L)
  ),
  identical(
    dim(daily_price_matrix),
    c(365L, 48L)
  ),
  !anyNA(daily_tariff_matrix),
  !anyNA(daily_price_matrix),
  all(
    daily_tariff_matrix %in%
      valid_tariff_categories
  ),
  all(
    is.finite(daily_price_matrix)
  ),
  all(daily_price_matrix > 0)
)

# Independently reconstruct expected scheduled prices
validation_expected_prices <- matrix(
  unname(
    official_tariff_prices[
      as.vector(daily_tariff_matrix)
    ]
  ) / 100,
  nrow = 365,
  ncol = 48
)

# Verify tariff category and price consistency
stopifnot(
  max(
    abs(
      daily_price_matrix -
        validation_expected_prices
    )
  ) <= comparison_tolerance
)

# Construct the tariff and calendar integrity summary
final_tariff_calendar_integrity <- data.frame(
  indicator = c(
    "Analytical calendar dates",
    "Analytical bank holidays",
    "Unmatched calendar profiles",
    "Profiles with tariff schedule",
    "Profiles without tariff schedule",
    "Dynamically exposed profiles",
    "Annual tariff intervals",
    "Analytical tariff intervals",
    "Common alignment intervals"
  ),
  count = c(
    nrow(calendar_clean),
    sum(calendar_clean$is_bank_holiday),
    sum(is.na(final_calendar_match)),
    sum(hh_final$has_tariff_schedule),
    sum(!hh_final$has_tariff_schedule),
    sum(hh_final$is_dynamic_exposure),
    length(daily_tariff_matrix),
    length(
      daily_tariff_matrix[
        analysis_tariff_rows,
        ,
        drop = FALSE
      ]
    ),
    sum(analysis_common_alignment_mask)
  )
)

# Inspect tariff and calendar integrity results
print(final_tariff_calendar_integrity)

# Report the documented temporal alignment limitation
print(temporal_convention_reference)

# Report whether exact interval alignment is verified
print(
  c(
    exact_interval_alignment_verified =
      exact_interval_alignment_verified
  )
)

# ------------------------------------------------------------
# E. Final validation and consolidation
# ------------------------------------------------------------
# Verify the primary sensitivity sample specification
stopifnot(
  setequal(
    sensitivity_sample_ids[["Primary"]],
    final_household_ids
  ),
  setequal(
    sensitivity_sample_dates[["Primary"]],
    analysis_dates
  ),
  all(
    final_household_ids %in%
      sensitivity_sample_ids[["Relaxed_coverage"]]
  ),
  setequal(
    sensitivity_sample_ids[["Exclude_persistent_zeros"]],
    setdiff(
      final_household_ids,
      final_persistent_zero_ids
    )
  )
)

# Verify sensitivity sample household and date accounting
for (sample_name in names(sensitivity_sample_ids)) {
  
  # Extract the current sensitivity specification
  sample_ids <- sensitivity_sample_ids[[sample_name]]
  sample_dates <- sensitivity_sample_dates[[sample_name]]
  
  # Extract the corresponding summary record
  sample_summary <- sensitivity_sample_comparison[
    sensitivity_sample_comparison$sample == sample_name,
  ]
  
  # Verify sensitivity sample consistency
  stopifnot(
    !anyDuplicated(sample_ids),
    !anyDuplicated(sample_dates),
    all(sample_ids %in% eligible_household_ids),
    all(sample_dates %in% analysis_dates),
    length(sample_ids) == sample_summary$n_households,
    length(sample_dates) ==
      sample_summary$expected_days_2012 +
      sample_summary$expected_days_2013
  )
}

# Document completed internal validation checks
final_validation_checks <- data.frame(
  validation_area = c(
    "Household identifiers and eligibility",
    "Socioeconomic classification",
    "Household exclusion accounting",
    "Half-hourly consumption integrity",
    "Derived consumption variables",
    "Reconstruction provenance",
    "Temporal coverage requirements",
    "Paired household structure",
    "Quasi-experimental design indicators",
    "Calendar integration",
    "Tariff schedule and price consistency",
    "Sensitivity sample consistency",
    "Exact tariff-consumption interval alignment"
  ),
  status = c(
    rep("Passed", 12),
    ifelse(
      exact_interval_alignment_verified,
      "Verified",
      "Not independently verified"
    )
  )
)

# Inspect the comprehensive validation status
print(final_validation_checks)

# Construct the final analytical dataset overview
final_dataset_overview <- data.frame(
  dataset = c(
    "household_clean",
    "hh_clean",
    "household_final",
    "hh_final",
    "household_exclusion_log",
    "acorn_details_clean",
    "tariff_clean",
    "calendar_clean",
    "bank_holidays_clean"
  ),
  n_rows = c(
    nrow(household_clean),
    nrow(hh_clean),
    nrow(household_final),
    nrow(hh_final),
    nrow(household_exclusion_log),
    nrow(acorn_details_clean),
    nrow(tariff_clean),
    nrow(calendar_clean),
    nrow(bank_holidays_clean)
  ),
  n_columns = c(
    ncol(household_clean),
    ncol(hh_clean),
    ncol(household_final),
    ncol(hh_final),
    ncol(household_exclusion_log),
    ncol(acorn_details_clean),
    ncol(tariff_clean),
    ncol(calendar_clean),
    ncol(bank_holidays_clean)
  )
)

# Inspect the final analytical dataset overview
print(final_dataset_overview)

# Consolidate final sample selection and validation results
final_validation_objects <- list(
  preferred_window = preferred_window,
  analysis_years = analysis_years,
  analysis_months = analysis_months,
  analysis_dates = analysis_dates,
  overall_requirement = overall_requirement,
  monthly_requirement = monthly_requirement,
  final_household_ids = final_household_ids,
  final_household_coverage = final_household_coverage,
  final_monthly_counts = final_monthly_counts,
  final_monthly_coverage = final_monthly_coverage,
  final_coverage_summary = final_coverage_summary,
  coverage_selection_comparison =
    coverage_selection_comparison,
  final_sample_selection_summary =
    final_sample_selection_summary,
  final_sample_retention = final_sample_retention,
  final_profile_quality_summary =
    final_profile_quality_summary,
  final_household_integrity =
    final_household_integrity,
  final_consumption_integrity =
    final_consumption_integrity,
  final_design_validation =
    final_design_validation,
  final_tariff_calendar_integrity =
    final_tariff_calendar_integrity,
  final_validation_checks =
    final_validation_checks,
  final_dataset_overview =
    final_dataset_overview
)

# Inspect consolidated validation objects
print(names(final_validation_objects))

# Inspect memory required by validation objects
print(
  format(
    object.size(final_validation_objects),
    units = "MB"
  )
)

# Verify that the primary analytical sample is unchanged
stopifnot(
  nrow(household_final) == length(final_household_ids),
  nrow(hh_final) == sum(final_profile_counts),
  nrow(hh_clean) ==
    sum(hh_cleaning_summary$retained_profiles)
)

# Remove temporary validation objects
rm(
  final_metadata_match,
  validation_daily_total,
  validation_daily_peak,
  validation_zero_intervals,
  interval_values,
  final_calendar_match,
  final_tariff_match,
  final_reconstruction_match,
  validation_expected_prices,
  cell_index
)

# Release unused memory
gc()

# Confirm successful internal validation
message(
  "Final analytical dataset validation successfully completed."
)

# Findings:
#
# All final household identifiers and
# socioeconomic classifications are consistent
# across the analytical datasets.
#
# All 5,566 original households are accounted
# for through the final analytical sample
# and the household exclusion log.
#
# The final consumption dataset contains
# 68,979,936 half-hourly measurements.
#
# No missing, infinite or negative consumption
# measurements are identified.
#
# No duplicated household-date records
# are present in the final dataset.
#
# Independently recalculated daily totals
# and peaks exactly match the previously
# constructed consumption indicators.
#
# All reconstructed profiles are traceable
# to previously validated reconstruction records.
#
# All 3,930 selected households are observed
# in both analytical years and satisfy
# the predefined temporal coverage requirements.
#
# The four quasi-experimental design cells
# are correctly defined and internally consistent.
#
# Overall temporal coverage reaches 99.37%,
# with only 9,158 missing daily profiles
# relative to a fully complete daily panel.
#
# All daily profiles are successfully matched
# to the corresponding calendar information.
#
# All 2013 profiles are successfully matched
# to the available dynamic tariff schedule.
#
# Tariff categories and scheduled prices
# are internally consistent.
#
# Exact tariff-consumption interval alignment
# remains independently unverified.
#
# Alternative alignment scenarios are retained
# for subsequent sensitivity analyses.
#
# All five analytical sample specifications
# are internally consistent.
#
# All twelve internal validation areas
# are successfully passed.
#
# The primary analytical sample is preserved
# without additional transformations
# or household exclusions.
#
# The cleaned analytical datasets are ready
# for storage and subsequent exploratory analysis.

# ============================================================
# 9. SAVE CLEANED ANALYTICAL DATASETS
# ============================================================
# Problem:
# The cleaned analytical datasets and methodological
# information are currently stored in the R environment.
#
# Repeating the entire data understanding and cleaning
# process before each analysis would be inefficient.

# Reference:
# Data Cleaning - Sections 1-8.4.

# Evidence:
# All twelve internal validation areas have passed.
#
# The primary analytical sample contains 3,930
# households and 1,437,082 daily profiles.
#
# Alternative analytical samples and methodological
# limitations have been documented.

# Cleaning strategy:
# Save the primary and broader analytical datasets
# separately using the RDS format.
#
# Consolidate methodological information, cleaning
# decisions and validation results.
#
# Export selected summaries for reporting purposes.
#
# Verify that all saved objects can be retrieved
# without loss of information.

# ------------------------------------------------------------
# A. Prepare analytical objects
# ------------------------------------------------------------
# Verify successful completion of internal validation
stopifnot(
  all(
    final_validation_checks$status[1:12] == "Passed"
  ),
  nrow(household_final) == 3930,
  nrow(hh_final) == 1437082
)

# Define the directory for cleaned analytical datasets
cleaned_dir <- file.path(data_dir, "Cleaned")

# Create the cleaned data directory if necessary
dir.create(
  cleaned_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Define the directory for cleaning summary tables
cleaning_tables_dir <- file.path(
  results_dir,
  "Tables",
  "Data_Cleaning"
)

# Create the cleaning summary directory if necessary
dir.create(
  cleaning_tables_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Consolidate methodological and auxiliary information
cleaning_metadata <- list(
  
  # Store the detailed socioeconomic information
  acorn_details = acorn_details_clean,
  valid_acorn_groups = valid_acorn_groups,
  
  # Store household exclusion information
  household_exclusion_log = household_exclusion_log,
  
  # Store consumption cleaning information
  hh_columns = hh_columns,
  comparison_tolerance = comparison_tolerance,
  reconstruction_results = reconstruction_results,
  hh_cleaning_summary = hh_cleaning_summary,
  half_hourly_quality_summary =
    half_hourly_quality_summary,
  
  # Store zero-consumption information
  zero_profile_summary = zero_profile_summary,
  household_year_zero = household_year_zero,
  high_zero_records = high_zero_records,
  final_persistent_zero_ids =
    final_persistent_zero_ids,
  
  # Store extreme-consumption thresholds
  extreme_total_threshold = extreme_total_threshold,
  extreme_peak_threshold = extreme_peak_threshold,
  
  # Store tariff-related information
  tariff = tariff_analysis_objects,
  
  # Store calendar-related information
  calendar = calendar_analysis_objects,
  
  # Store alternative analytical sample specifications
  sensitivity = sensitivity_analysis_objects,
  
  # Store final sample selection and validation results
  validation = final_validation_objects,
  
  # Store documented cleaning decisions
  cleaning_decision_log = cleaning_decision_log,
  
  # Store reproducibility information
  random_seed = 123,
  session_information = sessionInfo(),
  creation_time = Sys.time()
)

# Inspect the consolidated metadata structure
print(names(cleaning_metadata))

# Inspect metadata memory requirements
print(
  format(
    object.size(cleaning_metadata),
    units = "MB"
  )
)

# ------------------------------------------------------------
# B. Save cleaned analytical datasets
# ------------------------------------------------------------
# Define the analytical objects to be saved
analytical_objects <- list(
  household_final = household_final,
  hh_final = hh_final,
  household_clean = household_clean,
  hh_clean = hh_clean,
  cleaning_metadata = cleaning_metadata
)

# Define the corresponding RDS file paths
analytical_file_paths <- file.path(
  cleaned_dir,
  paste0(names(analytical_objects), ".rds")
)

# Associate file paths with analytical object names
names(analytical_file_paths) <- names(analytical_objects)

# Save each analytical object separately
for (object_name in names(analytical_objects)) {
  
  # Identify the corresponding output file
  output_file <- analytical_file_paths[[object_name]]
  
  # Save the analytical object using compression
  saveRDS(
    analytical_objects[[object_name]],
    file = output_file,
    compress = "gzip"
  )
  
  # Report successful file creation
  message("Saved: ", output_file)
}

# Verify that all analytical files exist
stopifnot(
  all(file.exists(analytical_file_paths))
)

# Construct the saved file summary
saved_file_summary <- data.frame(
  object = names(analytical_objects),
  file = basename(analytical_file_paths),
  size_mb = round(
    file.info(analytical_file_paths)$size / 1024^2,
    2
  ),
  stringsAsFactors = FALSE
)

# Reset row names
rownames(saved_file_summary) <- NULL

# Inspect the saved analytical files
print(saved_file_summary)

# Inspect total disk space requirements
print(
  c(
    total_saved_size_mb =
      sum(saved_file_summary$size_mb)
  )
)

# ------------------------------------------------------------
# C. Export cleaning summaries
# ------------------------------------------------------------
# Select the main cleaning and validation summaries
cleaning_summary_tables <- list(
  household_exclusion_log =
    household_exclusion_log,
  final_coverage_summary =
    final_coverage_summary,
  final_sample_selection_summary =
    final_sample_selection_summary,
  final_sample_retention =
    final_sample_retention,
  final_profile_quality_summary =
    final_profile_quality_summary,
  final_household_integrity =
    final_household_integrity,
  final_consumption_integrity =
    final_consumption_integrity,
  final_design_validation =
    final_design_validation,
  final_tariff_calendar_integrity =
    final_tariff_calendar_integrity,
  sensitivity_sample_comparison =
    sensitivity_sample_comparison,
  final_validation_checks =
    final_validation_checks,
  final_dataset_overview =
    final_dataset_overview,
  cleaning_decision_log =
    cleaning_decision_log,
  saved_file_summary =
    saved_file_summary
)

# Define output paths for the summary tables
cleaning_table_paths <- file.path(
  cleaning_tables_dir,
  paste0(names(cleaning_summary_tables), ".csv")
)

# Associate file paths with summary table names
names(cleaning_table_paths) <- names(
  cleaning_summary_tables
)

# Export each cleaning summary as a CSV file
for (table_name in names(cleaning_summary_tables)) {
  
  # Export the current summary table
  write.csv(
    cleaning_summary_tables[[table_name]],
    file = cleaning_table_paths[[table_name]],
    row.names = FALSE,
    na = ""
  )
  
  # Report successful table creation
  message(
    "Exported: ",
    cleaning_table_paths[[table_name]]
  )
}

# Verify that all summary tables exist
stopifnot(
  all(file.exists(cleaning_table_paths))
)

# Inspect the exported summary tables
print(basename(cleaning_table_paths))

# ------------------------------------------------------------
# D. Validate saved analytical files
# ------------------------------------------------------------
# Initialise file validation results
saved_object_validation <- data.frame(
  object = names(analytical_objects),
  file_exists = file.exists(analytical_file_paths),
  non_empty_file =
    file.info(analytical_file_paths)$size > 0,
  identical_after_loading = FALSE,
  stringsAsFactors = FALSE
)

# Validate each saved object individually
for (i in seq_along(analytical_objects)) {
  
  # Identify the current analytical object
  object_name <- names(analytical_objects)[i]
  
  # Reload the saved object from disk
  reloaded_object <- readRDS(
    analytical_file_paths[[object_name]]
  )
  
  # Compare the reloaded object with the original
  saved_object_validation$identical_after_loading[i] <-
    identical(
      reloaded_object,
      analytical_objects[[object_name]]
    )
  
  # Verify exact preservation of the analytical object
  stopifnot(
    saved_object_validation$identical_after_loading[i]
  )
  
  # Report successful validation
  message("Validated: ", object_name)
  
  # Remove the temporary reloaded object
  rm(reloaded_object)
  
  # Release unused memory
  invisible(gc())
}

# Reset row names
rownames(saved_object_validation) <- NULL

# Inspect saved object validation results
print(saved_object_validation)

# Verify successful storage of all analytical objects
stopifnot(
  all(saved_object_validation$file_exists),
  all(saved_object_validation$non_empty_file),
  all(saved_object_validation$identical_after_loading)
)

# Construct the final storage summary
final_storage_summary <- data.frame(
  indicator = c(
    "Saved analytical objects",
    "Successfully validated analytical objects",
    "Exported cleaning summary tables",
    "Primary analytical households",
    "Primary analytical daily profiles",
    "Broader eligible households",
    "Broader eligible daily profiles",
    "Total RDS file size in MiB"
  ),
  value = c(
    length(analytical_objects),
    sum(
      saved_object_validation$identical_after_loading
    ),
    length(cleaning_summary_tables),
    nrow(household_final),
    nrow(hh_final),
    nrow(household_clean),
    nrow(hh_clean),
    sum(saved_file_summary$size_mb)
  )
)

# Inspect the final storage summary
print(final_storage_summary)

# Export the saved object validation results
write.csv(
  saved_object_validation,
  file = file.path(
    cleaning_tables_dir,
    "saved_object_validation.csv"
  ),
  row.names = FALSE
)

# Export the final storage summary
write.csv(
  final_storage_summary,
  file = file.path(
    cleaning_tables_dir,
    "final_storage_summary.csv"
  ),
  row.names = FALSE
)

# Verify creation of the final validation tables
stopifnot(
  file.exists(
    file.path(
      cleaning_tables_dir,
      "saved_object_validation.csv"
    )
  ),
  file.exists(
    file.path(
      cleaning_tables_dir,
      "final_storage_summary.csv"
    )
  )
)

# Remove temporary object collections
rm(
  analytical_objects,
  cleaning_summary_tables
)

# Release unused memory
gc()

# Confirm successful completion of data cleaning
message(
  "All cleaned analytical datasets successfully saved."
)

message(
  "Data cleaning successfully completed."
)