# ============================================================
# NONPARAMETRIC STATISTICS - PROJECT ON THE ENERGY MARKET
# 06. ANALYSIS DESIGN
# ============================================================
# Objective:
# Establish a common analytical framework for the
# subsequent inferential and predictive analyses.
#
# This script defines the statistical units, response
# variables, baseline explanatory features and
# validation protocol used in the following scripts.
#
# Previously constructed analytical objects are
# reused to ensure consistency with the exploratory
# analyses and avoid unnecessary computations.
#
# No hypothesis tests or predictive models are
# implemented at this stage.


# ============================================================
# 0. SETUP AND DATA LOADING
# ============================================================
# Objective:
# Initialise the analytical environment and load
# the datasets required for the subsequent analyses.
#
# Preserve the primary analytical sample defined
# during data cleaning and ensure consistency with
# the previously completed exploratory analyses.

# ------------------------------------------------------------
# A. Initialise the analytical environment
# ------------------------------------------------------------
# Load the common project configuration
source("R/00_setup.R")

# Define the directory containing the cleaned data
cleaned_dir <- file.path(data_dir, "Cleaned")

# Define the directory for shared analytical objects
analysis_dir <- file.path(data_dir, "Analysis")

# Define the directory for analysis design summaries
analysis_tables_dir <- file.path(
  results_dir,
  "Tables",
  "Analysis_Design"
)

# Create the analytical output directory if necessary
dir.create(
  analysis_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Create the summary table directory if necessary
dir.create(
  analysis_tables_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# B. Identify the required analytical inputs
# ------------------------------------------------------------
# Define the files produced during data cleaning
# and exploratory data analysis
required_files <- c(
  "household_final.rds",
  "hh_final.rds",
  "cleaning_metadata.rds",
  "household_year_indicators.rds",
  "functional_change_data.rds",
  "functional_depth_data.rds"
)

# Construct the corresponding file paths
required_paths <- file.path(
  cleaned_dir,
  required_files
)

# Verify the availability of all required files
file_availability <- data.frame(
  File = required_files,
  Available = file.exists(required_paths)
)

# Inspect the availability of the analytical inputs
print(file_availability)

# Stop execution if any required input is missing
stopifnot(
  all(file_availability$Available)
)

# ------------------------------------------------------------
# C. Load the previously constructed datasets
# ------------------------------------------------------------
# Load the primary household-level analytical sample
household_final <- readRDS(
  file.path(cleaned_dir, "household_final.rds")
)

# Load the validated half-hourly consumption profiles
hh_final <- readRDS(
  file.path(cleaned_dir, "hh_final.rds")
)

# Load the documented cleaning decisions and metadata
cleaning_metadata <- readRDS(
  file.path(cleaned_dir, "cleaning_metadata.rds")
)

# Load the household-year consumption indicators
household_year_indicators <- readRDS(
  file.path(
    cleaned_dir,
    "household_year_indicators.rds"
  )
)

# Load the previously constructed functional changes
functional_change_data <- readRDS(
  file.path(
    cleaned_dir,
    "functional_change_data.rds"
  )
)

# Load the exploratory functional depth results
# These objects are retained for descriptive and
# sensitivity analyses, not automatically included
# as explanatory variables in predictive models
functional_depth_data <- readRDS(
  file.path(
    cleaned_dir,
    "functional_depth_data.rds"
  )
)

# ------------------------------------------------------------
# D. Retrieve the common analytical definitions
# ------------------------------------------------------------
# Retrieve the ordered half-hourly consumption columns
hh_columns <- cleaning_metadata$hh_columns

# Retrieve the valid socioeconomic categories
valid_acorn_groups <-
  cleaning_metadata$valid_acorn_groups

# Retrieve the prepared tariff objects
tariff_objects <- cleaning_metadata$tariff

# Retrieve the baseline and intervention years
baseline_year <- tariff_objects$baseline_year

intervention_year <- tariff_objects$intervention_year

# Define the tariff group ordering
tariff_groups <- c("Std", "ToU")

# Retrieve the previously defined functional time grid
time_grid <- functional_change_data$time_grid

# ------------------------------------------------------------
# E. Inspect the loaded analytical objects
# ------------------------------------------------------------
# Construct a summary of the main analytical inputs
analytical_input_summary <- data.frame(
  Dataset = c(
    "Household sample",
    "Half-hourly profiles",
    "Household-year indicators",
    "Functional depth data"
  ),
  Rows = c(
    nrow(household_final),
    nrow(hh_final),
    nrow(household_year_indicators),
    nrow(functional_depth_data)
  ),
  Columns = c(
    ncol(household_final),
    ncol(hh_final),
    ncol(household_year_indicators),
    ncol(functional_depth_data)
  )
)

# Inspect the dimensions of the loaded datasets
print(analytical_input_summary)

# Inspect the structure of the functional change object
print(names(functional_change_data))

# Inspect the available household-level variables
print(names(household_final))

# Inspect the available consumption indicators
print(names(household_year_indicators))

# Inspect the functional change matrix dimensions
print(dim(functional_change_data$absolute_changes))
print(dim(functional_change_data$normalised_changes))

# Inspect the functional change metadata
print(names(functional_change_data$metadata))

# ------------------------------------------------------------
# F. Perform preliminary consistency checks
# ------------------------------------------------------------
# Verify the uniqueness of household identifiers
stopifnot(
  !anyDuplicated(household_final$LCLid)
)

# Verify the half-hourly functional domain
stopifnot(
  length(hh_columns) == 48L,
  length(time_grid) == 48L,
  all(hh_columns %in% names(hh_final))
)

# Verify the consistency of the study periods
stopifnot(
  baseline_year == 2012,
  intervention_year == 2013,
  setequal(
    unique(hh_final$year),
    c(baseline_year, intervention_year)
  )
)

# Verify the consistency of the tariff groups
stopifnot(
  setequal(
    unique(household_final$stdorToU),
    tariff_groups
  )
)

# Confirm successful initialisation
message(
  "Analysis design initialisation completed successfully."
)

# Findings:
# All six required analytical input files are
# available and were successfully loaded.
#
# The primary analytical sample contains 3,930
# households and 1,437,082 half-hourly daily
# consumption profiles.
#
# Both the household-year indicators and the
# functional depth dataset contain 7,860 records,
# corresponding to two observations per household.
#
# The absolute and normalised functional change
# matrices contain 3,930 rows and 48 columns.
# Their structure is consistent with the household
# as the statistical unit and the half-hourly
# functional domain.
#
# The preliminary consistency checks confirm
# unique household identifiers, the expected
# functional domain, the two study periods and
# the two tariff groups.
#
# The previously constructed analytical objects
# can therefore be reused in the subsequent
# analysis design sections.

# ============================================================
# 1. ANALYTICAL SAMPLE AND DESIGN VALIDATION
# ============================================================
# Objective:
# Consolidate the primary analytical sample and
# establish a common household-level reference
# for all subsequent statistical analyses.
#
# Preserve the original sample selection decisions
# and verify the paired structure of the study.
#
# The household is the statistical unit, while
# daily consumption profiles represent repeated
# observations within each household.

# ------------------------------------------------------------
# A. Construct the household-level reference dataset
# ------------------------------------------------------------
# Select the essential household identifiers and
# socioeconomic characteristics
analysis_households <- household_final[
  ,
  c(
    "LCLid",
    "stdorToU",
    "Acorn",
    "Acorn_grouped"
  )
]

# Order households by their unique identifiers
# to establish a reproducible reference ordering
analysis_households <- analysis_households[
  order(analysis_households$LCLid),
]

# Reset row identifiers after ordering
rownames(analysis_households) <- NULL

# Define the tariff group as a categorical variable
# with Standard as the reference category
analysis_households$stdorToU <- factor(
  analysis_households$stdorToU,
  levels = tariff_groups
)

# Define the socioeconomic group as a categorical
# variable using the previously established levels
analysis_households$Acorn_grouped <- factor(
  analysis_households$Acorn_grouped,
  levels = valid_acorn_groups
)

# Construct a binary indicator identifying households
# assigned to the dynamic tariff group in 2013
#
# This indicator identifies group membership rather
# than actual exposure in both study periods
analysis_households$treatment_group <- as.integer(
  analysis_households$stdorToU == "ToU"
)

# Inspect the household-level reference dataset
print(head(analysis_households))

# Inspect its dimensions
print(dim(analysis_households))

# ------------------------------------------------------------
# B. Verify consistency across analytical datasets
# ------------------------------------------------------------
# Retrieve the reference household identifiers
analysis_ids <- analysis_households$LCLid

# Verify that all analytical datasets refer to the
# same primary household sample
stopifnot(
  setequal(
    analysis_ids,
    unique(hh_final$LCLid)
  ),
  setequal(
    analysis_ids,
    unique(household_year_indicators$LCLid)
  ),
  setequal(
    analysis_ids,
    unique(functional_depth_data$LCLid)
  ),
  setequal(
    analysis_ids,
    functional_change_data$metadata$LCLid
  )
)

# Verify that functional change identifiers are unique
stopifnot(
  !anyDuplicated(
    functional_change_data$metadata$LCLid
  )
)

# Match the household-year indicators to the
# common household-level reference dataset
indicator_household_index <- match(
  household_year_indicators$LCLid,
  analysis_ids
)

# Verify consistency of tariff group membership
stopifnot(
  all(
    as.character(
      household_year_indicators$stdorToU
    ) ==
      as.character(
        analysis_households$stdorToU[
          indicator_household_index
        ]
      )
  )
)

# Verify consistency of socioeconomic information
stopifnot(
  all(
    as.character(
      household_year_indicators$Acorn_grouped
    ) ==
      as.character(
        analysis_households$Acorn_grouped[
          indicator_household_index
        ]
      )
  )
)

# ------------------------------------------------------------
# C. Validate the paired study design
# ------------------------------------------------------------
# Construct a household-by-year frequency table
household_year_check <- table(
  factor(
    household_year_indicators$LCLid,
    levels = analysis_ids
  ),
  factor(
    household_year_indicators$year,
    levels = c(
      baseline_year,
      intervention_year
    )
  )
)

# Verify that every household contributes exactly
# one set of indicators in each study period
stopifnot(
  nrow(household_year_check) ==
    nrow(analysis_households),
  ncol(household_year_check) == 2L,
  all(household_year_check == 1L)
)

# Construct the four-cell analytical design table
analysis_design_table <- table(
  Tariff_group = factor(
    household_year_indicators$stdorToU,
    levels = tariff_groups
  ),
  Year = household_year_indicators$year
)

# Inspect the balanced household-level design
print(analysis_design_table)

# Verify that the number of households is preserved
# across the two study periods within each group
stopifnot(
  all(
    analysis_design_table[, 1] ==
      analysis_design_table[, 2]
  )
)

# ------------------------------------------------------------
# D. Identify valid functional shape pairs
# ------------------------------------------------------------
# Match the functional change metadata to the
# common household-level reference ordering
functional_household_index <- match(
  analysis_ids,
  functional_change_data$metadata$LCLid
)

# Verify that all households have been matched
stopifnot(
  !anyNA(functional_household_index)
)

# Verify consistency of functional group information
stopifnot(
  all(
    as.character(
      functional_change_data$metadata$stdorToU[
        functional_household_index
      ]
    ) ==
      as.character(analysis_households$stdorToU)
  ),
  all(
    as.character(
      functional_change_data$metadata$Acorn_grouped[
        functional_household_index
      ]
    ) ==
      as.character(
        analysis_households$Acorn_grouped
      )
  )
)

# Retrieve the validity indicator for paired
# normalised functional profiles
analysis_households$valid_shape_pair <-
  functional_change_data$metadata$valid_shape_pair[
    functional_household_index
  ]

# Verify that shape validity is defined for all
# households in the primary analytical sample
stopifnot(
  is.logical(
    analysis_households$valid_shape_pair
  ),
  !anyNA(
    analysis_households$valid_shape_pair
  )
)

# Identify households without valid shape pairs
invalid_shape_households <- analysis_households[
  !analysis_households$valid_shape_pair,
]

# Inspect households excluded only from the
# paired normalised functional analyses
print(invalid_shape_households)

# ------------------------------------------------------------
# E. Summarise the analytical samples
# ------------------------------------------------------------
# Construct the tariff-specific sample summary
analysis_sample_summary <- do.call(
  rbind,
  lapply(
    tariff_groups,
    function(group) {
      
      # Identify households in the tariff group
      idx <- analysis_households$stdorToU == group
      
      # Summarise absolute and normalised samples
      data.frame(
        Tariff_group = group,
        Absolute_sample = sum(idx),
        Normalised_sample = sum(
          idx &
            analysis_households$valid_shape_pair
        ),
        Invalid_shape_pairs = sum(
          idx &
            !analysis_households$valid_shape_pair
        )
      )
    }
  )
)

# Inspect the analytical sample sizes
print(analysis_sample_summary)

# Construct the socioeconomic composition table
analysis_acorn_table <- table(
  Tariff_group = analysis_households$stdorToU,
  ACORN_group = analysis_households$Acorn_grouped
)

# Inspect the socioeconomic sample composition
print(analysis_acorn_table)

# ------------------------------------------------------------
# F. Perform final sample consistency checks
# ------------------------------------------------------------
# Verify that no households have been removed
# from the primary analytical sample
stopifnot(
  nrow(analysis_households) ==
    nrow(household_final),
  !anyDuplicated(analysis_households$LCLid),
  !anyNA(analysis_households),
  sum(
    analysis_sample_summary$Absolute_sample
  ) == nrow(analysis_households),
  sum(
    analysis_sample_summary$Normalised_sample
  ) == sum(
    analysis_households$valid_shape_pair
  )
)

# Confirm successful analytical sample validation
message(
  "Analytical sample and design validation completed successfully."
)

# Findings:
# The common analytical reference dataset contains
# 3,930 uniquely identified households, ordered by
# their household identifiers.
#
# All analytical datasets refer to the same primary
# household sample. Tariff group membership and
# socioeconomic information are consistent across
# the validated analytical objects.
#
# The paired study design contains 3,135 Standard
# households and 795 ToU households, each observed
# in both 2012 and 2013.
#
# The household-level panel is therefore balanced
# across study periods, although the two tariff
# groups have different sample sizes.
#
# The absolute analytical sample includes all
# 3,930 households. The normalised functional
# sample includes 3,929 households, since one
# Standard household from the Adversity category
# does not have a valid normalised profile pair.
#
# The socioeconomic composition differs between
# tariff groups, confirming the importance of
# considering ACORN in the subsequent analyses.
#
# No additional households have been removed from
# the primary analytical sample.
#
# All analytical sample and study design
# consistency checks were successfully passed.

# ============================================================
# 2. OUTCOME DEFINITION AND PAIRED FUNCTIONAL DATA
# ============================================================
# Objective:
# Define the scalar and functional response
# variables used in the subsequent analyses.
#
# Construct paired household-level observations
# and individual changes between the baseline
# and intervention periods.
#
# Reuse the previously constructed functional
# changes and verify their consistency with the
# scalar consumption indicators.
#
# No inferential comparisons are performed at
# this stage.

# ------------------------------------------------------------
# A. Align baseline and intervention indicators
# ------------------------------------------------------------
# Extract the baseline household-year indicators
baseline_indicators <- household_year_indicators[
  household_year_indicators$year == baseline_year,
]

# Extract the intervention household-year indicators
intervention_indicators <- household_year_indicators[
  household_year_indicators$year == intervention_year,
]

# Align baseline observations with the common
# household-level reference ordering
baseline_indicators <- baseline_indicators[
  match(
    analysis_ids,
    baseline_indicators$LCLid
  ),
]

# Align intervention observations with the same
# household-level reference ordering
intervention_indicators <- intervention_indicators[
  match(
    analysis_ids,
    intervention_indicators$LCLid
  ),
]

# Reset row identifiers
rownames(baseline_indicators) <- NULL
rownames(intervention_indicators) <- NULL

# Verify the correct pairing of households
stopifnot(
  identical(
    baseline_indicators$LCLid,
    analysis_ids
  ),
  identical(
    intervention_indicators$LCLid,
    analysis_ids
  )
)

# ------------------------------------------------------------
# B. Define the scalar response variables
# ------------------------------------------------------------
# Define the consumption indicators considered
# as potential scalar outcomes
scalar_outcomes <- c(
  "mean_daily_consumption",
  "median_daily_consumption",
  "sd_daily_consumption",
  "iqr_daily_consumption",
  "mean_daily_peak",
  "mean_peak_to_total_ratio"
)

# Verify the availability of all selected outcomes
stopifnot(
  all(
    scalar_outcomes %in%
      names(baseline_indicators)
  ),
  all(
    scalar_outcomes %in%
      names(intervention_indicators)
  )
)

# Identify the primary scalar outcome
primary_scalar_outcome <- "mean_daily_consumption"

# Identify the remaining secondary scalar outcomes
secondary_scalar_outcomes <- setdiff(
  scalar_outcomes,
  primary_scalar_outcome
)

# ------------------------------------------------------------
# C. Construct paired scalar outcomes
# ------------------------------------------------------------
# Retain the common household-level information
paired_scalar_outcomes <- analysis_households

# Construct baseline, intervention and change
# variables for each selected consumption indicator
for (variable in scalar_outcomes) {
  
  # Extract the baseline outcome
  baseline_values <- baseline_indicators[[variable]]
  
  # Extract the intervention outcome
  intervention_values <-
    intervention_indicators[[variable]]
  
  # Store the baseline outcome
  paired_scalar_outcomes[[
    paste0(variable, "_2012")
  ]] <- baseline_values
  
  # Store the intervention outcome
  paired_scalar_outcomes[[
    paste0(variable, "_2013")
  ]] <- intervention_values
  
  # Calculate the individual outcome change
  # as intervention minus baseline
  paired_scalar_outcomes[[
    paste0(variable, "_change")
  ]] <- intervention_values - baseline_values
}

# Inspect the resulting household-level dataset
print(dim(paired_scalar_outcomes))
print(names(paired_scalar_outcomes))

# Inspect the primary scalar outcome
print(
  head(
    paired_scalar_outcomes[
      ,
      c(
        "LCLid",
        "stdorToU",
        "mean_daily_consumption_2012",
        "mean_daily_consumption_2013",
        "mean_daily_consumption_change"
      )
    ]
  )
)

# ------------------------------------------------------------
# D. Retrieve the paired functional changes
# ------------------------------------------------------------
# Verify that the functional matrices have one
# row per household and one column per interval
stopifnot(
  nrow(
    functional_change_data$absolute_changes
  ) == nrow(functional_change_data$metadata),
  nrow(
    functional_change_data$normalised_changes
  ) == nrow(functional_change_data$metadata),
  ncol(
    functional_change_data$absolute_changes
  ) == length(time_grid),
  ncol(
    functional_change_data$normalised_changes
  ) == length(time_grid)
)

# Align absolute functional changes with the
# common household-level reference ordering
absolute_changes <-
  functional_change_data$absolute_changes[
    functional_household_index,
    ,
    drop = FALSE
  ]

# Align normalised functional changes with the
# same household-level reference ordering
normalised_changes <-
  functional_change_data$normalised_changes[
    functional_household_index,
    ,
    drop = FALSE
  ]

# Assign household identifiers to matrix rows
rownames(absolute_changes) <- analysis_ids
rownames(normalised_changes) <- analysis_ids

# Assign half-hourly interval identifiers
colnames(absolute_changes) <- hh_columns
colnames(normalised_changes) <- hh_columns

# Retrieve the valid paired shape indicator
valid_shape_pairs <-
  analysis_households$valid_shape_pair

# Explicitly mark undefined normalised changes
# as missing rather than treating them as zero
normalised_changes[
  !valid_shape_pairs,
] <- NA_real_

# ------------------------------------------------------------
# E. Validate the functional response variables
# ------------------------------------------------------------
# Verify that all absolute functional changes
# are finite and available
stopifnot(
  all(is.finite(absolute_changes))
)

# Verify that all valid normalised functional
# changes are finite and available
stopifnot(
  all(
    is.finite(
      normalised_changes[
        valid_shape_pairs,
        ,
        drop = FALSE
      ]
    )
  )
)

# Verify that invalid shape pairs are explicitly
# represented by missing functional changes
stopifnot(
  all(
    is.na(
      normalised_changes[
        !valid_shape_pairs,
        ,
        drop = FALSE
      ]
    )
  )
)

# Recover daily consumption changes by summing
# the absolute changes over all 48 intervals
functional_daily_changes <- rowSums(
  absolute_changes
)

# Calculate the discrepancy between the scalar
# and functional daily consumption changes
scalar_functional_difference <-
  functional_daily_changes -
  paired_scalar_outcomes$mean_daily_consumption_change

# Inspect the maximum numerical discrepancy
max_scalar_functional_difference <- max(
  abs(scalar_functional_difference)
)

print(max_scalar_functional_difference)

# Define a tolerance for numerical comparisons
analysis_tolerance <- 1e-6

# Verify the equivalence of the scalar and
# aggregated functional consumption changes
stopifnot(
  max_scalar_functional_difference <
    analysis_tolerance
)

# Calculate the sum of each valid normalised
# functional change over the daily domain
normalised_change_sums <- rowSums(
  normalised_changes[
    valid_shape_pairs,
    ,
    drop = FALSE
  ]
)

# Inspect the maximum deviation from zero
max_normalised_sum_difference <- max(
  abs(normalised_change_sums)
)

print(max_normalised_sum_difference)

# Verify the zero-sum property of normalised
# functional changes
stopifnot(
  max_normalised_sum_difference <
    analysis_tolerance
)

# ------------------------------------------------------------
# F. Summarise outcome availability
# ------------------------------------------------------------
# Construct a summary of missing scalar outcomes
scalar_outcome_availability <- do.call(
  rbind,
  lapply(
    scalar_outcomes,
    function(variable) {
      
      # Retrieve the corresponding paired outcomes
      baseline_values <- paired_scalar_outcomes[[
        paste0(variable, "_2012")
      ]]
      
      intervention_values <- paired_scalar_outcomes[[
        paste0(variable, "_2013")
      ]]
      
      change_values <- paired_scalar_outcomes[[
        paste0(variable, "_change")
      ]]
      
      # Summarise the availability of each outcome
      data.frame(
        Outcome = variable,
        Missing_baseline = sum(
          !is.finite(baseline_values)
        ),
        Missing_intervention = sum(
          !is.finite(intervention_values)
        ),
        Missing_change = sum(
          !is.finite(change_values)
        ),
        Valid_pairs = sum(
          is.finite(change_values)
        )
      )
    }
  )
)

# Inspect the availability of scalar outcomes
print(scalar_outcome_availability)

# Verify complete availability of the primary
# scalar response variable
stopifnot(
  all(
    is.finite(
      paired_scalar_outcomes$
        mean_daily_consumption_change
    )
  )
)

# ------------------------------------------------------------
# G. Organise the shared functional change object
# ------------------------------------------------------------
# Combine the functional response matrices with
# their corresponding household-level information
paired_curves <- list(
  metadata = analysis_households,
  time_grid = time_grid,
  hh_columns = hh_columns,
  absolute_changes = absolute_changes,
  normalised_changes = normalised_changes,
  valid_shape_pairs = valid_shape_pairs
)

# Inspect the structure of the shared object
print(names(paired_curves))

# Inspect the functional response dimensions
print(dim(paired_curves$absolute_changes))
print(dim(paired_curves$normalised_changes))

# Confirm successful response variable definition
message(
  "Outcome definition completed successfully."
)

# ------------------------------------------------------------
# H. Retrieve and validate annual functional profiles
# ------------------------------------------------------------
# Load the previously constructed functional dataset
functional_data <- readRDS(
  file.path(cleaned_dir, "functional_data.rds")
)

# Retrieve the household-year functional metadata
functional_metadata <- functional_data$metadata

# Verify consistency of the functional time grid
stopifnot(
  identical(
    functional_data$time_grid,
    time_grid
  )
)

# Verify the dimensions of the functional matrices
stopifnot(
  nrow(functional_data$absolute_profiles) ==
    nrow(functional_metadata),
  nrow(functional_data$normalised_profiles) ==
    nrow(functional_metadata),
  ncol(functional_data$absolute_profiles) ==
    length(time_grid),
  ncol(functional_data$normalised_profiles) ==
    length(time_grid)
)

# Verify the ordering of the half-hourly intervals
stopifnot(
  identical(
    colnames(functional_data$absolute_profiles),
    hh_columns
  ),
  identical(
    colnames(functional_data$normalised_profiles),
    hh_columns
  )
)

# Verify the uniqueness of household-year observations
stopifnot(
  !anyDuplicated(
    functional_metadata[, c("LCLid", "year")]
  )
)

# Identify baseline functional observations
baseline_functional_indices <- which(
  functional_metadata$year == baseline_year
)

# Identify intervention functional observations
intervention_functional_indices <- which(
  functional_metadata$year == intervention_year
)

# Align baseline functional observations with
# the common household-level reference ordering
baseline_functional_indices <-
  baseline_functional_indices[
    match(
      analysis_ids,
      functional_metadata$LCLid[
        baseline_functional_indices
      ]
    )
  ]

# Align intervention functional observations with
# the same household-level reference ordering
intervention_functional_indices <-
  intervention_functional_indices[
    match(
      analysis_ids,
      functional_metadata$LCLid[
        intervention_functional_indices
      ]
    )
  ]

# Verify that every household has been matched
# correctly in both study periods
stopifnot(
  !anyNA(baseline_functional_indices),
  !anyNA(intervention_functional_indices),
  identical(
    functional_metadata$LCLid[
      baseline_functional_indices
    ],
    analysis_ids
  ),
  identical(
    functional_metadata$LCLid[
      intervention_functional_indices
    ],
    analysis_ids
  )
)

# Extract the baseline absolute consumption curves
absolute_baseline <-
  functional_data$absolute_profiles[
    baseline_functional_indices,
    ,
    drop = FALSE
  ]

# Extract the intervention absolute consumption curves
absolute_intervention <-
  functional_data$absolute_profiles[
    intervention_functional_indices,
    ,
    drop = FALSE
  ]

# Extract the baseline normalised consumption curves
normalised_baseline <-
  functional_data$normalised_profiles[
    baseline_functional_indices,
    ,
    drop = FALSE
  ]

# Extract the intervention normalised consumption curves
normalised_intervention <-
  functional_data$normalised_profiles[
    intervention_functional_indices,
    ,
    drop = FALSE
  ]

# Assign the common household identifiers
# to all functional matrix rows
rownames(absolute_baseline) <- analysis_ids
rownames(absolute_intervention) <- analysis_ids
rownames(normalised_baseline) <- analysis_ids
rownames(normalised_intervention) <- analysis_ids

# Retrieve year-specific shape validity indicators
valid_shape_baseline <-
  functional_metadata$valid_shape_profile[
    baseline_functional_indices
  ]

valid_shape_intervention <-
  functional_metadata$valid_shape_profile[
    intervention_functional_indices
  ]

# Verify consistency with the paired shape indicator
stopifnot(
  !anyNA(valid_shape_baseline),
  !anyNA(valid_shape_intervention),
  all(
    valid_shape_pairs ==
      (
        valid_shape_baseline &
          valid_shape_intervention
      )
  )
)

# Explicitly represent undefined annual shape
# profiles as missing values
normalised_baseline[
  !valid_shape_baseline,
] <- NA_real_

normalised_intervention[
  !valid_shape_intervention,
] <- NA_real_

# Verify that all absolute profiles are finite
# and contain non-negative consumption values
stopifnot(
  all(is.finite(absolute_baseline)),
  all(is.finite(absolute_intervention)),
  all(absolute_baseline >= 0),
  all(absolute_intervention >= 0)
)

# Verify that all valid normalised profiles
# contain finite and non-negative values
stopifnot(
  all(
    is.finite(
      normalised_baseline[
        valid_shape_baseline, , drop = FALSE
      ]
    )
  ),
  all(
    is.finite(
      normalised_intervention[
        valid_shape_intervention, , drop = FALSE
      ]
    )
  ),
  all(
    normalised_baseline[
      valid_shape_baseline, , drop = FALSE
    ] >= 0
  ),
  all(
    normalised_intervention[
      valid_shape_intervention, , drop = FALSE
    ] >= 0
  )
)

# Verify that each absolute annual curve sums
# to the corresponding mean daily consumption
stopifnot(
  max(
    abs(
      rowSums(absolute_baseline) -
        baseline_indicators$mean_daily_consumption
    )
  ) < analysis_tolerance,
  max(
    abs(
      rowSums(absolute_intervention) -
        intervention_indicators$mean_daily_consumption
    )
  ) < analysis_tolerance
)

# Verify that each valid normalised annual
# curve sums to 100 percent
stopifnot(
  all(
    abs(
      rowSums(
        normalised_baseline[
          valid_shape_baseline, , drop = FALSE
        ]
      ) - 100
    ) < analysis_tolerance
  ),
  all(
    abs(
      rowSums(
        normalised_intervention[
          valid_shape_intervention, , drop = FALSE
        ]
      ) - 100
    ) < analysis_tolerance
  )
)

# Reconstruct absolute functional changes
# from the two annual consumption curves
reconstructed_absolute_changes <-
  absolute_intervention - absolute_baseline

# Reconstruct normalised functional changes
# from the two annual shape curves
reconstructed_normalised_changes <-
  normalised_intervention - normalised_baseline

# Calculate the maximum absolute discrepancy
# relative to the previously saved changes
max_absolute_change_difference <- max(
  abs(
    reconstructed_absolute_changes -
      absolute_changes
  )
)

# Calculate the maximum normalised discrepancy
# using only valid paired shape profiles
max_normalised_change_difference <- max(
  abs(
    reconstructed_normalised_changes[
      valid_shape_pairs, , drop = FALSE
    ] -
      normalised_changes[
        valid_shape_pairs, , drop = FALSE
      ]
  )
)

# Inspect the numerical discrepancies
print(max_absolute_change_difference)
print(max_normalised_change_difference)

# Verify consistency with the previously
# constructed functional change matrices
stopifnot(
  max_absolute_change_difference <
    analysis_tolerance,
  max_normalised_change_difference <
    analysis_tolerance
)

# Integrate the annual functional matrices
# into the common paired functional object
paired_curves$absolute_baseline <-
  absolute_baseline

paired_curves$absolute_intervention <-
  absolute_intervention

paired_curves$normalised_baseline <-
  normalised_baseline

paired_curves$normalised_intervention <-
  normalised_intervention

# Retain the year-specific shape validity indicators
paired_curves$valid_shape_baseline <-
  valid_shape_baseline

paired_curves$valid_shape_intervention <-
  valid_shape_intervention

# Define the temporal grid spacing in hours
paired_curves$time_step <- 0.5

# Construct a summary of functional availability
functional_availability_summary <- data.frame(
  Representation = c(
    "Absolute",
    "Normalised"
  ),
  Valid_baseline = c(
    nrow(absolute_baseline),
    sum(valid_shape_baseline)
  ),
  Valid_intervention = c(
    nrow(absolute_intervention),
    sum(valid_shape_intervention)
  ),
  Valid_pairs = c(
    nrow(absolute_changes),
    sum(valid_shape_pairs)
  )
)

# Inspect the availability of functional observations
print(functional_availability_summary)

# Inspect the final shared functional object
str(paired_curves, max.level = 1)

# Confirm successful annual profile integration
message(
  "Annual functional profile integration completed successfully."
)

# ------------------------------------------------------------
# I. Define the evening peak energy outcome
# ------------------------------------------------------------
# Define a fixed nominal evening peak window
# for the secondary scalar outcome
evening_peak_window <- c(
  Start = 17,
  End = 20
)

# Identify half-hourly intervals belonging
# to the predefined evening peak window
evening_peak_indices <- which(
  time_grid >= evening_peak_window["Start"] &
    time_grid < evening_peak_window["End"]
)

# Verify that the window contains six intervals
stopifnot(
  length(evening_peak_indices) == 6L
)

# Calculate baseline evening peak energy
# in kWh per representative day
paired_scalar_outcomes$evening_peak_energy_2012 <-
  rowSums(
    absolute_baseline[
      , evening_peak_indices, drop = FALSE
    ]
  )

# Calculate intervention evening peak energy
# in kWh per representative day
paired_scalar_outcomes$evening_peak_energy_2013 <-
  rowSums(
    absolute_intervention[
      , evening_peak_indices, drop = FALSE
    ]
  )

# Calculate the individual change in evening
# peak energy consumption
paired_scalar_outcomes$evening_peak_energy_change <-
  paired_scalar_outcomes$evening_peak_energy_2013 -
  paired_scalar_outcomes$evening_peak_energy_2012

# Verify consistency with the functional changes
stopifnot(
  all(
    abs(
      rowSums(
        absolute_changes[
          , evening_peak_indices, drop = FALSE
        ]
      ) -
        paired_scalar_outcomes$evening_peak_energy_change
    ) < analysis_tolerance
  )
)

# Extend the secondary scalar outcome definitions
scalar_outcomes <- unique(
  c(scalar_outcomes, "evening_peak_energy")
)

secondary_scalar_outcomes <- setdiff(
  scalar_outcomes,
  primary_scalar_outcome
)

# Store the nominal evening peak definition
paired_curves$evening_peak_window <-
  evening_peak_window

paired_curves$evening_peak_indices <-
  evening_peak_indices

# Inspect the evening peak energy outcomes
print(
  summary(
    paired_scalar_outcomes[
      ,
      c(
        "evening_peak_energy_2012",
        "evening_peak_energy_2013",
        "evening_peak_energy_change"
      )
    ]
  )
)

# Confirm successful secondary outcome construction
message(
  "Evening peak energy outcome constructed successfully."
)

# Findings:
# Seven scalar consumption outcomes have been
# defined and organised into paired baseline,
# intervention and individual change variables.
#
# Mean daily consumption has been identified as
# the primary scalar outcome, while the remaining
# six indicators represent secondary outcomes.
#
# The paired scalar dataset contains 3,930
# households and 27 variables.
#
# All scalar outcomes are available for the entire
# analytical sample, except for the peak-to-total
# ratio, which has one undefined baseline value.
#
# The annual functional profiles and individual
# functional changes have been successfully
# integrated into a common analytical object.
#
# The absolute representation contains 3,930
# valid household pairs, while the normalised
# representation contains 3,929 valid pairs.
#
# The missing normalised profile belongs to the
# baseline period. The corresponding intervention
# profile remains available for annual analyses.
#
# All six functional matrices share the same
# household ordering and the same temporal grid
# of 48 half-hourly intervals.
#
# The sum of the absolute functional changes
# reproduces the scalar daily consumption changes
# up to numerical precision.
#
# Valid normalised annual profiles sum to 100,
# while their individual changes sum to zero.
#
# The functional changes reconstructed from the
# annual profiles exactly reproduce the previously
# saved functional change matrices.
#
# Evening peak energy has been introduced as an
# additional secondary scalar outcome using the
# fixed nominal window from 17:00 to 20:00.
#
# Mean evening peak energy decreases from
# approximately 1.744 to 1.661 kWh per day,
# corresponding to a descriptive reduction
# of approximately 4.78%.
#
# This reduction refers to the pooled analytical
# sample and does not identify a tariff effect.
#
# The evening peak energy changes are consistent
# with the corresponding functional changes.
#
# All outcome consistency checks were successfully
# passed. No additional household exclusions
# or missing value imputations were introduced.
#
# The resulting analytical objects provide a
# consistent foundation for the subsequent
# scalar and functional statistical analyses.

# ============================================================
# 3. BASELINE EXPLANATORY FEATURES
# ============================================================
# Objective:
# Construct a common set of candidate explanatory
# variables for the subsequent statistical models.
#
# All consumption-based predictors must be derived
# exclusively from the baseline period to prevent
# information leakage from the intervention period.
#
# Preserve the original measurement units and
# postpone feature selection and transformations
# until the model development stage.

# ------------------------------------------------------------
# A. Define the candidate baseline predictors
# ------------------------------------------------------------
# Select the consumption indicators describing
# household behaviour before the intervention
baseline_feature_names <- c(
  "mean_daily_consumption",
  "median_daily_consumption",
  "sd_daily_consumption",
  "iqr_daily_consumption",
  "mean_daily_peak",
  "mean_peak_to_total_ratio"
)

# Verify the availability of the selected features
stopifnot(
  all(
    baseline_feature_names %in%
      names(baseline_indicators)
  )
)

# Verify that all selected observations belong
# exclusively to the baseline period
stopifnot(
  all(
    baseline_indicators$year == baseline_year
  ),
  identical(
    baseline_indicators$LCLid,
    analysis_ids
  )
)

# ------------------------------------------------------------
# B. Construct the baseline feature dataset
# ------------------------------------------------------------
# Retain household identifiers, socioeconomic
# characteristics and tariff group membership
#
# Tariff group membership represents the study
# design and may be used for stratification or
# as a treatment indicator in specific models.
#
# It is not automatically considered a predictor
# in every subsequent predictive analysis.
baseline_features <- analysis_households[
  ,
  c(
    "LCLid",
    "stdorToU",
    "Acorn",
    "Acorn_grouped",
    "treatment_group"
  )
]

# Add the selected baseline consumption indicators
for (variable in baseline_feature_names) {
  
  # Store the consumption indicator observed
  # before the introduction of the dynamic tariff
  baseline_features[[variable]] <-
    baseline_indicators[[variable]]
}

# Retain the baseline-specific shape validity
# indicator rather than the paired indicator,
# which also depends on intervention information
baseline_features$valid_shape_baseline <-
  valid_shape_baseline

# Inspect the baseline feature dataset
print(head(baseline_features))

# Inspect its dimensions and variable names
print(dim(baseline_features))
print(names(baseline_features))

# ------------------------------------------------------------
# C. Assess baseline feature availability
# ------------------------------------------------------------
# Construct a summary of missing and non-finite
# values for each candidate numerical predictor
baseline_feature_availability <- do.call(
  rbind,
  lapply(
    baseline_feature_names,
    function(variable) {
      
      # Retrieve the corresponding baseline feature
      values <- baseline_features[[variable]]
      
      # Summarise the availability of the feature
      data.frame(
        Feature = variable,
        Valid = sum(is.finite(values)),
        Missing = sum(!is.finite(values)),
        Missing_percentage = 100 *
          mean(!is.finite(values))
      )
    }
  )
)

# Inspect the availability of baseline predictors
print(baseline_feature_availability)

# Identify households with at least one missing
# or non-finite numerical baseline feature
incomplete_baseline_features <- !Reduce(
  `&`,
  lapply(
    baseline_features[baseline_feature_names],
    is.finite
  )
)

# Inspect households with incomplete predictors
print(
  baseline_features[
    incomplete_baseline_features,
  ]
)

# Count households with complete numerical features
print(
  sum(!incomplete_baseline_features)
)

# Missing baseline features are retained at this
# stage. Any model-specific exclusion or imputation
# will be defined during model development.

# ------------------------------------------------------------
# D. Validate the baseline feature construction
# ------------------------------------------------------------
# Verify that the primary household sample
# and the common ordering have been preserved
stopifnot(
  nrow(baseline_features) ==
    nrow(analysis_households),
  identical(
    baseline_features$LCLid,
    analysis_ids
  ),
  !anyDuplicated(
    baseline_features$LCLid
  )
)

# Verify that each consumption feature exactly
# reproduces its original baseline indicator
for (variable in baseline_feature_names) {
  
  stopifnot(
    identical(
      baseline_features[[variable]],
      baseline_indicators[[variable]]
    )
  )
}

# Verify that the baseline-specific shape validity
# indicator is available for every household
stopifnot(
  is.logical(
    baseline_features$valid_shape_baseline
  ),
  !anyNA(
    baseline_features$valid_shape_baseline
  )
)

# Define variables that must not automatically
# enter the numerical predictor matrix
non_predictor_columns <- c(
  "LCLid",
  "stdorToU",
  "Acorn",
  "treatment_group",
  "valid_shape_baseline"
)

# Define the initial candidate predictor set
# using the grouped socioeconomic classification
# and the baseline consumption indicators
candidate_predictors <- c(
  "Acorn_grouped",
  baseline_feature_names
)

# Verify that the candidate predictors are
# available in the baseline feature dataset
stopifnot(
  all(
    candidate_predictors %in%
      names(baseline_features)
  ),
  !any(
    candidate_predictors %in%
      non_predictor_columns
  )
)

# Inspect the initial candidate predictor set
print(candidate_predictors)

# Confirm successful initial feature construction
message(
  "Initial baseline feature construction completed successfully."
)

# ------------------------------------------------------------
# E. Construct weekday and weekend features
# ------------------------------------------------------------
# Select daily consumption observations belonging
# exclusively to the baseline period
baseline_daily_data <- hh_final[
  hh_final$year == baseline_year,
  c(
    "LCLid",
    "year",
    "daily_total",
    "is_weekend",
    "is_bank_holiday"
  )
]

# Verify that all selected observations belong
# to the baseline period
stopifnot(
  all(baseline_daily_data$year == baseline_year),
  setequal(
    unique(baseline_daily_data$LCLid),
    analysis_ids
  ),
  all(is.finite(baseline_daily_data$daily_total)),
  all(baseline_daily_data$daily_total >= 0),
  !anyNA(baseline_daily_data$is_weekend),
  !anyNA(baseline_daily_data$is_bank_holiday)
)

# Define regular weekdays as Monday to Friday,
# excluding bank holidays
weekday_data <- baseline_daily_data[
  !baseline_daily_data$is_weekend &
    !baseline_daily_data$is_bank_holiday,
]

# Define weekend observations as Saturdays and
# Sundays, including any weekend bank holidays
weekend_data <- baseline_daily_data[
  baseline_daily_data$is_weekend,
]

# Calculate the mean daily consumption on
# regular weekdays for each household
weekday_features <- aggregate(
  daily_total ~ LCLid,
  data = weekday_data,
  FUN = mean
)

# Rename the aggregated consumption variable
names(weekday_features)[2] <-
  "weekday_mean_consumption"

# Calculate the mean daily consumption during
# weekends for each household
weekend_features <- aggregate(
  daily_total ~ LCLid,
  data = weekend_data,
  FUN = mean
)

# Rename the aggregated consumption variable
names(weekend_features)[2] <-
  "weekend_mean_consumption"

# Verify uniqueness of the aggregated household
# identifiers before matching the features
stopifnot(
  !anyDuplicated(weekday_features$LCLid),
  !anyDuplicated(weekend_features$LCLid)
)

# Match weekday observations to the common
# household-level reference ordering
weekday_index <- match(
  analysis_ids,
  weekday_features$LCLid
)

# Match weekend observations to the common
# household-level reference ordering
weekend_index <- match(
  analysis_ids,
  weekend_features$LCLid
)

# Add weekday mean consumption to the baseline
# feature dataset
baseline_features$weekday_mean_consumption <-
  weekday_features$weekday_mean_consumption[
    weekday_index
  ]

# Add weekend mean consumption to the baseline
# feature dataset
baseline_features$weekend_mean_consumption <-
  weekend_features$weekend_mean_consumption[
    weekend_index
  ]

# Calculate the difference between weekend
# and regular weekday mean consumption
#
# Positive values indicate higher consumption
# during weekends, while negative values indicate
# higher consumption during regular weekdays
baseline_features$weekend_consumption_difference <-
  baseline_features$weekend_mean_consumption -
  baseline_features$weekday_mean_consumption

# Inspect the newly constructed baseline features
print(
  head(
    baseline_features[
      ,
      c(
        "LCLid",
        "weekday_mean_consumption",
        "weekend_mean_consumption",
        "weekend_consumption_difference"
      )
    ]
  )
)

# ------------------------------------------------------------
# F. Validate the calendar-based features
# ------------------------------------------------------------
# Count the number of available regular weekday
# observations for each household
weekday_counts <- table(
  factor(
    weekday_data$LCLid,
    levels = analysis_ids
  )
)

# Count the number of available weekend
# observations for each household
weekend_counts <- table(
  factor(
    weekend_data$LCLid,
    levels = analysis_ids
  )
)

# Construct a household-level availability summary
calendar_feature_coverage <- data.frame(
  LCLid = analysis_ids,
  n_weekdays = as.integer(weekday_counts),
  n_weekends = as.integer(weekend_counts)
)

# Inspect the number of observations used to
# construct the calendar-based features
print(
  summary(
    calendar_feature_coverage[
      ,
      c("n_weekdays", "n_weekends")
    ]
  )
)

# Verify that every household contributes at
# least one observation to each day category
stopifnot(
  all(calendar_feature_coverage$n_weekdays > 0),
  all(calendar_feature_coverage$n_weekends > 0),
  !anyNA(weekday_index),
  !anyNA(weekend_index)
)

# Define the newly constructed numerical features
calendar_feature_names <- c(
  "weekday_mean_consumption",
  "weekend_mean_consumption",
  "weekend_consumption_difference"
)

# Verify that all calendar-based features
# contain finite values
stopifnot(
  all(
    vapply(
      baseline_features[calendar_feature_names],
      function(x) all(is.finite(x)),
      logical(1)
    )
  )
)

# Verify that mean consumption is non-negative
# for both calendar categories
stopifnot(
  all(
    baseline_features$weekday_mean_consumption >= 0
  ),
  all(
    baseline_features$weekend_mean_consumption >= 0
  )
)

# Verify the construction of the weekend
# consumption difference
stopifnot(
  all(
    abs(
      baseline_features$weekend_consumption_difference -
        (
          baseline_features$weekend_mean_consumption -
            baseline_features$weekday_mean_consumption
        )
    ) < analysis_tolerance
  )
)

# Inspect the distributions of the newly
# constructed numerical features
print(
  summary(
    baseline_features[calendar_feature_names]
  )
)

# ------------------------------------------------------------
# G. Finalise the candidate predictor dataset
# ------------------------------------------------------------
# Extend the set of numerical baseline features
# with the calendar-based consumption indicators
baseline_feature_names <- unique(
  c(
    baseline_feature_names,
    calendar_feature_names
  )
)

# Update the complete candidate predictor set
candidate_predictors <- c(
  "Acorn_grouped",
  baseline_feature_names
)

# Recalculate feature availability after adding
# the calendar-based consumption indicators
baseline_feature_availability <- do.call(
  rbind,
  lapply(
    baseline_feature_names,
    function(variable) {
      
      # Retrieve the corresponding baseline feature
      values <- baseline_features[[variable]]
      
      # Summarise the availability of the feature
      data.frame(
        Feature = variable,
        Valid = sum(is.finite(values)),
        Missing = sum(!is.finite(values)),
        Missing_percentage = 100 *
          mean(!is.finite(values))
      )
    }
  )
)

# Inspect the final feature availability summary
print(baseline_feature_availability)

# Identify households with incomplete numerical
# baseline features
incomplete_baseline_features <- !Reduce(
  `&`,
  lapply(
    baseline_features[baseline_feature_names],
    is.finite
  )
)

# Inspect the number of complete feature records
print(
  sum(!incomplete_baseline_features)
)

# Verify that all candidate predictors are
# available in the final baseline feature dataset
stopifnot(
  all(
    candidate_predictors %in%
      names(baseline_features)
  ),
  !anyDuplicated(candidate_predictors),
  !any(
    candidate_predictors %in%
      non_predictor_columns
  )
)

# Verify that the primary household sample
# and the reference ordering remain unchanged
stopifnot(
  nrow(baseline_features) ==
    nrow(analysis_households),
  identical(
    baseline_features$LCLid,
    analysis_ids
  ),
  !anyDuplicated(baseline_features$LCLid)
)

# Inspect the final baseline feature dimensions
print(dim(baseline_features))

# Inspect the complete candidate predictor set
print(candidate_predictors)

# The candidate predictor set intentionally
# contains potentially redundant variables.
#
# Feature selection, scaling and other fitted
# transformations will be performed during
# model development using training data only.
#
# Functional baseline profiles are already
# available in the paired_curves object.
# Their dimensionality reduction is postponed
# until the dedicated modelling stage.

# Confirm successful baseline feature construction
message(
  "Baseline explanatory feature construction completed successfully."
)

# Findings:
# The baseline feature dataset contains 3,930
# households and 15 variables, including nine
# numerical candidate predictors and one
# categorical socioeconomic predictor.
#
# All consumption-based features have been
# constructed exclusively from the baseline
# period to prevent intervention information
# from entering the explanatory variables.
#
# Three calendar-based features have been added
# to describe regular weekday consumption,
# weekend consumption and their difference.
#
# Each household contributes between 120 and
# 128 regular weekdays and between 47 and 53
# weekend days to these calculations.
#
# Average daily consumption is descriptively
# higher during weekends, with a mean individual
# difference of approximately 0.44 kWh per day.
#
# Individual differences vary considerably,
# suggesting heterogeneous consumption habits
# across households.
#
# All calendar-based features are available
# for the entire primary analytical sample.
#
# Only one household has an incomplete numerical
# feature record due to an undefined baseline
# peak-to-total ratio.
#
# No additional household exclusions or missing
# value imputations have been introduced.
#
# The candidate predictor set intentionally
# retains potentially redundant indicators.
# Their final selection will depend on the
# objectives of each statistical model.
#
# Scaling, feature selection and functional
# dimensionality reduction are postponed until
# model development to prevent data leakage
# in the predictive analyses.
#
# All baseline feature consistency checks
# were successfully passed.

# ============================================================
# 4. PREDICTION AND VALIDATION PROTOCOL
# ============================================================
# Objective:
# Establish a reproducible household-level data
# partition for subsequent predictive analyses.
#
# Separate model development, conformal calibration
# and final predictive performance evaluation.
#
# Preserve tariff group and socioeconomic
# representation through stratified sampling.
#
# The full analytical sample remains available
# for the separate inferential analyses.

# ------------------------------------------------------------
# A. Define the predictive validation protocol
# ------------------------------------------------------------
# Define the target proportions of the three
# predictive data partitions
split_proportions <- c(
  Training = 0.60,
  Calibration = 0.20,
  Test = 0.20
)

# Verify that the proportions are positive
# and sum to one
stopifnot(
  all(split_proportions > 0),
  abs(sum(split_proportions) - 1) <
    analysis_tolerance
)

# Define a dedicated random seed to ensure
# reproducibility of the household partition
split_seed <- 123L

# Initialise the random number generator
set.seed(split_seed)

# Define the stratification variables
stratification_variables <- c(
  "stdorToU",
  "Acorn_grouped"
)

# ------------------------------------------------------------
# B. Construct the stratification groups
# ------------------------------------------------------------
# Combine tariff group and socioeconomic category
# into a common stratification variable
split_strata <- interaction(
  analysis_households$stdorToU,
  analysis_households$Acorn_grouped,
  drop = TRUE,
  sep = "_"
)

# Inspect the number of households in each stratum
print(table(split_strata))

# Verify that every household belongs to a stratum
stopifnot(
  !anyNA(split_strata),
  length(split_strata) ==
    nrow(analysis_households)
)

# Create a household-level partition dataset
split_ids <- analysis_households[
  ,
  c(
    "LCLid",
    "stdorToU",
    "Acorn_grouped"
  )
]

# Retain the stratification group
split_ids$stratum <- split_strata

# Initialise the partition assignment variable
split_ids$partition <- NA_character_

# ------------------------------------------------------------
# C. Perform stratified household-level splitting
# ------------------------------------------------------------
# Allocate households separately within each
# tariff-by-ACORN stratum
for (stratum in levels(split_strata)) {
  
  # Identify households belonging to the stratum
  stratum_indices <- which(
    split_strata == stratum
  )
  
  # Determine the number of households
  n_stratum <- length(stratum_indices)
  
  # Calculate the target training sample size
  n_training <- round(
    n_stratum * split_proportions["Training"]
  )
  
  # Calculate the target calibration sample size
  n_calibration <- round(
    n_stratum * split_proportions["Calibration"]
  )
  
  # Allocate the remaining households to testing
  n_test <- n_stratum -
    n_training -
    n_calibration
  
  # Verify that each partition is represented
  # within the current stratum
  stopifnot(
    n_training > 0,
    n_calibration > 0,
    n_test > 0
  )
  
  # Randomly reorder households within the stratum
  shuffled_indices <- sample(
    stratum_indices,
    size = n_stratum,
    replace = FALSE
  )
  
  # Identify training household indices
  training_indices <- shuffled_indices[
    seq_len(n_training)
  ]
  
  # Identify calibration household indices
  calibration_indices <- shuffled_indices[
    n_training + seq_len(n_calibration)
  ]
  
  # Identify test household indices
  test_indices <- shuffled_indices[
    n_training +
      n_calibration +
      seq_len(n_test)
  ]
  
  # Assign households to the training partition
  split_ids$partition[training_indices] <-
    "Training"
  
  # Assign households to the calibration partition
  split_ids$partition[calibration_indices] <-
    "Calibration"
  
  # Assign households to the test partition
  split_ids$partition[test_indices] <-
    "Test"
}

# Define the partition ordering
split_ids$partition <- factor(
  split_ids$partition,
  levels = names(split_proportions)
)

# Inspect the household-level partition dataset
print(head(split_ids))

# ------------------------------------------------------------
# D. Summarise the predictive partitions
# ------------------------------------------------------------
# Construct the overall partition frequency table
split_size_table <- table(
  split_ids$partition
)

# Construct the overall partition summary
split_summary <- data.frame(
  Partition = names(split_size_table),
  Households = as.integer(split_size_table),
  Percentage = 100 *
    as.numeric(prop.table(split_size_table))
)

# Inspect the overall partition sizes
print(split_summary)

# Construct the tariff-specific partition table
split_tariff_table <- table(
  Tariff_group = split_ids$stdorToU,
  Partition = split_ids$partition
)

# Inspect tariff group representation
print(split_tariff_table)

# Construct the socioeconomic partition table
split_acorn_table <- table(
  ACORN_group = split_ids$Acorn_grouped,
  Partition = split_ids$partition
)

# Inspect socioeconomic representation
print(split_acorn_table)

# Construct the joint stratification table
split_stratum_table <- table(
  Stratum = split_ids$stratum,
  Partition = split_ids$partition
)

# Inspect the allocation within each stratum
print(split_stratum_table)

# Inspect the achieved partition proportions
# separately within each stratification group
print(
  round(
    100 * prop.table(
      split_stratum_table,
      margin = 1
    ),
    2
  )
)

# ------------------------------------------------------------
# E. Retrieve and validate partition identifiers
# ------------------------------------------------------------
# Retrieve the training household identifiers
training_ids <- split_ids$LCLid[
  split_ids$partition == "Training"
]

# Retrieve the calibration household identifiers
calibration_ids <- split_ids$LCLid[
  split_ids$partition == "Calibration"
]

# Retrieve the test household identifiers
test_ids <- split_ids$LCLid[
  split_ids$partition == "Test"
]

# Verify that the three partitions are mutually
# exclusive at the household level
stopifnot(
  length(
    intersect(training_ids, calibration_ids)
  ) == 0L,
  length(
    intersect(training_ids, test_ids)
  ) == 0L,
  length(
    intersect(calibration_ids, test_ids)
  ) == 0L
)

# Verify that every household belongs to exactly
# one predictive partition
stopifnot(
  !anyNA(split_ids$partition),
  !anyDuplicated(split_ids$LCLid),
  identical(split_ids$LCLid, analysis_ids),
  setequal(
    c(
      training_ids,
      calibration_ids,
      test_ids
    ),
    analysis_ids
  ),
  length(training_ids) +
    length(calibration_ids) +
    length(test_ids) ==
    length(analysis_ids)
)

# Verify that every tariff-by-ACORN stratum
# is represented in all three partitions
stopifnot(
  all(split_stratum_table > 0)
)

# Match household-year observations to their
# corresponding household-level partition
household_year_partitions <- split_ids$partition[
  match(
    household_year_indicators$LCLid,
    split_ids$LCLid
  )
]

# Verify that all household-year observations
# have a valid partition assignment
stopifnot(
  !anyNA(household_year_partitions)
)

# Verify that both study periods of each
# household belong to the same partition
household_partition_check <- table(
  factor(
    household_year_indicators$LCLid,
    levels = analysis_ids
  ),
  household_year_partitions
)

stopifnot(
  all(rowSums(household_partition_check) == 2L),
  all(rowSums(household_partition_check > 0) == 1L)
)

# Inspect the household-year partition sizes
print(table(household_year_partitions))

# ------------------------------------------------------------
# F. Document the predictive analysis protocol
# ------------------------------------------------------------
# Store the common predictive validation rules
prediction_protocol <- list(
  statistical_unit = "Household",
  predictor_period = baseline_year,
  response_period = intervention_year,
  split_seed = split_seed,
  target_proportions = split_proportions,
  stratification_variables =
    stratification_variables,
  training_ids = training_ids,
  calibration_ids = calibration_ids,
  test_ids = test_ids,
  model_development =
    "Training data only",
  hyperparameter_selection =
    "Cross-validation within training data",
  fitted_preprocessing =
    "Training data only",
  conformal_calibration =
    "Calibration data only",
  final_performance_evaluation =
    "Test data only",
  missing_feature_handling =
    "Model-specific, defined during training",
  inferential_sample =
    "Full eligible analytical sample"
)

# Inspect the documented protocol components
print(names(prediction_protocol))

# Document the separation between inference
# and predictive validation.
#
# Hypothesis testing and bootstrap inference
# use the full eligible analytical sample.
#
# Predictive model fitting, feature selection,
# scaling, dimensionality reduction and tuning
# must use training observations only.
#
# Calibration observations are reserved for
# conformal nonconformity score estimation.
#
# Test observations are reserved for final
# predictive performance evaluation.
#
# Both study periods and all daily profiles
# belonging to the same household must remain
# within the same predictive partition.
#
# The partition must not be modified according
# to the observed predictive performance.

# Confirm successful predictive partitioning
message(
  "Prediction and validation protocol completed successfully."
)

# Findings:
# A reproducible household-level partition has
# been constructed using a dedicated random seed
# and stratified sampling.
#
# The stratification combines tariff membership
# and socioeconomic classification, resulting
# in six distinct household strata.
#
# The training, calibration and test partitions
# contain 2,358, 785 and 787 households,
# respectively.
#
# The achieved proportions are approximately
# 60%, 20% and 20%, with minor deviations due
# to rounding within individual strata.
#
# All tariff and socioeconomic categories are
# represented in each predictive partition.
#
# The three partitions are mutually exclusive
# and collectively cover the entire primary
# analytical sample.
#
# Both annual observations of each household
# belong to the same predictive partition,
# preventing household-level information leakage
# across the three datasets.
#
# Model fitting, feature selection, preprocessing
# and hyperparameter tuning are restricted to
# the training partition.
#
# The calibration partition is reserved for
# conformal nonconformity score estimation,
# while the test partition is reserved for
# final predictive performance evaluation.
#
# The full analytical sample remains available
# for the separate inferential analyses.
#
# Previous exploratory analyses were conducted
# on the full sample. Therefore, the test set
# represents an internal holdout rather than
# a completely independent external validation.
#
# All predictive partition consistency checks
# were successfully passed.

# ============================================================
# 5. FINAL VALIDATION AND OUTPUT STORAGE
# ============================================================
# Objective:
# Verify the consistency of all analytical objects
# and store the common inputs required by the
# subsequent statistical analysis scripts.
#
# Preserve the household ordering, outcome
# definitions and predictive validation protocol.


# ------------------------------------------------------------
# A. Validate the final analytical objects
# ------------------------------------------------------------
# Verify that all household-level datasets
# share the same reference ordering
stopifnot(
  identical(
    analysis_households$LCLid,
    analysis_ids
  ),
  identical(
    paired_scalar_outcomes$LCLid,
    analysis_ids
  ),
  identical(
    baseline_features$LCLid,
    analysis_ids
  ),
  identical(
    paired_curves$metadata$LCLid,
    analysis_ids
  ),
  identical(
    split_ids$LCLid,
    analysis_ids
  )
)

# Define the six functional matrix components
functional_matrix_names <- c(
  "absolute_baseline",
  "absolute_intervention",
  "absolute_changes",
  "normalised_baseline",
  "normalised_intervention",
  "normalised_changes"
)

# Verify the dimensions and reference ordering
# of every functional matrix
for (matrix_name in functional_matrix_names) {
  
  # Retrieve the corresponding functional matrix
  current_matrix <- paired_curves[[matrix_name]]
  
  # Verify household and temporal consistency
  stopifnot(
    is.matrix(current_matrix),
    nrow(current_matrix) == length(analysis_ids),
    ncol(current_matrix) == length(time_grid),
    identical(
      rownames(current_matrix),
      analysis_ids
    ),
    identical(
      colnames(current_matrix),
      hh_columns
    )
  )
}

# Verify the temporal grid spacing
stopifnot(
  all(
    abs(
      diff(time_grid) - paired_curves$time_step
    ) < analysis_tolerance
  )
)

# Verify the consistency of the scalar
# outcome definitions
stopifnot(
  primary_scalar_outcome %in% scalar_outcomes,
  !anyDuplicated(scalar_outcomes),
  identical(
    secondary_scalar_outcomes,
    setdiff(
      scalar_outcomes,
      primary_scalar_outcome
    )
  )
)

# Verify the availability of baseline,
# intervention and change variables
for (outcome in scalar_outcomes) {
  
  # Construct the expected outcome column names
  expected_columns <- paste0(
    outcome,
    c("_2012", "_2013", "_change")
  )
  
  # Verify that all expected columns exist
  stopifnot(
    all(
      expected_columns %in%
        names(paired_scalar_outcomes)
    )
  )
}

# Inspect the final analytical dataset dimensions
print(dim(analysis_households))
print(dim(paired_scalar_outcomes))
print(dim(baseline_features))
print(dim(split_ids))

# Confirm successful analytical validation
message(
  "Final analytical consistency checks passed."
)


# ------------------------------------------------------------
# B. Update the scalar outcome availability
# ------------------------------------------------------------
# Construct the final availability summary
# including the evening peak energy outcome
scalar_outcome_availability <- do.call(
  rbind,
  lapply(
    scalar_outcomes,
    function(outcome) {
      
      # Retrieve baseline outcome values
      baseline_values <- paired_scalar_outcomes[[
        paste0(outcome, "_2012")
      ]]
      
      # Retrieve intervention outcome values
      intervention_values <- paired_scalar_outcomes[[
        paste0(outcome, "_2013")
      ]]
      
      # Retrieve individual outcome changes
      change_values <- paired_scalar_outcomes[[
        paste0(outcome, "_change")
      ]]
      
      # Identify households with valid observations
      # in both study periods
      valid_pairs <- is.finite(baseline_values) &
        is.finite(intervention_values)
      
      # Verify consistency of outcome availability
      stopifnot(
        all(is.finite(change_values) == valid_pairs)
      )
      
      # Verify the individual change calculations
      # for all valid household pairs
      stopifnot(
        all(
          abs(
            change_values[valid_pairs] -
              (
                intervention_values[valid_pairs] -
                  baseline_values[valid_pairs]
              )
          ) < analysis_tolerance
        )
      )
      
      # Summarise outcome availability
      data.frame(
        Outcome = outcome,
        Valid_baseline =
          sum(is.finite(baseline_values)),
        Valid_intervention =
          sum(is.finite(intervention_values)),
        Valid_changes =
          sum(is.finite(change_values)),
        Missing_baseline =
          sum(!is.finite(baseline_values)),
        Missing_intervention =
          sum(!is.finite(intervention_values)),
        Missing_changes =
          sum(!is.finite(change_values))
      )
    }
  )
)

# Inspect the final outcome availability summary
print(scalar_outcome_availability)

# Verify complete availability of the primary
# scalar outcome
stopifnot(
  scalar_outcome_availability$Valid_changes[
    scalar_outcome_availability$Outcome ==
      primary_scalar_outcome
  ] == length(analysis_ids)
)

# Confirm successful outcome validation
message(
  "Final scalar outcome availability validated."
)


# ------------------------------------------------------------
# C. Document the common analysis protocol
# ------------------------------------------------------------
# Construct a metadata object containing the
# methodological definitions shared by the
# subsequent statistical analysis scripts
analysis_protocol <- list(
  
  # Define the statistical unit and study periods
  statistical_unit = "Household",
  baseline_year = baseline_year,
  intervention_year = intervention_year,
  analysis_months = 7:12,
  
  # Store the analytical sample definitions
  tariff_groups = tariff_groups,
  acorn_groups = valid_acorn_groups,
  household_ids = analysis_ids,
  
  # Store the scalar outcome definitions
  primary_scalar_outcome =
    primary_scalar_outcome,
  secondary_scalar_outcomes =
    secondary_scalar_outcomes,
  scalar_outcomes = scalar_outcomes,
  
  # Store the functional outcome definitions
  primary_functional_outcome =
    "absolute_changes",
  secondary_functional_outcome =
    "normalised_changes",
  change_definition =
    "Intervention minus baseline",
  
  # Document the measurement units
  absolute_profile_unit =
    "kWh per half-hour",
  scalar_energy_unit =
    "kWh per representative day",
  normalised_profile_unit =
    "Percentage of daily consumption",
  normalised_change_unit =
    "Percentage points",
  
  # Document the functional normalisation
  normalisation_definition =
    "Mean of daily percentage shares on positive-total days",
  
  # Store the temporal grid definitions
  time_grid = time_grid,
  time_step = paired_curves$time_step,
  
  # Store the nominal evening peak window
  evening_peak_window = evening_peak_window,
  evening_peak_indices = evening_peak_indices,
  evening_peak_definition =
    "Fixed nominal window selected after exploratory analysis",
  
  # Document the temporal alignment convention
  temporal_alignment =
    "Nominal date and half-hourly interval",
  exact_interval_alignment_verified = FALSE,
  
  # Store the candidate explanatory variables
  candidate_predictors = candidate_predictors,
  numerical_baseline_features =
    baseline_feature_names,
  non_predictor_columns =
    non_predictor_columns,
  
  # Document the calendar-based definitions
  weekday_definition =
    "Monday to Friday excluding bank holidays",
  weekend_definition =
    "Saturday and Sunday",
  
  # Document the missing value policy
  missing_value_policy =
    "Retain undefined values without global imputation",
  
  # Document potential predictor redundancy
  feature_selection_policy =
    "Model-specific selection using training data only",
  
  # Store the predictive validation protocol
  prediction_protocol = prediction_protocol,
  
  # Document the limitations of the predictive
  # validation and analytical sample selection
  validation_limitation =
    "Full-sample EDA preceded the predictive split",
  selection_limitation =
    "Analytical eligibility depends on both study periods",
  
  # Document the scope of household-level inference
  inference_limitation =
    "Household-level inference conditional on the observed calendar",
  
  # Document the assumptions required for
  # household-level bootstrap inference
  bootstrap_assumption =
    "Independent households within the relevant sampling groups",
  
  # Document the limitations of generalisation
  generalisation_limitation =
    "Future tariff schedules require additional validation",
  
  # Document the conformal prediction limitation
  conformal_limitation =
    "Coverage requires appropriate exchangeability conditions",
  
  # Store numerical and computational information
  analysis_tolerance = analysis_tolerance,
  session_information = sessionInfo(),
  creation_time = Sys.time()
)

# Inspect the documented analysis definitions
print(names(analysis_protocol))

# Confirm successful protocol construction
message(
  "Common analysis protocol documented."
)


# ------------------------------------------------------------
# D. Save the common analytical objects
# ------------------------------------------------------------
# Ensure that the analytical output directory
# is available
dir.create(
  analysis_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Collect the objects required by the subsequent
# statistical analysis scripts
analysis_outputs <- list(
  analysis_households = analysis_households,
  paired_scalar_outcomes = paired_scalar_outcomes,
  paired_curves = paired_curves,
  baseline_features = baseline_features,
  split_ids = split_ids,
  analysis_protocol = analysis_protocol
)

# Save each analytical object as an RDS file
for (object_name in names(analysis_outputs)) {
  
  # Define the output file path
  output_path <- file.path(
    analysis_dir,
    paste0(object_name, ".rds")
  )
  
  # Save the corresponding analytical object
  saveRDS(
    analysis_outputs[[object_name]],
    output_path
  )
}

# Confirm successful analytical object storage
message(
  "Common analytical objects saved successfully."
)


# ------------------------------------------------------------
# E. Save the analytical summary tables
# ------------------------------------------------------------
# Ensure that the summary table output directory
# is available
dir.create(
  analysis_tables_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Collect the principal analysis design summaries
analysis_summary_tables <- list(
  analysis_sample_summary =
    analysis_sample_summary,
  analysis_acorn_table =
    as.data.frame.matrix(analysis_acorn_table),
  scalar_outcome_availability =
    scalar_outcome_availability,
  functional_availability_summary =
    functional_availability_summary,
  baseline_feature_availability =
    baseline_feature_availability,
  calendar_feature_coverage =
    calendar_feature_coverage,
  split_summary =
    split_summary,
  split_tariff_table =
    as.data.frame.matrix(split_tariff_table),
  split_acorn_table =
    as.data.frame.matrix(split_acorn_table),
  split_stratum_table =
    as.data.frame.matrix(split_stratum_table)
)

# Identify tables requiring informative row names
tables_with_row_names <- c(
  "analysis_acorn_table",
  "split_tariff_table",
  "split_acorn_table",
  "split_stratum_table"
)

# Save each summary table as a CSV file
for (table_name in names(analysis_summary_tables)) {
  
  # Define the summary table output path
  output_path <- file.path(
    analysis_tables_dir,
    paste0(table_name, ".csv")
  )
  
  # Save the corresponding summary table
  write.csv(
    analysis_summary_tables[[table_name]],
    output_path,
    row.names =
      table_name %in% tables_with_row_names
  )
}

# Confirm successful summary table storage
message(
  "Analysis design summary tables saved successfully."
)


# ------------------------------------------------------------
# F. Verify the saved analytical outputs
# ------------------------------------------------------------
# Define the expected analytical file paths
expected_analysis_files <- file.path(
  analysis_dir,
  paste0(
    names(analysis_outputs),
    ".rds"
  )
)

# Define the expected summary table file paths
expected_summary_files <- file.path(
  analysis_tables_dir,
  paste0(
    names(analysis_summary_tables),
    ".csv"
  )
)

# Verify that all expected files exist
stopifnot(
  all(file.exists(expected_analysis_files)),
  all(file.exists(expected_summary_files))
)

# Verify that all saved files are non-empty
stopifnot(
  all(file.info(expected_analysis_files)$size > 0),
  all(file.info(expected_summary_files)$size > 0)
)

# Verify that the saved analytical objects
# can be retrieved without modifications
for (object_name in names(analysis_outputs)) {
  
  # Reload the corresponding analytical object
  saved_object <- readRDS(
    file.path(
      analysis_dir,
      paste0(object_name, ".rds")
    )
  )
  
  # Verify consistency with the original object
  stopifnot(
    identical(
      saved_object,
      analysis_outputs[[object_name]]
    )
  )
}

# Construct a summary of the saved RDS files
analysis_file_summary <- data.frame(
  File = basename(expected_analysis_files),
  Size_MB = round(
    file.info(expected_analysis_files)$size /
      1024^2,
    3
  )
)

# Inspect the saved analytical objects
print(analysis_file_summary)

# Inspect the saved summary table names
print(basename(expected_summary_files))

# Inspect the total number of saved files
print(
  data.frame(
    RDS_files = length(expected_analysis_files),
    CSV_files = length(expected_summary_files),
    Total_files = length(expected_analysis_files) +
      length(expected_summary_files)
  )
)

# Confirm successful analytical output storage
message(
  "All analytical objects and summary tables saved successfully."
)

# Confirm successful completion of the script
message(
  "06_analysis_design.R completed successfully."
)

# Findings:
# All analytical objects have been successfully
# validated and share the same household ordering.
#
# The final analytical sample contains 3,930
# households, with no additional exclusions
# introduced during the analysis design stage.
#
# Seven scalar outcomes and six functional
# matrices have been consistently defined
# across the two study periods.
#
# The primary scalar outcome is available for
# the entire analytical sample.
#
# Only the baseline peak-to-total ratio contains
# one undefined scalar outcome value, resulting
# in one unavailable individual change.
#
# All individual scalar changes are consistent
# with the corresponding differences between
# intervention and baseline observations.
#
# A common analysis protocol containing 42
# components has been constructed to document
# the methodological definitions, assumptions
# and limitations of the subsequent analyses.
#
# The predictive partition remains fixed and
# separate from the full-sample inferential
# analysis framework.
#
# Six analytical objects have been successfully
# saved in RDS format, together with ten
# analytical summary tables in CSV format.
#
# All sixteen expected output files exist
# and contain non-empty data.
#
# All saved RDS objects have been successfully
# reloaded and verified to be identical to
# their original versions.
#
# The analytical infrastructure is now ready
# for the subsequent inferential, regression
# and predictive modelling stages.