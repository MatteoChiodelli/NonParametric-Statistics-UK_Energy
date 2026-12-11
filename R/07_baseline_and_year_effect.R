# ============================================================
# NONPARAMETRIC STATISTICS - PROJECT ON THE ENERGY MARKET
# 07. BASELINE AND YEAR EFFECT
# ============================================================
# Objectives:
# - Assess baseline comparability between the standard
#   and future dynamic tariff groups.
# - Investigate temporal consumption changes in the
#   standard tariff group.
# - Explore the plausibility of the parallel trends
#   assumption through baseline diagnostics.
# - Provide the inferential context for the subsequent
#   Difference-in-Differences analysis.
#
# Statistical unit: Household
# Baseline period: July-December 2012
# Intervention period: July-December 2013
#
# Important:
# Baseline comparability does not establish parallel trends.
# Within-group temporal changes do not identify the causal
# effect of the dynamic tariff.
# ============================================================


# ============================================================
# 0. SETUP AND DATA LOADING
# ============================================================


# ------------------------------------------------------------
# A. Load the common project configuration
# ------------------------------------------------------------
# Load the shared project settings, directory
# definitions and reproducibility configuration
source("R/00_setup.R")


# ------------------------------------------------------------
# B. Define input and output directories
# ------------------------------------------------------------
# Define the cleaned data directory
cleaned_dir <- file.path(
  data_dir,
  "Cleaned"
)

# Define the common analytical input directory
analysis_dir <- file.path(
  data_dir,
  "Analysis"
)

# Define the output directory for statistical tables
baseline_tables_dir <- file.path(
  results_dir,
  "Tables",
  "Baseline_and_Year_Effect"
)

# Define the output directory for statistical figures
baseline_figures_dir <- file.path(
  results_dir,
  "Figures",
  "Baseline_and_Year_Effect"
)

# Define the output directory for statistical objects
baseline_objects_dir <- file.path(
  analysis_dir,
  "Baseline_and_Year_Effect"
)

# Create the output directories if necessary
dir.create(
  baseline_tables_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  baseline_figures_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  baseline_objects_dir,
  recursive = TRUE,
  showWarnings = FALSE
)


# ------------------------------------------------------------
# C. Verify the availability of analytical inputs
# ------------------------------------------------------------
# Define the analytical objects constructed
# during the analysis design stage
required_analysis_files <- c(
  "analysis_households.rds",
  "paired_scalar_outcomes.rds",
  "paired_curves.rds",
  "baseline_features.rds",
  "analysis_protocol.rds"
)

# Construct the corresponding input file paths
required_analysis_paths <- file.path(
  analysis_dir,
  required_analysis_files
)

# Identify potentially missing analytical files
missing_analysis_files <- required_analysis_files[
  !file.exists(required_analysis_paths)
]

# Stop execution if any required file is missing
if (length(missing_analysis_files) > 0) {
  
  stop(
    paste(
      "Missing analytical input files:",
      paste(
        missing_analysis_files,
        collapse = ", "
      )
    )
  )
}

# Confirm the availability of analytical inputs
message(
  "All required analytical input files are available."
)


# ------------------------------------------------------------
# D. Load the common analytical objects
# ------------------------------------------------------------
# Load the reference household-level dataset
analysis_households <- readRDS(
  file.path(
    analysis_dir,
    "analysis_households.rds"
  )
)

# Load the paired scalar consumption outcomes
paired_scalar_outcomes <- readRDS(
  file.path(
    analysis_dir,
    "paired_scalar_outcomes.rds"
  )
)

# Load the annual functional profiles and
# individual functional changes
paired_curves <- readRDS(
  file.path(
    analysis_dir,
    "paired_curves.rds"
  )
)

# Load the baseline explanatory features
baseline_features <- readRDS(
  file.path(
    analysis_dir,
    "baseline_features.rds"
  )
)

# Load the common methodological definitions
analysis_protocol <- readRDS(
  file.path(
    analysis_dir,
    "analysis_protocol.rds"
  )
)


# ------------------------------------------------------------
# E. Retrieve the common analytical definitions
# ------------------------------------------------------------
# Retrieve the reference household ordering
analysis_ids <- analysis_protocol$household_ids

# Retrieve the study period definitions
baseline_year <- analysis_protocol$baseline_year

intervention_year <-
  analysis_protocol$intervention_year

analysis_months <- analysis_protocol$analysis_months

# Retrieve the tariff and socioeconomic groups
tariff_groups <- analysis_protocol$tariff_groups

valid_acorn_groups <- analysis_protocol$acorn_groups

# Retrieve the primary and secondary outcomes
primary_scalar_outcome <-
  analysis_protocol$primary_scalar_outcome

secondary_scalar_outcomes <-
  analysis_protocol$secondary_scalar_outcomes

scalar_outcomes <- analysis_protocol$scalar_outcomes

# Retrieve the temporal grid
time_grid <- analysis_protocol$time_grid

time_step <- analysis_protocol$time_step

# Retrieve the numerical consistency tolerance
analysis_tolerance <-
  analysis_protocol$analysis_tolerance

# Retrieve the evening peak window definition
evening_peak_window <-
  analysis_protocol$evening_peak_window

evening_peak_indices <-
  analysis_protocol$evening_peak_indices


# ------------------------------------------------------------
# F. Define the inferential configuration
# ------------------------------------------------------------
# Define the significance level used for
# statistical hypothesis testing
alpha <- 0.05

# Define the confidence level used for
# interval estimation
confidence_level <- 1 - alpha

# Define the default number of Monte Carlo
# permutations for statistical testing
n_permutations <- 9999L

# Define the default number of bootstrap
# replications for interval estimation
n_bootstrap <- 5000L

# Define a reproducible inferential seed
inference_seed <- 123L

set.seed(inference_seed)

# Define the common tariff group colours
tariff_colours <- c(
  Std = "#E78AAE",
  ToU = "#7952B3"
)

# Store the inferential configuration
inference_settings <- list(
  alpha = alpha,
  confidence_level = confidence_level,
  n_permutations = n_permutations,
  n_bootstrap = n_bootstrap,
  inference_seed = inference_seed,
  statistical_unit = "Household",
  inferential_sample =
    "Full eligible analytical sample",
  permutation_p_value_definition =
    "(Number of equally or more extreme permutations + 1) / (B + 1)",
  secondary_outcome_adjustment =
    "Holm adjustment within each defined testing family",
  bootstrap_sampling_unit = "Household",
  inference_scope =
    "Conditional on the observed study calendar"
)


# ------------------------------------------------------------
# G. Validate the loaded analytical objects
# ------------------------------------------------------------
# Verify that the reference household IDs
# are unique and consistently ordered
stopifnot(
  !anyDuplicated(analysis_ids),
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
  )
)

# Verify the common study period definitions
stopifnot(
  baseline_year == 2012,
  intervention_year == 2013,
  identical(
    analysis_months,
    7:12
  ),
  identical(
    tariff_groups,
    c("Std", "ToU")
  )
)

# Verify the temporal grid definitions
stopifnot(
  length(time_grid) == 48L,
  identical(
    time_grid,
    paired_curves$time_grid
  ),
  all(
    abs(diff(time_grid) - time_step) <
      analysis_tolerance
  )
)

# Define the primary baseline outcome column
primary_baseline_column <- paste0(
  primary_scalar_outcome,
  "_",
  baseline_year
)

# Define the primary intervention outcome column
primary_intervention_column <- paste0(
  primary_scalar_outcome,
  "_",
  intervention_year
)

# Define the primary individual change column
primary_change_column <- paste0(
  primary_scalar_outcome,
  "_change"
)

# Verify the complete availability of the
# primary scalar outcome in both study periods
# and of the corresponding individual changes
stopifnot(
  all(
    is.finite(
      paired_scalar_outcomes[[
        primary_baseline_column
      ]]
    )
  ),
  all(
    is.finite(
      paired_scalar_outcomes[[
        primary_intervention_column
      ]]
    )
  ),
  all(
    is.finite(
      paired_scalar_outcomes[[
        primary_change_column
      ]]
    )
  )
)

# Verify the consistency of the primary
# individual consumption changes
stopifnot(
  all(
    abs(
      paired_scalar_outcomes[[
        primary_change_column
      ]] -
        (
          paired_scalar_outcomes[[
            primary_intervention_column
          ]] -
            paired_scalar_outcomes[[
              primary_baseline_column
            ]]
        )
    ) < analysis_tolerance
  )
)

# Confirm successful analytical validation
message(
  "Loaded analytical objects successfully validated."
)


# ------------------------------------------------------------
# H. Identify the inferential comparison groups
# ------------------------------------------------------------
# Identify the standard tariff households
std_indices <- which(
  analysis_households$stdorToU == "Std"
)

# Identify the future dynamic tariff households
tou_indices <- which(
  analysis_households$stdorToU == "ToU"
)

# Verify that the two groups are disjoint
# and cover the entire analytical sample
stopifnot(
  length(
    intersect(std_indices, tou_indices)
  ) == 0L,
  setequal(
    c(std_indices, tou_indices),
    seq_along(analysis_ids)
  )
)

# Construct the inferential sample summary
inference_sample_summary <- data.frame(
  Tariff = tariff_groups,
  Households = c(
    length(std_indices),
    length(tou_indices)
  ),
  Valid_absolute_pairs = c(
    sum(
      complete.cases(
        paired_curves$absolute_changes[
          std_indices, , drop = FALSE
        ]
      )
    ),
    sum(
      complete.cases(
        paired_curves$absolute_changes[
          tou_indices, , drop = FALSE
        ]
      )
    )
  ),
  Valid_normalised_pairs = c(
    sum(
      paired_curves$valid_shape_pairs[
        std_indices
      ]
    ),
    sum(
      paired_curves$valid_shape_pairs[
        tou_indices
      ]
    )
  )
)

# Inspect the inferential sample composition
print(inference_sample_summary)

# Inspect the common outcome definitions
print(primary_scalar_outcome)
print(secondary_scalar_outcomes)

# Inspect the inferential configuration
print(inference_settings)

# Inspect the analytical object dimensions
print(dim(analysis_households))
print(dim(paired_scalar_outcomes))
print(dim(baseline_features))
print(dim(paired_curves$absolute_baseline))
print(dim(paired_curves$normalised_baseline))

# Confirm successful setup and validation
message(
  "Baseline and year effect setup completed successfully."
)

# Findings:
# All required analytical objects have been
# successfully loaded and validated.
#
# The inferential sample contains 3,930
# households, including 3,135 standard tariff
# households and 795 future dynamic tariff
# households.
#
# All households have valid paired absolute
# functional profiles, while 3,929 households
# have valid paired normalised profiles.
#
# The primary scalar outcome is fully available
# in both study periods, and all individual
# changes are consistent with the corresponding
# intervention-minus-baseline differences.
#
# The common inferential configuration has
# been established using a significance level
# of 5%, 9,999 Monte Carlo permutations and
# 5,000 bootstrap replications.
#
# Holm adjustment will be applied within
# explicitly defined secondary testing families. 
# This is an extension of FWER.
#
# Statistical inference will use the full
# eligible analytical sample, independently
# of the predictive validation partitions.
#
# The household remains the statistical and
# resampling unit throughout the analysis.
#
# All setup and consistency checks have been
# successfully passed.

# ============================================================
# 1. BASELINE SOCIOECONOMIC COMPARABILITY
# ============================================================
# Research question:
# Were standard and future dynamic tariff households
# socioeconomically comparable before the intervention?
#
# Statistical hypotheses:
# H0: Tariff group and ACORN group are independent.
# H1: Tariff group and ACORN group are associated.
#
# Course references:
# - Independence tests for two categorical variables.
# - Monte Carlo permutation tests.
# - Asymptotic equivalence between classical and
#   permutation tests using the same test statistic,
#   under the appropriate assumptions.
#
# Choice of the test statistic:
# Both tariff group and ACORN group are categorical.
# A difference between sample means would require
# assigning arbitrary numerical scores to the
# socioeconomic categories and could fail to detect
# differences in their overall distributions.
#
# The Pearson chi-square statistic is therefore
# selected because it measures discrepancies between
# observed and expected contingency table frequencies
# under the null hypothesis of independence.
#
# Large values provide evidence against independence,
# without requiring a numerical encoding of ACORN.
#
# Inferential strategy:
# - Primary method: Pearson permutation test.
# - Benchmark 1: asymptotic Pearson chi-square test.
# - Benchmark 2: Fisher exact test.
#
# Additional balance diagnostics:
# - Cramer's V.
# - Standardized mean differences.
# - Adjusted standardized residuals.
#
# Important:
# Socioeconomic imbalance does not necessarily imply
# a violation of the parallel trends assumption.
# However, it motivates ACORN-adjusted and stratified
# analyses in the subsequent inferential stages.


# ------------------------------------------------------------
# A. Construct the socioeconomic contingency table
# ------------------------------------------------------------
# Verify the availability of the categorical variables
stopifnot(
  !anyNA(analysis_households$stdorToU),
  !anyNA(analysis_households$Acorn_grouped)
)

# Construct the contingency table using the common
# tariff and socioeconomic group definitions
baseline_acorn_counts <- table(
  Tariff = factor(
    analysis_households$stdorToU,
    levels = tariff_groups
  ),
  ACORN = factor(
    analysis_households$Acorn_grouped,
    levels = valid_acorn_groups
  )
)

# Verify that all households are represented
stopifnot(
  sum(baseline_acorn_counts) ==
    length(analysis_ids),
  all(rowSums(baseline_acorn_counts) > 0),
  all(colSums(baseline_acorn_counts) > 0)
)

# Calculate within-tariff socioeconomic proportions
baseline_acorn_proportions <- prop.table(
  baseline_acorn_counts,
  margin = 1
)

# Convert the proportions into percentages
baseline_acorn_percentages <-
  100 * baseline_acorn_proportions

# Inspect the observed frequencies
print(baseline_acorn_counts)

# Inspect the socioeconomic composition
# of each tariff group
print(
  round(baseline_acorn_percentages, 3)
)


# ------------------------------------------------------------
# B. Calculate the Pearson chi-square statistic
# ------------------------------------------------------------
# Under the null hypothesis of independence,
# expected frequencies are calculated as:
#
# E_ga = n_g * n_a / n
#
# The Pearson statistic measures the discrepancy
# between observed and expected cell frequencies:
#
# T = sum((O_ga - E_ga)^2 / E_ga)
#
# Large values indicate greater departures
# from the null hypothesis of independence.

# Calculate the expected cell frequencies
baseline_acorn_expected <- outer(
  rowSums(baseline_acorn_counts),
  colSums(baseline_acorn_counts)
) / sum(baseline_acorn_counts)

# Preserve the contingency table dimension names
dimnames(baseline_acorn_expected) <-
  dimnames(baseline_acorn_counts)

# Verify the expected marginal frequencies
stopifnot(
  all(
    abs(
      rowSums(baseline_acorn_expected) -
        rowSums(baseline_acorn_counts)
    ) < analysis_tolerance
  ),
  all(
    abs(
      colSums(baseline_acorn_expected) -
        colSums(baseline_acorn_counts)
    ) < analysis_tolerance
  ),
  all(baseline_acorn_expected > 0)
)

# Calculate the observed Pearson statistic
observed_acorn_statistic <- sum(
  (
    baseline_acorn_counts -
      baseline_acorn_expected
  )^2 / baseline_acorn_expected
)

# Inspect the expected cell frequencies
print(
  round(baseline_acorn_expected, 3)
)

# Inspect the observed test statistic
print(observed_acorn_statistic)


# ------------------------------------------------------------
# C. Perform the asymptotic Pearson chi-square test
# ------------------------------------------------------------
# Under the null hypothesis of independence,
# the Pearson statistic asymptotically follows
# a chi-square distribution with:
#
# df = (r - 1) * (c - 1)
#
# This approach provides an asymptotic benchmark
# for the primary permutation-based analysis.

# Calculate the degrees of freedom
baseline_acorn_df <- (
  nrow(baseline_acorn_counts) - 1
) * (
  ncol(baseline_acorn_counts) - 1
)

# Verify the conventional expected-frequency
# condition for the chi-square approximation
stopifnot(
  all(baseline_acorn_expected >= 5)
)

# Calculate the asymptotic p-value
baseline_acorn_asymptotic_p <- pchisq(
  observed_acorn_statistic,
  df = baseline_acorn_df,
  lower.tail = FALSE
)

# Perform the corresponding built-in R test
baseline_acorn_chisq <- chisq.test(
  baseline_acorn_counts,
  correct = FALSE
)

# Verify that the manually calculated results
# reproduce the built-in R test
stopifnot(
  abs(
    observed_acorn_statistic -
      unname(baseline_acorn_chisq$statistic)
  ) < analysis_tolerance,
  abs(
    baseline_acorn_asymptotic_p -
      baseline_acorn_chisq$p.value
  ) < analysis_tolerance
)

# Inspect the asymptotic test results
print(baseline_acorn_chisq)


# ------------------------------------------------------------
# D. Perform the Pearson permutation test
# ------------------------------------------------------------
# This is the primary inferential method.
#
# Under the null hypothesis of independence
# and assuming independent and identically
# distributed household observations, tariff
# labels are exchangeable across households.
#
# Permuting tariff labels while keeping ACORN
# classifications fixed preserves both sets
# of marginal frequencies.
#
# The Pearson statistic is recalculated for
# each permuted contingency table to construct
# its empirical null distribution.

# Convert tariff labels into integer group codes
tariff_codes <- as.integer(
  factor(
    analysis_households$stdorToU,
    levels = tariff_groups
  )
)

# Convert ACORN classifications into integer codes
acorn_codes <- as.integer(
  factor(
    analysis_households$Acorn_grouped,
    levels = valid_acorn_groups
  )
)

# Define the contingency table dimensions
n_tariff_groups <- length(tariff_groups)

n_acorn_groups <- length(valid_acorn_groups)

# Verify the categorical group codes
stopifnot(
  !anyNA(tariff_codes),
  !anyNA(acorn_codes)
)

# Define a function calculating the Pearson
# statistic from a vector of tariff labels
calculate_acorn_statistic <- function(group_codes) {
  
  # Construct the contingency table cell indices
  cell_indices <- group_codes +
    n_tariff_groups * (acorn_codes - 1L)
  
  # Calculate the corresponding cell frequencies
  permuted_counts <- matrix(
    tabulate(
      cell_indices,
      nbins = n_tariff_groups * n_acorn_groups
    ),
    nrow = n_tariff_groups,
    ncol = n_acorn_groups
  )
  
  # Expected frequencies remain unchanged because
  # both sets of marginal frequencies are preserved
  sum(
    (permuted_counts - baseline_acorn_expected)^2 /
      baseline_acorn_expected
  )
}

# Verify that the custom function reproduces
# the observed Pearson statistic
stopifnot(
  abs(
    calculate_acorn_statistic(tariff_codes) -
      observed_acorn_statistic
  ) < analysis_tolerance
)

# Set a reproducible permutation seed
set.seed(inference_seed)

# Generate the Monte Carlo permutation distribution
baseline_acorn_permutation_statistics <- replicate(
  n_permutations,
  {
    
    # Randomly permute the tariff group labels
    permuted_tariff_codes <- sample(
      tariff_codes,
      replace = FALSE
    )
    
    # Calculate the statistic for the permutation
    calculate_acorn_statistic(
      permuted_tariff_codes
    )
  }
)

# Verify the validity of the permutation statistics
stopifnot(
  length(baseline_acorn_permutation_statistics) ==
    n_permutations,
  all(is.finite(
    baseline_acorn_permutation_statistics
  )),
  all(baseline_acorn_permutation_statistics >= 0)
)

# Count the permutations producing statistics
# at least as extreme as the observed statistic
acorn_extreme_permutations <- sum(
  baseline_acorn_permutation_statistics >=
    observed_acorn_statistic - 1e-10
)

# Calculate the Monte Carlo permutation p-value
# using the plus-one correction
baseline_acorn_permutation_p <- (
  acorn_extreme_permutations + 1
) / (
  n_permutations + 1
)

# Verify the admissible p-value range
stopifnot(
  baseline_acorn_permutation_p > 0,
  baseline_acorn_permutation_p <= 1
)

# Inspect the permutation test results
print(
  data.frame(
    Observed_statistic =
      observed_acorn_statistic,
    Permutations =
      n_permutations,
    Extreme_permutations =
      acorn_extreme_permutations,
    Permutation_p_value =
      baseline_acorn_permutation_p
  )
)


# ------------------------------------------------------------
# E. Perform the Fisher exact test
# ------------------------------------------------------------
# Fisher's exact test is directly connected
# to the categorical independence test
# discussed in the course.
#
# Unlike the asymptotic Pearson test, Fisher's
# exact test uses the conditional probabilities
# of contingency tables given their margins.
#
# For the two-sided test, tables with probabilities
# less than or equal to that of the observed table
# contribute to the p-value.
#
# Attempt exact computation first. If the exact
# calculation is computationally infeasible,
# use a Monte Carlo approximation and explicitly
# record the computational method.

# Attempt the exact Fisher test
baseline_acorn_fisher_attempt <- tryCatch(
  fisher.test(
    baseline_acorn_counts,
    workspace = 2000000,
    simulate.p.value = FALSE
  ),
  error = function(e) e
)

# Determine whether exact computation succeeded
if (
  inherits(
    baseline_acorn_fisher_attempt,
    "error"
  )
) {
  
  # Record the reason for the computational fallback
  baseline_acorn_fisher_exact_error <-
    conditionMessage(
      baseline_acorn_fisher_attempt
    )
  
  message(
    "Exact Fisher computation unsuccessful: ",
    baseline_acorn_fisher_exact_error
  )
  
  # Use a reproducible Monte Carlo approximation
  set.seed(inference_seed + 1L)
  
  baseline_acorn_fisher <- fisher.test(
    baseline_acorn_counts,
    simulate.p.value = TRUE,
    B = n_permutations
  )
  
  baseline_acorn_fisher_method <-
    "Monte Carlo approximation"
  
} else {
  
  # Retain the exact conditional test results
  baseline_acorn_fisher <-
    baseline_acorn_fisher_attempt
  
  baseline_acorn_fisher_method <-
    "Exact conditional calculation"
  
  baseline_acorn_fisher_exact_error <-
    NA_character_
}

# Verify the validity of the Fisher p-value
stopifnot(
  is.finite(baseline_acorn_fisher$p.value),
  baseline_acorn_fisher$p.value >= 0,
  baseline_acorn_fisher$p.value <= 1
)

# Inspect the Fisher test results
print(baseline_acorn_fisher)

# Inspect the computational method
print(baseline_acorn_fisher_method)


# ------------------------------------------------------------
# F. Quantify the overall socioeconomic association
# ------------------------------------------------------------
# Statistical significance does not necessarily
# imply a strong or practically relevant association.
#
# Cramer's V provides a standardized measure
# of the overall strength of association.

# Calculate Cramer's V
baseline_acorn_cramers_v <- sqrt(
  observed_acorn_statistic /
    (
      sum(baseline_acorn_counts) *
        min(
          nrow(baseline_acorn_counts) - 1,
          ncol(baseline_acorn_counts) - 1
        )
    )
)

# Verify the admissible range of Cramer's V
stopifnot(
  baseline_acorn_cramers_v >= 0,
  baseline_acorn_cramers_v <= 1
)

# Construct the overall association summary
baseline_acorn_test_summary <- data.frame(
  Households =
    sum(baseline_acorn_counts),
  Chi_square =
    observed_acorn_statistic,
  Degrees_of_freedom =
    baseline_acorn_df,
  Asymptotic_p_value =
    baseline_acorn_asymptotic_p,
  Permutation_p_value =
    baseline_acorn_permutation_p,
  Fisher_p_value =
    baseline_acorn_fisher$p.value,
  Fisher_method =
    baseline_acorn_fisher_method,
  Cramers_V =
    baseline_acorn_cramers_v
)

# Inspect the overall association results
print(baseline_acorn_test_summary)


# ------------------------------------------------------------
# G. Quantify category-specific socioeconomic imbalance
# ------------------------------------------------------------
# The overall association statistic does not
# identify which socioeconomic categories are
# overrepresented or underrepresented.
#
# Standardized mean differences quantify the
# imbalance separately for each ACORN category,
# treating category membership as a binary indicator.

# Retrieve the standard tariff group proportions
std_acorn_proportions <-
  baseline_acorn_proportions["Std", ]

# Retrieve the future dynamic tariff group proportions
tou_acorn_proportions <-
  baseline_acorn_proportions["ToU", ]

# Calculate the differences in proportions
# using the common ToU-minus-Std convention
acorn_proportion_differences <-
  tou_acorn_proportions -
  std_acorn_proportions

# Calculate the pooled standard deviation
# for each binary ACORN category indicator
acorn_pooled_sd <- sqrt(
  (
    std_acorn_proportions *
      (1 - std_acorn_proportions) +
      tou_acorn_proportions *
      (1 - tou_acorn_proportions)
  ) / 2
)

# Verify that all standardized differences
# can be calculated
stopifnot(
  all(acorn_pooled_sd > 0)
)

# Calculate the standardized mean differences
acorn_standardized_differences <-
  acorn_proportion_differences /
  acorn_pooled_sd

# Define a descriptive imbalance threshold
# This is a conventional diagnostic criterion,
# not a statistical significance threshold
acorn_imbalance_threshold <- 0.1

# Construct the category-specific balance summary
baseline_acorn_balance <- data.frame(
  ACORN = valid_acorn_groups,
  Std_count =
    as.integer(baseline_acorn_counts["Std", ]),
  ToU_count =
    as.integer(baseline_acorn_counts["ToU", ]),
  Std_percentage =
    as.numeric(100 * std_acorn_proportions),
  ToU_percentage =
    as.numeric(100 * tou_acorn_proportions),
  Difference_pp =
    as.numeric(100 * acorn_proportion_differences),
  Standardized_difference =
    as.numeric(acorn_standardized_differences),
  Absolute_standardized_difference =
    as.numeric(abs(acorn_standardized_differences))
)

# Identify categories exceeding the descriptive
# standardized imbalance threshold
baseline_acorn_balance$Imbalance_flag <-
  baseline_acorn_balance[[
    "Absolute_standardized_difference"
  ]] >= acorn_imbalance_threshold

# Verify that the differences in category
# proportions sum to zero
stopifnot(
  abs(sum(acorn_proportion_differences)) <
    analysis_tolerance
)

# Inspect the category-specific balance results
print(baseline_acorn_balance)


# ------------------------------------------------------------
# H. Inspect the adjusted standardized residuals
# ------------------------------------------------------------
# Adjusted standardized residuals identify
# deviations from the expected cell frequencies
# while accounting for the marginal proportions.
#
# Positive residuals indicate more households
# than expected under independence.
#
# Negative residuals indicate fewer households
# than expected under independence.
#
# Residuals are used descriptively rather than
# as additional cell-specific hypothesis tests.

# Retrieve the adjusted standardized residuals
baseline_acorn_residuals <-
  baseline_acorn_chisq$stdres

# Inspect the adjusted standardized residuals
print(
  round(baseline_acorn_residuals, 3)
)

# Calculate each cell's contribution to the
# overall Pearson chi-square statistic
baseline_acorn_contributions <- (
  baseline_acorn_counts -
    baseline_acorn_expected
)^2 / baseline_acorn_expected

# Express the contributions as percentages
# of the overall Pearson statistic
if (observed_acorn_statistic > 0) {
  
  baseline_acorn_contribution_percentages <-
    100 * baseline_acorn_contributions /
    observed_acorn_statistic
  
} else {
  
  # Relative contributions are undefined
  # when the overall statistic equals zero
  baseline_acorn_contribution_percentages <-
    baseline_acorn_contributions * NA_real_
}

# Verify the decomposition of the statistic
stopifnot(
  abs(
    sum(baseline_acorn_contributions) -
      observed_acorn_statistic
  ) < analysis_tolerance
)

# Inspect the relative cell contributions
print(
  round(
    baseline_acorn_contribution_percentages,
    3
  )
)

# Calculate the contribution of each ACORN category
# by aggregating across tariff groups
baseline_acorn_category_contributions <- colSums(
  baseline_acorn_contribution_percentages
)

# Inspect the category-specific contributions
print(
  round(
    baseline_acorn_category_contributions,
    3
  )
)

# Confirm successful socioeconomic analysis
message(
  "Baseline socioeconomic comparability analysis completed successfully."
)

# ------------------------------------------------------------
# I. Visualize socioeconomic balance
# ------------------------------------------------------------
# A Love plot displays standardized mean differences
# for each socioeconomic category.
#
# The reference lines at -0.1 and +0.1 represent
# conventional descriptive imbalance thresholds,
# not statistical significance thresholds.

png(
  file.path(
    baseline_figures_dir,
    "baseline_acorn_balance.png"
  ),
  width = 1800,
  height = 1000,
  res = 200
)

par(mar = c(5, 8, 4, 2))

balance_plot_values <-
  baseline_acorn_balance$Standardized_difference

balance_plot_labels <-
  baseline_acorn_balance$ACORN

balance_plot_positions <- rev(
  seq_along(balance_plot_values)
)

balance_plot_limit <- max(
  0.2,
  abs(balance_plot_values) * 1.2
)

# Create the plotting area
plot(
  balance_plot_values,
  balance_plot_positions,
  type = "n",
  xlim = c(
    -balance_plot_limit,
    balance_plot_limit
  ),
  ylim = c(
    0.5,
    length(balance_plot_values) + 0.5
  ),
  yaxt = "n",
  xlab = "Standardized mean difference (ToU - Std)",
  ylab = "",
  main = "Baseline socioeconomic balance",
  bty = "n"
)

# Highlight the conventional balance region
rect(
  -acorn_imbalance_threshold,
  0.5,
  acorn_imbalance_threshold,
  length(balance_plot_values) + 0.5,
  col = "grey95",
  border = NA
)

# Add the reference lines
abline(
  v = 0,
  col = "grey40"
)

abline(
  v = c(
    -acorn_imbalance_threshold,
    acorn_imbalance_threshold
  ),
  col = "grey50",
  lty = 2
)

# Add the socioeconomic category labels
axis(
  2,
  at = balance_plot_positions,
  labels = balance_plot_labels,
  las = 1,
  tick = FALSE
)

# Add the standardized differences
points(
  balance_plot_values,
  balance_plot_positions,
  pch = 19,
  cex = 1.6,
  col = tariff_colours["ToU"]
)

# Display the numerical values
text(
  balance_plot_values,
  balance_plot_positions,
  labels = sprintf(
    "%.3f",
    balance_plot_values
  ),
  pos = 3,
  cex = 0.85
)

dev.off()

# Verify that the figure was saved
stopifnot(
  file.exists(
    file.path(
      baseline_figures_dir,
      "baseline_acorn_balance.png"
    )
  )
)

# ------------------------------------------------------------
# FINDINGS
# ------------------------------------------------------------
# - The Pearson permutation test, the asymptotic
#   Pearson chi-square test and Fisher's exact test
#   consistently reject independence between tariff
#   group and socioeconomic classification.
#
# - The observed Pearson statistic is 22.9415.
#   None of the 9,999 random permutations produces
#   an equally or more extreme statistic, resulting
#   in a Monte Carlo p-value of 0.0001.
#
# - Fisher's exact test is successfully computed
#   without requiring Monte Carlo approximation.
#
# - Despite the strong statistical evidence against
#   independence, Cramer's V (0.0764) indicates
#   a weak overall socioeconomic association.
#
# - Future dynamic tariff households are
#   overrepresented in the Affluent category
#   (+8.02 percentage points) and underrepresented
#   in the Adversity category (-8.26 percentage points).
#
# - The standardized differences for Affluent
#   (0.162) and Adversity (-0.180) exceed the
#   conventional absolute imbalance threshold of 0.1.
#
# - The Comfortable category exhibits negligible
#   socioeconomic imbalance (SMD = 0.005).
#
# - Affluent and Adversity jointly account for
#   approximately 99.94% of the observed Pearson
#   chi-square statistic.
#
# - These results motivate ACORN-stratified and
#   ACORN-adjusted Difference-in-Differences analyses
#   to account for potential compositional differences.
#
# - Socioeconomic imbalance does not establish
#   a violation of the parallel trends assumption,
#   nor does it demonstrate causal selection bias.

# ============================================================
# 2. BASELINE SCALAR CONSUMPTION COMPARABILITY
# ============================================================
# Research question:
# Did standard and future dynamic tariff households
# exhibit different consumption characteristics
# before the intervention?
#
# Statistical hypotheses:
# H0: F_ToU = F_Std
# H1: F_ToU != F_Std
#
# Course connections:
# - Two-sample permutation tests.
# - Mann-Whitney rank-sum test.
# - Nonparametric bootstrap confidence intervals.
#
# Choice of the test statistics:
# The absolute difference between sample means
# is selected as the primary statistic because
# consumption differences have a direct physical
# and economic interpretation.
#
# This choice is also consistent with the mean-based
# Difference-in-Differences estimand used later.
#
# The Mann-Whitney statistic provides complementary
# evidence based on relative ordering rather than
# the magnitude of individual observations.
#
# It is less sensitive to extreme magnitudes but
# is not a universal test of equality of medians.
#
# Inferential strategy:
# - Primary: two-sided permutation test.
# - Complementary: Mann-Whitney rank-sum test.
# - Effect estimation: mean difference, SMD,
#   probability of superiority and rank-biserial
#   correlation.
# - Uncertainty: stratified two-sample bootstrap.
#
# Multiplicity:
# Holm adjustment within each secondary-outcome
# testing family.
#
# Important:
# Baseline differences do not establish a violation
# of the parallel trends assumption.


# ------------------------------------------------------------
# A. Verify baseline outcome availability
# ------------------------------------------------------------
# Identify the baseline columns corresponding
# to the predefined scalar outcomes
baseline_scalar_columns <- paste0(
  scalar_outcomes,
  "_",
  baseline_year
)

# Verify that all baseline outcomes are available
stopifnot(
  all(
    baseline_scalar_columns %in%
      names(paired_scalar_outcomes)
  ),
  identical(
    paired_scalar_outcomes$LCLid,
    analysis_ids
  )
)

# Verify that all outcomes are numeric
stopifnot(
  all(
    vapply(
      paired_scalar_outcomes[
        baseline_scalar_columns
      ],
      is.numeric,
      logical(1)
    )
  )
)

# Summarize the available observations
# separately for each outcome and tariff group
baseline_scalar_availability <- do.call(
  rbind,
  lapply(
    seq_along(scalar_outcomes),
    function(j) {
      
      values <- paired_scalar_outcomes[[
        baseline_scalar_columns[j]
      ]]
      
      data.frame(
        Outcome = scalar_outcomes[j],
        Std_available = sum(
          is.finite(values[std_indices])
        ),
        ToU_available = sum(
          is.finite(values[tou_indices])
        ),
        Std_missing = sum(
          !is.finite(values[std_indices])
        ),
        ToU_missing = sum(
          !is.finite(values[tou_indices])
        )
      )
    }
  )
)

# Verify that availability counts reproduce
# the original tariff group sizes
stopifnot(
  all(
    baseline_scalar_availability$Std_available +
      baseline_scalar_availability$Std_missing ==
      length(std_indices)
  ),
  all(
    baseline_scalar_availability$ToU_available +
      baseline_scalar_availability$ToU_missing ==
      length(tou_indices)
  )
)

# Verify complete availability of the primary outcome
primary_availability <-
  baseline_scalar_availability[
    baseline_scalar_availability$Outcome ==
      primary_scalar_outcome,
  ]

stopifnot(
  nrow(primary_availability) == 1,
  primary_availability$Std_missing == 0,
  primary_availability$ToU_missing == 0
)

# Inspect outcome-specific sample availability
print(baseline_scalar_availability)

# ------------------------------------------------------------
# B. Define the two-sample permutation procedure
# ------------------------------------------------------------
# The statistic is the absolute difference
# between the two sample means.
#
# Under equality in distribution, the pooled
# household observations are exchangeable.
#
# Random permutations preserve the original
# sample sizes but remove the observed
# association with tariff membership.

baseline_mean_permutation <- function(
    x,
    y,
    B = n_permutations
) {
  
  # x: future dynamic tariff households
  # y: standard tariff households
  
  stopifnot(
    length(x) > 1,
    length(y) > 1,
    all(is.finite(x)),
    all(is.finite(y)),
    B > 0
  )
  
  n_x <- length(x)
  n_y <- length(y)
  
  pooled <- c(x, y)
  
  pooled_total <- sum(pooled)
  
  # Calculate the signed observed mean difference
  observed_difference <- mean(x) - mean(y)
  
  # Define the two-sided test statistic
  observed_statistic <- abs(
    observed_difference
  )
  
  # Generate the Monte Carlo null distribution
  permutation_statistics <- replicate(
    B,
    {
      
      # Select the observations assigned to the
      # first group in the permuted sample
      permuted_x_indices <- sample.int(
        n_x + n_y,
        size = n_x,
        replace = FALSE
      )
      
      # Calculate the permuted group totals
      permuted_x_total <- sum(
        pooled[permuted_x_indices]
      )
      
      permuted_y_total <-
        pooled_total - permuted_x_total
      
      # Calculate the absolute difference
      # between the permuted sample means
      abs(
        permuted_x_total / n_x -
          permuted_y_total / n_y
      )
    }
  )
  
  # Verify the simulated null distribution
  stopifnot(
    length(permutation_statistics) == B,
    all(is.finite(permutation_statistics)),
    all(permutation_statistics >= 0)
  )
  
  # Count equally or more extreme permutations
  extreme_permutations <- sum(
    permutation_statistics >=
      observed_statistic - 1e-10
  )
  
  # Apply the plus-one Monte Carlo correction
  permutation_p_value <- (
    extreme_permutations + 1
  ) / (
    B + 1
  )
  
  stopifnot(
    permutation_p_value > 0,
    permutation_p_value <= 1
  )
  
  # Return the complete permutation results
  list(
    observed_difference = observed_difference,
    observed_statistic = observed_statistic,
    permutation_statistics =
      permutation_statistics,
    extreme_permutations =
      extreme_permutations,
    p_value = permutation_p_value
  )
}

# ------------------------------------------------------------
# C. Define the Mann-Whitney procedure
# ------------------------------------------------------------
# The Mann-Whitney statistic counts pairwise
# wins of observations from the first group
# over observations from the second group.
#
# Average ranks assign half-weight to ties.
#
# The rank-based calculation avoids constructing
# all possible pairwise comparisons.

baseline_mann_whitney <- function(x, y) {
  
  stopifnot(
    length(x) > 1,
    length(y) > 1,
    all(is.finite(x)),
    all(is.finite(y))
  )
  
  n_x <- length(x)
  n_y <- length(y)
  
  pooled <- c(x, y)
  
  # Calculate pooled ranks
  pooled_ranks <- rank(
    pooled,
    ties.method = "average"
  )
  
  # Calculate the rank sum of the first group
  rank_sum_x <- sum(
    pooled_ranks[seq_len(n_x)]
  )
  
  # Calculate the Mann-Whitney statistic
  U_x <- rank_sum_x -
    n_x * (n_x + 1) / 2
  
  U_y <- n_x * n_y - U_x
  
  # Verify the admissible statistic range
  stopifnot(
    U_x >= 0,
    U_x <= n_x * n_y,
    U_y >= 0,
    U_y <= n_x * n_y
  )
  
  # Calculate the probability of superiority
  probability_superiority <-
    U_x / (n_x * n_y)
  
  # Calculate the rank-biserial correlation
  rank_biserial <-
    2 * probability_superiority - 1
  
  # Use the asymptotic rank-sum test because
  # the sample is large and ties may occur.
  #
  # R accounts for ties in the normal
  # approximation to the null distribution.
  
  if (length(unique(pooled)) == 1L) {
    
    # Identical constant observations provide
    # no evidence of a distributional difference
    mann_whitney_p_value <- 1
    
  } else {
    
    mann_whitney_test <- wilcox.test(
      x,
      y,
      paired = FALSE,
      alternative = "two.sided",
      exact = FALSE,
      correct = TRUE
    )
    
    # Verify the rank-based implementation
    # against the built-in R statistic
    stopifnot(
      abs(
        U_x -
          unname(mann_whitney_test$statistic)
      ) < analysis_tolerance
    )
    
    mann_whitney_p_value <-
      mann_whitney_test$p.value
  }
  
  # Verify the estimated effect sizes
  stopifnot(
    probability_superiority >= 0,
    probability_superiority <= 1,
    rank_biserial >= -1,
    rank_biserial <= 1,
    is.finite(mann_whitney_p_value)
  )
  
  list(
    U_x = U_x,
    U_y = U_y,
    probability_superiority =
      probability_superiority,
    rank_biserial = rank_biserial,
    p_value = mann_whitney_p_value
  )
}

# ------------------------------------------------------------
# D. Define the two-sample bootstrap procedure
# ------------------------------------------------------------
# Resample households independently within
# each original tariff group.
#
# Unlike the permutation procedure, bootstrap
# resampling preserves the group-specific
# empirical distributions.
#
# The target is the population mean difference:
# delta = mean_ToU - mean_Std.

baseline_mean_bootstrap <- function(
    x,
    y,
    B = n_bootstrap
) {
  
  stopifnot(
    length(x) > 1,
    length(y) > 1,
    all(is.finite(x)),
    all(is.finite(y)),
    B > 1
  )
  
  n_x <- length(x)
  n_y <- length(y)
  
  # Generate bootstrap mean differences
  bootstrap_differences <- replicate(
    B,
    {
      
      bootstrap_x <- x[
        sample.int(
          n_x,
          size = n_x,
          replace = TRUE
        )
      ]
      
      bootstrap_y <- y[
        sample.int(
          n_y,
          size = n_y,
          replace = TRUE
        )
      ]
      
      mean(bootstrap_x) -
        mean(bootstrap_y)
    }
  )
  
  # Verify the bootstrap distribution
  stopifnot(
    length(bootstrap_differences) == B,
    all(is.finite(bootstrap_differences))
  )
  
  # Calculate the bootstrap standard error
  bootstrap_se <- sd(
    bootstrap_differences
  )
  
  # Calculate the percentile confidence interval
  bootstrap_ci <- quantile(
    bootstrap_differences,
    probs = c(
      alpha / 2,
      1 - alpha / 2
    ),
    names = FALSE
  )
  
  stopifnot(
    all(is.finite(bootstrap_ci)),
    bootstrap_ci[1] <= bootstrap_ci[2]
  )
  
  list(
    bootstrap_differences =
      bootstrap_differences,
    bootstrap_se = bootstrap_se,
    lower = bootstrap_ci[1],
    upper = bootstrap_ci[2]
  )
}


# ------------------------------------------------------------
# E. Define the complete outcome-specific analysis
# ------------------------------------------------------------
# Apply the same inferential framework to each
# predefined scalar consumption outcome.

analyse_baseline_scalar <- function(
    outcome,
    outcome_index
) {
  
  # Identify the corresponding baseline column
  outcome_column <- paste0(
    outcome,
    "_",
    baseline_year
  )
  
  values <- paired_scalar_outcomes[[
    outcome_column
  ]]
  
  # Extract the two independent household samples
  x <- values[tou_indices]
  y <- values[std_indices]
  
  # Apply outcome-specific complete-case analysis
  x <- x[is.finite(x)]
  y <- y[is.finite(y)]
  
  stopifnot(
    length(x) > 1,
    length(y) > 1
  )
  
  # Calculate descriptive statistics
  mean_tou <- mean(x)
  mean_std <- mean(y)
  
  median_tou <- median(x)
  median_std <- median(y)
  
  sd_tou <- sd(x)
  sd_std <- sd(y)
  
  mean_difference <- mean_tou - mean_std
  
  # Calculate the pooled standard deviation
  pooled_sd <- sqrt(
    (sd_tou^2 + sd_std^2) / 2
  )
  
  # Calculate the standardized mean difference
  standardized_difference <- if (
    pooled_sd > 0
  ) {
    
    mean_difference / pooled_sd
    
  } else {
    
    NA_real_
  }
  
  # Perform the primary permutation test
  set.seed(
    inference_seed + 100L + outcome_index
  )
  
  permutation_result <-
    baseline_mean_permutation(x, y)
  
  # Perform the complementary rank-sum test
  mann_whitney_result <-
    baseline_mann_whitney(x, y)
  
  # Estimate uncertainty using the bootstrap
  set.seed(
    inference_seed + 200L + outcome_index
  )
  
  bootstrap_result <-
    baseline_mean_bootstrap(x, y)
  
  # Identify the role of the outcome
  outcome_role <- if (
    outcome == primary_scalar_outcome
  ) {
    
    "Primary"
    
  } else {
    
    "Secondary"
  }
  
  # Construct the outcome-specific result table
  summary <- data.frame(
    Outcome = outcome,
    Role = outcome_role,
    N_Std = length(y),
    N_ToU = length(x),
    Mean_Std = mean_std,
    Mean_ToU = mean_tou,
    Median_Std = median_std,
    Median_ToU = median_tou,
    SD_Std = sd_std,
    SD_ToU = sd_tou,
    Mean_difference = mean_difference,
    Standardized_difference =
      standardized_difference,
    Permutation_statistic =
      permutation_result$observed_statistic,
    Extreme_permutations =
      permutation_result$extreme_permutations,
    Permutation_p_value =
      permutation_result$p_value,
    Mann_Whitney_U =
      mann_whitney_result$U_x,
    Mann_Whitney_p_value =
      mann_whitney_result$p_value,
    Probability_superiority =
      mann_whitney_result$probability_superiority,
    Rank_biserial =
      mann_whitney_result$rank_biserial,
    Bootstrap_SE =
      bootstrap_result$bootstrap_se,
    CI_lower = bootstrap_result$lower,
    CI_upper = bootstrap_result$upper
  )
  
  # Return both the summary and the complete
  # resampling distributions for later use
  list(
    summary = summary,
    permutation = permutation_result,
    mann_whitney = mann_whitney_result,
    bootstrap = bootstrap_result
  )
}

# ------------------------------------------------------------
# F. Run the baseline scalar analyses
# ------------------------------------------------------------
# Initialize the outcome-specific result objects
baseline_scalar_results <- setNames(
  vector(
    "list",
    length(scalar_outcomes)
  ),
  scalar_outcomes
)

# Apply the complete inferential procedure
# to each predefined scalar outcome
for (j in seq_along(scalar_outcomes)) {
  
  current_outcome <- scalar_outcomes[j]
  
  message(
    "Analysing baseline outcome ",
    j,
    "/",
    length(scalar_outcomes),
    ": ",
    current_outcome
  )
  
  baseline_scalar_results[[current_outcome]] <-
    analyse_baseline_scalar(
      outcome = current_outcome,
      outcome_index = j
    )
}

# Combine the outcome-specific result tables
baseline_scalar_summary <- do.call(
  rbind,
  lapply(
    baseline_scalar_results,
    function(result) result$summary
  )
)

rownames(baseline_scalar_summary) <- NULL

# Verify the outcome ordering
stopifnot(
  identical(
    baseline_scalar_summary$Outcome,
    scalar_outcomes
  ),
  nrow(baseline_scalar_summary) ==
    length(scalar_outcomes)
)

# Verify the outcome-specific sample sizes
stopifnot(
  all(
    baseline_scalar_summary$N_Std ==
      baseline_scalar_availability$Std_available
  ),
  all(
    baseline_scalar_summary$N_ToU ==
      baseline_scalar_availability$ToU_available
  )
)


# ------------------------------------------------------------
# G. Apply the multiple testing correction
# ------------------------------------------------------------
# Identify the primary and secondary outcomes
primary_scalar_index <- which(
  baseline_scalar_summary$Role == "Primary"
)

secondary_scalar_indices <- which(
  baseline_scalar_summary$Role == "Secondary"
)

stopifnot(
  length(primary_scalar_index) == 1,
  length(secondary_scalar_indices) ==
    length(secondary_scalar_outcomes)
)

# Initialize the decision p-values
baseline_scalar_summary$Permutation_adjusted_p <-
  baseline_scalar_summary$Permutation_p_value

baseline_scalar_summary$Mann_Whitney_adjusted_p <-
  baseline_scalar_summary$Mann_Whitney_p_value

# Apply Holm correction within the family
# of secondary permutation tests
baseline_scalar_summary$Permutation_adjusted_p[
  secondary_scalar_indices
] <- p.adjust(
  baseline_scalar_summary$Permutation_p_value[
    secondary_scalar_indices
  ],
  method = "holm"
)

# Apply Holm correction separately within
# the family of secondary rank-sum tests
baseline_scalar_summary$Mann_Whitney_adjusted_p[
  secondary_scalar_indices
] <- p.adjust(
  baseline_scalar_summary$Mann_Whitney_p_value[
    secondary_scalar_indices
  ],
  method = "holm"
)

# Determine the primary inferential decisions
baseline_scalar_summary$Permutation_reject <-
  baseline_scalar_summary$Permutation_adjusted_p <=
  alpha

# Determine the complementary rank-based decisions
baseline_scalar_summary$Mann_Whitney_reject <-
  baseline_scalar_summary$Mann_Whitney_adjusted_p <=
  alpha

# Verify the multiplicity correction
stopifnot(
  all(
    baseline_scalar_summary$Permutation_adjusted_p >=
      baseline_scalar_summary$Permutation_p_value
  ),
  all(
    baseline_scalar_summary$Mann_Whitney_adjusted_p >=
      baseline_scalar_summary$Mann_Whitney_p_value
  ),
  all(
    baseline_scalar_summary$Permutation_adjusted_p <= 1
  ),
  all(
    baseline_scalar_summary$Mann_Whitney_adjusted_p <= 1
  )
)


# ------------------------------------------------------------
# H. Inspect the inferential and effect size results
# ------------------------------------------------------------
# Construct a compact descriptive comparison table
baseline_scalar_descriptive_summary <-
  baseline_scalar_summary[
    ,
    c(
      "Outcome",
      "Role",
      "N_Std",
      "N_ToU",
      "Mean_Std",
      "Mean_ToU",
      "Median_Std",
      "Median_ToU",
      "Mean_difference"
    )
  ]

print(baseline_scalar_descriptive_summary)


# Construct the hypothesis testing summary
baseline_scalar_test_summary <-
  baseline_scalar_summary[
    ,
    c(
      "Outcome",
      "Role",
      "Permutation_statistic",
      "Extreme_permutations",
      "Permutation_p_value",
      "Permutation_adjusted_p",
      "Permutation_reject",
      "Mann_Whitney_p_value",
      "Mann_Whitney_adjusted_p",
      "Mann_Whitney_reject"
    )
  ]

print(baseline_scalar_test_summary)


# Construct the effect size and uncertainty summary
baseline_scalar_effect_summary <-
  baseline_scalar_summary[
    ,
    c(
      "Outcome",
      "Mean_difference",
      "Standardized_difference",
      "Probability_superiority",
      "Rank_biserial",
      "Bootstrap_SE",
      "CI_lower",
      "CI_upper"
    )
  ]

print(baseline_scalar_effect_summary)


# ------------------------------------------------------------
# I. Final validation of the baseline scalar analysis
# ------------------------------------------------------------
# Verify the direction of the mean differences
stopifnot(
  all(
    abs(
      baseline_scalar_summary$Mean_difference -
        (
          baseline_scalar_summary$Mean_ToU -
            baseline_scalar_summary$Mean_Std
        )
    ) < analysis_tolerance
  )
)

# Verify the probability of superiority range
stopifnot(
  all(
    baseline_scalar_summary$Probability_superiority >= 0
  ),
  all(
    baseline_scalar_summary$Probability_superiority <= 1
  )
)

# Verify the bootstrap confidence intervals
stopifnot(
  all(
    baseline_scalar_summary$CI_lower <=
      baseline_scalar_summary$CI_upper
  ),
  all(
    baseline_scalar_summary$Bootstrap_SE >= 0
  )
)

# Verify that the primary outcome p-values
# remain unadjusted
stopifnot(
  baseline_scalar_summary$Permutation_adjusted_p[
    primary_scalar_index
  ] ==
    baseline_scalar_summary$Permutation_p_value[
      primary_scalar_index
    ],
  baseline_scalar_summary$Mann_Whitney_adjusted_p[
    primary_scalar_index
  ] ==
    baseline_scalar_summary$Mann_Whitney_p_value[
      primary_scalar_index
    ]
)

# Inspect the primary outcome separately
print(
  baseline_scalar_summary[
    primary_scalar_index,
  ]
)

# Confirm successful completion
message(
  "Baseline scalar consumption comparability analysis completed successfully."
)

# ------------------------------------------------------------
# J. Visualize the primary permutation test
# ------------------------------------------------------------
# Display the empirical null distribution of the
# absolute difference between sample means.
#
# The observed statistic is compared with the
# distribution generated under exchangeability.

primary_permutation_result <-
  baseline_scalar_results[[
    primary_scalar_outcome
  ]]$permutation

png(
  file.path(
    baseline_figures_dir,
    "baseline_primary_permutation.png"
  ),
  width = 1800,
  height = 1200,
  res = 200
)

par(mar = c(5, 5, 4, 2))

# Construct the histogram without plotting
permutation_histogram <- hist(
  primary_permutation_result$permutation_statistics,
  breaks = 50,
  plot = FALSE
)

# Highlight bins entirely beyond the observed statistic
permutation_bin_colours <- ifelse(
  head(permutation_histogram$breaks, -1) >=
    primary_permutation_result$observed_statistic,
  tariff_colours["ToU"],
  "grey85"
)

# Display the empirical null distribution
plot(
  permutation_histogram,
  freq = TRUE,
  col = permutation_bin_colours,
  border = "white",
  main = "Baseline mean consumption: permutation test",
  xlab = "Absolute mean difference (kWh/day)",
  ylab = "Frequency",
  xlim = c(
    0,
    max(
      permutation_histogram$breaks,
      primary_permutation_result$observed_statistic
    ) * 1.05
  )
)

# Add the observed test statistic
abline(
  v = primary_permutation_result$observed_statistic,
  col = tariff_colours["ToU"],
  lwd = 3
)

legend(
  "topright",
  legend = c(
    sprintf(
      "Observed statistic = %.3f",
      primary_permutation_result$observed_statistic
    ),
    sprintf(
      "Monte Carlo p-value = %.4f",
      primary_permutation_result$p_value
    )
  ),
  bty = "n",
  cex = 0.85
)

dev.off()

# ------------------------------------------------------------
# K. Visualize the primary bootstrap distribution
# ------------------------------------------------------------
# Display the sampling uncertainty of the estimated
# difference in mean daily consumption.

primary_bootstrap_result <-
  baseline_scalar_results[[
    primary_scalar_outcome
  ]]$bootstrap

primary_mean_difference <-
  baseline_scalar_summary$Mean_difference[
    primary_scalar_index
  ]

png(
  file.path(
    baseline_figures_dir,
    "baseline_primary_bootstrap.png"
  ),
  width = 1800,
  height = 1200,
  res = 200
)

par(mar = c(5, 5, 4, 2))

hist(
  primary_bootstrap_result$bootstrap_differences,
  breaks = 50,
  freq = FALSE,
  col = "grey85",
  border = "white",
  main = "Baseline mean consumption: bootstrap distribution",
  xlab = "Mean difference: ToU - Std (kWh/day)",
  ylab = "Density",
  xlim = range(
    primary_bootstrap_result$bootstrap_differences,
    0
  )
)

# Add the observed mean difference
abline(
  v = primary_mean_difference,
  col = tariff_colours["ToU"],
  lwd = 3
)

# Add the percentile confidence interval
abline(
  v = c(
    primary_bootstrap_result$lower,
    primary_bootstrap_result$upper
  ),
  col = tariff_colours["ToU"],
  lty = 2,
  lwd = 2
)

# Add the reference value of zero
abline(
  v = 0,
  col = "grey30",
  lwd = 2
)

legend(
  "topleft",
  legend = c(
    "Observed mean difference",
    "95% percentile confidence interval",
    "Zero difference"
  ),
  col = c(
    tariff_colours["ToU"],
    tariff_colours["ToU"],
    "grey30"
  ),
  lty = c(1, 2, 1),
  lwd = c(3, 2, 2),
  bty = "n",
  cex = 0.8
)

dev.off()

# ------------------------------------------------------------
# L. Visualize baseline scalar balance
# ------------------------------------------------------------
# Standardized differences allow comparisons
# across outcomes measured on different scales.
#
# The +/- 0.1 thresholds are descriptive
# conventions, not statistical significance limits.

scalar_balance_labels <- c(
  mean_daily_consumption = "Mean daily consumption",
  median_daily_consumption = "Median daily consumption",
  sd_daily_consumption = "SD daily consumption",
  iqr_daily_consumption = "IQR daily consumption",
  mean_daily_peak = "Mean daily peak",
  mean_peak_to_total_ratio = "Peak-to-total ratio",
  evening_peak_energy = "Evening peak energy"
)

scalar_balance_values <-
  baseline_scalar_summary$Standardized_difference

scalar_balance_names <- unname(
  scalar_balance_labels[
    baseline_scalar_summary$Outcome
  ]
)

scalar_balance_positions <- rev(
  seq_along(scalar_balance_values)
)

scalar_balance_threshold <- 0.1

stopifnot(
  all(is.finite(scalar_balance_values)),
  !anyNA(scalar_balance_names)
)

scalar_balance_limit <- max(
  0.2,
  abs(scalar_balance_values) * 1.3
)

png(
  file.path(
    baseline_figures_dir,
    "baseline_scalar_balance.png"
  ),
  width = 2000,
  height = 1400,
  res = 200
)

par(mar = c(5, 12, 4, 2))

plot(
  scalar_balance_values,
  scalar_balance_positions,
  type = "n",
  xlim = c(
    -scalar_balance_limit,
    scalar_balance_limit
  ),
  ylim = c(
    0.5,
    length(scalar_balance_values) + 0.5
  ),
  yaxt = "n",
  xlab = "Standardized mean difference (ToU - Std)",
  ylab = "",
  main = "Baseline scalar consumption balance",
  bty = "n"
)

# Highlight the conventional balance region
rect(
  -scalar_balance_threshold,
  0.5,
  scalar_balance_threshold,
  length(scalar_balance_values) + 0.5,
  col = "grey95",
  border = NA
)

# Add the reference lines
abline(
  v = 0,
  col = "grey40"
)

abline(
  v = c(
    -scalar_balance_threshold,
    scalar_balance_threshold
  ),
  col = "grey50",
  lty = 2
)

# Add the outcome labels
axis(
  2,
  at = scalar_balance_positions,
  labels = scalar_balance_names,
  las = 1,
  tick = FALSE,
  cex.axis = 0.85
)

# Highlight the primary outcome using a diamond
scalar_balance_symbols <- ifelse(
  baseline_scalar_summary$Role == "Primary",
  18,
  19
)

points(
  scalar_balance_values,
  scalar_balance_positions,
  pch = scalar_balance_symbols,
  cex = 1.5,
  col = tariff_colours["ToU"]
)

text(
  scalar_balance_values,
  scalar_balance_positions,
  labels = sprintf(
    "%.3f",
    scalar_balance_values
  ),
  pos = 3,
  cex = 0.8
)

dev.off()

# Verify that all inferential figures were saved
baseline_scalar_figure_files <- file.path(
  baseline_figures_dir,
  c(
    "baseline_primary_permutation.png",
    "baseline_primary_bootstrap.png",
    "baseline_scalar_balance.png"
  )
)

stopifnot(
  all(file.exists(baseline_scalar_figure_files)),
  all(file.info(baseline_scalar_figure_files)$size > 0)
)

message(
  "Baseline scalar inferential figures saved successfully."
)

# Findings:
# All seven baseline scalar outcomes are successfully analysed.
# The sample includes 3,930 households for six outcomes and
# 3,929 households for the mean peak-to-total ratio.
#
# Future dynamic tariff households already exhibit lower mean
# daily electricity consumption in 2012 than standard tariff
# households (9.136 vs 9.715 kWh/day).
# The observed difference is -0.579 kWh/day, corresponding
# to approximately 5.96% lower baseline consumption.
#
# The permutation test rejects the null hypothesis of equality
# in distribution for the primary outcome (p = 0.0323), whereas
# the Mann-Whitney test does not reject it (p = 0.0686).
# This illustrates the different sensitivity of magnitude-based
# and rank-based test statistics.
#
# The probability of superiority (0.4791) and the rank-biserial
# correlation (-0.0418) indicate limited rank-based separation
# between the two tariff groups.
#
# The 95% percentile bootstrap confidence interval for the
# primary mean difference is [-1.0585, -0.0942] kWh/day,
# indicating a negative baseline difference between group means.
#
# Before multiplicity correction, the permutation tests also
# reject the null hypothesis for median daily consumption
# and mean daily peak. However, after Holm adjustment, none
# of the six secondary outcomes is statistically significant
# under either testing procedure.
#
# All seven absolute standardized mean differences are below
# the conventional threshold of 0.1, suggesting limited
# imbalance in baseline scalar consumption characteristics.
# Mean daily peak exhibits the largest absolute standardized
# difference (0.0987).
#
# Socioeconomic imbalance is more pronounced than the imbalance
# observed in the selected scalar consumption characteristics,
# further motivating subsequent ACORN-adjusted analyses.
#
# Bootstrap confidence intervals are marginal rather than
# simultaneous and should not be used to override the
# multiplicity-adjusted hypothesis testing decisions.
#
# The observed baseline consumption differences motivate the
# Difference-in-Differences approach rather than a simple
# post-intervention comparison between tariff groups.
#
# However, baseline differences do not establish a violation
# of the parallel trends assumption, and failure to reject
# equality does not demonstrate equivalence between groups.
#
# These findings refer to the eligible analytical sample
# and should not be interpreted as causal effects.

# ============================================================
# 3. BASELINE FUNCTIONAL COMPARABILITY
# ============================================================
# Research question:
# Did standard and future dynamic tariff households exhibit
# different daily consumption profiles before the intervention?
#
# Course references:
# - Global and local permutational inference for functional data.
# - Lab 05, Task 1: squared L2 mean distance.
# - Lab 05, Task 5: pointwise permutation p-values.
# - Lab 05, Task 6: interval-wise testing.
#
# Statistical hypotheses:
# H0: The two populations of functional observations have
#     the same distribution.
# H1: The functional distributions differ.
#
# Choice of the test statistic:
# The squared L2 distance between the group mean functions
# is selected because it captures differences across the
# entire daily profile without allowing positive and negative
# discrepancies to cancel.
#
# Unlike a comparison of total daily consumption, this
# statistic preserves information about consumption timing.
#
# Complete household curves are permuted to preserve the
# within-curve temporal dependence.
#
# Inferential strategy:
# - Global functional permutation test.
# - Unadjusted pointwise permutation tests.
# - Discrete interval-wise testing.
# - Functional effect size estimation.
#
# Absolute profiles are the primary functional outcome.
# Normalised profiles provide a complementary analysis
# of relative consumption allocation.
#
# Baseline functional differences do not establish a
# violation of the parallel trends assumption.


# ------------------------------------------------------------
# A. Verify functional data availability
# ------------------------------------------------------------
baseline_absolute_curves <-
  paired_curves$absolute_baseline

baseline_normalised_curves <-
  paired_curves$normalised_baseline

# Verify household alignment and temporal dimensions
stopifnot(
  identical(
    rownames(baseline_absolute_curves),
    analysis_ids
  ),
  identical(
    rownames(baseline_normalised_curves),
    analysis_ids
  ),
  ncol(baseline_absolute_curves) ==
    length(time_grid),
  ncol(baseline_normalised_curves) ==
    length(time_grid),
  all(is.finite(baseline_absolute_curves)),
  all(baseline_absolute_curves >= 0),
  length(time_grid) == 48L
)

# Identify valid baseline normalised profiles
baseline_valid_shape <-
  paired_curves$valid_shape_baseline

stopifnot(
  length(baseline_valid_shape) ==
    length(analysis_ids),
  !anyNA(baseline_valid_shape),
  all(is.finite(
    baseline_normalised_curves[
      baseline_valid_shape, , drop = FALSE
    ]
  )),
  all(is.na(
    baseline_normalised_curves[
      !baseline_valid_shape, , drop = FALSE
    ]
  ))
)

# Verify the normalisation constraint
stopifnot(
  all(
    abs(
      rowSums(
        baseline_normalised_curves[
          baseline_valid_shape, , drop = FALSE
        ]
      ) - 100
    ) < analysis_tolerance
  )
)

# Construct the independent absolute samples
baseline_absolute_std <-
  baseline_absolute_curves[
    std_indices, , drop = FALSE
  ]

baseline_absolute_tou <-
  baseline_absolute_curves[
    tou_indices, , drop = FALSE
  ]

# Construct the independent normalised samples
baseline_normalised_std <-
  baseline_normalised_curves[
    std_indices[baseline_valid_shape[std_indices]],
    , drop = FALSE
  ]

baseline_normalised_tou <-
  baseline_normalised_curves[
    tou_indices[baseline_valid_shape[tou_indices]],
    , drop = FALSE
  ]

# Summarize functional sample availability
baseline_functional_availability <- data.frame(
  Profile = c("Absolute", "Normalised"),
  N_Std = c(
    nrow(baseline_absolute_std),
    nrow(baseline_normalised_std)
  ),
  N_ToU = c(
    nrow(baseline_absolute_tou),
    nrow(baseline_normalised_tou)
  )
)

baseline_functional_availability$Total <-
  baseline_functional_availability$N_Std +
  baseline_functional_availability$N_ToU

print(baseline_functional_availability)

# ------------------------------------------------------------
# B. Define the functional permutation procedure
# ------------------------------------------------------------
# Each row represents one complete household curve.
# The same permutation is applied to all temporal
# positions of a household.
#
# Equal interval weights are used because the
# consumption profiles consist of equally spaced
# half-hourly intervals.

baseline_functional_permutation <- function(
    x,
    y,
    B = n_permutations,
    dt = time_step
) {
  
  stopifnot(
    is.matrix(x),
    is.matrix(y),
    nrow(x) > 1,
    nrow(y) > 1,
    ncol(x) == ncol(y),
    all(is.finite(x)),
    all(is.finite(y)),
    B > 0,
    dt > 0
  )
  
  n_x <- nrow(x)
  n_y <- nrow(y)
  P <- ncol(x)
  
  pooled <- rbind(x, y)
  
  pooled_totals <- colSums(pooled)
  
  # Calculate the observed group mean functions
  mean_x <- colMeans(x)
  mean_y <- colMeans(y)
  
  # Calculate the observed mean difference function
  observed_difference <- mean_x - mean_y
  
  # Calculate the global squared L2 statistic
  observed_statistic <-
    dt * sum(observed_difference^2)
  
  # Generate complete-curve permutations
  permutation_differences <- vapply(
    seq_len(B),
    function(b) {
      
      permuted_x_indices <- sample.int(
        n_x + n_y,
        size = n_x,
        replace = FALSE
      )
      
      permuted_x_totals <- colSums(
        pooled[
          permuted_x_indices, , drop = FALSE
        ]
      )
      
      permuted_y_totals <-
        pooled_totals - permuted_x_totals
      
      permuted_x_totals / n_x -
        permuted_y_totals / n_y
    },
    numeric(P)
  )
  
  # Calculate the global statistic for each permutation
  permutation_statistics <-
    dt * colSums(permutation_differences^2)
  
  stopifnot(
    identical(
      dim(permutation_differences),
      c(as.integer(P), as.integer(B))
    ),
    all(is.finite(permutation_differences)),
    all(is.finite(permutation_statistics)),
    all(permutation_statistics >= 0)
  )
  
  # Count equally or more extreme permutations
  extreme_permutations <- sum(
    permutation_statistics >=
      observed_statistic - 1e-10
  )
  
  # Calculate the global Monte Carlo p-value
  global_p_value <- (
    extreme_permutations + 1
  ) / (
    B + 1
  )
  
  # Calculate the unadjusted pointwise p-value function
  pointwise_p_values <- vapply(
    seq_len(P),
    function(k) {
      
      (
        1 + sum(
          abs(permutation_differences[k, ]) >=
            abs(observed_difference[k]) - 1e-10
        )
      ) / (B + 1)
    },
    numeric(1)
  )
  
  stopifnot(
    global_p_value > 0,
    global_p_value <= 1,
    all(pointwise_p_values > 0),
    all(pointwise_p_values <= 1)
  )
  
  list(
    mean_tou = mean_x,
    mean_std = mean_y,
    observed_difference = observed_difference,
    observed_statistic = observed_statistic,
    permutation_differences =
      permutation_differences,
    permutation_statistics =
      permutation_statistics,
    extreme_permutations =
      extreme_permutations,
    global_p_value = global_p_value,
    pointwise_p_values = pointwise_p_values,
    n_permutations = B,
    time_step = dt
  )
}

# ------------------------------------------------------------
# C. Define the discrete interval-wise testing procedure
# ------------------------------------------------------------
# For each contiguous interval, calculate a restricted
# squared L2 statistic and its permutation p-value.
#
# The corrected p-value at each temporal position is
# the maximum p-value over all tested intervals
# containing that position.
#
# Cumulative sums avoid repeatedly calculating
# the same squared differences.

baseline_functional_iwt <- function(
    permutation_result
) {
  
  observed_difference <-
    permutation_result$observed_difference
  
  permutation_differences <-
    permutation_result$permutation_differences
  
  dt <- permutation_result$time_step
  
  P <- length(observed_difference)
  
  B <- ncol(permutation_differences)
  
  # Calculate cumulative observed squared differences
  observed_cumulative <- c(
    0,
    cumsum(dt * observed_difference^2)
  )
  
  # Calculate cumulative permuted squared differences
  permutation_cumulative <- rbind(
    rep(0, B),
    apply(
      dt * permutation_differences^2,
      2,
      cumsum
    )
  )
  
  # Initialize the interval p-value matrix
  interval_p_values <- matrix(
    NA_real_,
    nrow = P,
    ncol = P
  )
  
  # Initialize the corrected p-value function
  corrected_p_values <- numeric(P)
  
  # Evaluate all contiguous intervals
  for (start in seq_len(P)) {
    
    for (end in seq.int(start, P)) {
      
      # Calculate the observed restricted statistic
      observed_interval_statistic <-
        observed_cumulative[end + 1L] -
        observed_cumulative[start]
      
      # Calculate the permuted restricted statistics
      permuted_interval_statistics <-
        permutation_cumulative[end + 1L, ] -
        permutation_cumulative[start, ]
      
      # Use a tolerance on the distance scale
      # to account for floating-point arithmetic
      interval_p_value <- (
        1 + sum(
          sqrt(pmax(
            permuted_interval_statistics, 0
          )) >=
            sqrt(max(
              observed_interval_statistic, 0
            )) - sqrt(dt) * 1e-10
        )
      ) / (B + 1)
      
      # Store the interval-specific p-value
      interval_p_values[start, end] <-
        interval_p_value
      
      # Update all positions contained in the interval
      current_positions <- seq.int(start, end)
      
      corrected_p_values[current_positions] <- pmax(
        corrected_p_values[current_positions],
        interval_p_value
      )
    }
  }
  
  # Calculate the number of tested intervals
  n_intervals <- sum(
    !is.na(interval_p_values)
  )
  
  # Verify the interval family and p-value range
  stopifnot(
    n_intervals == P * (P + 1) / 2,
    all(corrected_p_values > 0),
    all(corrected_p_values <= 1)
  )
  
  # Singleton intervals must reproduce the
  # unadjusted pointwise tests, up to numerical
  # precision in the cumulative sums
  singleton_p_values <- diag(interval_p_values)
  
  stopifnot(
    all(
      abs(
        singleton_p_values -
          permutation_result$pointwise_p_values
      ) <= 1 / (B + 1) + analysis_tolerance
    )
  )
  
  # Verify that adjustment does not decrease p-values
  stopifnot(
    all(
      corrected_p_values >=
        singleton_p_values
    )
  )
  
  # The full-domain interval reproduces the global test
  stopifnot(
    abs(
      interval_p_values[1, P] -
        permutation_result$global_p_value
    ) <= 1 / (B + 1) + analysis_tolerance
  )
  
  list(
    interval_p_values = interval_p_values,
    singleton_p_values = singleton_p_values,
    corrected_p_values = corrected_p_values,
    n_intervals = n_intervals,
    significant_positions = which(
      corrected_p_values <= alpha
    )
  )
}

# ------------------------------------------------------------
# D. Define the complete functional analysis
# ------------------------------------------------------------
# Combine global and local inference with
# interpretable functional effect sizes.

analyse_baseline_functional <- function(
    x,
    y,
    profile_type,
    seed
) {
  
  set.seed(seed)
  
  # Perform the functional permutation test
  permutation_result <-
    baseline_functional_permutation(x, y)
  
  # Perform discrete interval-wise testing
  iwt_result <- baseline_functional_iwt(
    permutation_result
  )
  
  difference <-
    permutation_result$observed_difference
  
  # Calculate functional effect sizes
  l2_distance <- sqrt(
    permutation_result$observed_statistic
  )
  
  rms_difference <- sqrt(
    mean(difference^2)
  )
  
  mean_absolute_difference <- mean(
    abs(difference)
  )
  
  maximum_absolute_difference <- max(
    abs(difference)
  )
  
  maximum_difference_index <- which.max(
    abs(difference)
  )
  
  total_difference <- sum(difference)
  
  # Construct the global summary
  global_summary <- data.frame(
    Profile = profile_type,
    N_Std = nrow(y),
    N_ToU = nrow(x),
    Squared_L2 =
      permutation_result$observed_statistic,
    L2_distance = l2_distance,
    RMS_difference = rms_difference,
    Mean_absolute_difference =
      mean_absolute_difference,
    Maximum_absolute_difference =
      maximum_absolute_difference,
    Maximum_difference_time =
      time_grid[maximum_difference_index],
    Total_difference = total_difference,
    Extreme_permutations =
      permutation_result$extreme_permutations,
    Global_p_value =
      permutation_result$global_p_value,
    Global_reject =
      permutation_result$global_p_value <= alpha,
    Tested_intervals =
      iwt_result$n_intervals,
    Unadjusted_significant_positions = sum(
      permutation_result$pointwise_p_values <= alpha
    ),
    IWT_significant_positions = sum(
      iwt_result$corrected_p_values <= alpha
    )
  )
  
  # Construct the local inference summary
  local_summary <- data.frame(
    Profile = profile_type,
    Time = time_grid,
    Mean_Std =
      permutation_result$mean_std,
    Mean_ToU =
      permutation_result$mean_tou,
    Mean_difference = difference,
    Pointwise_p_value =
      permutation_result$pointwise_p_values,
    IWT_p_value =
      iwt_result$corrected_p_values
  )
  
  local_summary$Pointwise_reject <-
    local_summary$Pointwise_p_value <= alpha
  
  local_summary$IWT_reject <-
    local_summary$IWT_p_value <= alpha
  
  list(
    global_summary = global_summary,
    local_summary = local_summary,
    permutation = permutation_result,
    iwt = iwt_result
  )
}

# ------------------------------------------------------------
# E. Run the baseline functional analyses
# ------------------------------------------------------------
# Absolute profiles represent consumption magnitude
# and timing.
#
# Normalised profiles represent relative consumption
# allocation independently of total daily magnitude.

baseline_functional_results <- list()

message(
  "Analysing absolute baseline consumption profiles..."
)

baseline_functional_results$Absolute <-
  analyse_baseline_functional(
    x = baseline_absolute_tou,
    y = baseline_absolute_std,
    profile_type = "Absolute",
    seed = inference_seed + 301L
  )

message(
  "Analysing normalised baseline consumption profiles..."
)

baseline_functional_results$Normalised <-
  analyse_baseline_functional(
    x = baseline_normalised_tou,
    y = baseline_normalised_std,
    profile_type = "Normalised",
    seed = inference_seed + 302L
  )

# Combine the global functional results
baseline_functional_global_summary <- do.call(
  rbind,
  lapply(
    baseline_functional_results,
    function(result) result$global_summary
  )
)

rownames(baseline_functional_global_summary) <- NULL

# Combine the local functional results
baseline_functional_local_summary <- do.call(
  rbind,
  lapply(
    baseline_functional_results,
    function(result) result$local_summary
  )
)

rownames(baseline_functional_local_summary) <- NULL

# Inspect the global results
print(baseline_functional_global_summary)

# Inspect the complete local inference results
print(baseline_functional_local_summary)

# ------------------------------------------------------------
# F. Identify significant temporal regions
# ------------------------------------------------------------
# Consecutive significant half-hourly positions
# are grouped into interpretable temporal regions.
#
# The end of each region corresponds to the end
# of its final half-hourly interval.

identify_functional_regions <- function(
    significant,
    grid = time_grid,
    dt = time_step
) {
  
  stopifnot(
    length(significant) == length(grid),
    !anyNA(significant)
  )
  
  if (!any(significant)) {
    
    return(
      data.frame(
        Start = numeric(0),
        End = numeric(0),
        Intervals = integer(0),
        Duration_hours = numeric(0)
      )
    )
  }
  
  # Identify consecutive runs
  runs <- rle(significant)
  
  run_ends <- cumsum(runs$lengths)
  
  run_starts <- run_ends -
    runs$lengths + 1L
  
  selected_runs <- which(runs$values)
  
  data.frame(
    Start = grid[
      run_starts[selected_runs]
    ],
    End = grid[
      run_ends[selected_runs]
    ] + dt,
    Intervals = runs$lengths[selected_runs],
    Duration_hours =
      runs$lengths[selected_runs] * dt
  )
}

# Extract the significant regions separately
# for each functional representation
baseline_functional_regions <- lapply(
  baseline_functional_results,
  function(result) {
    
    list(
      Pointwise = identify_functional_regions(
        result$local_summary$Pointwise_reject
      ),
      IWT = identify_functional_regions(
        result$local_summary$IWT_reject
      )
    )
  }
)

# Inspect the selected temporal regions
print(baseline_functional_regions)

# ------------------------------------------------------------
# G. Final validation of the functional analysis
# ------------------------------------------------------------
# Verify consistency between the scalar and
# functional representations of baseline consumption.

absolute_functional_difference <-
  baseline_functional_results$
  Absolute$global_summary$Total_difference

primary_scalar_difference <-
  baseline_scalar_summary$Mean_difference[
    baseline_scalar_summary$Outcome ==
      primary_scalar_outcome
  ]

# The sum of absolute half-hourly differences
# must reproduce the scalar daily mean difference
stopifnot(
  length(primary_scalar_difference) == 1L,
  abs(
    absolute_functional_difference -
      primary_scalar_difference
  ) < analysis_tolerance
)

# The normalised difference function must sum to zero
normalised_functional_difference <-
  baseline_functional_results$
  Normalised$global_summary$Total_difference

stopifnot(
  abs(normalised_functional_difference) <
    analysis_tolerance
)

# Verify the expected number of tested intervals
expected_functional_intervals <-
  length(time_grid) *
  (length(time_grid) + 1) / 2

stopifnot(
  all(
    baseline_functional_global_summary$
      Tested_intervals ==
      expected_functional_intervals
  )
)

# Verify consistency between global and local inference
for (result in baseline_functional_results) {
  
  local_p_values <-
    result$local_summary$IWT_p_value
  
  global_p_value <-
    result$global_summary$Global_p_value
  
  stopifnot(
    all(
      local_p_values >=
        global_p_value -
        1 / (n_permutations + 1) -
        analysis_tolerance
    ),
    all(
      local_p_values >=
        result$local_summary$Pointwise_p_value -
        1 / (n_permutations + 1) -
        analysis_tolerance
    )
  )
  
  # A non-significant global test should not
  # produce significant IWT positions
  if (global_p_value > alpha) {
    
    stopifnot(
      !any(result$local_summary$IWT_reject)
    )
  }
}

# Verify the functional sample sizes
stopifnot(
  all(
    baseline_functional_global_summary$N_Std ==
      baseline_functional_availability$N_Std
  ),
  all(
    baseline_functional_global_summary$N_ToU ==
      baseline_functional_availability$N_ToU
  )
)

# Inspect scalar-functional consistency
print(
  data.frame(
    Scalar_mean_difference =
      primary_scalar_difference,
    Absolute_functional_difference =
      absolute_functional_difference,
    Normalised_functional_difference =
      normalised_functional_difference
  )
)

# Inspect the final global functional results
print(baseline_functional_global_summary)

message(
  "Baseline functional comparability analysis completed successfully."
)

# ------------------------------------------------------------
# H. Graphical representation of functional inference
# ------------------------------------------------------------
# Display group mean functions, mean differences
# and local permutation p-values.
#
# Shaded regions identify half-hourly intervals
# declared significant by interval-wise testing.

plot_baseline_functional_inference <- function(
    result,
    profile_type,
    output_file
) {
  
  local_results <- result$local_summary
  
  significant_regions <- identify_functional_regions(
    local_results$IWT_reject
  )
  
  profile_unit <- if (profile_type == "Absolute") {
    "Consumption (kWh / half-hour)"
  } else {
    "Daily consumption share (%)"
  }
  
  difference_unit <- if (profile_type == "Absolute") {
    "Difference (kWh / half-hour)"
  } else {
    "Difference (percentage points)"
  }
  
  time_ticks <- seq(0, 24, by = 3)
  
  time_labels <- sprintf(
    "%02d:00",
    time_ticks
  )
  
  # Open the graphical device
  png(
    filename = output_file,
    width = 2400,
    height = 2700,
    res = 300
  )
  
  old_par <- par(no.readonly = TRUE)
  
  on.exit({
    par(old_par)
    dev.off()
  })
  
  par(
    mfrow = c(3, 1),
    mar = c(4, 5, 3, 2),
    oma = c(0, 0, 3, 0)
  )
  
  # Panel 1: Group mean functions
  plot(
    local_results$Time,
    local_results$Mean_Std,
    type = "n",
    xlim = c(0, 24),
    ylim = range(
      local_results$Mean_Std,
      local_results$Mean_ToU
    ),
    xaxt = "n",
    xlab = "Time of day",
    ylab = profile_unit,
    main = "Group mean functions"
  )
  
  axis(
    1,
    at = time_ticks,
    labels = time_labels
  )
  
  grid()
  
  lines(
    local_results$Time,
    local_results$Mean_Std,
    col = tariff_colours["Std"],
    lwd = 2.5
  )
  
  lines(
    local_results$Time,
    local_results$Mean_ToU,
    col = tariff_colours["ToU"],
    lwd = 2.5
  )
  
  legend(
    "topleft",
    legend = c("Standard", "Future ToU"),
    col = tariff_colours[c("Std", "ToU")],
    lwd = 2.5,
    bty = "n"
  )
  
  # Panel 2: Mean difference function
  plot(
    local_results$Time,
    local_results$Mean_difference,
    type = "n",
    xlim = c(0, 24),
    ylim = range(
      0,
      local_results$Mean_difference
    ),
    xaxt = "n",
    xlab = "Time of day",
    ylab = difference_unit,
    main = "Mean difference: ToU - Std"
  )
  
  axis(
    1,
    at = time_ticks,
    labels = time_labels
  )
  
  grid()
  
  # Highlight IWT-significant temporal regions
  if (nrow(significant_regions) > 0) {
    
    for (i in seq_len(nrow(significant_regions))) {
      
      rect(
        xleft = significant_regions$Start[i],
        ybottom = par("usr")[3],
        xright = significant_regions$End[i],
        ytop = par("usr")[4],
        col = adjustcolor(
          tariff_colours["ToU"],
          alpha.f = 0.15
        ),
        border = NA
      )
    }
  }
  
  abline(
    h = 0,
    lty = 2,
    col = "grey40"
  )
  
  lines(
    local_results$Time,
    local_results$Mean_difference,
    col = tariff_colours["ToU"],
    lwd = 2.5
  )
  
  legend(
    "bottomright",
    legend = "IWT-significant region",
    fill = adjustcolor(
      tariff_colours["ToU"],
      alpha.f = 0.15
    ),
    border = NA,
    bty = "n"
  )
  
  # Panel 3: Local p-value functions
  plot(
    local_results$Time,
    local_results$Pointwise_p_value,
    type = "n",
    xlim = c(0, 24),
    ylim = c(0, 1),
    xaxt = "n",
    xlab = "Time of day",
    ylab = "Permutation p-value",
    main = "Local functional inference"
  )
  
  axis(
    1,
    at = time_ticks,
    labels = time_labels
  )
  
  grid()
  
  lines(
    local_results$Time,
    local_results$Pointwise_p_value,
    col = "grey50",
    lwd = 2,
    lty = 2
  )
  
  lines(
    local_results$Time,
    local_results$IWT_p_value,
    col = tariff_colours["ToU"],
    lwd = 2.5
  )
  
  abline(
    h = alpha,
    col = "grey25",
    lty = 3,
    lwd = 1.5
  )
  
  legend(
    "topright",
    legend = c(
      "Unadjusted pointwise",
      "IWT-adjusted",
      "Significance threshold"
    ),
    col = c(
      "grey50",
      tariff_colours["ToU"],
      "grey25"
    ),
    lty = c(2, 1, 3),
    lwd = c(2, 2.5, 1.5),
    bty = "n",
    cex = 0.8
  )
  
  # Add the overall figure title
  mtext(
    paste0(
      "Baseline functional comparability: ",
      profile_type,
      " profiles (2012)"
    ),
    outer = TRUE,
    font = 2,
    cex = 1.1
  )
}


# Generate the absolute inference figure
baseline_absolute_figure <- file.path(
  baseline_figures_dir,
  "baseline_absolute_functional_inference.png"
)

plot_baseline_functional_inference(
  result = baseline_functional_results$Absolute,
  profile_type = "Absolute",
  output_file = baseline_absolute_figure
)


# Generate the normalised inference figure
baseline_normalised_figure <- file.path(
  baseline_figures_dir,
  "baseline_normalised_functional_inference.png"
)

plot_baseline_functional_inference(
  result = baseline_functional_results$Normalised,
  profile_type = "Normalised",
  output_file = baseline_normalised_figure
)


# Verify graphical output
baseline_functional_figure_files <- c(
  baseline_absolute_figure,
  baseline_normalised_figure
)

stopifnot(
  all(file.exists(
    baseline_functional_figure_files
  )),
  all(file.info(
    baseline_functional_figure_files
  )$size > 0)
)

print(
  file.info(
    baseline_functional_figure_files
  )[, "size", drop = FALSE]
)

message(
  "Baseline functional inference figures saved successfully."
)

# Findings:
# All baseline functional analyses are successfully completed.
# Absolute profiles include 3,930 households, whereas normalised
# profiles include 3,929 households due to one undefined
# baseline consumption shape in the standard tariff group.
#
# The global functional permutation test rejects the null
# hypothesis of equality in distribution for both absolute
# profiles (p = 0.0154) and normalised profiles (p = 0.0003).
#
# These results indicate that baseline differences between
# tariff groups concern both consumption magnitude and
# relative temporal allocation.
#
# Future dynamic tariff households exhibit lower mean
# absolute consumption across all 48 half-hourly intervals.
# The largest absolute difference occurs at 00:30 and
# corresponds to -0.0408 kWh per half-hour.
#
# For absolute profiles, 15 half-hourly intervals are
# significant before multiplicity adjustment, whereas only
# four remain significant after interval-wise testing,
# corresponding to the period from 00:00 to 02:00.
#
# For normalised profiles, 20 half-hourly intervals are
# significant before adjustment and 11 remain significant
# after interval-wise testing.
#
# Future dynamic tariff households allocate a significantly
# lower share of their daily consumption between 00:30 and
# 05:00 and a significantly higher share between 22:00
# and 23:00, according to interval-wise inference.
#
# The apparent differences in normalised consumption shares
# between 17:30 and 19:00 do not remain significant after
# interval-wise adjustment.
#
# The sum of the absolute mean difference function reproduces
# the scalar mean daily consumption difference of
# -0.5789 kWh/day, confirming scalar-functional consistency.
#
# The normalised mean difference function sums to zero,
# consistently with the daily consumption share constraint.
#
# Baseline functional differences further motivate the
# Functional Difference-in-Differences approach rather than
# a direct comparison of post-intervention consumption curves.
#
# These differences are observed before the intervention
# and must not be interpreted as dynamic tariff effects.
#
# Baseline functional imbalance does not establish a
# violation of the parallel trends assumption.
#
# Inference remains conditional on the eligible analytical
# sample, the nominal temporal grid and the exchangeability
# assumptions underlying the permutation procedures.

# ============================================================
# 4. TEMPORAL CHANGE IN THE CONTROL GROUP
# ============================================================
# Research question:
# Did households remaining on the standard tariff
# experience a significant change in electricity
# consumption between 2012 and 2013?
#
# Course references:
# - Sign test.
# - Wilcoxon signed-rank test.
# - Bootstrap inference and confidence intervals.
# - Lab 03, Tasks 1-3.
# - Lab 06, Task 3 and Extension A.
#
# Statistical design:
# The same households are observed in both years.
# The paired problem is reduced to a one-sample
# problem using household-level differences.
#
# Change definition:
# D_i = Y_i,2013 - Y_i,2012.
#
# Inferential strategy:
# - Exact conditional binomial sign test.
# - Wilcoxon signed-rank test.
# - Paired bootstrap confidence intervals.
# - Descriptive and rank-based effect sizes.
#
# The sign test assesses the direction of change.
# The signed-rank test additionally incorporates
# the ranks of absolute differences.
#
# The paired bootstrap estimates uncertainty
# around the mean temporal change, which is the
# quantity entering the Difference-in-Differences.
#
# Temporal changes in the control group must not
# be interpreted as causal effects of the year.


# ------------------------------------------------------------
# A. Verify paired scalar data availability
# ------------------------------------------------------------
control_baseline_columns <- paste0(
  scalar_outcomes,
  "_",
  baseline_year
)

control_intervention_columns <- paste0(
  scalar_outcomes,
  "_",
  intervention_year
)

control_change_columns <- paste0(
  scalar_outcomes,
  "_change"
)

# Verify the required scalar columns
stopifnot(
  all(
    c(
      control_baseline_columns,
      control_intervention_columns,
      control_change_columns
    ) %in% names(paired_scalar_outcomes)
  ),
  identical(
    paired_scalar_outcomes$LCLid,
    analysis_ids
  )
)

# Extract the control group
control_scalar_data <- paired_scalar_outcomes[
  std_indices, , drop = FALSE
]

stopifnot(
  nrow(control_scalar_data) == length(std_indices),
  all(control_scalar_data$stdorToU == "Std"),
  !anyDuplicated(control_scalar_data$LCLid)
)

# Determine the availability of valid paired observations
control_scalar_availability <- do.call(
  rbind,
  lapply(
    scalar_outcomes,
    function(outcome) {
      
      before <- control_scalar_data[[
        paste0(outcome, "_", baseline_year)
      ]]
      
      after <- control_scalar_data[[
        paste0(outcome, "_", intervention_year)
      ]]
      
      difference <- control_scalar_data[[
        paste0(outcome, "_change")
      ]]
      
      valid <- is.finite(before) &
        is.finite(after) &
        is.finite(difference)
      
      # Verify the paired change definition
      stopifnot(
        all(
          abs(
            difference[valid] -
              (after[valid] - before[valid])
          ) < analysis_tolerance
        )
      )
      
      data.frame(
        Outcome = outcome,
        N_total = length(difference),
        N_valid = sum(valid),
        N_missing = sum(!valid)
      )
    }
  )
)

rownames(control_scalar_availability) <- NULL

print(control_scalar_availability)

# Verify complete availability of the primary outcome
stopifnot(
  control_scalar_availability$N_missing[
    control_scalar_availability$Outcome ==
      primary_scalar_outcome
  ] == 0
)

# ------------------------------------------------------------
# B. Define the paired sign test
# ------------------------------------------------------------
# The exact binomial test is conditional on the
# number of non-zero differences.
#
# Zero differences are retained for descriptive
# purposes but excluded from the sign statistic.

control_sign_test <- function(d) {
  
  stopifnot(
    length(d) > 0,
    all(is.finite(d))
  )
  
  n <- length(d)
  
  # Count the direction of individual changes
  n_positive <- sum(d > 0)
  n_negative <- sum(d < 0)
  n_zero <- sum(d == 0)
  
  n_nonzero <- n_positive + n_negative
  
  stopifnot(
    n_positive + n_negative + n_zero == n
  )
  
  # Handle the degenerate all-zero case
  if (n_nonzero == 0) {
    
    return(
      list(
        n_positive = n_positive,
        n_negative = n_negative,
        n_zero = n_zero,
        n_nonzero = n_nonzero,
        statistic = 0,
        p_value = 1,
        proportion_reducing = 0,
        proportion_increasing = 0,
        proportion_unchanged = 1,
        conditional_reduction_probability = NA_real_
      )
    )
  }
  
  # Observed sign statistic
  W <- n_positive
  
  # Exact two-sided binomial p-value
  sign_result <- binom.test(
    x = W,
    n = n_nonzero,
    p = 0.5,
    alternative = "two.sided"
  )
  
  # Reproduce the lecture's two-sided calculation
  W_max <- max(
    n_positive,
    n_negative
  )
  
  manual_p_value <- min(
    1,
    2 * pbinom(
      W_max - 1,
      size = n_nonzero,
      prob = 0.5,
      lower.tail = FALSE
    )
  )
  
  # Verify consistency with the R implementation
  stopifnot(
    isTRUE(
      all.equal(
        manual_p_value,
        sign_result$p.value,
        tolerance = 1e-8
      )
    )
  )
  
  list(
    n_positive = n_positive,
    n_negative = n_negative,
    n_zero = n_zero,
    n_nonzero = n_nonzero,
    statistic = W,
    p_value = sign_result$p.value,
    proportion_reducing = n_negative / n,
    proportion_increasing = n_positive / n,
    proportion_unchanged = n_zero / n,
    conditional_reduction_probability =
      n_negative / n_nonzero
  )
}

# ------------------------------------------------------------
# C. Define the Wilcoxon signed-rank test
# ------------------------------------------------------------
# Zero differences are excluded.
# Average ranks are assigned to tied absolute differences.
#
# Both the signed statistic used in the lecture and
# the positive-rank statistic returned by R are computed.
#
# The asymptotic implementation is used because of
# the large sample size.

control_signed_rank_test <- function(d) {
  
  stopifnot(
    length(d) > 0,
    all(is.finite(d))
  )
  
  # Remove zero differences
  nonzero_d <- d[d != 0]
  
  m <- length(nonzero_d)
  
  # Handle the degenerate all-zero case
  if (m == 0) {
    
    return(
      list(
        n_nonzero = 0L,
        W_plus = 0,
        W_minus = 0,
        W_signed = 0,
        p_value = 1,
        rank_biserial = NA_real_
      )
    )
  }
  
  # Rank absolute differences
  absolute_ranks <- rank(
    abs(nonzero_d),
    ties.method = "average"
  )
  
  # Calculate positive and negative rank sums
  W_plus <- sum(
    absolute_ranks[nonzero_d > 0]
  )
  
  W_minus <- sum(
    absolute_ranks[nonzero_d < 0]
  )
  
  # Calculate the signed statistic
  W_signed <- W_plus - W_minus
  
  total_rank_sum <- m * (m + 1) / 2
  
  stopifnot(
    abs(
      W_plus + W_minus -
        total_rank_sum
    ) < analysis_tolerance
  )
  
  # Perform the one-sample signed-rank test
  signed_rank_result <- wilcox.test(
    nonzero_d,
    mu = 0,
    alternative = "two.sided",
    exact = FALSE,
    correct = TRUE
  )
  
  # Verify the statistic returned by R
  stopifnot(
    abs(
      as.numeric(signed_rank_result$statistic) -
        W_plus
    ) < analysis_tolerance
  )
  
  # Calculate the paired rank-biserial effect size
  rank_biserial <- W_signed / total_rank_sum
  
  stopifnot(
    is.finite(signed_rank_result$p.value),
    abs(rank_biserial) <= 1 + analysis_tolerance
  )
  
  list(
    n_nonzero = m,
    W_plus = W_plus,
    W_minus = W_minus,
    W_signed = W_signed,
    p_value = signed_rank_result$p.value,
    rank_biserial = rank_biserial
  )
}

# ------------------------------------------------------------
# D. Define the paired bootstrap procedure
# ------------------------------------------------------------
# Household-level differences are resampled with
# replacement to preserve the original pairing.
#
# Percentile intervals are used for consistency
# with the baseline scalar analysis.

control_paired_bootstrap <- function(
    d,
    B = n_bootstrap
) {
  
  stopifnot(
    length(d) > 1,
    all(is.finite(d)),
    B > 1
  )
  
  n <- length(d)
  
  observed_mean <- mean(d)
  
  # Generate bootstrap mean changes
  bootstrap_means <- replicate(
    B,
    {
      bootstrap_indices <- sample.int(
        n,
        size = n,
        replace = TRUE
      )
      
      mean(d[bootstrap_indices])
    }
  )
  
  # Estimate bootstrap standard error
  bootstrap_se <- sd(bootstrap_means)
  
  # Estimate bootstrap bias
  bootstrap_bias <- mean(
    bootstrap_means
  ) - observed_mean
  
  # Construct the percentile confidence interval
  confidence_interval <- quantile(
    bootstrap_means,
    probs = c(
      alpha / 2,
      1 - alpha / 2
    ),
    names = FALSE
  )
  
  stopifnot(
    all(is.finite(bootstrap_means)),
    is.finite(bootstrap_se),
    bootstrap_se >= 0,
    confidence_interval[1] <=
      confidence_interval[2]
  )
  
  list(
    observed_mean = observed_mean,
    bootstrap_means = bootstrap_means,
    bootstrap_se = bootstrap_se,
    bootstrap_bias = bootstrap_bias,
    lower = confidence_interval[1],
    upper = confidence_interval[2]
  )
}

# ------------------------------------------------------------
# E. Define descriptive symmetry diagnostics
# ------------------------------------------------------------
# Moment-based and quartile-based skewness measures
# are used to describe asymmetry.
#
# These diagnostics do not establish the validity
# of the signed-rank symmetry assumption.

control_symmetry_diagnostics <- function(d) {
  
  stopifnot(
    length(d) > 1,
    all(is.finite(d))
  )
  
  centred_d <- d - mean(d)
  
  second_moment <- mean(
    centred_d^2
  )
  
  third_moment <- mean(
    centred_d^3
  )
  
  # Moment-based skewness
  moment_skewness <- if (second_moment > 0) {
    
    third_moment / second_moment^(3 / 2)
    
  } else {
    
    NA_real_
  }
  
  # Calculate sample quartiles
  quartiles <- quantile(
    d,
    probs = c(0.25, 0.50, 0.75),
    names = FALSE
  )
  
  q1 <- quartiles[1]
  q2 <- quartiles[2]
  q3 <- quartiles[3]
  
  # Quartile-based skewness
  bowley_skewness <- if (q3 > q1) {
    
    (q3 + q1 - 2 * q2) / (q3 - q1)
    
  } else {
    
    NA_real_
  }
  
  list(
    Q1 = q1,
    Median = q2,
    Q3 = q3,
    Moment_skewness = moment_skewness,
    Bowley_skewness = bowley_skewness
  )
}

# ------------------------------------------------------------
# F. Define the complete paired scalar analysis
# ------------------------------------------------------------
# Combine descriptive statistics, paired tests,
# bootstrap inference and symmetry diagnostics.

analyse_control_scalar <- function(
    outcome,
    outcome_index
) {
  
  # Extract the paired observations
  before <- control_scalar_data[[
    paste0(outcome, "_", baseline_year)
  ]]
  
  after <- control_scalar_data[[
    paste0(outcome, "_", intervention_year)
  ]]
  
  d <- control_scalar_data[[
    paste0(outcome, "_change")
  ]]
  
  # Retain valid pairs for the selected outcome
  valid <- is.finite(before) &
    is.finite(after) &
    is.finite(d)
  
  before <- before[valid]
  after <- after[valid]
  d <- d[valid]
  
  stopifnot(
    length(d) > 1,
    length(before) == length(after),
    length(after) == length(d),
    all(
      abs(d - (after - before)) <
        analysis_tolerance
    )
  )
  
  # Calculate descriptive statistics
  mean_before <- mean(before)
  mean_after <- mean(after)
  
  mean_change <- mean(d)
  median_change <- median(d)
  
  sd_change <- sd(d)
  iqr_change <- IQR(d)
  
  # Relative change in the group mean
  relative_mean_change <- if (
    mean_before > 0 &&
    outcome != "mean_peak_to_total_ratio"
  ) {
    
    100 * mean_change / mean_before
    
  } else {
    
    NA_real_
  }
  
  # Perform the exact sign test
  sign_result <- control_sign_test(d)
  
  # Perform the signed-rank test
  signed_rank_result <-
    control_signed_rank_test(d)
  
  # Perform paired bootstrap inference
  set.seed(
    inference_seed + 400L + outcome_index
  )
  
  bootstrap_result <-
    control_paired_bootstrap(d)
  
  # Calculate descriptive symmetry diagnostics
  symmetry_result <-
    control_symmetry_diagnostics(d)
  
  # Identify the role of the outcome
  outcome_role <- if (
    outcome == primary_scalar_outcome
  ) {
    
    "Primary"
    
  } else {
    
    "Secondary"
  }
  
  # Construct the complete outcome summary
  outcome_summary <- data.frame(
    Outcome = outcome,
    Role = outcome_role,
    N_pairs = length(d),
    
    Mean_2012 = mean_before,
    Mean_2013 = mean_after,
    
    Median_2012 = median(before),
    Median_2013 = median(after),
    
    Mean_change = mean_change,
    Median_change = median_change,
    SD_change = sd_change,
    IQR_change = iqr_change,
    
    Relative_mean_change_pct =
      relative_mean_change,
    
    N_reducing = sign_result$n_negative,
    N_increasing = sign_result$n_positive,
    N_unchanged = sign_result$n_zero,
    
    Percentage_reducing =
      100 * sign_result$proportion_reducing,
    
    Percentage_increasing =
      100 * sign_result$proportion_increasing,
    
    Percentage_unchanged =
      100 * sign_result$proportion_unchanged,
    
    Conditional_reduction_probability =
      sign_result$conditional_reduction_probability,
    
    Sign_statistic = sign_result$statistic,
    Sign_p_value = sign_result$p_value,
    
    W_plus = signed_rank_result$W_plus,
    W_minus = signed_rank_result$W_minus,
    W_signed = signed_rank_result$W_signed,
    
    Signed_rank_p_value =
      signed_rank_result$p_value,
    
    Rank_biserial =
      signed_rank_result$rank_biserial,
    
    Bootstrap_SE =
      bootstrap_result$bootstrap_se,
    
    Bootstrap_bias =
      bootstrap_result$bootstrap_bias,
    
    CI_lower = bootstrap_result$lower,
    CI_upper = bootstrap_result$upper,
    
    Moment_skewness =
      symmetry_result$Moment_skewness,
    
    Bowley_skewness =
      symmetry_result$Bowley_skewness
  )
  
  list(
    summary = outcome_summary,
    differences = d,
    sign = sign_result,
    signed_rank = signed_rank_result,
    bootstrap = bootstrap_result,
    symmetry = symmetry_result
  )
}

# ------------------------------------------------------------
# G. Run the paired scalar analyses
# ------------------------------------------------------------
control_scalar_results <- setNames(
  vector(
    "list",
    length(scalar_outcomes)
  ),
  scalar_outcomes
)

for (i in seq_along(scalar_outcomes)) {
  
  outcome <- scalar_outcomes[i]
  
  message(
    "Analysing control group change: ",
    outcome
  )
  
  control_scalar_results[[outcome]] <-
    analyse_control_scalar(
      outcome = outcome,
      outcome_index = i
    )
}

# Combine the individual outcome summaries
control_scalar_summary <- do.call(
  rbind,
  lapply(
    control_scalar_results,
    function(result) result$summary
  )
)

rownames(control_scalar_summary) <- NULL

# Verify the outcome order and sample availability
stopifnot(
  identical(
    control_scalar_summary$Outcome,
    scalar_outcomes
  ),
  all(
    control_scalar_summary$N_pairs ==
      control_scalar_availability$N_valid
  )
)

print(control_scalar_summary)

# ------------------------------------------------------------
# H. Adjust secondary outcome p-values
# ------------------------------------------------------------
control_primary_index <- which(
  control_scalar_summary$Outcome ==
    primary_scalar_outcome
)

control_secondary_indices <- which(
  control_scalar_summary$Outcome %in%
    secondary_scalar_outcomes
)

stopifnot(
  length(control_primary_index) == 1L,
  length(control_secondary_indices) ==
    length(secondary_scalar_outcomes)
)

# Initialize adjusted p-values
control_scalar_summary$Sign_adjusted_p <-
  control_scalar_summary$Sign_p_value

control_scalar_summary$Signed_rank_adjusted_p <-
  control_scalar_summary$Signed_rank_p_value

# Adjust secondary sign tests
control_scalar_summary$Sign_adjusted_p[
  control_secondary_indices
] <- p.adjust(
  control_scalar_summary$Sign_p_value[
    control_secondary_indices
  ],
  method = "holm"
)

# Adjust secondary signed-rank tests
control_scalar_summary$Signed_rank_adjusted_p[
  control_secondary_indices
] <- p.adjust(
  control_scalar_summary$Signed_rank_p_value[
    control_secondary_indices
  ],
  method = "holm"
)

# Determine test decisions
control_scalar_summary$Sign_reject <-
  control_scalar_summary$Sign_adjusted_p <= alpha

control_scalar_summary$Signed_rank_reject <-
  control_scalar_summary$
  Signed_rank_adjusted_p <= alpha

# Identify marginal confidence intervals
# excluding zero
control_scalar_summary$CI_excludes_zero <-
  control_scalar_summary$CI_lower > 0 |
  control_scalar_summary$CI_upper < 0

# ------------------------------------------------------------
# I. Construct interpretable result tables
# ------------------------------------------------------------

# Descriptive temporal changes
control_scalar_descriptive_summary <-
  control_scalar_summary[, c(
    "Outcome",
    "Role",
    "N_pairs",
    "Mean_2012",
    "Mean_2013",
    "Mean_change",
    "Median_change",
    "SD_change",
    "IQR_change",
    "Relative_mean_change_pct"
  )]

print(control_scalar_descriptive_summary)


# Direction of household-level changes
control_scalar_direction_summary <-
  control_scalar_summary[, c(
    "Outcome",
    "N_reducing",
    "N_increasing",
    "N_unchanged",
    "Percentage_reducing",
    "Percentage_increasing",
    "Percentage_unchanged",
    "Conditional_reduction_probability"
  )]

print(control_scalar_direction_summary)


# Nonparametric test results
control_scalar_test_summary <-
  control_scalar_summary[, c(
    "Outcome",
    "Sign_statistic",
    "Sign_p_value",
    "Sign_adjusted_p",
    "Sign_reject",
    "W_signed",
    "Signed_rank_p_value",
    "Signed_rank_adjusted_p",
    "Signed_rank_reject"
  )]

print(control_scalar_test_summary)


# Effect sizes and bootstrap uncertainty
control_scalar_effect_summary <-
  control_scalar_summary[, c(
    "Outcome",
    "Mean_change",
    "Median_change",
    "Rank_biserial",
    "Bootstrap_SE",
    "Bootstrap_bias",
    "CI_lower",
    "CI_upper",
    "CI_excludes_zero",
    "Moment_skewness",
    "Bowley_skewness"
  )]

print(control_scalar_effect_summary)

# ------------------------------------------------------------
# J. Final validation of the paired scalar analysis
# ------------------------------------------------------------

# Verify the direction counts
stopifnot(
  all(
    control_scalar_summary$N_reducing +
      control_scalar_summary$N_increasing +
      control_scalar_summary$N_unchanged ==
      control_scalar_summary$N_pairs
  )
)

# Verify the direction percentages
stopifnot(
  all(
    abs(
      control_scalar_summary$Percentage_reducing +
        control_scalar_summary$Percentage_increasing +
        control_scalar_summary$Percentage_unchanged -
        100
    ) < analysis_tolerance
  )
)

# Verify the paired mean identity
stopifnot(
  all(
    abs(
      control_scalar_summary$Mean_change -
        (
          control_scalar_summary$Mean_2013 -
            control_scalar_summary$Mean_2012
        )
    ) < analysis_tolerance
  )
)

# Verify rank-biserial effect sizes
valid_rank_biserial <- is.finite(
  control_scalar_summary$Rank_biserial
)

stopifnot(
  all(
    abs(
      control_scalar_summary$Rank_biserial[
        valid_rank_biserial
      ]
    ) <= 1 + analysis_tolerance
  )
)

# Verify confidence interval ordering
stopifnot(
  all(
    control_scalar_summary$CI_lower <=
      control_scalar_summary$CI_upper
  )
)

# Verify p-value adjustment
stopifnot(
  all(
    control_scalar_summary$Sign_adjusted_p >=
      control_scalar_summary$Sign_p_value
  ),
  all(
    control_scalar_summary$Signed_rank_adjusted_p >=
      control_scalar_summary$Signed_rank_p_value
  )
)

# Verify that the primary outcome remains unadjusted
stopifnot(
  control_scalar_summary$Sign_adjusted_p[
    control_primary_index
  ] ==
    control_scalar_summary$Sign_p_value[
      control_primary_index
    ],
  
  control_scalar_summary$Signed_rank_adjusted_p[
    control_primary_index
  ] ==
    control_scalar_summary$Signed_rank_p_value[
      control_primary_index
    ]
)

# Verify consistency with the absolute functional changes
control_functional_daily_changes <- rowSums(
  paired_curves$absolute_changes[
    std_indices, , drop = FALSE
  ]
)

control_primary_scalar_changes <-
  control_scalar_data[[primary_change_column]]

stopifnot(
  all(
    abs(
      control_functional_daily_changes -
        control_primary_scalar_changes
    ) < analysis_tolerance
  )
)

# Inspect the primary outcome
control_primary_summary <- control_scalar_summary[
  control_primary_index, , drop = FALSE
]

print(control_primary_summary)

# Inspect the primary mean temporal change
print(
  data.frame(
    Scalar_mean_change = mean(
      control_primary_scalar_changes
    ),
    Functional_mean_change = mean(
      control_functional_daily_changes
    )
  )
)

message(
  "Control group temporal change analysis completed successfully."
)

# ------------------------------------------------------------
# K. Graphical representation of paired scalar inference
# ------------------------------------------------------------

# Define readable outcome labels
control_outcome_labels <- c(
  mean_daily_consumption = "Mean daily consumption",
  median_daily_consumption = "Median daily consumption",
  sd_daily_consumption = "SD daily consumption",
  iqr_daily_consumption = "IQR daily consumption",
  mean_daily_peak = "Mean daily peak",
  mean_peak_to_total_ratio = "Peak-to-total ratio",
  evening_peak_energy = "Evening peak energy"
)


# ------------------------------------------------------------
# K.1. Direction of household-level changes
# ------------------------------------------------------------

control_direction_figure <- file.path(
  baseline_figures_dir,
  "control_scalar_change_direction.png"
)

# Order outcomes by the percentage of reductions
direction_order <- order(
  control_scalar_summary$Percentage_reducing
)

direction_matrix <- rbind(
  Reducing = control_scalar_summary$
    Percentage_reducing[direction_order],
  
  Unchanged = control_scalar_summary$
    Percentage_unchanged[direction_order],
  
  Increasing = control_scalar_summary$
    Percentage_increasing[direction_order]
)

png(
  control_direction_figure,
  width = 2400,
  height = 1500,
  res = 250
)

par(mar = c(5, 12, 4, 2))

direction_positions <- barplot(
  direction_matrix,
  horiz = TRUE,
  beside = FALSE,
  names.arg = control_outcome_labels[
    control_scalar_summary$Outcome[direction_order]
  ],
  col = c(
    tariff_colours["Std"],
    "grey80",
    "grey45"
  ),
  border = NA,
  las = 1,
  xlim = c(0, 100),
  xlab = "Percentage of households",
  main = "Direction of temporal changes: standard tariff"
)

# Add the equal-probability benchmark
abline(
  v = 50,
  lty = 2,
  lwd = 2,
  col = "grey25"
)

# Display the percentage of households reducing each outcome
text(
  x = direction_matrix["Reducing", ] / 2,
  y = direction_positions,
  labels = sprintf(
    "%.1f%%",
    direction_matrix["Reducing", ]
  ),
  cex = 0.9
)

legend(
  "bottomright",
  legend = c(
    "Reducing",
    "Unchanged",
    "Increasing"
  ),
  fill = c(
    tariff_colours["Std"],
    "grey80",
    "grey45"
  ),
  border = NA,
  bty = "n",
  cex = 0.8
)

dev.off()

# ------------------------------------------------------------
# K.2. Relative mean changes and bootstrap intervals
# ------------------------------------------------------------
# Resample paired baseline values and differences jointly.
# This accounts for uncertainty in both the numerator
# and denominator of the relative mean change.

control_relative_outcomes <- setdiff(
  scalar_outcomes,
  "mean_peak_to_total_ratio"
)

control_relative_summary <- do.call(
  rbind,
  lapply(
    seq_along(control_relative_outcomes),
    function(i) {
      
      outcome <- control_relative_outcomes[i]
      
      before <- control_scalar_data[[
        paste0(outcome, "_", baseline_year)
      ]]
      
      d <- control_scalar_data[[
        paste0(outcome, "_change")
      ]]
      
      valid <- is.finite(before) &
        is.finite(d)
      
      before <- before[valid]
      d <- d[valid]
      
      n <- length(d)
      
      stopifnot(
        n > 1,
        mean(before) > 0
      )
      
      observed_relative_change <-
        100 * mean(d) / mean(before)
      
      set.seed(
        inference_seed + 500L + i
      )
      
      bootstrap_relative_changes <- replicate(
        n_bootstrap,
        {
          indices <- sample.int(
            n,
            size = n,
            replace = TRUE
          )
          
          bootstrap_baseline <- mean(
            before[indices]
          )
          
          if (bootstrap_baseline > 0) {
            
            100 * mean(d[indices]) /
              bootstrap_baseline
            
          } else {
            
            NA_real_
          }
        }
      )
      
      stopifnot(
        all(is.finite(
          bootstrap_relative_changes
        ))
      )
      
      ci <- quantile(
        bootstrap_relative_changes,
        probs = c(
          alpha / 2,
          1 - alpha / 2
        ),
        names = FALSE
      )
      
      data.frame(
        Outcome = outcome,
        Relative_change = observed_relative_change,
        CI_lower = ci[1],
        CI_upper = ci[2]
      )
    }
  )
)

rownames(control_relative_summary) <- NULL

print(control_relative_summary)


# Verify consistency with the original relative estimates
relative_match <- match(
  control_relative_summary$Outcome,
  control_scalar_summary$Outcome
)

stopifnot(
  all(
    abs(
      control_relative_summary$Relative_change -
        control_scalar_summary$
        Relative_mean_change_pct[relative_match]
    ) < analysis_tolerance
  )
)


# Order outcomes by relative change
relative_plot_data <- control_relative_summary[
  order(
    control_relative_summary$Relative_change,
    decreasing = TRUE
  ),
]

relative_positions <- seq_len(
  nrow(relative_plot_data)
)

control_relative_figure <- file.path(
  baseline_figures_dir,
  "control_relative_mean_changes.png"
)

png(
  control_relative_figure,
  width = 2400,
  height = 1500,
  res = 250
)

par(mar = c(5, 12, 4, 2))

plot(
  relative_plot_data$Relative_change,
  relative_positions,
  type = "n",
  xlim = range(
    0,
    relative_plot_data$CI_lower,
    relative_plot_data$CI_upper
  ),
  ylim = c(
    0.5,
    nrow(relative_plot_data) + 0.5
  ),
  yaxt = "n",
  xlab = "Relative mean change (%)",
  ylab = "",
  main = "Temporal changes in the standard tariff group"
)

axis(
  2,
  at = relative_positions,
  labels = control_outcome_labels[
    relative_plot_data$Outcome
  ],
  las = 1
)

grid()

abline(
  v = 0,
  lty = 2,
  col = "grey35",
  lwd = 1.5
)

# Add marginal bootstrap confidence intervals
arrows(
  x0 = relative_plot_data$CI_lower,
  y0 = relative_positions,
  x1 = relative_plot_data$CI_upper,
  y1 = relative_positions,
  angle = 90,
  code = 3,
  length = 0.06,
  col = tariff_colours["Std"],
  lwd = 2.5
)

points(
  relative_plot_data$Relative_change,
  relative_positions,
  pch = 19,
  col = tariff_colours["Std"],
  cex = 1.5
)

mtext(
  "Marginal 95% paired bootstrap confidence intervals",
  side = 3,
  line = 0.2,
  cex = 0.8
)

dev.off()

# ------------------------------------------------------------
# K.3. Primary outcome distribution and bootstrap inference
# ------------------------------------------------------------

control_primary_result <- control_scalar_results[[
  primary_scalar_outcome
]]

control_primary_differences <-
  control_primary_result$differences

control_primary_bootstrap <-
  control_primary_result$bootstrap

control_primary_figure <- file.path(
  baseline_figures_dir,
  "control_primary_paired_inference.png"
)

png(
  control_primary_figure,
  width = 2400,
  height = 2700,
  res = 300
)

par(
  mfrow = c(3, 1),
  mar = c(4, 5, 3, 2),
  oma = c(0, 0, 3, 0)
)


# Panel 1: Full distribution of individual differences
hist(
  control_primary_differences,
  breaks = "FD",
  col = adjustcolor(
    tariff_colours["Std"],
    alpha.f = 0.65
  ),
  border = "white",
  main = "Distribution of household-level changes",
  xlab = "Change in mean daily consumption (kWh/day)"
)

abline(
  v = 0,
  lty = 2,
  lwd = 2,
  col = "grey35"
)

abline(
  v = mean(control_primary_differences),
  col = "#A53F65",
  lwd = 2
)

abline(
  v = median(control_primary_differences),
  col = "grey20",
  lty = 3,
  lwd = 2
)

legend(
  "topright",
  legend = c(
    "Zero change",
    "Mean change",
    "Median change"
  ),
  col = c(
    "grey35",
    "#A53F65",
    "grey20"
  ),
  lty = c(2, 1, 3),
  lwd = 2,
  bty = "n",
  cex = 0.8
)


# Panel 2: Zoomed distribution
# All observations are retained in the histogram.
# Only the displayed horizontal range is restricted.

central_limits <- quantile(
  control_primary_differences,
  probs = c(0.01, 0.99),
  names = FALSE
)

hist(
  control_primary_differences,
  breaks = "FD",
  xlim = central_limits,
  col = adjustcolor(
    tariff_colours["Std"],
    alpha.f = 0.65
  ),
  border = "white",
  main = "Central distribution: 1st to 99th percentile",
  xlab = "Change in mean daily consumption (kWh/day)"
)

abline(
  v = 0,
  lty = 2,
  lwd = 2,
  col = "grey35"
)

abline(
  v = mean(control_primary_differences),
  col = "#A53F65",
  lwd = 2
)

abline(
  v = median(control_primary_differences),
  col = "grey20",
  lty = 3,
  lwd = 2
)


# Panel 3: Bootstrap distribution of the mean
hist(
  control_primary_bootstrap$bootstrap_means,
  breaks = "FD",
  col = adjustcolor(
    tariff_colours["Std"],
    alpha.f = 0.65
  ),
  border = "white",
  main = "Paired bootstrap distribution of the mean change",
  xlab = "Bootstrap mean change (kWh/day)"
)

abline(
  v = control_primary_bootstrap$observed_mean,
  col = "#A53F65",
  lwd = 2.5
)

abline(
  v = c(
    control_primary_bootstrap$lower,
    control_primary_bootstrap$upper
  ),
  col = "grey25",
  lty = 2,
  lwd = 2
)

legend(
  "topright",
  legend = c(
    "Observed mean change",
    "95% percentile interval"
  ),
  col = c(
    "#A53F65",
    "grey25"
  ),
  lty = c(1, 2),
  lwd = 2,
  bty = "n",
  cex = 0.8
)

mtext(
  "Paired scalar inference: standard tariff households",
  outer = TRUE,
  font = 2,
  cex = 1.1
)

dev.off()


# Verify graphical output
control_scalar_figure_files <- c(
  control_direction_figure,
  control_relative_figure,
  control_primary_figure
)

stopifnot(
  all(file.exists(
    control_scalar_figure_files
  )),
  all(file.info(
    control_scalar_figure_files
  )$size > 0)
)

print(
  file.info(
    control_scalar_figure_files
  )[, "size", drop = FALSE]
)

message(
  "Control group scalar inference figures saved successfully."
)

# Findings:
# All paired scalar analyses for the standard tariff group
# are successfully completed.
# A total of 3,135 paired households are available for all
# outcomes except the mean peak-to-total ratio, for which
# 3,134 valid pairs are available.
#
# Mean daily electricity consumption decreases from
# 9.7153 kWh/day in 2012 to 9.4089 kWh/day in 2013.
# The estimated mean temporal change is -0.3064 kWh/day,
# corresponding to a relative reduction of 3.15%.
#
# The median household-level change is -0.1798 kWh/day.
# A total of 1,853 households (59.11%) reduce their mean
# daily consumption, whereas 1,282 households (40.89%)
# increase it.
#
# The exact sign test rejects the null hypothesis of
# equally probable positive and negative changes
# (p = 1.82e-24).
#
# The paired bootstrap confidence interval for the mean
# daily consumption change is [-0.3957, -0.2135] kWh/day,
# providing evidence of a negative mean temporal change.
#
# All seven scalar outcomes exhibit negative mean changes.
# Evening peak energy presents the largest relative mean
# reduction (-3.95%), followed by mean daily peak (-3.66%)
# and median daily consumption (-3.63%).
#
# Mean daily peak presents the highest proportion of
# households experiencing a reduction (61.18%).
#
# All sign tests remain significant after Holm adjustment
# of the six secondary outcomes.
# All signed-rank tests also produce adjusted p-values
# below the significance threshold.
#
# However, the symmetry diagnostics reveal substantial
# moment-based skewness for several outcomes, particularly
# the mean peak-to-total ratio.
# Quartile-based skewness is considerably smaller,
# suggesting that asymmetry may be concentrated in the
# tails rather than in the central distribution.
#
# Consequently, signed-rank results must be interpreted
# cautiously, and greater inferential emphasis is placed
# on the sign tests and paired bootstrap intervals.
#
# Bootstrap confidence intervals exclude zero for mean
# daily consumption, median daily consumption, mean daily
# peak and evening peak energy.
#
# Conversely, the confidence intervals for daily SD,
# daily IQR and mean peak-to-total ratio include zero.
#
# The coexistence of significant sign tests and confidence
# intervals containing zero illustrates the distinction
# between directional changes and changes in the mean.
# A majority of households may reduce an outcome without
# producing a statistically detectable reduction in its
# population mean.
#
# The negative temporal change in the standard tariff
# group demonstrates that electricity consumption also
# decreases in the absence of dynamic tariff exposure.
#
# In particular, the reduction in evening peak energy
# indicates that changes in peak-period consumption
# cannot automatically be attributed to dynamic pricing.
#
# These findings further motivate the Difference-in-
# Differences approach rather than a simple pre-post
# comparison within the dynamic tariff group.
#
# The scalar mean temporal change is exactly reproduced
# by summing the absolute functional changes, confirming
# scalar-functional consistency.
#
# Temporal changes in the control group do not establish
# causal effects of the year or validate the parallel
# trends assumption.
#
# Bootstrap confidence intervals are marginal rather
# than simultaneous, and inference remains conditional
# on the eligible analytical sample, the observed study
# calendar and the relevant household-level assumptions.

# ============================================================
# 5. FUNCTIONAL TEMPORAL CHANGE IN THE CONTROL GROUP
# ============================================================
# Research questions:
# - Did standard tariff households experience changes
#   in their daily electricity consumption profiles?
# - Which periods of the day exhibit temporal changes?
# - Did the relative allocation of consumption change
#   even in the absence of dynamic pricing?
#
# Course references:
# - Lab 05, Task 6.2: paired functional location tests.
# - Lab 06, Extension A: paired bootstrap.
# - Lab 06, Extension B: whole-curve bootstrap and
#   simultaneous confidence bands.
#
# Statistical design:
# Each household contributes one difference function:
#
# D_i(t) = X_i,2013(t) - X_i,2012(t).
#
# Inferential strategy:
# - Global functional sign-flip tests.
# - Pointwise permutation tests.
# - Discrete interval-wise testing.
# - Pointwise bootstrap-t confidence intervals.
# - Simultaneous bootstrap-t confidence bands.
#
# Sign-flip inference requires joint central symmetry
# under the relevant null hypothesis.
#
# Given the asymmetry observed in the scalar analysis,
# greater emphasis is placed on bootstrap inference
# for the mean temporal change function.


# ------------------------------------------------------------
# A. Verify paired functional data availability
# ------------------------------------------------------------

# Extract absolute functional changes
control_absolute_changes <- paired_curves$
  absolute_changes[std_indices, , drop = FALSE]

# Identify valid normalised pairs
control_valid_shape_indices <- std_indices[
  paired_curves$valid_shape_pairs[std_indices]
]

# Extract normalised functional changes
control_normalised_changes <- paired_curves$
  normalised_changes[
    control_valid_shape_indices, , drop = FALSE
  ]

# Verify dimensions and household alignment
stopifnot(
  nrow(control_absolute_changes) ==
    length(std_indices),
  
  nrow(control_normalised_changes) ==
    length(control_valid_shape_indices),
  
  ncol(control_absolute_changes) ==
    length(time_grid),
  
  ncol(control_normalised_changes) ==
    length(time_grid),
  
  identical(
    rownames(control_absolute_changes),
    analysis_ids[std_indices]
  ),
  
  identical(
    rownames(control_normalised_changes),
    analysis_ids[control_valid_shape_indices]
  ),
  
  all(is.finite(control_absolute_changes)),
  all(is.finite(control_normalised_changes))
)

# Verify the original paired difference definition
stopifnot(
  all(
    abs(
      control_absolute_changes -
        (
          paired_curves$absolute_intervention[
            std_indices, , drop = FALSE
          ] -
            paired_curves$absolute_baseline[
              std_indices, , drop = FALSE
            ]
        )
    ) < analysis_tolerance
  ),
  
  all(
    abs(
      control_normalised_changes -
        (
          paired_curves$normalised_intervention[
            control_valid_shape_indices,
            , drop = FALSE
          ] -
            paired_curves$normalised_baseline[
              control_valid_shape_indices,
              , drop = FALSE
            ]
        )
    ) < analysis_tolerance
  )
)

# Verify the normalised consumption share constraint
stopifnot(
  all(
    abs(
      rowSums(control_normalised_changes)
    ) < analysis_tolerance
  )
)

# Summarise functional availability
control_functional_availability <- data.frame(
  Profile = c("Absolute", "Normalised"),
  N_total = length(std_indices),
  N_valid = c(
    nrow(control_absolute_changes),
    nrow(control_normalised_changes)
  ),
  N_missing = c(
    length(std_indices) -
      nrow(control_absolute_changes),
    
    length(std_indices) -
      nrow(control_normalised_changes)
  )
)

print(control_functional_availability)

# ------------------------------------------------------------
# B. Define the functional sign-flip procedure
# ------------------------------------------------------------
# One random sign is assigned to each complete
# household difference function.
#
# Matrix multiplication is used to calculate
# permuted mean functions efficiently.
#
# Permutations are generated in batches to limit
# memory usage.

control_functional_sign_flip <- function(
    D,
    B = n_permutations,
    dt = time_step,
    batch_size = 250L
) {
  
  stopifnot(
    is.matrix(D),
    nrow(D) > 1,
    ncol(D) == length(time_grid),
    all(is.finite(D)),
    B > 0,
    dt > 0,
    batch_size > 0
  )
  
  n <- nrow(D)
  P <- ncol(D)
  
  # Calculate the observed mean difference function
  observed_difference <- colMeans(D)
  
  # Calculate the observed squared L2 statistic
  observed_statistic <- dt * sum(
    observed_difference^2
  )
  
  # Store permuted mean difference functions
  permutation_differences <- matrix(
    NA_real_,
    nrow = P,
    ncol = B
  )
  
  # Generate sign flips in batches
  for (start in seq.int(
    1L, B, by = batch_size
  )) {
    
    end <- min(
      start + batch_size - 1L,
      B
    )
    
    current_B <- end - start + 1L
    
    # Generate one sign per household and permutation
    signs <- matrix(
      sample(
        c(-1, 1),
        size = n * current_B,
        replace = TRUE
      ),
      nrow = n,
      ncol = current_B
    )
    
    # Calculate permuted mean functions
    permutation_differences[
      , seq.int(start, end)
    ] <- crossprod(D, signs) / n
  }
  
  # Calculate global permutation statistics
  permutation_statistics <- dt * colSums(
    permutation_differences^2
  )
  
  # Count equally or more extreme permutations
  extreme_permutations <- sum(
    sqrt(permutation_statistics) >=
      sqrt(observed_statistic) -
      sqrt(dt) * 1e-10
  )
  
  # Monte Carlo global p-value
  global_p_value <- (
    extreme_permutations + 1
  ) / (B + 1)
  
  # Calculate pointwise permutation p-values
  pointwise_p_values <- vapply(
    seq_len(P),
    function(k) {
      
      (
        1 + sum(
          abs(
            permutation_differences[k, ]
          ) >=
            abs(observed_difference[k]) -
            1e-10
        )
      ) / (B + 1)
    },
    numeric(1)
  )
  
  # Validate the permutation output
  stopifnot(
    all(is.finite(permutation_differences)),
    all(is.finite(permutation_statistics)),
    all(permutation_statistics >= 0),
    global_p_value >= 1 / (B + 1),
    global_p_value <= 1,
    all(pointwise_p_values > 0),
    all(pointwise_p_values <= 1)
  )
  
  list(
    observed_difference = observed_difference,
    observed_statistic = observed_statistic,
    permutation_differences =
      permutation_differences,
    permutation_statistics =
      permutation_statistics,
    extreme_permutations =
      extreme_permutations,
    global_p_value = global_p_value,
    pointwise_p_values = pointwise_p_values
  )
}

# ------------------------------------------------------------
# C. Define paired interval-wise testing
# ------------------------------------------------------------
# Evaluate all contiguous intervals on the
# observed half-hourly grid.
#
# The corrected p-value at each position is the
# maximum restricted-test p-value among all
# intervals containing that position.

control_functional_iwt <- function(
    permutation_result,
    dt = time_step
) {
  
  observed_difference <-
    permutation_result$observed_difference
  
  permutation_differences <-
    permutation_result$permutation_differences
  
  P <- length(observed_difference)
  B <- ncol(permutation_differences)
  
  # Cumulative observed squared differences
  observed_cumulative <- c(
    0,
    cumsum(dt * observed_difference^2)
  )
  
  # Cumulative permuted squared differences
  permutation_cumulative <- rbind(
    rep(0, B),
    apply(
      dt * permutation_differences^2,
      2,
      cumsum
    )
  )
  
  # Initialise interval-specific p-values
  interval_p_values <- matrix(
    NA_real_,
    nrow = P,
    ncol = P
  )
  
  # Initialise the adjusted p-value function
  corrected_p_values <- numeric(P)
  
  # Evaluate all contiguous intervals
  for (start in seq_len(P)) {
    
    for (end in seq.int(start, P)) {
      
      observed_interval_statistic <-
        observed_cumulative[end + 1L] -
        observed_cumulative[start]
      
      permuted_interval_statistics <-
        permutation_cumulative[end + 1L, ] -
        permutation_cumulative[start, ]
      
      # Calculate the restricted permutation p-value
      interval_p_value <- (
        1 + sum(
          sqrt(
            pmax(permuted_interval_statistics, 0)
          ) >=
            sqrt(
              max(observed_interval_statistic, 0)
            ) - sqrt(dt) * 1e-10
        )
      ) / (B + 1)
      
      interval_p_values[start, end] <-
        interval_p_value
      
      current_positions <- seq.int(
        start,
        end
      )
      
      # Update all positions belonging to the interval
      corrected_p_values[current_positions] <- pmax(
        corrected_p_values[current_positions],
        interval_p_value
      )
    }
  }
  
  singleton_p_values <- diag(
    interval_p_values
  )
  
  n_intervals <- sum(
    !is.na(interval_p_values)
  )
  
  # Verify the interval family
  stopifnot(
    n_intervals == P * (P + 1) / 2,
    
    all(
      corrected_p_values >= singleton_p_values
    ),
    
    all(corrected_p_values > 0),
    all(corrected_p_values <= 1)
  )
  
  # Verify agreement with the pointwise tests
  stopifnot(
    all(
      abs(
        singleton_p_values -
          permutation_result$pointwise_p_values
      ) <= 1 / (B + 1) + analysis_tolerance
    )
  )
  
  # Verify agreement with the global test
  stopifnot(
    abs(
      interval_p_values[1, P] -
        permutation_result$global_p_value
    ) <= 1 / (B + 1) + analysis_tolerance
  )
  
  list(
    interval_p_values = interval_p_values,
    singleton_p_values = singleton_p_values,
    corrected_p_values = corrected_p_values,
    n_intervals = n_intervals,
    significant_positions = which(
      corrected_p_values <= alpha
    )
  )
}

# ------------------------------------------------------------
# D. Define the paired functional bootstrap
# ------------------------------------------------------------
# Complete household difference functions are
# resampled with replacement.
#
# Studentised bootstrap statistics are used to
# construct pointwise confidence intervals and
# simultaneous confidence bands.
#
# Simultaneous coverage refers to the observed
# finite half-hourly grid.

control_functional_bootstrap <- function(
    D,
    B = n_bootstrap
) {
  
  stopifnot(
    is.matrix(D),
    nrow(D) > 1,
    all(is.finite(D)),
    B > 1
  )
  
  n <- nrow(D)
  P <- ncol(D)
  
  # Calculate the observed mean function
  observed_mean <- colMeans(D)
  
  # Calculate pointwise standard errors
  observed_se <- apply(
    D,
    2,
    sd
  ) / sqrt(n)
  
  # Studentisation requires positive standard errors
  stopifnot(
    all(is.finite(observed_se)),
    all(observed_se > 0)
  )
  
  # Store bootstrap mean functions
  bootstrap_means <- matrix(
    NA_real_,
    nrow = B,
    ncol = P
  )
  
  # Store studentised bootstrap statistics
  bootstrap_t <- matrix(
    NA_real_,
    nrow = B,
    ncol = P
  )
  
  # Resample complete household difference functions
  for (b in seq_len(B)) {
    
    bootstrap_indices <- sample.int(
      n,
      size = n,
      replace = TRUE
    )
    
    D_star <- D[
      bootstrap_indices, , drop = FALSE
    ]
    
    mean_star <- colMeans(D_star)
    
    se_star <- apply(
      D_star,
      2,
      sd
    ) / sqrt(n)
    
    # Verify that studentisation is well defined
    stopifnot(
      all(is.finite(se_star)),
      all(se_star > 0)
    )
    
    bootstrap_means[b, ] <- mean_star
    
    bootstrap_t[b, ] <- (
      mean_star - observed_mean
    ) / se_star
  }
  
  # Pointwise bootstrap-t quantiles
  pointwise_quantiles <- apply(
    bootstrap_t,
    2,
    quantile,
    probs = c(
      alpha / 2,
      1 - alpha / 2
    ),
    names = FALSE
  )
  
  # Pointwise bootstrap-t confidence intervals
  pointwise_lower <- observed_mean -
    pointwise_quantiles[2, ] * observed_se
  
  pointwise_upper <- observed_mean -
    pointwise_quantiles[1, ] * observed_se
  
  # Maximum absolute studentised statistic
  max_t_star <- apply(
    abs(bootstrap_t),
    1,
    max
  )
  
  # Critical value for simultaneous coverage
  simultaneous_critical_value <- unname(
    quantile(
      max_t_star,
      probs = 1 - alpha
    )
  )
  
  # Simultaneous bootstrap-t confidence band
  simultaneous_lower <- observed_mean -
    simultaneous_critical_value * observed_se
  
  simultaneous_upper <- observed_mean +
    simultaneous_critical_value * observed_se
  
  # Bootstrap standard errors and bias estimates
  bootstrap_se <- apply(
    bootstrap_means,
    2,
    sd
  )
  
  bootstrap_bias <- colMeans(
    bootstrap_means
  ) - observed_mean
  
  # Identify positions where intervals exclude zero
  pointwise_excludes_zero <-
    pointwise_lower > 0 |
    pointwise_upper < 0
  
  simultaneous_excludes_zero <-
    simultaneous_lower > 0 |
    simultaneous_upper < 0
  
  # Validate the bootstrap output
  stopifnot(
    all(is.finite(bootstrap_means)),
    all(is.finite(bootstrap_t)),
    all(is.finite(max_t_star)),
    
    all(
      pointwise_lower <= pointwise_upper
    ),
    
    all(
      simultaneous_lower <= simultaneous_upper
    ),
    
    simultaneous_critical_value > 0
  )
  
  list(
    observed_mean = observed_mean,
    observed_se = observed_se,
    bootstrap_means = bootstrap_means,
    bootstrap_t = bootstrap_t,
    bootstrap_se = bootstrap_se,
    bootstrap_bias = bootstrap_bias,
    
    pointwise_lower = pointwise_lower,
    pointwise_upper = pointwise_upper,
    
    max_t_star = max_t_star,
    simultaneous_critical_value =
      simultaneous_critical_value,
    
    simultaneous_lower = simultaneous_lower,
    simultaneous_upper = simultaneous_upper,
    
    pointwise_excludes_zero =
      pointwise_excludes_zero,
    
    simultaneous_excludes_zero =
      simultaneous_excludes_zero
  )
}

# ------------------------------------------------------------
# E. Define the complete functional temporal analysis
# ------------------------------------------------------------

analyse_control_functional <- function(
    D,
    before,
    after,
    profile_type,
    profile_index
) {
  
  stopifnot(
    identical(dim(D), dim(before)),
    identical(dim(D), dim(after)),
    identical(rownames(D), rownames(before)),
    identical(rownames(D), rownames(after)),
    all(is.finite(before)),
    all(is.finite(after))
  )
  
  # Calculate the observed mean functions
  mean_before <- colMeans(before)
  mean_after <- colMeans(after)
  mean_change <- colMeans(D)
  
  # Verify the paired mean identity
  stopifnot(
    all(
      abs(
        mean_change -
          (mean_after - mean_before)
      ) < analysis_tolerance
    )
  )
  
  # Perform global and pointwise sign-flip tests
  set.seed(
    inference_seed + 600L + profile_index
  )
  
  permutation_result <-
    control_functional_sign_flip(D)
  
  # Perform interval-wise testing
  iwt_result <- control_functional_iwt(
    permutation_result
  )
  
  # Perform paired functional bootstrap
  set.seed(
    inference_seed + 700L + profile_index
  )
  
  bootstrap_result <-
    control_functional_bootstrap(D)
  
  # Identify the largest absolute mean change
  max_change_index <- which.max(
    abs(mean_change)
  )
  
  # Construct the local inference table
  local_summary <- data.frame(
    Profile = profile_type,
    Time = time_grid,
    
    Mean_2012 = mean_before,
    Mean_2013 = mean_after,
    Mean_change = mean_change,
    
    Pointwise_p_value =
      permutation_result$pointwise_p_values,
    
    IWT_p_value =
      iwt_result$corrected_p_values,
    
    Pointwise_reject =
      permutation_result$pointwise_p_values <=
      alpha,
    
    IWT_reject =
      iwt_result$corrected_p_values <= alpha,
    
    Standard_error =
      bootstrap_result$observed_se,
    
    Bootstrap_SE =
      bootstrap_result$bootstrap_se,
    
    Bootstrap_bias =
      bootstrap_result$bootstrap_bias,
    
    Pointwise_CI_lower =
      bootstrap_result$pointwise_lower,
    
    Pointwise_CI_upper =
      bootstrap_result$pointwise_upper,
    
    Simultaneous_lower =
      bootstrap_result$simultaneous_lower,
    
    Simultaneous_upper =
      bootstrap_result$simultaneous_upper,
    
    Pointwise_CI_excludes_zero =
      bootstrap_result$pointwise_excludes_zero,
    
    Simultaneous_excludes_zero =
      bootstrap_result$simultaneous_excludes_zero
  )
  
  # Construct the global summary
  global_summary <- data.frame(
    Profile = profile_type,
    N_pairs = nrow(D),
    
    Squared_L2_statistic =
      permutation_result$observed_statistic,
    
    L2_distance = sqrt(
      permutation_result$observed_statistic
    ),
    
    RMS_change = sqrt(
      mean(mean_change^2)
    ),
    
    Mean_absolute_change = mean(
      abs(mean_change)
    ),
    
    Maximum_absolute_change = max(
      abs(mean_change)
    ),
    
    Time_maximum_change =
      time_grid[max_change_index],
    
    Signed_change_at_maximum =
      mean_change[max_change_index],
    
    Extreme_permutations =
      permutation_result$extreme_permutations,
    
    Global_p_value =
      permutation_result$global_p_value,
    
    Global_reject =
      permutation_result$global_p_value <= alpha,
    
    N_pointwise_rejections =
      sum(local_summary$Pointwise_reject),
    
    N_IWT_rejections =
      sum(local_summary$IWT_reject),
    
    N_pointwise_CI_exclusions =
      sum(
        local_summary$Pointwise_CI_excludes_zero
      ),
    
    N_simultaneous_exclusions =
      sum(
        local_summary$Simultaneous_excludes_zero
      ),
    
    Simultaneous_critical_value =
      bootstrap_result$simultaneous_critical_value
  )
  
  list(
    global_summary = global_summary,
    local_summary = local_summary,
    permutation = permutation_result,
    iwt = iwt_result,
    bootstrap = bootstrap_result
  )
}

# ------------------------------------------------------------
# F. Run the paired functional analyses
# ------------------------------------------------------------

message(
  "Analysing absolute control group functional changes..."
)

control_absolute_result <-
  analyse_control_functional(
    
    D = control_absolute_changes,
    
    before = paired_curves$absolute_baseline[
      std_indices, , drop = FALSE
    ],
    
    after = paired_curves$absolute_intervention[
      std_indices, , drop = FALSE
    ],
    
    profile_type = "Absolute",
    profile_index = 1L
  )


message(
  "Analysing normalised control group functional changes..."
)

control_normalised_result <-
  analyse_control_functional(
    
    D = control_normalised_changes,
    
    before = paired_curves$normalised_baseline[
      control_valid_shape_indices,
      , drop = FALSE
    ],
    
    after = paired_curves$normalised_intervention[
      control_valid_shape_indices,
      , drop = FALSE
    ],
    
    profile_type = "Normalised",
    profile_index = 2L
  )


# Store the functional analysis results
control_functional_results <- list(
  Absolute = control_absolute_result,
  Normalised = control_normalised_result
)

# Combine global summaries
control_functional_global_summary <- do.call(
  rbind,
  lapply(
    control_functional_results,
    function(result) result$global_summary
  )
)

rownames(
  control_functional_global_summary
) <- NULL

print(control_functional_global_summary)


# Combine local summaries
control_functional_local_summary <- do.call(
  rbind,
  lapply(
    control_functional_results,
    function(result) result$local_summary
  )
)

rownames(
  control_functional_local_summary
) <- NULL

print(control_functional_local_summary)

# ------------------------------------------------------------
# G. Identify significant temporal regions
# ------------------------------------------------------------

control_functional_regions <- lapply(
  control_functional_results,
  function(result) {
    
    local <- result$local_summary
    
    list(
      
      Pointwise = identify_functional_regions(
        local$Pointwise_reject
      ),
      
      IWT = identify_functional_regions(
        local$IWT_reject
      ),
      
      Bootstrap_pointwise_negative =
        identify_functional_regions(
          local$Pointwise_CI_upper < 0
        ),
      
      Bootstrap_pointwise_positive =
        identify_functional_regions(
          local$Pointwise_CI_lower > 0
        ),
      
      Bootstrap_simultaneous_negative =
        identify_functional_regions(
          local$Simultaneous_upper < 0
        ),
      
      Bootstrap_simultaneous_positive =
        identify_functional_regions(
          local$Simultaneous_lower > 0
        )
    )
  }
)

print(control_functional_regions)

# ------------------------------------------------------------
# H. Quantify changes in the evening peak
# ------------------------------------------------------------

control_functional_peak_summary <- do.call(
  rbind,
  lapply(
    names(control_functional_results),
    function(profile_type) {
      
      result <- control_functional_results[[
        profile_type
      ]]
      
      local <- result$local_summary
      
      # Aggregate the evening peak intervals
      peak_before <- sum(
        local$Mean_2012[evening_peak_indices]
      )
      
      peak_after <- sum(
        local$Mean_2013[evening_peak_indices]
      )
      
      peak_change <- sum(
        local$Mean_change[evening_peak_indices]
      )
      
      # Aggregate complete bootstrap mean functions
      peak_bootstrap <- rowSums(
        result$bootstrap$bootstrap_means[
          , evening_peak_indices, drop = FALSE
        ]
      )
      
      # Percentile confidence interval for the
      # aggregated evening peak change
      peak_ci <- quantile(
        peak_bootstrap,
        probs = c(
          alpha / 2,
          1 - alpha / 2
        ),
        names = FALSE
      )
      
      data.frame(
        Profile = profile_type,
        Mean_2012 = peak_before,
        Mean_2013 = peak_after,
        Mean_change = peak_change,
        
        Bootstrap_SE = sd(
          peak_bootstrap
        ),
        
        CI_lower = peak_ci[1],
        CI_upper = peak_ci[2],
        
        N_peak_intervals =
          length(evening_peak_indices),
        
        N_IWT_rejections = sum(
          local$IWT_reject[
            evening_peak_indices
          ]
        ),
        
        N_simultaneous_exclusions = sum(
          local$Simultaneous_excludes_zero[
            evening_peak_indices
          ]
        )
      )
    }
  )
)

rownames(
  control_functional_peak_summary
) <- NULL

print(control_functional_peak_summary)

# ------------------------------------------------------------
# J. Graphical representation of functional temporal inference
# ------------------------------------------------------------

control_profile_colours <- c(
  Baseline = tariff_colours["Std"],
  Intervention = "#A53F65"
)

names(control_profile_colours) <- c(
  "Baseline",
  "Intervention"
)

control_functional_units <- c(
  Absolute = "Consumption (kWh per half-hour)",
  Normalised = "Daily consumption share (%)"
)

control_change_units <- c(
  Absolute = "Mean change (kWh per half-hour)",
  Normalised = "Mean change (percentage points)"
)


# ------------------------------------------------------------
# J.1. Mean functional profiles
# ------------------------------------------------------------

control_profiles_figure <- file.path(
  baseline_figures_dir,
  "control_functional_mean_profiles.png"
)

png(
  control_profiles_figure,
  width = 2400,
  height = 2200,
  res = 250
)

par(
  mfrow = c(2, 1),
  mar = c(4, 5, 3, 2),
  oma = c(0, 0, 3, 0)
)

for (profile_type in names(control_functional_results)) {
  
  local <- control_functional_results[[
    profile_type
  ]]$local_summary
  
  plot(
    time_grid,
    local$Mean_2012,
    type = "n",
    xlim = c(0, 24),
    ylim = range(
      local$Mean_2012,
      local$Mean_2013
    ),
    xaxt = "n",
    xlab = "Time of day",
    ylab = control_functional_units[profile_type],
    main = paste(profile_type, "mean profiles")
  )
  
  axis(
    1,
    at = seq(0, 24, by = 3),
    labels = sprintf(
      "%02d:00",
      seq(0, 24, by = 3)
    )
  )
  
  # Highlight the evening peak window
  rect(
    xleft = evening_peak_window["Start"],
    ybottom = par("usr")[3],
    xright = evening_peak_window["End"],
    ytop = par("usr")[4],
    col = "grey95",
    border = NA
  )
  
  grid()
  
  lines(
    time_grid,
    local$Mean_2012,
    col = control_profile_colours["Baseline"],
    lwd = 2.5
  )
  
  lines(
    time_grid,
    local$Mean_2013,
    col = control_profile_colours["Intervention"],
    lwd = 2.5
  )
  
  legend(
    "topleft",
    legend = c("2012", "2013"),
    col = control_profile_colours,
    lwd = 2.5,
    bty = "n"
  )
}

mtext(
  "Mean daily profiles: standard tariff households",
  outer = TRUE,
  font = 2,
  cex = 1.1
)

dev.off()

# ------------------------------------------------------------
# J.2. Functional bootstrap confidence bands
# ------------------------------------------------------------

control_bands_figure <- file.path(
  baseline_figures_dir,
  "control_functional_bootstrap_bands.png"
)

png(
  control_bands_figure,
  width = 2400,
  height = 2200,
  res = 250
)

par(
  mfrow = c(2, 1),
  mar = c(4, 5, 3, 2),
  oma = c(0, 0, 3, 0)
)

for (profile_type in names(control_functional_results)) {
  
  local <- control_functional_results[[
    profile_type
  ]]$local_summary
  
  plot(
    time_grid,
    local$Mean_change,
    type = "n",
    xlim = c(0, 24),
    ylim = range(
      0,
      local$Pointwise_CI_lower,
      local$Pointwise_CI_upper,
      local$Simultaneous_lower,
      local$Simultaneous_upper
    ),
    xaxt = "n",
    xlab = "Time of day",
    ylab = control_change_units[profile_type],
    main = paste(profile_type, "temporal changes")
  )
  
  axis(
    1,
    at = seq(0, 24, by = 3),
    labels = sprintf(
      "%02d:00",
      seq(0, 24, by = 3)
    )
  )
  
  # Highlight the evening peak window
  rect(
    evening_peak_window["Start"],
    par("usr")[3],
    evening_peak_window["End"],
    par("usr")[4],
    col = "grey95",
    border = NA
  )
  
  grid()
  
  # Simultaneous confidence band
  polygon(
    x = c(time_grid, rev(time_grid)),
    y = c(
      local$Simultaneous_lower,
      rev(local$Simultaneous_upper)
    ),
    col = adjustcolor(
      tariff_colours["Std"],
      alpha.f = 0.25
    ),
    border = NA
  )
  
  # Pointwise confidence band
  polygon(
    x = c(time_grid, rev(time_grid)),
    y = c(
      local$Pointwise_CI_lower,
      rev(local$Pointwise_CI_upper)
    ),
    col = adjustcolor(
      tariff_colours["Std"],
      alpha.f = 0.50
    ),
    border = NA
  )
  
  # Zero-change reference
  abline(
    h = 0,
    lty = 2,
    col = "grey35",
    lwd = 1.5
  )
  
  # Observed mean difference function
  lines(
    time_grid,
    local$Mean_change,
    col = "#A53F65",
    lwd = 2.5
  )
  
  # Highlight positions with simultaneous evidence
  significant <- local$Simultaneous_excludes_zero
  
  points(
    time_grid[significant],
    local$Mean_change[significant],
    pch = 19,
    col = "#A53F65",
    cex = 0.65
  )
  
  legend(
    "topright",
    legend = c(
      "Mean change",
      "95% pointwise band",
      "95% simultaneous band"
    ),
    fill = c(
      NA,
      adjustcolor(
        tariff_colours["Std"],
        alpha.f = 0.50
      ),
      adjustcolor(
        tariff_colours["Std"],
        alpha.f = 0.25
      )
    ),
    border = NA,
    lty = c(1, NA, NA),
    lwd = c(2.5, NA, NA),
    col = "#A53F65",
    bty = "n",
    cex = 0.8
  )
}

mtext(
  "Paired functional bootstrap: standard tariff households",
  outer = TRUE,
  font = 2,
  cex = 1.1
)

dev.off()

# ------------------------------------------------------------
# J.3. Pointwise and interval-wise p-value functions
# ------------------------------------------------------------

control_pvalues_figure <- file.path(
  baseline_figures_dir,
  "control_functional_pvalues.png"
)

png(
  control_pvalues_figure,
  width = 2400,
  height = 2000,
  res = 250
)

par(
  mfrow = c(2, 1),
  mar = c(4, 5, 3, 2),
  oma = c(0, 0, 3, 0)
)

for (profile_type in names(control_functional_results)) {
  
  local <- control_functional_results[[
    profile_type
  ]]$local_summary
  
  plot(
    time_grid,
    local$Pointwise_p_value,
    type = "n",
    log = "y",
    xlim = c(0, 24),
    ylim = c(
      1 / (n_permutations + 1),
      1
    ),
    xaxt = "n",
    yaxt = "n",
    xlab = "Time of day",
    ylab = "Permutation p-value",
    main = paste(profile_type, "profiles")
  )
  
  axis(
    1,
    at = seq(0, 24, by = 3),
    labels = sprintf(
      "%02d:00",
      seq(0, 24, by = 3)
    )
  )
  
  axis(
    2,
    at = c(
      0.0001,
      0.001,
      0.01,
      0.05,
      0.1,
      1
    ),
    labels = c(
      "0.0001",
      "0.001",
      "0.01",
      "0.05",
      "0.1",
      "1"
    ),
    las = 1
  )
  
  grid()
  
  lines(
    time_grid,
    local$Pointwise_p_value,
    col = tariff_colours["Std"],
    lwd = 2,
    type = "b",
    pch = 16,
    cex = 0.45
  )
  
  lines(
    time_grid,
    local$IWT_p_value,
    col = "#A53F65",
    lwd = 2,
    type = "b",
    pch = 16,
    cex = 0.45
  )
  
  abline(
    h = alpha,
    lty = 2,
    col = "grey30",
    lwd = 1.5
  )
  
  legend(
    "topright",
    legend = c(
      "Pointwise",
      "IWT",
      "Significance threshold"
    ),
    col = c(
      tariff_colours["Std"],
      "#A53F65",
      "grey30"
    ),
    lty = c(1, 1, 2),
    lwd = 2,
    bty = "n",
    cex = 0.8
  )
}

mtext(
  "Paired functional permutation inference",
  outer = TRUE,
  font = 2,
  cex = 1.1
)

dev.off()

# ------------------------------------------------------------
# J.4. Comparison of significant temporal regions
# ------------------------------------------------------------

control_regions_figure <- file.path(
  baseline_figures_dir,
  "control_functional_significant_regions.png"
)

png(
  control_regions_figure,
  width = 2400,
  height = 1600,
  res = 250
)

par(
  mfrow = c(2, 1),
  mar = c(4, 12, 3, 2),
  oma = c(0, 0, 3, 0)
)

for (profile_type in names(control_functional_results)) {
  
  local <- control_functional_results[[
    profile_type
  ]]$local_summary
  
  # Construct the matrix of inferential decisions
  significance_matrix <- rbind(
    "Pointwise sign-flip" =
      local$Pointwise_reject,
    
    "Interval-wise testing" =
      local$IWT_reject,
    
    "Pointwise bootstrap-t" =
      local$Pointwise_CI_excludes_zero,
    
    "Simultaneous bootstrap-t" =
      local$Simultaneous_excludes_zero
  )
  
  method_positions <- rev(
    seq_len(nrow(significance_matrix))
  )
  
  plot(
    NA,
    xlim = c(0, 24),
    ylim = c(0.5, 4.5),
    xaxt = "n",
    yaxt = "n",
    xlab = "Time of day",
    ylab = "",
    main = paste(profile_type, "profiles")
  )
  
  axis(
    1,
    at = seq(0, 24, by = 3),
    labels = sprintf(
      "%02d:00",
      seq(0, 24, by = 3)
    )
  )
  
  axis(
    2,
    at = method_positions,
    labels = rownames(significance_matrix),
    las = 1
  )
  
  # Draw one rectangle for each half-hourly interval
  for (m in seq_len(nrow(significance_matrix))) {
    
    for (k in seq_along(time_grid)) {
      
      interval_colour <- if (
        !significance_matrix[m, k]
      ) {
        
        "grey92"
        
      } else if (local$Mean_change[k] < 0) {
        
        tariff_colours["Std"]
        
      } else {
        
        "#A53F65"
      }
      
      rect(
        xleft = time_grid[k],
        ybottom = method_positions[m] - 0.32,
        xright = time_grid[k] + time_step,
        ytop = method_positions[m] + 0.32,
        col = interval_colour,
        border = NA
      )
    }
  }
  
  # Mark the evening peak boundaries
  abline(
    v = evening_peak_window,
    lty = 2,
    col = "grey35"
  )
  
  legend(
    "bottom",
    inset = -0.02,
    legend = c(
      "Negative change",
      "Positive change",
      "Not significant"
    ),
    fill = c(
      tariff_colours["Std"],
      "#A53F65",
      "grey92"
    ),
    border = NA,
    horiz = TRUE,
    bty = "n",
    cex = 0.75
  )
}

mtext(
  "Comparison of local functional inference methods",
  outer = TRUE,
  font = 2,
  cex = 1.1
)

dev.off()


# Verify graphical output
control_functional_figure_files <- c(
  control_profiles_figure,
  control_bands_figure,
  control_pvalues_figure,
  control_regions_figure
)

stopifnot(
  all(file.exists(
    control_functional_figure_files
  )),
  all(file.info(
    control_functional_figure_files
  )$size > 0)
)

print(
  file.info(
    control_functional_figure_files
  )[, "size", drop = FALSE]
)

message(
  "Control group functional inference figures saved successfully."
)

# Findings:
# All paired functional analyses for the standard tariff
# group are successfully completed.
# A total of 3,135 absolute functional pairs and 3,134
# valid normalised functional pairs are available.
#
# Both global functional sign-flip tests reject the
# corresponding null hypotheses (p = 0.0001).
# No simulated permutation statistic is at least as
# extreme as the observed statistic.
# These results remain conditional on the relevant
# joint symmetry assumptions.
#
# For absolute profiles, the pointwise permutation test
# identifies 45 significant half-hourly intervals,
# whereas interval-wise testing identifies 44.
#
# Pointwise bootstrap-t confidence intervals exclude
# zero at 45 positions, while simultaneous bootstrap-t
# confidence bands exclude zero at 43 positions.
#
# Simultaneous inference identifies negative mean
# changes between 00:30 and 03:00 and between 05:30
# and 24:00, together with a positive mean change
# during the first half-hour of the day.
#
# Therefore, the reduction in absolute electricity
# consumption extends across most of the daily profile.
#
# For normalised profiles, pointwise permutation tests
# identify 14 significant intervals, whereas interval-wise
# testing identifies only five.
#
# The significant IWT regions are 00:00-00:30 and
# 18:30-20:30.
#
# Pointwise bootstrap-t confidence intervals exclude
# zero at 11 positions, whereas the simultaneous
# confidence band excludes zero only at midnight.
#
# The more limited evidence for normalised profiles
# suggests that temporal changes in the control group
# primarily concern the overall consumption level,
# rather than widespread changes in profile shape.
#
# The largest absolute mean change occurs at midnight
# for both functional representations.
# The absolute change is +0.02183 kWh per half-hour,
# while the normalised change is +0.19344 percentage
# points.
#
# The midnight interval accounts for approximately
# 79.3% of the normalised squared L2 statistic.
# Consequently, the global normalised test is strongly
# influenced by this individual temporal position.
#
# The origin of the midnight discontinuity remains
# uncertain and may reflect behavioural or data-related
# factors. A dedicated sensitivity analysis is warranted.
#
# Absolute evening peak consumption decreases from
# 1.7561 to 1.6867 kWh/day, corresponding to a mean
# change of -0.0694 kWh/day.
#
# The associated percentile bootstrap confidence
# interval is [-0.08596, -0.05323] kWh/day.
#
# All six evening peak intervals exhibit negative
# changes according to the simultaneous absolute
# bootstrap confidence band.
#
# The mean normalised evening consumption share
# decreases from 18.2837% to 18.1353%.
# The estimated change is -0.1484 percentage points,
# with a marginal percentile bootstrap confidence
# interval of [-0.23805, -0.05078].
#
# Although no individual normalised evening interval
# is significant according to the simultaneous band,
# the aggregated evening share change is statistically
# detectable.
#
# This distinction illustrates how inference on an
# aggregated functional parameter may reveal changes
# that are not individually detectable under simultaneous
# pointwise inference.
#
# Standard tariff households therefore exhibit both
# lower absolute evening consumption and a lower
# relative allocation of consumption to the evening
# peak window, despite the absence of dynamic pricing.
#
# These findings further motivate the functional
# Difference-in-Differences approach, since temporal
# changes in consumption levels and allocation cannot
# automatically be attributed to dynamic tariff exposure.
#
# The absolute functional changes exactly reproduce
# the previously estimated scalar changes in mean daily
# consumption and evening peak energy, up to numerical
# precision.
#
# Normalised mean changes and bootstrap mean functions
# satisfy the zero-sum constraint.
#
# Greater inferential emphasis is placed on bootstrap
# confidence bands because sign-flip inference requires
# symmetry under the relevant null hypotheses.
#
# Simultaneous bootstrap coverage refers separately
# to each functional representation on the observed
# 48-point grid.
#
# The results do not establish causal temporal effects,
# physical load shifting or the validity of the parallel
# trends assumption.

# ------------------------------------------------------------
# I. Final validation of functional temporal inference
# ------------------------------------------------------------

# Verify the number of valid functional pairs
stopifnot(
  all(
    control_functional_global_summary$N_pairs ==
      control_functional_availability$N_valid
  )
)

# Verify the size of the local summary
stopifnot(
  nrow(control_functional_local_summary) ==
    2L * length(time_grid)
)

# Verify the functional results separately
for (result in control_functional_results) {
  
  local <- result$local_summary
  
  stopifnot(
    identical(
      local$Time,
      time_grid
    ),
    
    all(
      abs(
        local$Mean_change -
          (local$Mean_2013 - local$Mean_2012)
      ) < analysis_tolerance
    ),
    
    all(
      local$Pointwise_CI_lower <=
        local$Pointwise_CI_upper
    ),
    
    all(
      local$Simultaneous_lower <=
        local$Simultaneous_upper
    ),
    
    all(
      local$IWT_p_value +
        1 / (n_permutations + 1) +
        analysis_tolerance >=
        local$Pointwise_p_value
    ),
    
    result$iwt$n_intervals ==
      length(time_grid) *
      (length(time_grid) + 1) / 2
  )
}


# Verify absolute scalar-functional consistency
control_absolute_total_change <- sum(
  control_absolute_result$
    local_summary$Mean_change
)

control_scalar_total_change <-
  control_scalar_summary$Mean_change[
    control_scalar_summary$Outcome ==
      primary_scalar_outcome
  ]

stopifnot(
  abs(
    control_absolute_total_change -
      control_scalar_total_change
  ) < analysis_tolerance
)


# Verify normalised functional consistency
control_normalised_total_change <- sum(
  control_normalised_result$
    local_summary$Mean_change
)

stopifnot(
  abs(
    control_normalised_total_change
  ) < analysis_tolerance
)

# Verify the normalised bootstrap constraint
stopifnot(
  all(
    abs(
      rowSums(
        control_normalised_result$
          bootstrap$bootstrap_means
      )
    ) < analysis_tolerance
  )
)


# Verify evening peak scalar-functional consistency
control_absolute_peak_change <-
  control_functional_peak_summary$Mean_change[
    control_functional_peak_summary$Profile ==
      "Absolute"
  ]

control_scalar_peak_change <-
  control_scalar_summary$Mean_change[
    control_scalar_summary$Outcome ==
      "evening_peak_energy"
  ]

stopifnot(
  abs(
    control_absolute_peak_change -
      control_scalar_peak_change
  ) < analysis_tolerance
)


# Summarise scalar-functional consistency
control_functional_consistency <- data.frame(
  Quantity = c(
    "Mean daily consumption change",
    "Evening peak energy change",
    "Normalised total change"
  ),
  
  Scalar_reference = c(
    control_scalar_total_change,
    control_scalar_peak_change,
    0
  ),
  
  Functional_estimate = c(
    control_absolute_total_change,
    control_absolute_peak_change,
    control_normalised_total_change
  )
)

print(control_functional_consistency)


# Summarise local inferential results
control_functional_inference_summary <-
  control_functional_global_summary[, c(
    "Profile",
    "Global_p_value",
    "Global_reject",
    "N_pointwise_rejections",
    "N_IWT_rejections",
    "N_pointwise_CI_exclusions",
    "N_simultaneous_exclusions",
    "Simultaneous_critical_value"
  )]

print(control_functional_inference_summary)

message(
  "Control group functional temporal analysis completed successfully."
)

# Findings:
# All paired functional analyses for the standard tariff
# group are successfully completed.
# A total of 3,135 absolute functional pairs and 3,134
# valid normalised functional pairs are available.
#
# Both global functional sign-flip tests reject the
# corresponding null hypotheses (p = 0.0001).
# No simulated permutation statistic is at least as
# extreme as the observed statistic.
# These results remain conditional on the relevant
# joint symmetry assumptions.
#
# For absolute profiles, the pointwise permutation test
# identifies 45 significant half-hourly intervals,
# whereas interval-wise testing identifies 44.
#
# Pointwise bootstrap-t confidence intervals exclude
# zero at 45 positions, while simultaneous bootstrap-t
# confidence bands exclude zero at 43 positions.
#
# Simultaneous inference identifies negative mean
# changes between 00:30 and 03:00 and between 05:30
# and 24:00, together with a positive mean change
# during the first half-hour of the day.
#
# Therefore, the reduction in absolute electricity
# consumption extends across most of the daily profile.
#
# For normalised profiles, pointwise permutation tests
# identify 14 significant intervals, whereas interval-wise
# testing identifies only five.
#
# The significant IWT regions are 00:00-00:30 and
# 18:30-20:30.
#
# Pointwise bootstrap-t confidence intervals exclude
# zero at 11 positions, whereas the simultaneous
# confidence band excludes zero only at midnight.
#
# The more limited evidence for normalised profiles
# suggests that temporal changes in the control group
# primarily concern the overall consumption level,
# rather than widespread changes in profile shape.
#
# The largest absolute mean change occurs at midnight
# for both functional representations.
# The absolute change is +0.02183 kWh per half-hour,
# while the normalised change is +0.19344 percentage
# points.
#
# The midnight interval accounts for approximately
# 79.3% of the normalised squared L2 statistic.
# Consequently, the global normalised test is strongly
# influenced by this individual temporal position.
#
# The origin of the midnight discontinuity remains
# uncertain and may reflect behavioural or data-related
# factors. A dedicated sensitivity analysis is warranted.
#
# Absolute evening peak consumption decreases from
# 1.7561 to 1.6867 kWh/day, corresponding to a mean
# change of -0.0694 kWh/day.
#
# The associated percentile bootstrap confidence
# interval is [-0.08596, -0.05323] kWh/day.
#
# All six evening peak intervals exhibit negative
# changes according to the simultaneous absolute
# bootstrap confidence band.
#
# The mean normalised evening consumption share
# decreases from 18.2837% to 18.1353%.
# The estimated change is -0.1484 percentage points,
# with a marginal percentile bootstrap confidence
# interval of [-0.23805, -0.05078].
#
# Although no individual normalised evening interval
# is significant according to the simultaneous band,
# the aggregated evening share change is statistically
# detectable.
#
# This distinction illustrates how inference on an
# aggregated functional parameter may reveal changes
# that are not individually detectable under simultaneous
# pointwise inference.
#
# Standard tariff households therefore exhibit both
# lower absolute evening consumption and a lower
# relative allocation of consumption to the evening
# peak window, despite the absence of dynamic pricing.
#
# These findings further motivate the functional
# Difference-in-Differences approach, since temporal
# changes in consumption levels and allocation cannot
# automatically be attributed to dynamic tariff exposure.
#
# The absolute functional changes exactly reproduce
# the previously estimated scalar changes in mean daily
# consumption and evening peak energy, up to numerical
# precision.
#
# Normalised mean changes and bootstrap mean functions
# satisfy the zero-sum constraint.
#
# Greater inferential emphasis is placed on bootstrap
# confidence bands because sign-flip inference requires
# symmetry under the relevant null hypotheses.
#
# Simultaneous bootstrap coverage refers separately
# to each functional representation on the observed
# 48-point grid.
#
# The results do not establish causal temporal effects,
# physical load shifting or the validity of the parallel
# trends assumption.

# ============================================================
# 6. PRE-TREND DIAGNOSTICS
# ============================================================
# Research question:
# Did standard and future dynamic tariff households
# exhibit comparable consumption trends before the
# introduction of dynamic pricing?
#
# Inferential strategy:
# - Monthly pre-treatment consumption profiles.
# - Scalar placebo Difference-in-Differences.
# - Independent two-sample permutation tests.
# - Household-level bootstrap confidence intervals.
# - ACORN-specific and standardised placebo estimates.
# - Functional placebo Difference-in-Differences.
#
# The placebo intervention is defined as 1 October 2012.
# Both groups are unexposed to dynamic pricing throughout
# the placebo observation period.
#
# Failure to reject a placebo null hypothesis does not
# establish the parallel trends assumption.


# ------------------------------------------------------------
# A. Load and verify pre-treatment daily data
# ------------------------------------------------------------

# Load the cleaned daily household observations
hh_final <- readRDS(
  file.path(cleaned_dir, "hh_final.rds")
)

# Define the placebo observation periods
placebo_pre_months <- 7:9
placebo_post_months <- 10:12

placebo_periods <- c("Pre", "Post")

placebo_expected_days <- c(
  Pre = 92L,
  Post = 92L
)

# Define minimum period-specific coverage
placebo_minimum_coverage <- 0.95

placebo_minimum_days <- ceiling(
  placebo_expected_days *
    placebo_minimum_coverage
)

# Identify the required half-hourly columns
placebo_hh_columns <- paired_curves$hh_columns

# Verify the required variables
placebo_required_columns <- c(
  "LCLid",
  "year",
  "month",
  "day",
  "daily_total",
  placebo_hh_columns
)

stopifnot(
  all(
    placebo_required_columns %in%
      names(hh_final)
  )
)

# Retain only pre-treatment observations
placebo_daily <- hh_final[
  hh_final$year == baseline_year &
    hh_final$month %in%
    c(placebo_pre_months, placebo_post_months) &
    hh_final$LCLid %in% analysis_ids,
  placebo_required_columns
]

# Define the fictitious intervention period
placebo_daily$Period <- factor(
  ifelse(
    placebo_daily$month %in%
      placebo_pre_months,
    "Pre",
    "Post"
  ),
  levels = placebo_periods
)

# Verify the pre-treatment dataset
stopifnot(
  all(placebo_daily$year == baseline_year),
  
  all(placebo_daily$LCLid %in% analysis_ids),
  
  all(is.finite(placebo_daily$daily_total)),
  
  all(placebo_daily$daily_total >= 0),
  
  !anyDuplicated(
    placebo_daily[, c("LCLid", "day")]
  )
)

# Summarise the available observations
print(dim(placebo_daily))

print(
  table(placebo_daily$Period)
)

print(
  table(placebo_daily$month)
)

print(placebo_minimum_days)

# ------------------------------------------------------------
# B. Define the eligible placebo sample
# ------------------------------------------------------------

# Count available days by household and placebo period
placebo_coverage <- table(
  factor(
    placebo_daily$LCLid,
    levels = analysis_ids
  ),
  placebo_daily$Period
)

# Verify period-specific coverage
stopifnot(
  all(placebo_coverage[, "Pre"] <=
        placebo_expected_days["Pre"]),
  
  all(placebo_coverage[, "Post"] <=
        placebo_expected_days["Post"])
)

# Identify households satisfying both coverage criteria
placebo_eligible <- (
  placebo_coverage[, "Pre"] >=
    placebo_minimum_days["Pre"]
) & (
  placebo_coverage[, "Post"] >=
    placebo_minimum_days["Post"]
)

# Retain eligible household identifiers
placebo_ids <- analysis_ids[
  placebo_eligible
]

# Construct aligned household metadata
placebo_households <- analysis_households[
  match(placebo_ids, analysis_ids),
  ,
  drop = FALSE
]

rownames(placebo_households) <- NULL

# Construct the placebo analytical dataset
placebo_daily <- placebo_daily[
  placebo_daily$LCLid %in% placebo_ids,
  ,
  drop = FALSE
]

# Verify household alignment
stopifnot(
  identical(
    placebo_households$LCLid,
    placebo_ids
  ),
  
  !anyDuplicated(placebo_ids),
  
  all(
    placebo_coverage[
      placebo_ids, "Pre"
    ] >= placebo_minimum_days["Pre"]
  ),
  
  all(
    placebo_coverage[
      placebo_ids, "Post"
    ] >= placebo_minimum_days["Post"]
  )
)

# Summarise placebo sample retention
placebo_sample_summary <- data.frame(
  Tariff = tariff_groups,
  
  N_main = as.integer(
    table(
      factor(
        analysis_households$stdorToU,
        levels = tariff_groups
      )
    )
  ),
  
  N_placebo = as.integer(
    table(
      factor(
        placebo_households$stdorToU,
        levels = tariff_groups
      )
    )
  )
)

placebo_sample_summary$N_excluded <-
  placebo_sample_summary$N_main -
  placebo_sample_summary$N_placebo

placebo_sample_summary$Retention_percentage <-
  100 *
  placebo_sample_summary$N_placebo /
  placebo_sample_summary$N_main

print(placebo_sample_summary)

# Inspect socioeconomic composition
placebo_acorn_table <- with(
  placebo_households,
  table(stdorToU, Acorn_grouped)
)

print(placebo_acorn_table)

print(
  round(
    100 * prop.table(
      placebo_acorn_table,
      margin = 1
    ),
    2
  )
)

# Define independent tariff group indices
placebo_std_indices <- which(
  placebo_households$stdorToU == "Std"
)

placebo_tou_indices <- which(
  placebo_households$stdorToU == "ToU"
)

stopifnot(
  length(placebo_std_indices) > 1,
  length(placebo_tou_indices) > 1
)

# ------------------------------------------------------------
# C. Construct monthly pre-treatment consumption trends
# ------------------------------------------------------------

# Calculate household-specific monthly mean consumption
placebo_monthly_household <- aggregate(
  daily_total ~ LCLid + month,
  data = placebo_daily,
  FUN = mean
)

names(placebo_monthly_household)[3] <-
  "Mean_daily_consumption"

# Attach household-level tariff and ACORN information
placebo_monthly_metadata_index <- match(
  placebo_monthly_household$LCLid,
  placebo_ids
)

stopifnot(
  !anyNA(placebo_monthly_metadata_index)
)

placebo_monthly_household$stdorToU <-
  placebo_households$stdorToU[
    placebo_monthly_metadata_index
  ]

placebo_monthly_household$Acorn_grouped <-
  placebo_households$Acorn_grouped[
    placebo_monthly_metadata_index
  ]

# Verify that each household contributes all six months
stopifnot(
  all(
    table(
      placebo_monthly_household$LCLid
    ) == 6L
  ),
  
  nrow(placebo_monthly_household) ==
    6L * length(placebo_ids)
)

# Calculate group-specific monthly mean consumption
placebo_monthly_summary <- aggregate(
  Mean_daily_consumption ~ month + stdorToU,
  data = placebo_monthly_household,
  FUN = mean
)

# Calculate monthly household-level standard errors
placebo_monthly_se <- aggregate(
  Mean_daily_consumption ~ month + stdorToU,
  data = placebo_monthly_household,
  FUN = function(x) sd(x) / sqrt(length(x))
)

placebo_monthly_summary$Standard_error <-
  placebo_monthly_se$Mean_daily_consumption

# Construct monthly between-group contrasts
placebo_monthly_gap <- data.frame(
  Month = 7:12
)

placebo_monthly_gap$Mean_Std <- with(
  placebo_monthly_summary,
  Mean_daily_consumption[
    match(
      7:12,
      month[stdorToU == "Std"]
    ) +
      0L
  ]
)

# Explicitly align monthly group summaries
placebo_monthly_std <- subset(
  placebo_monthly_summary,
  stdorToU == "Std"
)

placebo_monthly_tou <- subset(
  placebo_monthly_summary,
  stdorToU == "ToU"
)

placebo_monthly_gap$Mean_Std <-
  placebo_monthly_std$Mean_daily_consumption[
    match(
      placebo_monthly_gap$Month,
      placebo_monthly_std$month
    )
  ]

placebo_monthly_gap$Mean_ToU <-
  placebo_monthly_tou$Mean_daily_consumption[
    match(
      placebo_monthly_gap$Month,
      placebo_monthly_tou$month
    )
  ]

# Calculate the monthly consumption gap
placebo_monthly_gap$Gap <-
  placebo_monthly_gap$Mean_ToU -
  placebo_monthly_gap$Mean_Std

# Calculate changes relative to July
placebo_monthly_gap$Std_change_from_July <-
  placebo_monthly_gap$Mean_Std -
  placebo_monthly_gap$Mean_Std[1]

placebo_monthly_gap$ToU_change_from_July <-
  placebo_monthly_gap$Mean_ToU -
  placebo_monthly_gap$Mean_ToU[1]

placebo_monthly_gap$Gap_change_from_July <-
  placebo_monthly_gap$Gap -
  placebo_monthly_gap$Gap[1]

stopifnot(
  all(is.finite(
    as.matrix(placebo_monthly_gap)
  ))
)

print(placebo_monthly_summary)

print(placebo_monthly_gap)

# ------------------------------------------------------------
# D. Construct household-level placebo outcomes
# ------------------------------------------------------------

# Define the half-hourly evening peak columns
placebo_peak_columns <- placebo_hh_columns[
  evening_peak_indices
]

# Calculate daily evening peak energy
placebo_daily$Evening_peak_energy <- rowSums(
  placebo_daily[
    , placebo_peak_columns,
    drop = FALSE
  ]
)

# Calculate the daily evening consumption share
placebo_daily$Evening_consumption_share <-
  NA_real_

placebo_positive_days <- which(
  placebo_daily$daily_total > 0
)

placebo_daily$Evening_consumption_share[
  placebo_positive_days
] <- 100 *
  placebo_daily$Evening_peak_energy[
    placebo_positive_days
  ] /
  placebo_daily$daily_total[
    placebo_positive_days
  ]

# Verify daily outcomes
stopifnot(
  all(
    placebo_daily$Evening_peak_energy >= 0
  ),
  
  all(
    placebo_daily$Evening_peak_energy <=
      placebo_daily$daily_total +
      analysis_tolerance
  ),
  
  all(
    placebo_daily$Evening_consumption_share[
      placebo_positive_days
    ] >= 0
  ),
  
  all(
    placebo_daily$Evening_consumption_share[
      placebo_positive_days
    ] <= 100 + analysis_tolerance
  )
)

# Define the placebo scalar outcomes
placebo_outcome_columns <- c(
  mean_daily_consumption = "daily_total",
  evening_peak_energy = "Evening_peak_energy",
  evening_consumption_share =
    "Evening_consumption_share"
)

placebo_primary_outcome <-
  "mean_daily_consumption"

placebo_secondary_outcomes <- setdiff(
  names(placebo_outcome_columns),
  placebo_primary_outcome
)

# Define a mean function preserving undefined outcomes
placebo_valid_mean <- function(x) {
  
  valid <- is.finite(x)
  
  if (!any(valid)) {
    return(NA_real_)
  }
  
  mean(x[valid])
}

# Construct the household-period indicators
placebo_period_indicators <- aggregate(
  placebo_daily[
    , unname(placebo_outcome_columns),
    drop = FALSE
  ],
  
  by = list(
    LCLid = placebo_daily$LCLid,
    Period = placebo_daily$Period
  ),
  
  FUN = placebo_valid_mean
)

# Verify the household-period structure
stopifnot(
  nrow(placebo_period_indicators) ==
    2L * length(placebo_ids),
  
  !anyDuplicated(
    placebo_period_indicators[
      , c("LCLid", "Period")
    ]
  )
)

# Separate the two placebo periods
placebo_pre <- subset(
  placebo_period_indicators,
  Period == "Pre"
)

placebo_post <- subset(
  placebo_period_indicators,
  Period == "Post"
)

# Align both periods by household
placebo_pre <- placebo_pre[
  match(placebo_ids, placebo_pre$LCLid),
  ,
  drop = FALSE
]

placebo_post <- placebo_post[
  match(placebo_ids, placebo_post$LCLid),
  ,
  drop = FALSE
]

stopifnot(
  identical(placebo_pre$LCLid, placebo_ids),
  identical(placebo_post$LCLid, placebo_ids)
)

# Construct paired placebo outcomes
placebo_scalar_outcomes <- placebo_households

for (outcome in names(placebo_outcome_columns)) {
  
  source_column <- placebo_outcome_columns[[outcome]]
  
  pre_values <- placebo_pre[[source_column]]
  post_values <- placebo_post[[source_column]]
  
  placebo_scalar_outcomes[[
    paste0(outcome, "_pre")
  ]] <- pre_values
  
  placebo_scalar_outcomes[[
    paste0(outcome, "_post")
  ]] <- post_values
  
  placebo_scalar_outcomes[[
    paste0(outcome, "_change")
  ]] <- post_values - pre_values
}

# Summarise outcome-specific availability
placebo_scalar_availability <- do.call(
  rbind,
  lapply(
    names(placebo_outcome_columns),
    function(outcome) {
      
      values <- placebo_scalar_outcomes[[
        paste0(outcome, "_change")
      ]]
      
      data.frame(
        Outcome = outcome,
        
        N_Std = sum(
          is.finite(
            values[placebo_std_indices]
          )
        ),
        
        N_ToU = sum(
          is.finite(
            values[placebo_tou_indices]
          )
        ),
        
        N_missing = sum(
          !is.finite(values)
        )
      )
    }
  )
)

rownames(placebo_scalar_availability) <- NULL

print(placebo_scalar_availability)

print(
  summary(
    placebo_scalar_outcomes[
      , paste0(
        names(placebo_outcome_columns),
        "_change"
      )
    ]
  )
)

# Verify complete availability of the primary outcome
stopifnot(
  all(
    is.finite(
      placebo_scalar_outcomes$
        mean_daily_consumption_change
    )
  )
)

# ------------------------------------------------------------
# E. Perform scalar placebo inference
# ------------------------------------------------------------

analyse_placebo_scalar <- function(
    outcome,
    outcome_index
) {
  
  # Identify complete paired observations
  changes <- placebo_scalar_outcomes[[
    paste0(outcome, "_change")
  ]]
  
  pre_values <- placebo_scalar_outcomes[[
    paste0(outcome, "_pre")
  ]]
  
  post_values <- placebo_scalar_outcomes[[
    paste0(outcome, "_post")
  ]]
  
  valid_std <- placebo_std_indices[
    is.finite(changes[placebo_std_indices])
  ]
  
  valid_tou <- placebo_tou_indices[
    is.finite(changes[placebo_tou_indices])
  ]
  
  x <- changes[valid_tou]
  y <- changes[valid_std]
  
  stopifnot(
    length(x) > 1,
    length(y) > 1
  )
  
  # Calculate the observed placebo DiD
  observed_placebo <- mean(x) - mean(y)
  
  # Perform independent two-sample permutation inference
  set.seed(
    inference_seed + 800L + outcome_index
  )
  
  permutation_result <-
    baseline_mean_permutation(x, y)
  
  # Perform independent household-level bootstrap
  set.seed(
    inference_seed + 900L + outcome_index
  )
  
  bootstrap_result <-
    baseline_mean_bootstrap(x, y)
  
  # Verify the observed statistic
  stopifnot(
    abs(
      permutation_result$observed_difference -
        observed_placebo
    ) < analysis_tolerance
  )
  
  # Construct the scalar placebo summary
  outcome_summary <- data.frame(
    Outcome = outcome,
    
    Role = ifelse(
      outcome == placebo_primary_outcome,
      "Primary",
      "Secondary"
    ),
    
    N_Std = length(y),
    N_ToU = length(x),
    
    Mean_Std_pre = mean(
      pre_values[valid_std]
    ),
    
    Mean_Std_post = mean(
      post_values[valid_std]
    ),
    
    Mean_ToU_pre = mean(
      pre_values[valid_tou]
    ),
    
    Mean_ToU_post = mean(
      post_values[valid_tou]
    ),
    
    Mean_change_Std = mean(y),
    Mean_change_ToU = mean(x),
    
    SD_change_Std = sd(y),
    SD_change_ToU = sd(x),
    
    Placebo_DiD = observed_placebo,
    
    Permutation_statistic =
      permutation_result$observed_statistic,
    
    Extreme_permutations =
      permutation_result$extreme_permutations,
    
    Permutation_p_value =
      permutation_result$p_value,
    
    Bootstrap_SE =
      bootstrap_result$bootstrap_se,
    
    CI_lower = bootstrap_result$lower,
    CI_upper = bootstrap_result$upper
  )
  
  list(
    summary = outcome_summary,
    permutation = permutation_result,
    bootstrap = bootstrap_result
  )
}


# Run the placebo analyses
placebo_scalar_results <- setNames(
  lapply(
    seq_along(placebo_outcome_columns),
    function(k) {
      
      analyse_placebo_scalar(
        outcome = names(
          placebo_outcome_columns
        )[k],
        
        outcome_index = k
      )
    }
  ),
  names(placebo_outcome_columns)
)

# Combine the scalar results
placebo_scalar_summary <- do.call(
  rbind,
  lapply(
    placebo_scalar_results,
    function(result) result$summary
  )
)

rownames(placebo_scalar_summary) <- NULL

# Identify the primary and secondary outcomes
placebo_primary_index <- which(
  placebo_scalar_summary$Outcome ==
    placebo_primary_outcome
)

placebo_secondary_indices <- which(
  placebo_scalar_summary$Outcome %in%
    placebo_secondary_outcomes
)

# Adjust secondary permutation p-values
placebo_scalar_summary$Adjusted_p_value <-
  placebo_scalar_summary$Permutation_p_value

placebo_scalar_summary$Adjusted_p_value[
  placebo_secondary_indices
] <- p.adjust(
  placebo_scalar_summary$Permutation_p_value[
    placebo_secondary_indices
  ],
  method = "holm"
)

placebo_scalar_summary$Permutation_reject <-
  placebo_scalar_summary$Adjusted_p_value <= alpha

placebo_scalar_summary$CI_excludes_zero <-
  placebo_scalar_summary$CI_lower > 0 |
  placebo_scalar_summary$CI_upper < 0

print(placebo_scalar_summary)

# Print the primary placebo result separately
print(
  placebo_scalar_summary[
    placebo_primary_index,
    ,
    drop = FALSE
  ]
)

# ------------------------------------------------------------
# F. Investigate ACORN-specific pre-treatment changes
# ------------------------------------------------------------

placebo_acorn_results <- setNames(
  vector(
    "list",
    length(valid_acorn_groups)
  ),
  valid_acorn_groups
)

for (k in seq_along(valid_acorn_groups)) {
  
  acorn_group <- valid_acorn_groups[k]
  
  # Identify households in the current ACORN group
  std_group <- which(
    placebo_households$stdorToU == "Std" &
      placebo_households$Acorn_grouped ==
      acorn_group
  )
  
  tou_group <- which(
    placebo_households$stdorToU == "ToU" &
      placebo_households$Acorn_grouped ==
      acorn_group
  )
  
  # Extract primary placebo changes
  x <- placebo_scalar_outcomes$
    mean_daily_consumption_change[tou_group]
  
  y <- placebo_scalar_outcomes$
    mean_daily_consumption_change[std_group]
  
  stopifnot(
    length(x) > 1,
    length(y) > 1,
    all(is.finite(x)),
    all(is.finite(y))
  )
  
  # Perform within-ACORN permutation inference
  set.seed(
    inference_seed + 1000L + k
  )
  
  permutation_result <-
    baseline_mean_permutation(x, y)
  
  # Perform within-ACORN bootstrap inference
  set.seed(
    inference_seed + 1100L + k
  )
  
  bootstrap_result <-
    baseline_mean_bootstrap(x, y)
  
  placebo_acorn_results[[acorn_group]] <- list(
    
    summary = data.frame(
      Acorn_grouped = acorn_group,
      
      N_Std = length(y),
      N_ToU = length(x),
      
      Mean_change_Std = mean(y),
      Mean_change_ToU = mean(x),
      
      Placebo_DiD = mean(x) - mean(y),
      
      Permutation_p_value =
        permutation_result$p_value,
      
      Bootstrap_SE =
        bootstrap_result$bootstrap_se,
      
      CI_lower = bootstrap_result$lower,
      CI_upper = bootstrap_result$upper
    ),
    
    permutation = permutation_result,
    bootstrap = bootstrap_result
  )
}

# Combine ACORN-specific placebo results
placebo_acorn_summary <- do.call(
  rbind,
  lapply(
    placebo_acorn_results,
    function(result) result$summary
  )
)

rownames(placebo_acorn_summary) <- NULL

# Adjust for the three ACORN-specific comparisons
placebo_acorn_summary$Adjusted_p_value <-
  p.adjust(
    placebo_acorn_summary$Permutation_p_value,
    method = "holm"
  )

placebo_acorn_summary$Permutation_reject <-
  placebo_acorn_summary$Adjusted_p_value <= alpha

print(placebo_acorn_summary)

# ------------------------------------------------------------
# G. Construct an ACORN-standardised placebo estimate
# ------------------------------------------------------------

# Calculate the empirical ACORN composition of ToU
placebo_acorn_weights <-
  placebo_acorn_summary$N_ToU /
  sum(placebo_acorn_summary$N_ToU)

names(placebo_acorn_weights) <-
  placebo_acorn_summary$Acorn_grouped

stopifnot(
  all(placebo_acorn_weights > 0),
  
  abs(
    sum(placebo_acorn_weights) - 1
  ) < analysis_tolerance
)

# Calculate the ACORN-standardised placebo contrast
placebo_standardised_estimate <- sum(
  placebo_acorn_weights *
    placebo_acorn_summary$Placebo_DiD
)

# Combine independent within-stratum bootstrap replicates
placebo_acorn_bootstrap_matrix <- do.call(
  cbind,
  lapply(
    placebo_acorn_results,
    function(result) {
      
      result$bootstrap$bootstrap_differences
    }
  )
)

stopifnot(
  nrow(placebo_acorn_bootstrap_matrix) ==
    n_bootstrap,
  
  identical(
    colnames(placebo_acorn_bootstrap_matrix),
    names(placebo_acorn_weights)
  ),
  
  all(
    is.finite(
      placebo_acorn_bootstrap_matrix
    )
  )
)

# Calculate the standardised bootstrap distribution
placebo_standardised_bootstrap <- as.vector(
  placebo_acorn_bootstrap_matrix %*%
    placebo_acorn_weights
)

# Calculate a marginal percentile confidence interval
placebo_standardised_ci <- quantile(
  placebo_standardised_bootstrap,
  probs = c(
    alpha / 2,
    1 - alpha / 2
  ),
  names = FALSE
)

# Extract the unadjusted primary placebo estimate
placebo_unadjusted_primary <-
  placebo_scalar_summary[
    placebo_primary_index,
    ,
    drop = FALSE
  ]

# Compare unadjusted and standardised estimates
placebo_standardisation_summary <- data.frame(
  Method = c(
    "Unadjusted",
    "ACORN-standardised"
  ),
  
  Placebo_DiD = c(
    placebo_unadjusted_primary$Placebo_DiD,
    placebo_standardised_estimate
  ),
  
  Bootstrap_SE = c(
    placebo_unadjusted_primary$Bootstrap_SE,
    sd(placebo_standardised_bootstrap)
  ),
  
  CI_lower = c(
    placebo_unadjusted_primary$CI_lower,
    placebo_standardised_ci[1]
  ),
  
  CI_upper = c(
    placebo_unadjusted_primary$CI_upper,
    placebo_standardised_ci[2]
  )
)

placebo_standardisation_summary$
  CI_excludes_zero <-
  placebo_standardisation_summary$CI_lower > 0 |
  placebo_standardisation_summary$CI_upper < 0

print(placebo_acorn_weights)

print(placebo_standardisation_summary)

# ------------------------------------------------------------
# H. Construct functional placebo difference curves
# ------------------------------------------------------------

# Extract the daily absolute consumption profiles
placebo_daily_absolute <- as.matrix(
  placebo_daily[
    , placebo_hh_columns,
    drop = FALSE
  ]
)

stopifnot(
  all(is.finite(placebo_daily_absolute)),
  all(placebo_daily_absolute >= 0)
)

# Construct daily normalised consumption profiles
placebo_daily_normalised <- matrix(
  NA_real_,
  nrow = nrow(placebo_daily_absolute),
  ncol = length(time_grid),
  dimnames = list(
    NULL,
    placebo_hh_columns
  )
)

placebo_daily_normalised[
  placebo_positive_days,
] <- 100 * sweep(
  placebo_daily_absolute[
    placebo_positive_days,
    ,
    drop = FALSE
  ],
  1,
  placebo_daily$daily_total[
    placebo_positive_days
  ],
  FUN = "/"
)

# Define the household-period profile aggregation
construct_placebo_profiles <- function(
    profiles,
    period,
    valid_rows
) {
  
  selected <- which(
    placebo_daily$Period == period &
      valid_rows
  )
  
  selected_ids <- placebo_daily$LCLid[
    selected
  ]
  
  # Sum complete daily curves within households
  profile_sums <- rowsum(
    profiles[selected, , drop = FALSE],
    group = selected_ids,
    reorder = TRUE
  )
  
  # Count valid days for each household
  profile_counts <- table(selected_ids)
  
  # Calculate household-specific mean curves
  profile_means <- sweep(
    profile_sums,
    1,
    as.numeric(
      profile_counts[
        rownames(profile_sums)
      ]
    ),
    FUN = "/"
  )
  
  # Align profiles with the placebo household sample
  output <- matrix(
    NA_real_,
    nrow = length(placebo_ids),
    ncol = length(time_grid),
    dimnames = list(
      placebo_ids,
      placebo_hh_columns
    )
  )
  
  output[
    match(
      rownames(profile_means),
      placebo_ids
    ),
  ] <- profile_means
  
  output
}


# Construct absolute placebo profiles
placebo_absolute_pre <- construct_placebo_profiles(
  profiles = placebo_daily_absolute,
  period = "Pre",
  valid_rows = rep(
    TRUE,
    nrow(placebo_daily)
  )
)

placebo_absolute_post <- construct_placebo_profiles(
  profiles = placebo_daily_absolute,
  period = "Post",
  valid_rows = rep(
    TRUE,
    nrow(placebo_daily)
  )
)

# Construct normalised placebo profiles
placebo_normalised_pre <- construct_placebo_profiles(
  profiles = placebo_daily_normalised,
  period = "Pre",
  valid_rows = placebo_daily$daily_total > 0
)

placebo_normalised_post <- construct_placebo_profiles(
  profiles = placebo_daily_normalised,
  period = "Post",
  valid_rows = placebo_daily$daily_total > 0
)

# Calculate paired functional differences
placebo_absolute_changes <-
  placebo_absolute_post -
  placebo_absolute_pre

placebo_normalised_changes <-
  placebo_normalised_post -
  placebo_normalised_pre

# Identify valid normalised functional pairs
placebo_valid_shape_pairs <-
  complete.cases(
    placebo_normalised_changes
  )

# Verify absolute functional availability
stopifnot(
  all(is.finite(placebo_absolute_changes)),
  
  identical(
    rownames(placebo_absolute_changes),
    placebo_ids
  ),
  
  identical(
    rownames(placebo_normalised_changes),
    placebo_ids
  )
)

# Verify absolute scalar-functional consistency
stopifnot(
  all(
    abs(
      rowSums(placebo_absolute_changes) -
        placebo_scalar_outcomes$
        mean_daily_consumption_change
    ) < analysis_tolerance
  )
)

# Verify the normalised zero-sum constraint
stopifnot(
  all(
    abs(
      rowSums(
        placebo_normalised_changes[
          placebo_valid_shape_pairs,
          ,
          drop = FALSE
        ]
      )
    ) < analysis_tolerance
  )
)

# Summarise functional placebo availability
placebo_functional_availability <- data.frame(
  Profile = c(
    "Absolute",
    "Normalised"
  ),
  
  N_Std = c(
    length(placebo_std_indices),
    
    sum(
      placebo_valid_shape_pairs[
        placebo_std_indices
      ]
    )
  ),
  
  N_ToU = c(
    length(placebo_tou_indices),
    
    sum(
      placebo_valid_shape_pairs[
        placebo_tou_indices
      ]
    )
  )
)

print(placebo_functional_availability)

# Release temporary daily profile matrices
rm(
  placebo_daily_absolute,
  placebo_daily_normalised
)

invisible(gc())

# ------------------------------------------------------------
# I. Define two-sample functional bootstrap inference
# ------------------------------------------------------------

two_sample_functional_bootstrap <- function(
    X,
    Y,
    B = n_bootstrap
) {
  
  stopifnot(
    is.matrix(X),
    is.matrix(Y),
    nrow(X) > 1,
    nrow(Y) > 1,
    ncol(X) == ncol(Y),
    all(is.finite(X)),
    all(is.finite(Y)),
    B > 1
  )
  
  n_x <- nrow(X)
  n_y <- nrow(Y)
  P <- ncol(X)
  
  # Calculate the observed mean difference function
  observed_difference <-
    colMeans(X) - colMeans(Y)
  
  # Calculate pointwise standard errors
  observed_se <- sqrt(
    apply(X, 2, var) / n_x +
      apply(Y, 2, var) / n_y
  )
  
  stopifnot(
    all(is.finite(observed_se)),
    all(observed_se > 0)
  )
  
  # Initialise bootstrap storage
  bootstrap_differences <- matrix(
    NA_real_,
    nrow = B,
    ncol = P
  )
  
  bootstrap_t <- matrix(
    NA_real_,
    nrow = B,
    ncol = P
  )
  
  # Resample complete curves independently by group
  for (b in seq_len(B)) {
    
    X_star <- X[
      sample.int(
        n_x,
        size = n_x,
        replace = TRUE
      ),
      ,
      drop = FALSE
    ]
    
    Y_star <- Y[
      sample.int(
        n_y,
        size = n_y,
        replace = TRUE
      ),
      ,
      drop = FALSE
    ]
    
    # Calculate the bootstrap mean difference function
    difference_star <-
      colMeans(X_star) -
      colMeans(Y_star)
    
    # Calculate bootstrap standard errors
    se_star <- sqrt(
      apply(X_star, 2, var) / n_x +
        apply(Y_star, 2, var) / n_y
    )
    
    stopifnot(
      all(is.finite(se_star)),
      all(se_star > 0)
    )
    
    bootstrap_differences[b, ] <-
      difference_star
    
    bootstrap_t[b, ] <- (
      difference_star -
        observed_difference
    ) / se_star
  }
  
  # Calculate pointwise bootstrap-t quantiles
  pointwise_quantiles <- apply(
    bootstrap_t,
    2,
    quantile,
    probs = c(
      alpha / 2,
      1 - alpha / 2
    ),
    names = FALSE
  )
  
  # Construct pointwise confidence intervals
  pointwise_lower <- observed_difference -
    pointwise_quantiles[2, ] *
    observed_se
  
  pointwise_upper <- observed_difference -
    pointwise_quantiles[1, ] *
    observed_se
  
  # Construct the maximum studentised statistic
  max_t_star <- apply(
    abs(bootstrap_t),
    1,
    max
  )
  
  # Calculate the simultaneous critical value
  simultaneous_critical_value <- unname(
    quantile(
      max_t_star,
      probs = 1 - alpha
    )
  )
  
  # Construct simultaneous confidence bands
  simultaneous_lower <- observed_difference -
    simultaneous_critical_value *
    observed_se
  
  simultaneous_upper <- observed_difference +
    simultaneous_critical_value *
    observed_se
  
  # Identify positions with local evidence
  pointwise_excludes_zero <-
    pointwise_lower > 0 |
    pointwise_upper < 0
  
  simultaneous_excludes_zero <-
    simultaneous_lower > 0 |
    simultaneous_upper < 0
  
  # Verify the bootstrap output
  stopifnot(
    all(is.finite(bootstrap_differences)),
    all(is.finite(bootstrap_t)),
    
    all(
      pointwise_lower <= pointwise_upper
    ),
    
    all(
      simultaneous_lower <= simultaneous_upper
    ),
    
    simultaneous_critical_value > 0
  )
  
  list(
    observed_difference =
      observed_difference,
    
    observed_se = observed_se,
    
    bootstrap_differences =
      bootstrap_differences,
    
    bootstrap_t = bootstrap_t,
    
    max_t_star = max_t_star,
    
    simultaneous_critical_value =
      simultaneous_critical_value,
    
    pointwise_lower = pointwise_lower,
    pointwise_upper = pointwise_upper,
    
    simultaneous_lower =
      simultaneous_lower,
    
    simultaneous_upper =
      simultaneous_upper,
    
    pointwise_excludes_zero =
      pointwise_excludes_zero,
    
    simultaneous_excludes_zero =
      simultaneous_excludes_zero
  )
}

# ------------------------------------------------------------
# J. Run functional placebo inference
# ------------------------------------------------------------

placebo_functional_matrices <- list(
  Absolute = placebo_absolute_changes,
  Normalised = placebo_normalised_changes
)

placebo_functional_results <- setNames(
  vector("list", 2L),
  names(placebo_functional_matrices)
)

for (k in seq_along(placebo_functional_matrices)) {
  
  profile_type <- names(
    placebo_functional_matrices
  )[k]
  
  D <- placebo_functional_matrices[[k]]
  
  # Identify valid household difference functions
  valid <- complete.cases(D)
  
  std_valid <- placebo_std_indices[
    valid[placebo_std_indices]
  ]
  
  tou_valid <- placebo_tou_indices[
    valid[placebo_tou_indices]
  ]
  
  X <- D[tou_valid, , drop = FALSE]
  Y <- D[std_valid, , drop = FALSE]
  
  message(
    "Analysing functional placebo: ",
    profile_type
  )
  
  # Perform independent functional bootstrap inference
  set.seed(
    inference_seed + 1200L + k
  )
  
  bootstrap_result <-
    two_sample_functional_bootstrap(X, Y)
  
  # Calculate the observed placebo difference function
  observed_difference <-
    bootstrap_result$observed_difference
  
  # Identify the largest absolute placebo difference
  max_index <- which.max(
    abs(observed_difference)
  )
  
  # Construct the local functional summary
  local_summary <- data.frame(
    Profile = profile_type,
    Time = time_grid,
    
    Mean_change_Std = colMeans(Y),
    Mean_change_ToU = colMeans(X),
    
    Placebo_DiD = observed_difference,
    
    Standard_error =
      bootstrap_result$observed_se,
    
    Pointwise_lower =
      bootstrap_result$pointwise_lower,
    
    Pointwise_upper =
      bootstrap_result$pointwise_upper,
    
    Simultaneous_lower =
      bootstrap_result$simultaneous_lower,
    
    Simultaneous_upper =
      bootstrap_result$simultaneous_upper,
    
    Pointwise_excludes_zero =
      bootstrap_result$pointwise_excludes_zero,
    
    Simultaneous_excludes_zero =
      bootstrap_result$simultaneous_excludes_zero
  )
  
  # Construct the global functional summary
  global_summary <- data.frame(
    Profile = profile_type,
    
    N_Std = nrow(Y),
    N_ToU = nrow(X),
    
    Squared_L2 = time_step *
      sum(observed_difference^2),
    
    Maximum_absolute_placebo =
      max(abs(observed_difference)),
    
    Time_maximum_placebo =
      time_grid[max_index],
    
    Signed_placebo_at_maximum =
      observed_difference[max_index],
    
    N_pointwise_exclusions = sum(
      local_summary$Pointwise_excludes_zero
    ),
    
    N_simultaneous_exclusions = sum(
      local_summary$Simultaneous_excludes_zero
    ),
    
    Global_band_reject = any(
      local_summary$Simultaneous_excludes_zero
    ),
    
    Simultaneous_critical_value =
      bootstrap_result$
      simultaneous_critical_value
  )
  
  placebo_functional_results[[profile_type]] <-
    list(
      global_summary = global_summary,
      local_summary = local_summary,
      bootstrap = bootstrap_result
    )
}

# Combine global functional summaries
placebo_functional_global_summary <- do.call(
  rbind,
  lapply(
    placebo_functional_results,
    function(result) result$global_summary
  )
)

rownames(placebo_functional_global_summary) <-
  NULL

print(placebo_functional_global_summary)

# Combine local functional summaries
placebo_functional_local_summary <- do.call(
  rbind,
  lapply(
    placebo_functional_results,
    function(result) result$local_summary
  )
)

rownames(placebo_functional_local_summary) <-
  NULL

# Identify significant functional placebo regions
placebo_functional_regions <- lapply(
  placebo_functional_results,
  function(result) {
    
    local <- result$local_summary
    
    list(
      
      Pointwise_negative =
        identify_functional_regions(
          local$Pointwise_upper < 0
        ),
      
      Pointwise_positive =
        identify_functional_regions(
          local$Pointwise_lower > 0
        ),
      
      Simultaneous_negative =
        identify_functional_regions(
          local$Simultaneous_upper < 0
        ),
      
      Simultaneous_positive =
        identify_functional_regions(
          local$Simultaneous_lower > 0
        )
    )
  }
)

print(placebo_functional_regions)

# ------------------------------------------------------------
# K. Final validation of placebo inference
# ------------------------------------------------------------

# Verify the primary scalar placebo estimate
placebo_primary_estimate <-
  placebo_scalar_summary$Placebo_DiD[
    placebo_primary_index
  ]

# Verify absolute scalar-functional consistency
placebo_functional_total <- sum(
  placebo_functional_results$
    Absolute$local_summary$Placebo_DiD
)

stopifnot(
  abs(
    placebo_functional_total -
      placebo_primary_estimate
  ) < analysis_tolerance
)

# Verify normalised functional consistency
placebo_functional_normalised_total <- sum(
  placebo_functional_results$
    Normalised$local_summary$Placebo_DiD
)

stopifnot(
  abs(
    placebo_functional_normalised_total
  ) < analysis_tolerance
)

# Verify normalised bootstrap constraints
stopifnot(
  all(
    abs(
      rowSums(
        placebo_functional_results$
          Normalised$bootstrap$
          bootstrap_differences
      )
    ) < analysis_tolerance
  )
)

# Verify absolute evening peak consistency
placebo_functional_peak <- sum(
  placebo_functional_results$
    Absolute$local_summary$Placebo_DiD[
      evening_peak_indices
    ]
)

placebo_scalar_peak <-
  placebo_scalar_summary$Placebo_DiD[
    placebo_scalar_summary$Outcome ==
      "evening_peak_energy"
  ]

stopifnot(
  abs(
    placebo_functional_peak -
      placebo_scalar_peak
  ) < analysis_tolerance
)

# Verify normalised evening share consistency
placebo_functional_peak_share <- sum(
  placebo_functional_results$
    Normalised$local_summary$Placebo_DiD[
      evening_peak_indices
    ]
)

placebo_scalar_peak_share <-
  placebo_scalar_summary$Placebo_DiD[
    placebo_scalar_summary$Outcome ==
      "evening_consumption_share"
  ]

stopifnot(
  abs(
    placebo_functional_peak_share -
      placebo_scalar_peak_share
  ) < analysis_tolerance
)

# Summarise scalar-functional consistency
placebo_consistency_summary <- data.frame(
  Quantity = c(
    "Mean daily consumption",
    "Evening peak energy",
    "Evening consumption share",
    "Normalised total"
  ),
  
  Scalar_reference = c(
    placebo_primary_estimate,
    placebo_scalar_peak,
    placebo_scalar_peak_share,
    0
  ),
  
  Functional_estimate = c(
    placebo_functional_total,
    placebo_functional_peak,
    placebo_functional_peak_share,
    placebo_functional_normalised_total
  )
)

print(placebo_consistency_summary)

# Verify primary p-value preservation
stopifnot(
  placebo_scalar_summary$Adjusted_p_value[
    placebo_primary_index
  ] ==
    placebo_scalar_summary$Permutation_p_value[
      placebo_primary_index
    ]
)

# Verify confidence interval ordering
stopifnot(
  all(
    placebo_scalar_summary$CI_lower <=
      placebo_scalar_summary$CI_upper
  ),
  
  all(
    placebo_acorn_summary$CI_lower <=
      placebo_acorn_summary$CI_upper
  ),
  
  all(
    placebo_standardisation_summary$CI_lower <=
      placebo_standardisation_summary$CI_upper
  )
)

# Verify functional sample availability
stopifnot(
  all(
    placebo_functional_global_summary$N_Std ==
      placebo_functional_availability$N_Std
  ),
  
  all(
    placebo_functional_global_summary$N_ToU ==
      placebo_functional_availability$N_ToU
  )
)

message(
  "Pre-trend diagnostics completed successfully."
)

# ------------------------------------------------------------
# L. Plot monthly pre-treatment trends
# ------------------------------------------------------------

placebo_monthly_figure <- file.path(
  baseline_figures_dir,
  "placebo_monthly_trends.png"
)

png(
  filename = placebo_monthly_figure,
  width = 2400,
  height = 2700,
  res = 300
)

par(
  mfrow = c(3, 1),
  mar = c(4, 5, 3, 2)
)

month_labels <- month.abb[7:12]

# Panel 1: Monthly consumption levels
plot(
  placebo_monthly_gap$Month,
  placebo_monthly_gap$Mean_Std,
  type = "n",
  xaxt = "n",
  ylim = range(
    placebo_monthly_gap$Mean_Std,
    placebo_monthly_gap$Mean_ToU
  ),
  xlab = "",
  ylab = "Mean consumption (kWh/day)",
  main = "Pre-treatment consumption levels"
)

axis(1, at = 7:12, labels = month_labels)

abline(v = 9.5, lty = 2, col = "grey50")

lines(
  placebo_monthly_gap$Month,
  placebo_monthly_gap$Mean_Std,
  type = "b",
  pch = 19,
  lwd = 2,
  col = tariff_colours["Std"]
)

lines(
  placebo_monthly_gap$Month,
  placebo_monthly_gap$Mean_ToU,
  type = "b",
  pch = 19,
  lwd = 2,
  col = tariff_colours["ToU"]
)

legend(
  "topleft",
  legend = c("Std", "Future ToU"),
  col = tariff_colours[c("Std", "ToU")],
  lwd = 2,
  pch = 19,
  bty = "n"
)

# Panel 2: Changes relative to July
plot(
  placebo_monthly_gap$Month,
  placebo_monthly_gap$Std_change_from_July,
  type = "n",
  xaxt = "n",
  ylim = range(
    placebo_monthly_gap$Std_change_from_July,
    placebo_monthly_gap$ToU_change_from_July
  ),
  xlab = "",
  ylab = "Change from July (kWh/day)",
  main = "Pre-treatment trends relative to July"
)

axis(1, at = 7:12, labels = month_labels)

abline(h = 0, col = "grey60")
abline(v = 9.5, lty = 2, col = "grey50")

lines(
  placebo_monthly_gap$Month,
  placebo_monthly_gap$Std_change_from_July,
  type = "b",
  pch = 19,
  lwd = 2,
  col = tariff_colours["Std"]
)

lines(
  placebo_monthly_gap$Month,
  placebo_monthly_gap$ToU_change_from_July,
  type = "b",
  pch = 19,
  lwd = 2,
  col = tariff_colours["ToU"]
)

# Panel 3: Monthly between-group gap
plot(
  placebo_monthly_gap$Month,
  placebo_monthly_gap$Gap,
  type = "b",
  pch = 19,
  lwd = 2,
  col = tariff_colours["ToU"],
  xaxt = "n",
  ylim = range(0, placebo_monthly_gap$Gap),
  xlab = "Month in 2012",
  ylab = "ToU - Std (kWh/day)",
  main = "Monthly pre-treatment consumption gap"
)

axis(1, at = 7:12, labels = month_labels)

abline(h = 0, lty = 2, col = "grey60")
abline(v = 9.5, lty = 2, col = "grey50")

dev.off()

# ------------------------------------------------------------
# M. Plot scalar placebo estimates
# ------------------------------------------------------------

placebo_forest_data <- rbind(
  data.frame(
    Label = placebo_standardisation_summary$Method,
    Estimate = placebo_standardisation_summary$Placebo_DiD,
    Lower = placebo_standardisation_summary$CI_lower,
    Upper = placebo_standardisation_summary$CI_upper
  ),
  data.frame(
    Label = placebo_acorn_summary$Acorn_grouped,
    Estimate = placebo_acorn_summary$Placebo_DiD,
    Lower = placebo_acorn_summary$CI_lower,
    Upper = placebo_acorn_summary$CI_upper
  )
)

placebo_forest_positions <- rev(
  seq_len(nrow(placebo_forest_data))
)

placebo_scalar_figure <- file.path(
  baseline_figures_dir,
  "placebo_scalar_estimates.png"
)

png(
  filename = placebo_scalar_figure,
  width = 2400,
  height = 1500,
  res = 300
)

par(mar = c(5, 10, 4, 2))

plot(
  placebo_forest_data$Estimate,
  placebo_forest_positions,
  type = "n",
  yaxt = "n",
  xlim = range(
    0,
    placebo_forest_data$Lower,
    placebo_forest_data$Upper
  ) + c(-0.1, 0.1),
  ylim = c(0.5, 5.5),
  xlab = "Placebo DiD (kWh/day)",
  ylab = "",
  main = "Pre-treatment placebo estimates"
)

axis(
  2,
  at = placebo_forest_positions,
  labels = placebo_forest_data$Label,
  las = 1
)

abline(v = 0, lty = 2, col = "grey50")
abline(h = 3.5, col = "grey85")

arrows(
  x0 = placebo_forest_data$Lower,
  y0 = placebo_forest_positions,
  x1 = placebo_forest_data$Upper,
  y1 = placebo_forest_positions,
  angle = 90,
  code = 3,
  length = 0.05,
  lwd = 2,
  col = tariff_colours["ToU"]
)

points(
  placebo_forest_data$Estimate,
  placebo_forest_positions,
  pch = c(18, 18, 19, 19, 19),
  cex = 1.5,
  col = tariff_colours["ToU"]
)

dev.off()

# ------------------------------------------------------------
# N. Plot functional placebo inference
# ------------------------------------------------------------

plot_functional_placebo <- function(
    result,
    profile_type,
    output_file
) {
  
  local <- result$local_summary
  
  profile_unit <- if (
    profile_type == "Absolute"
  ) {
    "kWh / half-hour"
  } else {
    "Percentage points"
  }
  
  simultaneous_regions <- identify_functional_regions(
    local$Simultaneous_excludes_zero
  )
  
  png(
    filename = output_file,
    width = 2400,
    height = 1800,
    res = 300
  )
  
  par(
    mfrow = c(2, 1),
    mar = c(4, 5, 3, 2)
  )
  
  # Panel 1: Group-specific seasonal changes
  plot(
    local$Time,
    local$Mean_change_Std,
    type = "n",
    xaxt = "n",
    xlim = c(0, 24),
    ylim = range(
      0,
      local$Mean_change_Std,
      local$Mean_change_ToU
    ),
    xlab = "",
    ylab = profile_unit,
    main = paste(
      profile_type,
      "- Pre-treatment seasonal changes"
    )
  )
  
  axis(
    1,
    at = seq(0, 24, by = 4),
    labels = sprintf(
      "%02d:00",
      seq(0, 24, by = 4)
    )
  )
  
  abline(h = 0, lty = 2, col = "grey60")
  
  lines(
    local$Time,
    local$Mean_change_Std,
    col = tariff_colours["Std"],
    lwd = 2
  )
  
  lines(
    local$Time,
    local$Mean_change_ToU,
    col = tariff_colours["ToU"],
    lwd = 2
  )
  
  legend(
    "topright",
    legend = c("Std", "Future ToU"),
    col = tariff_colours[c("Std", "ToU")],
    lwd = 2,
    bty = "n"
  )
  
  # Panel 2: Functional placebo contrast
  plot(
    local$Time,
    local$Placebo_DiD,
    type = "n",
    xaxt = "n",
    xlim = c(0, 24),
    ylim = range(
      0,
      local$Pointwise_lower,
      local$Pointwise_upper,
      local$Simultaneous_lower,
      local$Simultaneous_upper
    ),
    xlab = "Time of day",
    ylab = profile_unit,
    main = "Functional placebo DiD"
  )
  
  axis(
    1,
    at = seq(0, 24, by = 4),
    labels = sprintf(
      "%02d:00",
      seq(0, 24, by = 4)
    )
  )
  
  # Highlight simultaneous exclusion regions
  if (nrow(simultaneous_regions) > 0) {
    
    for (r in seq_len(nrow(simultaneous_regions))) {
      
      rect(
        xleft = simultaneous_regions$Start[r],
        ybottom = par("usr")[3],
        xright = simultaneous_regions$End[r],
        ytop = par("usr")[4],
        col = adjustcolor(
          "grey60",
          alpha.f = 0.18
        ),
        border = NA
      )
    }
  }
  
  # Simultaneous confidence band
  polygon(
    x = c(local$Time, rev(local$Time)),
    y = c(
      local$Simultaneous_lower,
      rev(local$Simultaneous_upper)
    ),
    col = adjustcolor(
      tariff_colours["ToU"],
      alpha.f = 0.15
    ),
    border = NA
  )
  
  # Pointwise confidence band
  polygon(
    x = c(local$Time, rev(local$Time)),
    y = c(
      local$Pointwise_lower,
      rev(local$Pointwise_upper)
    ),
    col = adjustcolor(
      tariff_colours["ToU"],
      alpha.f = 0.30
    ),
    border = NA
  )
  
  abline(h = 0, lty = 2, col = "grey40")
  
  lines(
    local$Time,
    local$Placebo_DiD,
    col = tariff_colours["ToU"],
    lwd = 2
  )
  
  legend(
    "bottomright",
    legend = c(
      "Placebo DiD",
      "95% pointwise CI",
      "95% simultaneous band",
      "Simultaneous exclusion"
    ),
    col = c(
      tariff_colours["ToU"],
      adjustcolor(
        tariff_colours["ToU"],
        alpha.f = 0.30
      ),
      adjustcolor(
        tariff_colours["ToU"],
        alpha.f = 0.15
      ),
      adjustcolor(
        "grey60",
        alpha.f = 0.18
      )
    ),
    lwd = c(2, 7, 7, 7),
    bty = "n",
    cex = 0.8
  )
  
  dev.off()
}

# Define output paths
placebo_absolute_figure <- file.path(
  baseline_figures_dir,
  "placebo_absolute_functional.png"
)

placebo_normalised_figure <- file.path(
  baseline_figures_dir,
  "placebo_normalised_functional.png"
)

# Plot absolute functional placebo results
plot_functional_placebo(
  result = placebo_functional_results$Absolute,
  profile_type = "Absolute",
  output_file = placebo_absolute_figure
)

# Plot normalised functional placebo results
plot_functional_placebo(
  result = placebo_functional_results$Normalised,
  profile_type = "Normalised",
  output_file = placebo_normalised_figure
)

# Verify figure creation
placebo_figure_files <- c(
  placebo_monthly_figure,
  placebo_scalar_figure,
  placebo_absolute_figure,
  placebo_normalised_figure
)

stopifnot(
  all(file.exists(placebo_figure_files)),
  all(file.info(placebo_figure_files)$size > 0)
)

print(placebo_figure_files)

message(
  "All placebo diagnostic figures saved successfully."
)

# Findings:
#
# The placebo analysis was conducted entirely within the
# pre-treatment year (2012), using July-September as the
# placebo pre-period and October-December as the placebo
# post-period. Both groups were still exposed to the
# standard tariff during these periods.
#
# The placebo sample includes 3,759 households, retaining
# approximately 95.65% of the main analytical sample.
# Retention rates are nearly identical between Std and ToU,
# and the socioeconomic composition remains similar to
# that of the main sample.
#
# Monthly consumption increases substantially towards
# winter in both groups. Despite differences in baseline
# consumption levels, the two groups display broadly
# similar aggregate seasonal trajectories.
#
# The primary scalar placebo DiD is -0.0187 kWh/day,
# with a permutation p-value of 0.9241 and a 95%
# bootstrap confidence interval of [-0.3699, 0.3543].
# No statistically significant differential change in
# mean daily consumption is detected before treatment.
#
# Neither evening peak energy nor evening consumption
# share exhibits a statistically significant placebo
# contrast after Holm adjustment. Their marginal
# bootstrap confidence intervals also include zero.
#
# Seasonal consumption changes differ substantially
# across ACORN categories, with Affluent households
# exhibiting larger increases than Adversity households.
# However, none of the within-ACORN placebo contrasts
# is statistically significant.
#
# Standardising the placebo contrast to the empirical
# ACORN composition of ToU households changes the
# estimate from -0.0187 to -0.1891 kWh/day.
# The standardised bootstrap confidence interval
# [-0.5569, 0.1929] still includes zero.
# This highlights the relevance of socioeconomic
# composition when comparing temporal changes.
#
# Functional placebo inference reveals a more complex
# pattern. The simultaneous confidence bands exclude
# zero at six half-hourly positions for absolute
# profiles and four positions for normalised profiles.
#
# Absolute profiles exhibit a significant negative
# placebo contrast between 00:30 and 03:30.
# Normalised profiles exhibit a negative contrast
# between 01:30 and 02:30 and a positive contrast
# between 23:00 and 24:00.
#
# These findings indicate that differential changes
# in intraday consumption patterns were already
# present before the introduction of dynamic pricing.
# Such differences may remain undetected when
# consumption is aggregated at the daily level.
#
# Scalar-functional consistency is verified for total
# daily consumption, evening peak energy and evening
# consumption share. Normalised functional contrasts
# and their bootstrap replicates satisfy the zero-sum
# constraint.
#
# Overall, the scalar placebo results provide
# supportive but inconclusive evidence for the
# parallel trends assumption at the aggregate level.
# Non-rejection does not establish equivalence or
# guarantee the absence of economically relevant
# pre-treatment differences.
#
# Functional placebo results raise concerns about
# parallel trends across the entire daily profile,
# particularly during overnight and late-evening
# intervals. Subsequent functional DiD estimates
# should therefore be interpreted cautiously.
#
# The placebo comparison captures within-year
# seasonal changes rather than the year-on-year
# counterfactual trends required by the main DiD.
# Consequently, it constitutes a diagnostic rather
# than a definitive validation of causal identification.
#
# Functional placebo inference remains unadjusted
# for ACORN composition. Further socioeconomic
# standardisation may help assess the robustness
# of the detected pre-treatment differences.

# ============================================================
# 7. ATTRITION AND SELECTION DIAGNOSTICS
# ============================================================
# Research question:
# Does the construction of the analytical sample introduce
# systematic selection differences between Std and ToU
# households?
#
# Secondary research questions:
# - Is household retention associated with tariff group?
# - Is household retention associated with socioeconomic
#   characteristics?
# - Do tariff-specific retention differences persist after
#   accounting for ACORN composition?
# - Do retained and excluded households exhibit different
#   baseline consumption characteristics?
#
# Statistical hypotheses:
# - H0: Household retention is independent of tariff group.
# - H0: Household retention is independent of ACORN category.
# - H0: Retention probabilities are equal between Std and
#   ToU households within each ACORN category.
# - H0: Baseline consumption indicators have the same
#   distribution among retained and excluded households
#   within each tariff group.
#
# Inferential strategy:
# - Pearson chi-squared permutation tests.
# - Cramer's V and adjusted Pearson residuals.
# - Two-sample permutation tests for retention differences.
# - Household-level bootstrap confidence intervals.
# - ACORN-standardised retention contrasts.
# - Two-sample permutation and Mann-Whitney tests for
#   baseline consumption comparisons.
# - Standardised mean differences.
# - Holm adjustment for multiple comparisons.
#
# Statistical unit:
# Individual household.
#
# Reference populations:
# - Original household population.
# - Initially eligible household population.
# - Final analytical sample.
#
# Methodological considerations:
# - The initially eligible population is the main reference
#   population for retention inference.
# - Baseline consumption comparisons are restricted to
#   households with sufficiently observed baseline periods.
# - Bootstrap resampling is performed independently within
#   the relevant household groups.
# - Permutation validity relies on exchangeability under
#   the corresponding null hypothesis.
# - Similar retention rates do not establish the absence
#   of selection bias.
# - Selection diagnostics are associational, not causal.
# ------------------------------------------------------------
# A. Reconstruct the original household population
# ------------------------------------------------------------

selection_household_clean <- readRDS(
  file.path(cleaned_dir, "household_clean.rds")
)

selection_cleaning_metadata <- readRDS(
  file.path(cleaned_dir, "cleaning_metadata.rds")
)

selection_exclusion_log <-
  selection_cleaning_metadata$household_exclusion_log

# Define the common household identifiers
selection_metadata_columns <- c(
  "LCLid",
  "stdorToU",
  "Acorn_grouped"
)

stopifnot(
  all(
    selection_metadata_columns %in%
      names(analysis_households)
  ),
  all(
    selection_metadata_columns %in%
      names(selection_exclusion_log)
  ),
  !anyDuplicated(selection_exclusion_log$LCLid),
  !anyDuplicated(selection_household_clean$LCLid)
)

# Construct retained household records
selection_retained <- analysis_households[
  , selection_metadata_columns,
  drop = FALSE
]

selection_retained$Retained <- 1L
selection_retained$Exclusion_reason <- "Retained"

# Construct excluded household records
selection_excluded <- selection_exclusion_log[
  , selection_metadata_columns,
  drop = FALSE
]

selection_excluded$Retained <- 0L

selection_excluded$Exclusion_reason <-
  as.character(
    selection_exclusion_log$exclusion_reason
  )

# Combine retained and excluded households
selection_population <- rbind(
  selection_retained,
  selection_excluded
)

rownames(selection_population) <- NULL

# Define initial eligibility
selection_population$Initially_eligible <-
  selection_population$LCLid %in%
  selection_household_clean$LCLid

# Verify the reconstructed population
stopifnot(
  !anyDuplicated(selection_population$LCLid),
  
  all(
    selection_population$stdorToU %in%
      tariff_groups
  ),
  
  sum(selection_population$Retained) ==
    length(analysis_ids),
  
  all(
    selection_population$Initially_eligible[
      selection_population$Retained == 1L
    ]
  ),
  
  setequal(
    selection_population$LCLid[
      selection_population$Retained == 1L
    ],
    analysis_ids
  ),
  
  sum(selection_population$Initially_eligible) ==
    nrow(selection_household_clean)
)

# Define the initially eligible population
selection_eligible <- selection_population[
  selection_population$Initially_eligible,
  ,
  drop = FALSE
]

stopifnot(
  all(
    selection_eligible$Acorn_grouped %in%
      valid_acorn_groups
  )
)

# Summarise the selection stages
selection_stage_summary <- data.frame(
  Population = c(
    "Original",
    "Initially eligible",
    "Final analytical"
  ),
  
  N_households = c(
    nrow(selection_population),
    nrow(selection_eligible),
    sum(selection_population$Retained)
  )
)

selection_stage_summary$Percentage_original <-
  100 *
  selection_stage_summary$N_households /
  nrow(selection_population)

print(selection_stage_summary)

print(
  table(
    selection_population$stdorToU,
    selection_population$Retained
  )
)

# ------------------------------------------------------------
# B. Describe the household selection process
# ------------------------------------------------------------

# Tabulate the recorded selection reasons
selection_reason_table <- with(
  selection_population,
  table(
    stdorToU,
    Exclusion_reason
  )
)

print(selection_reason_table)

# Express each reason relative to the original group size
selection_reason_percentages <- 100 *
  prop.table(
    selection_reason_table,
    margin = 1
  )

print(
  round(selection_reason_percentages, 3)
)

# Define a reusable retention summary function
summarise_selection_retention <- function(
    data,
    population_name
) {
  
  do.call(
    rbind,
    lapply(
      tariff_groups,
      function(group) {
        
        retained <- data$Retained[
          data$stdorToU == group
        ]
        
        stopifnot(length(retained) > 0)
        
        data.frame(
          Population = population_name,
          Tariff = group,
          N_total = length(retained),
          N_retained = sum(retained),
          N_excluded = sum(retained == 0L),
          Retention_percentage =
            100 * mean(retained)
        )
      }
    )
  )
}

# Compare retention under the two reference populations
selection_tariff_summary <- rbind(
  summarise_selection_retention(
    selection_population,
    "Original"
  ),
  summarise_selection_retention(
    selection_eligible,
    "Initially eligible"
  )
)

rownames(selection_tariff_summary) <- NULL

print(selection_tariff_summary)

# Inspect socioeconomic composition by retention status
selection_acorn_status_table <- with(
  selection_eligible,
  table(
    Acorn_grouped,
    Retained
  )
)

print(selection_acorn_status_table)

print(
  round(
    100 * prop.table(
      selection_acorn_status_table,
      margin = 2
    ),
    3
  )
)

# ------------------------------------------------------------
# C. Test association between tariff and retention
# ------------------------------------------------------------

selection_pearson_permutation <- function(
    group,
    retained,
    B = n_permutations
) {
  
  group <- droplevels(factor(group))
  retained <- as.integer(retained)
  
  stopifnot(
    length(group) == length(retained),
    !anyNA(group),
    all(retained %in% c(0L, 1L)),
    nlevels(group) > 1L,
    length(unique(retained)) == 2L
  )
  
  n <- length(retained)
  K <- nlevels(group)
  
  group_index <- as.integer(group)
  
  group_counts <- tabulate(
    group_index,
    nbins = K
  )
  
  # Construct the observed contingency table
  observed <- table(
    group,
    factor(retained, levels = c(0L, 1L))
  )
  
  # Calculate expected frequencies under independence
  expected <- outer(
    rowSums(observed),
    colSums(observed)
  ) / n
  
  stopifnot(all(expected > 0))
  
  # Calculate the observed Pearson statistic
  observed_statistic <- sum(
    (observed - expected)^2 / expected
  )
  
  # Initialise the permutation distribution
  permutation_statistics <- numeric(B)
  
  for (b in seq_len(B)) {
    
    # Permute retention labels across households
    retained_star <- retained[
      sample.int(n)
    ]
    
    # Count retained households within each group
    retained_counts <- tabulate(
      group_index[retained_star == 1L],
      nbins = K
    )
    
    observed_star <- cbind(
      group_counts - retained_counts,
      retained_counts
    )
    
    permutation_statistics[b] <- sum(
      (observed_star - expected)^2 /
        expected
    )
  }
  
  # Calculate the Monte Carlo permutation p-value
  extreme_permutations <- sum(
    permutation_statistics >=
      observed_statistic - 1e-10
  )
  
  permutation_p_value <- (
    extreme_permutations + 1
  ) / (B + 1)
  
  # Calculate the asymptotic reference result
  asymptotic_test <- suppressWarnings(
    chisq.test(
      observed,
      correct = FALSE
    )
  )
  
  stopifnot(
    abs(
      unname(asymptotic_test$statistic) -
        observed_statistic
    ) < analysis_tolerance
  )
  
  # Calculate Cramer's V
  cramers_v <- sqrt(
    observed_statistic /
      (n * min(K - 1L, 1L))
  )
  
  list(
    observed_table = observed,
    expected_table = expected,
    observed_statistic = observed_statistic,
    permutation_statistics =
      permutation_statistics,
    extreme_permutations =
      extreme_permutations,
    p_value = permutation_p_value,
    asymptotic_p_value =
      asymptotic_test$p.value,
    cramers_v = cramers_v,
    adjusted_residuals =
      asymptotic_test$stdres
  )
}

# Perform the primary tariff-retention association test
set.seed(inference_seed + 1301L)

selection_tariff_test <-
  selection_pearson_permutation(
    group = selection_eligible$stdorToU,
    retained = selection_eligible$Retained
  )

print(selection_tariff_test$observed_table)
print(selection_tariff_test$expected_table)

print(
  data.frame(
    Pearson_statistic =
      selection_tariff_test$observed_statistic,
    
    Permutation_p_value =
      selection_tariff_test$p_value,
    
    Asymptotic_p_value =
      selection_tariff_test$asymptotic_p_value,
    
    Cramers_V =
      selection_tariff_test$cramers_v
  )
)

print(selection_tariff_test$adjusted_residuals)

# ------------------------------------------------------------
# D. Estimate the tariff-specific retention difference
# ------------------------------------------------------------

selection_retention_contrast <- function(data) {
  
  x <- data$Retained[
    data$stdorToU == "ToU"
  ]
  
  y <- data$Retained[
    data$stdorToU == "Std"
  ]
  
  stopifnot(
    length(x) > 1L,
    length(y) > 1L
  )
  
  # Perform independent household-level bootstrap
  bootstrap_result <-
    baseline_mean_bootstrap(x, y)
  
  # Construct the retention effect summary
  result_summary <- data.frame(
    N_Std = length(y),
    N_ToU = length(x),
    
    N_retained_Std = sum(y),
    N_retained_ToU = sum(x),
    
    Retention_Std_pct = 100 * mean(y),
    Retention_ToU_pct = 100 * mean(x),
    
    Risk_difference_pp =
      100 * (mean(x) - mean(y)),
    
    Bootstrap_SE_pp =
      100 * bootstrap_result$bootstrap_se,
    
    CI_lower_pp =
      100 * bootstrap_result$lower,
    
    CI_upper_pp =
      100 * bootstrap_result$upper
  )
  
  list(
    summary = result_summary,
    bootstrap = bootstrap_result
  )
}

# Estimate retention differences in the original population
set.seed(inference_seed + 1401L)

selection_original_contrast <-
  selection_retention_contrast(
    selection_population
  )

# Estimate retention differences in the eligible population
set.seed(inference_seed + 1402L)

selection_eligible_contrast <-
  selection_retention_contrast(
    selection_eligible
  )

# Combine the two estimates
selection_retention_effect_summary <- rbind(
  data.frame(
    Population = "Original",
    selection_original_contrast$summary
  ),
  data.frame(
    Population = "Initially eligible",
    selection_eligible_contrast$summary
  )
)

rownames(selection_retention_effect_summary) <- NULL

print(selection_retention_effect_summary)

# ------------------------------------------------------------
# E. Test association between ACORN and retention
# ------------------------------------------------------------

set.seed(inference_seed + 1501L)

selection_acorn_test <-
  selection_pearson_permutation(
    group = selection_eligible$Acorn_grouped,
    retained = selection_eligible$Retained
  )

# Inspect observed and expected frequencies
print(selection_acorn_test$observed_table)
print(selection_acorn_test$expected_table)

# Summarise the association test
print(
  data.frame(
    Pearson_statistic =
      selection_acorn_test$observed_statistic,
    
    Permutation_p_value =
      selection_acorn_test$p_value,
    
    Asymptotic_p_value =
      selection_acorn_test$asymptotic_p_value,
    
    Cramers_V =
      selection_acorn_test$cramers_v
  )
)

# Inspect the adjusted Pearson residuals
print(selection_acorn_test$adjusted_residuals)

# Calculate retention within each socioeconomic category
selection_acorn_retention_summary <- do.call(
  rbind,
  lapply(
    valid_acorn_groups,
    function(acorn_group) {
      
      retained <- selection_eligible$Retained[
        selection_eligible$Acorn_grouped ==
          acorn_group
      ]
      
      data.frame(
        Acorn_grouped = acorn_group,
        N_total = length(retained),
        N_retained = sum(retained),
        N_excluded = sum(retained == 0L),
        Retention_percentage =
          100 * mean(retained)
      )
    }
  )
)

rownames(selection_acorn_retention_summary) <- NULL

print(selection_acorn_retention_summary)

# ------------------------------------------------------------
# F. Investigate tariff-specific retention within ACORN
# ------------------------------------------------------------

selection_acorn_results <- setNames(
  vector(
    "list",
    length(valid_acorn_groups)
  ),
  valid_acorn_groups
)

for (k in seq_along(valid_acorn_groups)) {
  
  acorn_group <- valid_acorn_groups[k]
  
  # Restrict the analysis to the current ACORN category
  acorn_data <- selection_eligible[
    selection_eligible$Acorn_grouped ==
      acorn_group,
    ,
    drop = FALSE
  ]
  
  # Extract binary retention outcomes
  x <- acorn_data$Retained[
    acorn_data$stdorToU == "ToU"
  ]
  
  y <- acorn_data$Retained[
    acorn_data$stdorToU == "Std"
  ]
  
  stopifnot(
    length(x) > 1L,
    length(y) > 1L
  )
  
  # Perform within-ACORN permutation inference
  set.seed(
    inference_seed + 1600L + k
  )
  
  permutation_result <-
    baseline_mean_permutation(x, y)
  
  # Estimate the retention difference
  set.seed(
    inference_seed + 1700L + k
  )
  
  contrast_result <-
    selection_retention_contrast(acorn_data)
  
  # Verify the observed difference
  stopifnot(
    abs(
      permutation_result$observed_difference -
        contrast_result$summary$
        Risk_difference_pp / 100
    ) < analysis_tolerance
  )
  
  # Store the ACORN-specific results
  selection_acorn_results[[acorn_group]] <- list(
    
    summary = data.frame(
      Acorn_grouped = acorn_group,
      
      contrast_result$summary,
      
      Permutation_p_value =
        permutation_result$p_value
    ),
    
    permutation = permutation_result,
    
    bootstrap = contrast_result$bootstrap
  )
}

# Combine ACORN-specific retention contrasts
selection_acorn_contrast_summary <- do.call(
  rbind,
  lapply(
    selection_acorn_results,
    function(result) result$summary
  )
)

rownames(selection_acorn_contrast_summary) <- NULL

# Adjust for the three socioeconomic comparisons
selection_acorn_contrast_summary$Adjusted_p_value <-
  p.adjust(
    selection_acorn_contrast_summary$
      Permutation_p_value,
    method = "holm"
  )

selection_acorn_contrast_summary$Permutation_reject <-
  selection_acorn_contrast_summary$
  Adjusted_p_value <= alpha

selection_acorn_contrast_summary$CI_excludes_zero <-
  selection_acorn_contrast_summary$CI_lower_pp > 0 |
  selection_acorn_contrast_summary$CI_upper_pp < 0

print(selection_acorn_contrast_summary)

# ------------------------------------------------------------
# G. Construct an ACORN-standardised retention contrast
# ------------------------------------------------------------

# Define weights using the initially eligible ToU population
selection_acorn_weights <-
  selection_acorn_contrast_summary$N_ToU /
  sum(selection_acorn_contrast_summary$N_ToU)

names(selection_acorn_weights) <-
  selection_acorn_contrast_summary$Acorn_grouped

stopifnot(
  all(selection_acorn_weights > 0),
  
  abs(
    sum(selection_acorn_weights) - 1
  ) < analysis_tolerance
)

# Calculate the standardised retention difference
selection_standardised_estimate <- sum(
  selection_acorn_weights *
    selection_acorn_contrast_summary$
    Risk_difference_pp
)

# Combine within-ACORN bootstrap replicates
selection_acorn_bootstrap_matrix <- do.call(
  cbind,
  lapply(
    selection_acorn_results,
    function(result) {
      100 * result$bootstrap$bootstrap_differences
    }
  )
)

stopifnot(
  nrow(selection_acorn_bootstrap_matrix) ==
    n_bootstrap,
  
  identical(
    colnames(selection_acorn_bootstrap_matrix),
    names(selection_acorn_weights)
  ),
  
  all(
    is.finite(selection_acorn_bootstrap_matrix)
  )
)

# Construct the standardised bootstrap distribution
selection_standardised_bootstrap <- as.vector(
  selection_acorn_bootstrap_matrix %*%
    selection_acorn_weights
)

# Calculate the marginal percentile confidence interval
selection_standardised_ci <- quantile(
  selection_standardised_bootstrap,
  probs = c(
    alpha / 2,
    1 - alpha / 2
  ),
  names = FALSE
)

# Compare unadjusted and standardised retention differences
selection_standardisation_summary <- data.frame(
  
  Method = c(
    "Unadjusted",
    "ACORN-standardised"
  ),
  
  Risk_difference_pp = c(
    selection_eligible_contrast$summary$
      Risk_difference_pp,
    
    selection_standardised_estimate
  ),
  
  Bootstrap_SE_pp = c(
    selection_eligible_contrast$summary$
      Bootstrap_SE_pp,
    
    sd(selection_standardised_bootstrap)
  ),
  
  CI_lower_pp = c(
    selection_eligible_contrast$summary$
      CI_lower_pp,
    
    selection_standardised_ci[1]
  ),
  
  CI_upper_pp = c(
    selection_eligible_contrast$summary$
      CI_upper_pp,
    
    selection_standardised_ci[2]
  )
)

selection_standardisation_summary$CI_excludes_zero <-
  selection_standardisation_summary$CI_lower_pp > 0 |
  selection_standardisation_summary$CI_upper_pp < 0

print(selection_acorn_weights)

print(selection_standardisation_summary)

# ------------------------------------------------------------
# H. Investigate baseline consumption availability
# ------------------------------------------------------------

# Load the cleaned data before final household selection
selection_hh_clean <- readRDS(
  file.path(cleaned_dir, "hh_clean.rds")
)

# Define the baseline availability criterion
selection_baseline_monthly_coverage <- 0.80

# Construct the expected baseline calendar
selection_baseline_dates <- seq(
  as.Date(
    paste0(baseline_year, "-07-01")
  ),
  as.Date(
    paste0(baseline_year, "-12-31")
  ),
  by = "day"
)

selection_expected_monthly_days <- table(
  factor(
    as.integer(
      format(selection_baseline_dates, "%m")
    ),
    levels = analysis_months
  )
)

selection_minimum_monthly_days <- ceiling(
  selection_baseline_monthly_coverage *
    selection_expected_monthly_days
)

print(selection_minimum_monthly_days)

# Define the required baseline variables
selection_baseline_columns <- c(
  "LCLid",
  "year",
  "month",
  "day",
  "daily_total",
  "daily_peak"
)

stopifnot(
  all(
    selection_baseline_columns %in%
      names(selection_hh_clean)
  )
)

# Extract baseline observations before final selection
selection_baseline_daily <- selection_hh_clean[
  selection_hh_clean$year == baseline_year &
    selection_hh_clean$month %in%
    analysis_months &
    selection_hh_clean$LCLid %in%
    selection_eligible$LCLid,
  
  selection_baseline_columns,
  drop = FALSE
]

# Release the full half-hourly dataset
rm(selection_hh_clean)
invisible(gc())

# Verify the extracted baseline observations
stopifnot(
  all(
    selection_baseline_daily$year ==
      baseline_year
  ),
  
  all(
    is.finite(
      selection_baseline_daily$daily_total
    )
  ),
  
  all(
    selection_baseline_daily$daily_total >= 0
  ),
  
  all(
    is.finite(
      selection_baseline_daily$daily_peak
    )
  ),
  
  !anyDuplicated(
    selection_baseline_daily[
      , c("LCLid", "day")
    ]
  )
)

# Count baseline days within each household-month
selection_baseline_coverage <- table(
  factor(
    selection_baseline_daily$LCLid,
    levels = selection_eligible$LCLid
  ),
  
  factor(
    selection_baseline_daily$month,
    levels = analysis_months
  )
)

# Compare available days with the monthly thresholds
selection_baseline_coverage_valid <- sweep(
  selection_baseline_coverage,
  MARGIN = 2,
  STATS = as.numeric(
    selection_minimum_monthly_days
  ),
  FUN = ">="
)

# Identify households with sufficiently observed baselines
selection_baseline_valid_ids <- rownames(
  selection_baseline_coverage
)[
  rowSums(selection_baseline_coverage_valid) ==
    length(analysis_months)
]

# Attach baseline availability to the eligible population
selection_eligible$Baseline_available <-
  selection_eligible$LCLid %in%
  selection_baseline_valid_ids

# All retained households should satisfy this criterion
stopifnot(
  all(
    selection_eligible$Baseline_available[
      selection_eligible$Retained == 1L
    ]
  )
)

# Summarise baseline availability by tariff and retention
selection_baseline_availability_summary <- do.call(
  rbind,
  lapply(
    tariff_groups,
    function(group) {
      
      do.call(
        rbind,
        lapply(
          c(0L, 1L),
          function(status) {
            
            index <- which(
              selection_eligible$stdorToU == group &
                selection_eligible$Retained == status
            )
            
            available <-
              selection_eligible$Baseline_available[
                index
              ]
            
            data.frame(
              Tariff = group,
              
              Status = ifelse(
                status == 1L,
                "Retained",
                "Excluded"
              ),
              
              N_total = length(index),
              
              N_baseline_available =
                sum(available),
              
              N_baseline_unavailable =
                sum(!available),
              
              Availability_percentage =
                100 * mean(available)
            )
          }
        )
      )
    }
  )
)

rownames(selection_baseline_availability_summary) <-
  NULL

print(selection_baseline_availability_summary)

# ------------------------------------------------------------
# I. Construct baseline consumption indicators
# ------------------------------------------------------------

# Retain households with sufficiently observed baselines
selection_baseline_daily <- selection_baseline_daily[
  selection_baseline_daily$LCLid %in%
    selection_baseline_valid_ids,
  ,
  drop = FALSE
]

# Calculate mean daily consumption
selection_baseline_mean <- aggregate(
  daily_total ~ LCLid,
  data = selection_baseline_daily,
  FUN = mean
)

names(selection_baseline_mean)[2] <-
  "mean_daily_consumption"

# Calculate daily consumption variability
selection_baseline_sd <- aggregate(
  daily_total ~ LCLid,
  data = selection_baseline_daily,
  FUN = sd
)

names(selection_baseline_sd)[2] <-
  "sd_daily_consumption"

# Calculate mean daily peak consumption
selection_baseline_peak <- aggregate(
  daily_peak ~ LCLid,
  data = selection_baseline_daily,
  FUN = mean
)

names(selection_baseline_peak)[2] <-
  "mean_daily_peak"

# Construct the household-level baseline dataset
selection_baseline_data <- selection_eligible[
  match(
    selection_baseline_valid_ids,
    selection_eligible$LCLid
  ),
  ,
  drop = FALSE
]

rownames(selection_baseline_data) <- NULL

# Align the baseline consumption indicators
selection_baseline_data$mean_daily_consumption <-
  selection_baseline_mean$mean_daily_consumption[
    match(
      selection_baseline_data$LCLid,
      selection_baseline_mean$LCLid
    )
  ]

selection_baseline_data$sd_daily_consumption <-
  selection_baseline_sd$sd_daily_consumption[
    match(
      selection_baseline_data$LCLid,
      selection_baseline_sd$LCLid
    )
  ]

selection_baseline_data$mean_daily_peak <-
  selection_baseline_peak$mean_daily_peak[
    match(
      selection_baseline_data$LCLid,
      selection_baseline_peak$LCLid
    )
  ]

# Define the baseline diagnostic outcomes
selection_baseline_outcomes <- c(
  "mean_daily_consumption",
  "sd_daily_consumption",
  "mean_daily_peak"
)

selection_baseline_primary_outcome <-
  "mean_daily_consumption"

# Verify household alignment and outcome availability
stopifnot(
  identical(
    selection_baseline_data$LCLid,
    selection_baseline_valid_ids
  ),
  
  !anyDuplicated(selection_baseline_data$LCLid),
  
  all(
    is.finite(
      as.matrix(
        selection_baseline_data[
          , selection_baseline_outcomes
        ]
      )
    )
  ),
  
  all(
    as.matrix(
      selection_baseline_data[
        , selection_baseline_outcomes
      ]
    ) >= 0
  )
)

# Verify baseline indicators for retained households
selection_retained_index <- which(
  selection_baseline_data$Retained == 1L
)

selection_retained_match <- match(
  selection_baseline_data$LCLid[
    selection_retained_index
  ],
  paired_scalar_outcomes$LCLid
)

stopifnot(!anyNA(selection_retained_match))

for (outcome in selection_baseline_outcomes) {
  
  reference_values <- paired_scalar_outcomes[[
    paste0(outcome, "_2012")
  ]][selection_retained_match]
  
  reconstructed_values <-
    selection_baseline_data[[outcome]][
      selection_retained_index
    ]
  
  stopifnot(
    all(
      abs(
        reconstructed_values -
          reference_values
      ) < analysis_tolerance
    )
  )
}

print(
  table(
    selection_baseline_data$stdorToU,
    selection_baseline_data$Retained
  )
)

print(
  summary(
    selection_baseline_data[
      , selection_baseline_outcomes
    ]
  )
)

# ------------------------------------------------------------
# J. Compare retained and excluded households
# ------------------------------------------------------------

analyse_selection_baseline <- function(
    tariff_group,
    outcome,
    comparison_index
) {
  
  # Extract retained household observations
  x <- selection_baseline_data[[outcome]][
    selection_baseline_data$stdorToU ==
      tariff_group &
      selection_baseline_data$Retained == 1L
  ]
  
  # Extract excluded household observations
  y <- selection_baseline_data[[outcome]][
    selection_baseline_data$stdorToU ==
      tariff_group &
      selection_baseline_data$Retained == 0L
  ]
  
  # Verify sufficient observations for inference
  stopifnot(
    length(x) > 1L,
    length(y) > 1L,
    all(is.finite(x)),
    all(is.finite(y))
  )
  
  # Calculate the observed mean difference
  observed_difference <- mean(x) - mean(y)
  
  # Calculate the standardised mean difference
  standardisation_denominator <- sqrt(
    (var(x) + var(y)) / 2
  )
  
  standardised_difference <- if (
    standardisation_denominator > 0
  ) {
    observed_difference /
      standardisation_denominator
  } else {
    NA_real_
  }
  
  # Perform permutation inference
  set.seed(
    inference_seed + 1800L + comparison_index
  )
  
  permutation_result <-
    baseline_mean_permutation(x, y)
  
  # Perform rank-based inference
  mann_whitney_result <-
    baseline_mann_whitney(x, y)
  
  # Perform independent household-level bootstrap
  set.seed(
    inference_seed + 1900L + comparison_index
  )
  
  bootstrap_result <-
    baseline_mean_bootstrap(x, y)
  
  # Verify the observed permutation contrast
  stopifnot(
    abs(
      permutation_result$observed_difference -
        observed_difference
    ) < analysis_tolerance
  )
  
  # Construct the baseline selection summary
  outcome_summary <- data.frame(
    
    Tariff = tariff_group,
    
    Outcome = outcome,
    
    Role = ifelse(
      outcome == selection_baseline_primary_outcome,
      "Primary",
      "Secondary"
    ),
    
    N_retained = length(x),
    
    N_excluded = length(y),
    
    Mean_retained = mean(x),
    
    Mean_excluded = mean(y),
    
    Median_retained = median(x),
    
    Median_excluded = median(y),
    
    SD_retained = sd(x),
    
    SD_excluded = sd(y),
    
    Mean_difference = observed_difference,
    
    Standardised_difference =
      standardised_difference,
    
    Permutation_p_value =
      permutation_result$p_value,
    
    Mann_Whitney_p_value =
      mann_whitney_result$p_value,
    
    Bootstrap_SE =
      bootstrap_result$bootstrap_se,
    
    CI_lower =
      bootstrap_result$lower,
    
    CI_upper =
      bootstrap_result$upper
  )
  
  list(
    summary = outcome_summary,
    permutation = permutation_result,
    mann_whitney = mann_whitney_result,
    bootstrap = bootstrap_result
  )
}

# Define the baseline comparison grid
selection_baseline_comparisons <- expand.grid(
  Outcome = selection_baseline_outcomes,
  Tariff = tariff_groups,
  stringsAsFactors = FALSE
)

# Initialise the result list
selection_baseline_results <- setNames(
  vector(
    "list",
    nrow(selection_baseline_comparisons)
  ),
  
  paste(
    selection_baseline_comparisons$Tariff,
    selection_baseline_comparisons$Outcome,
    sep = "_"
  )
)

# Run all baseline selection comparisons
for (
  k in seq_len(
    nrow(selection_baseline_comparisons)
  )
) {
  
  tariff_group <-
    selection_baseline_comparisons$Tariff[k]
  
  outcome <-
    selection_baseline_comparisons$Outcome[k]
  
  message(
    "Analysing baseline selection: ",
    tariff_group,
    " - ",
    outcome
  )
  
  selection_baseline_results[[k]] <-
    analyse_selection_baseline(
      tariff_group = tariff_group,
      outcome = outcome,
      comparison_index = k
    )
}

# Combine the baseline selection results
selection_baseline_summary <- do.call(
  rbind,
  lapply(
    selection_baseline_results,
    function(result) result$summary
  )
)

rownames(selection_baseline_summary) <- NULL

print(selection_baseline_summary)

# ------------------------------------------------------------
# K. Adjust for multiple comparisons
# ------------------------------------------------------------

# Combine the global retention association tests
selection_association_summary <- data.frame(
  
  Association = c(
    "Tariff - Retention",
    "ACORN - Retention"
  ),
  
  Pearson_statistic = c(
    selection_tariff_test$observed_statistic,
    selection_acorn_test$observed_statistic
  ),
  
  Permutation_p_value = c(
    selection_tariff_test$p_value,
    selection_acorn_test$p_value
  ),
  
  Asymptotic_p_value = c(
    selection_tariff_test$asymptotic_p_value,
    selection_acorn_test$asymptotic_p_value
  ),
  
  Cramers_V = c(
    selection_tariff_test$cramers_v,
    selection_acorn_test$cramers_v
  )
)

# Adjust the two global association tests
selection_association_summary$Adjusted_p_value <-
  p.adjust(
    selection_association_summary$
      Permutation_p_value,
    method = "holm"
  )

selection_association_summary$Permutation_reject <-
  selection_association_summary$
  Adjusted_p_value <= alpha

print(selection_association_summary)

# Initialise adjusted baseline p-values
selection_baseline_summary$Permutation_adjusted_p <-
  NA_real_

selection_baseline_summary$Mann_Whitney_adjusted_p <-
  NA_real_

# Adjust within primary and secondary outcome families
for (role in c("Primary", "Secondary")) {
  
  index <- which(
    selection_baseline_summary$Role == role
  )
  
  selection_baseline_summary$
    Permutation_adjusted_p[index] <- p.adjust(
      
      selection_baseline_summary$
        Permutation_p_value[index],
      
      method = "holm"
    )
  
  selection_baseline_summary$
    Mann_Whitney_adjusted_p[index] <- p.adjust(
      
      selection_baseline_summary$
        Mann_Whitney_p_value[index],
      
      method = "holm"
    )
}

# Define inferential decisions
selection_baseline_summary$Permutation_reject <-
  selection_baseline_summary$
  Permutation_adjusted_p <= alpha

selection_baseline_summary$Mann_Whitney_reject <-
  selection_baseline_summary$
  Mann_Whitney_adjusted_p <= alpha

selection_baseline_summary$CI_excludes_zero <-
  selection_baseline_summary$CI_lower > 0 |
  selection_baseline_summary$CI_upper < 0

# Construct the descriptive baseline summary
selection_baseline_descriptive_summary <-
  selection_baseline_summary[
    , c(
      "Tariff",
      "Outcome",
      "N_retained",
      "N_excluded",
      "Mean_retained",
      "Mean_excluded",
      "Median_retained",
      "Median_excluded",
      "Standardised_difference"
    )
  ]

# Construct the inferential baseline summary
selection_baseline_test_summary <-
  selection_baseline_summary[
    , c(
      "Tariff",
      "Outcome",
      "Role",
      "Permutation_p_value",
      "Permutation_adjusted_p",
      "Permutation_reject",
      "Mann_Whitney_p_value",
      "Mann_Whitney_adjusted_p",
      "Mann_Whitney_reject"
    )
  ]

# Construct the baseline effect summary
selection_baseline_effect_summary <-
  selection_baseline_summary[
    , c(
      "Tariff",
      "Outcome",
      "Mean_difference",
      "Standardised_difference",
      "Bootstrap_SE",
      "CI_lower",
      "CI_upper",
      "CI_excludes_zero"
    )
  ]

print(selection_baseline_descriptive_summary)
print(selection_baseline_test_summary)
print(selection_baseline_effect_summary)

# ------------------------------------------------------------
# L. Final validation of selection diagnostics
# ------------------------------------------------------------

# Verify the original population reconstruction
stopifnot(
  nrow(selection_population) ==
    nrow(analysis_households) +
    nrow(selection_exclusion_log),
  
  sum(selection_population$Retained == 0L) ==
    nrow(selection_exclusion_log),
  
  sum(selection_eligible$Retained) ==
    length(analysis_ids)
)

# Verify retention counts
stopifnot(
  all(
    selection_tariff_summary$N_retained +
      selection_tariff_summary$N_excluded ==
      selection_tariff_summary$N_total
  ),
  
  all(
    selection_tariff_summary$
      Retention_percentage >= 0
  ),
  
  all(
    selection_tariff_summary$
      Retention_percentage <= 100
  )
)

# Verify ACORN-specific population counts
stopifnot(
  sum(
    selection_acorn_contrast_summary$N_Std
  ) == sum(
    selection_eligible$stdorToU == "Std"
  ),
  
  sum(
    selection_acorn_contrast_summary$N_ToU
  ) == sum(
    selection_eligible$stdorToU == "ToU"
  )
)

# Verify ACORN-standardised retention difference
selection_standardised_check <- 100 * sum(
  
  selection_acorn_weights *
    
    (
      selection_acorn_contrast_summary$
        N_retained_ToU /
        
        selection_acorn_contrast_summary$N_ToU -
        
        selection_acorn_contrast_summary$
        N_retained_Std /
        
        selection_acorn_contrast_summary$N_Std
    )
)

stopifnot(
  abs(
    selection_standardised_estimate -
      selection_standardised_check
  ) < analysis_tolerance
)

# Verify baseline sample availability
stopifnot(
  nrow(selection_baseline_data) ==
    sum(
      selection_baseline_availability_summary$
        N_baseline_available
    ),
  
  sum(selection_baseline_data$Retained) ==
    length(analysis_ids),
  
  all(
    selection_baseline_summary$N_retained > 1L
  ),
  
  all(
    selection_baseline_summary$N_excluded > 1L
  )
)

# Verify baseline mean differences
stopifnot(
  all(
    abs(
      selection_baseline_summary$Mean_difference -
        (
          selection_baseline_summary$Mean_retained -
            selection_baseline_summary$Mean_excluded
        )
    ) < analysis_tolerance
  )
)

# Verify confidence interval ordering
stopifnot(
  all(
    selection_retention_effect_summary$CI_lower_pp <=
      selection_retention_effect_summary$CI_upper_pp
  ),
  
  all(
    selection_acorn_contrast_summary$CI_lower_pp <=
      selection_acorn_contrast_summary$CI_upper_pp
  ),
  
  all(
    selection_standardisation_summary$CI_lower_pp <=
      selection_standardisation_summary$CI_upper_pp
  ),
  
  all(
    selection_baseline_summary$CI_lower <=
      selection_baseline_summary$CI_upper
  )
)

# Verify adjusted p-values
stopifnot(
  all(
    selection_association_summary$Adjusted_p_value >=
      selection_association_summary$
      Permutation_p_value
  ),
  
  all(
    selection_acorn_contrast_summary$
      Adjusted_p_value >=
      selection_acorn_contrast_summary$
      Permutation_p_value
  ),
  
  all(
    selection_baseline_summary$
      Permutation_adjusted_p >=
      selection_baseline_summary$
      Permutation_p_value
  ),
  
  all(
    selection_baseline_summary$
      Mann_Whitney_adjusted_p >=
      selection_baseline_summary$
      Mann_Whitney_p_value
  )
)

# Summarise the overall selection diagnostics
selection_validation_summary <- data.frame(
  
  N_original =
    nrow(selection_population),
  
  N_initially_eligible =
    nrow(selection_eligible),
  
  N_final =
    sum(selection_population$Retained),
  
  N_excluded_original =
    sum(selection_population$Retained == 0L),
  
  N_excluded_eligible =
    sum(selection_eligible$Retained == 0L),
  
  N_excluded_baseline_available =
    sum(selection_baseline_data$Retained == 0L),
  
  N_excluded_baseline_unavailable =
    sum(
      selection_eligible$Retained == 0L &
        !selection_eligible$Baseline_available
    ),
  
  Overall_retention_pct =
    100 * mean(selection_population$Retained),
  
  Eligible_retention_pct =
    100 * mean(selection_eligible$Retained)
)

print(selection_validation_summary)

message(
  "Attrition and selection diagnostics completed successfully."
)

# ------------------------------------------------------------
# M. Plot retention rates by ACORN and tariff
# ------------------------------------------------------------

selection_retention_figure <- file.path(
  baseline_figures_dir,
  "selection_acorn_retention.png"
)

selection_retention_matrix <- rbind(
  Std = selection_acorn_contrast_summary$
    Retention_Std_pct,
  
  ToU = selection_acorn_contrast_summary$
    Retention_ToU_pct
)

colnames(selection_retention_matrix) <-
  selection_acorn_contrast_summary$Acorn_grouped

png(
  filename = selection_retention_figure,
  width = 2400,
  height = 1800,
  res = 300
)

par(
  mar = c(5, 5, 4, 2),
  las = 1
)

selection_bar_positions <- barplot(
  selection_retention_matrix,
  beside = TRUE,
  col = tariff_colours[c("Std", "ToU")],
  border = NA,
  ylim = c(0, 100),
  ylab = "Household retention (%)",
  main = "Household retention by tariff and ACORN"
)

# Add overall eligible population retention
abline(
  h = selection_validation_summary$
    Eligible_retention_pct,
  lty = 2,
  col = "grey40",
  lwd = 1.5
)

# Add observed retention percentages
text(
  x = selection_bar_positions,
  y = selection_retention_matrix + 3,
  labels = sprintf(
    "%.1f%%",
    selection_retention_matrix
  ),
  cex = 0.8
)

legend(
  "topright",
  legend = c("Std", "ToU"),
  fill = tariff_colours[c("Std", "ToU")],
  border = NA,
  bty = "n",
  horiz = TRUE
)

legend(
  "bottomleft",
  legend = "Overall eligible population",
  lty = 2,
  col = "grey40",
  bty = "n",
  cex = 0.8
)

dev.off()

# ------------------------------------------------------------
# N. Plot retention contrasts and bootstrap confidence intervals
# ------------------------------------------------------------

selection_contrast_plot_data <- rbind(
  
  data.frame(
    Label = "Unadjusted",
    Estimate = selection_eligible_contrast$
      summary$Risk_difference_pp,
    Lower = selection_eligible_contrast$
      summary$CI_lower_pp,
    Upper = selection_eligible_contrast$
      summary$CI_upper_pp
  ),
  
  data.frame(
    Label = selection_acorn_contrast_summary$
      Acorn_grouped,
    Estimate = selection_acorn_contrast_summary$
      Risk_difference_pp,
    Lower = selection_acorn_contrast_summary$
      CI_lower_pp,
    Upper = selection_acorn_contrast_summary$
      CI_upper_pp
  ),
  
  data.frame(
    Label = "ACORN-standardised",
    Estimate = selection_standardised_estimate,
    Lower = selection_standardised_ci[1],
    Upper = selection_standardised_ci[2]
  )
)

selection_contrast_figure <- file.path(
  baseline_figures_dir,
  "selection_retention_contrasts.png"
)

selection_contrast_positions <- rev(
  seq_len(
    nrow(selection_contrast_plot_data)
  )
)

selection_contrast_limit <- ceiling(
  max(
    abs(selection_contrast_plot_data$Lower),
    abs(selection_contrast_plot_data$Upper)
  )
) + 1

png(
  filename = selection_contrast_figure,
  width = 2700,
  height = 1800,
  res = 300
)

par(
  mar = c(5, 10, 4, 2),
  las = 1
)

plot(
  NA,
  xlim = c(
    -selection_contrast_limit,
    selection_contrast_limit
  ),
  ylim = c(
    0.5,
    nrow(selection_contrast_plot_data) + 0.5
  ),
  yaxt = "n",
  xlab = "Retention difference: ToU - Std (pp)",
  ylab = "",
  main = "Household retention contrasts"
)

axis(
  side = 2,
  at = selection_contrast_positions,
  labels = selection_contrast_plot_data$Label,
  las = 1,
  tick = FALSE
)

# Reference line for equal retention
abline(
  v = 0,
  lty = 2,
  col = "grey50"
)

# Draw marginal bootstrap confidence intervals
arrows(
  x0 = selection_contrast_plot_data$Lower,
  y0 = selection_contrast_positions,
  x1 = selection_contrast_plot_data$Upper,
  y1 = selection_contrast_positions,
  angle = 90,
  code = 3,
  length = 0.06,
  col = "#7952B3",
  lwd = 2
)

# Highlight the aggregate and standardised estimates
points(
  x = selection_contrast_plot_data$Estimate,
  y = selection_contrast_positions,
  pch = c(18, 19, 19, 19, 18),
  col = "#7952B3",
  cex = 1.5
)

mtext(
  "95% marginal percentile bootstrap confidence intervals",
  side = 3,
  line = 0.2,
  cex = 0.75
)

dev.off()

# ------------------------------------------------------------
# O. Plot baseline consumption selection effects
# ------------------------------------------------------------

selection_smd_figure <- file.path(
  baseline_figures_dir,
  "selection_baseline_balance.png"
)

selection_smd_labels <- c(
  mean_daily_consumption = "Mean daily consumption",
  sd_daily_consumption = "SD of daily consumption",
  mean_daily_peak = "Mean daily peak"
)

selection_smd_positions <- rev(
  seq_along(selection_baseline_outcomes)
)

selection_smd_limit <- max(
  0.25,
  max(
    abs(
      selection_baseline_summary$
        Standardised_difference
    )
  ) + 0.05
)

png(
  filename = selection_smd_figure,
  width = 2700,
  height = 1800,
  res = 300
)

par(
  mar = c(5, 11, 4, 2),
  las = 1
)

plot(
  NA,
  xlim = c(
    -selection_smd_limit,
    selection_smd_limit
  ),
  ylim = c(
    0.5,
    length(selection_baseline_outcomes) + 0.5
  ),
  yaxt = "n",
  xlab = "Standardised mean difference: Retained - Excluded",
  ylab = "",
  main = "Baseline consumption selection effects"
)

# Highlight the conventional balance reference region
rect(
  xleft = -0.1,
  ybottom = 0.5,
  xright = 0.1,
  ytop = length(selection_baseline_outcomes) + 0.5,
  col = "grey92",
  border = NA
)

abline(
  v = 0,
  col = "grey40",
  lty = 2
)

abline(
  v = c(-0.1, 0.1),
  col = "grey60",
  lty = 3
)

axis(
  side = 2,
  at = selection_smd_positions,
  labels = selection_smd_labels[
    selection_baseline_outcomes
  ],
  las = 1,
  tick = FALSE
)

# Plot tariff-specific standardised differences
for (group in tariff_groups) {
  
  group_data <- selection_baseline_summary[
    selection_baseline_summary$Tariff == group,
    ,
    drop = FALSE
  ]
  
  group_data <- group_data[
    match(
      selection_baseline_outcomes,
      group_data$Outcome
    ),
    ,
    drop = FALSE
  ]
  
  vertical_offset <- if (
    group == "Std"
  ) 0.12 else -0.12
  
  points(
    x = group_data$Standardised_difference,
    y = selection_smd_positions + vertical_offset,
    pch = 19,
    col = tariff_colours[group],
    cex = 1.6
  )
}

legend(
  "topright",
  legend = tariff_groups,
  col = tariff_colours[tariff_groups],
  pch = 19,
  bty = "n"
)

dev.off()

# Verify that all selection figures were created
selection_figure_files <- c(
  selection_retention_figure,
  selection_contrast_figure,
  selection_smd_figure
)

stopifnot(
  all(file.exists(selection_figure_files)),
  all(file.info(selection_figure_files)$size > 0)
)

print(selection_figure_files)

# Findings:
#
# The original household population consists of 5,566
# households, of which 5,509 satisfy the preliminary
# eligibility criteria and 3,930 are retained in the final
# analytical sample. Overall retention is 70.61%, increasing
# to 71.34% when considering the initially eligible population.
# Insufficient overall temporal coverage represents the
# principal reason for household exclusion.
#
# Retention rates are highly similar between tariff groups.
# Among initially eligible households, retention is 71.27%
# for Std and 71.62% for ToU, corresponding to an observed
# difference of 0.36 percentage points. The permutation test
# provides no evidence of an association between tariff group
# and retention (p = 0.826), while Cramer's V indicates a
# negligible observed association (V = 0.0032).
#
# The 95% marginal bootstrap confidence interval for the
# tariff-specific retention difference ranges from -2.58
# to 3.31 percentage points. Although the observed difference
# is small, these results do not establish equivalence or
# demonstrate the absence of differential selection.
#
# Household retention is significantly associated with
# socioeconomic characteristics. The ACORN-retention
# permutation test remains significant after Holm adjustment
# (adjusted p = 0.0002), although the overall association
# is weak in magnitude (Cramer's V = 0.071).
#
# Affluent households exhibit the highest retention rate
# (74.49%), followed by Adversity households (71.54%) and
# Comfortable households (66.51%). Adjusted Pearson residuals
# indicate that Affluent households are overrepresented and
# Comfortable households are underrepresented among retained
# households relative to the independence model.
#
# Within-ACORN comparisons reveal heterogeneous observed
# retention differences between tariff groups. ToU households
# exhibit higher retention within the Affluent category and
# lower retention within the Comfortable and Adversity
# categories. However, none of these differences remains
# statistically significant after Holm adjustment.
#
# The marginal bootstrap confidence interval for the Affluent
# retention contrast excludes zero, whereas the corresponding
# permutation test does not reject the null hypothesis.
# This discrepancy reflects the different inferential
# procedures and does not provide robust evidence of a
# tariff-specific retention difference.
#
# Standardising retention differences to the socioeconomic
# composition of the initially eligible ToU population
# produces an estimate of 0.36 percentage points, almost
# identical to the unadjusted estimate. Its bootstrap
# confidence interval includes zero, indicating that ACORN
# standardisation does not materially alter the aggregate
# retention contrast.
#
# Baseline consumption comparisons are restricted to
# households with at least 80% temporal coverage in every
# baseline month. All retained households satisfy this
# requirement, but only 401 of the 1,579 initially eligible
# excluded households have sufficiently observed baselines.
# Consequently, baseline selection diagnostics cannot be
# generalised to the entire excluded population.
#
# Retained households exhibit lower mean daily consumption
# than excluded households with available baselines in both
# tariff groups. The observed difference is -1.19 kWh/day
# for Std and -0.83 kWh/day for ToU.
#
# For Std households, the mean consumption difference remains
# significant after Holm adjustment of permutation p-values
# (adjusted p = 0.0118), and the corresponding bootstrap
# confidence interval excludes zero. The Mann-Whitney test
# does not provide significant evidence of a rank-based
# difference. Similar medians and larger dispersion among
# excluded households suggest that upper-tail observations
# may contribute to the observed mean difference.
#
# The strongest evidence of baseline behavioural selection
# concerns day-to-day consumption variability among Std
# households. Retained households exhibit lower average
# daily consumption standard deviations, with consistent
# evidence from permutation inference, Mann-Whitney inference
# and bootstrap confidence intervals.
#
# No baseline consumption comparison within the ToU group
# remains statistically significant after Holm adjustment.
# However, the smaller number of excluded ToU households
# with available baselines limits estimation precision.
# Different significance decisions across tariff groups
# do not establish that the selection effects differ.
#
# Mean daily peak differences are not statistically
# significant after adjustment in either tariff group.
# Nevertheless, all six standardised mean differences are
# negative, indicating a consistent descriptive tendency
# towards lower consumption levels, variability and peaks
# among retained households.
#
# Overall, the analytical sample exhibits similar aggregate
# retention rates across tariff groups but measurable
# socioeconomic and baseline behavioural selection.
# These findings are relevant to the representativeness
# and external validity of the subsequent analyses.
#
# Similar retention rates do not guarantee the absence
# of selection bias in Difference-in-Differences estimation.
# Selection may still be associated with unobserved household
# characteristics or potential consumption changes.
#
# The selection diagnostics are associational rather than
# causal. Baseline consumption comparisons are not adjusted
# for ACORN, and bootstrap confidence intervals are marginal
# rather than simultaneous. Inference relies on household
# independence and the relevant exchangeability assumptions.
#
# The primary analytical sample is retained unchanged.
# Sensitivity to alternative temporal coverage requirements
# will be investigated in the subsequent robustness analysis.

# ============================================================
# 8. FINAL VALIDATION AND OUTPUT STORAGE
# ============================================================
# Objectives:
# - Verify the consistency of all baseline and year-effect
#   analyses with the analytical protocol.
# - Confirm the alignment between scalar and functional
#   consumption indicators.
# - Preserve descriptive and inferential results.
# - Store permutation and bootstrap distributions.
# - Document the main methodological limitations.
# - Ensure reproducibility of the statistical analyses.
# - Prepare the transition to the Difference-in-Differences
#   analysis.
#
# Methodological considerations:
# - No additional statistical hypotheses are tested.
# - The primary analytical sample remains unchanged.
# - Placebo analyses may involve a different sample because
#   of their specific temporal coverage requirements.
# - Statistical significance does not establish causality.
# - Non-rejection does not establish equivalence.
# - Bootstrap confidence intervals are marginal unless
#   explicitly stated otherwise.

# ------------------------------------------------------------
# A. Verify required analysis objects
# ------------------------------------------------------------

baseline_required_objects <- c(
  
  # Analysis design
  "analysis_households",
  "paired_scalar_outcomes",
  "paired_curves",
  "analysis_protocol",
  "inference_settings",
  
  # Section 1
  "baseline_acorn_test_summary",
  "baseline_acorn_balance",
  "baseline_acorn_permutation_statistics",
  
  # Section 2
  "baseline_scalar_summary",
  "baseline_scalar_results",
  
  # Section 3
  "baseline_functional_global_summary",
  "baseline_functional_local_summary",
  "baseline_functional_regions",
  "baseline_functional_results",
  
  # Section 4
  "control_scalar_summary",
  "control_scalar_results",
  
  # Section 5
  "control_functional_global_summary",
  "control_functional_local_summary",
  "control_functional_regions",
  "control_functional_results",
  
  # Section 6
  "placebo_scalar_summary",
  "placebo_scalar_results",
  "placebo_acorn_summary",
  "placebo_acorn_results",
  "placebo_standardisation_summary",
  "placebo_functional_global_summary",
  "placebo_functional_local_summary",
  "placebo_functional_regions",
  "placebo_functional_results",
  
  # Section 7
  "selection_validation_summary",
  "selection_association_summary",
  "selection_retention_effect_summary",
  "selection_acorn_contrast_summary",
  "selection_standardisation_summary",
  "selection_baseline_summary",
  "selection_baseline_results"
)

# Identify missing objects
baseline_missing_objects <- baseline_required_objects[
  !vapply(
    baseline_required_objects,
    exists,
    logical(1),
    envir = .GlobalEnv,
    inherits = FALSE
  )
]

if (length(baseline_missing_objects) > 0L) {
  
  stop(
    "Missing analysis objects: ",
    paste(
      baseline_missing_objects,
      collapse = ", "
    )
  )
}

message(
  "All required baseline and year-effect objects are available."
)

# ------------------------------------------------------------
# B. Verify consistency with the analytical protocol
# ------------------------------------------------------------

# Verify household identifiers and sample alignment
stopifnot(
  
  identical(
    analysis_households$LCLid,
    analysis_ids
  ),
  
  identical(
    paired_scalar_outcomes$LCLid,
    analysis_ids
  ),
  
  !anyDuplicated(analysis_ids),
  
  nrow(analysis_households) ==
    length(analysis_ids),
  
  nrow(paired_scalar_outcomes) ==
    length(analysis_ids),
  
  identical(
    rownames(paired_curves$absolute_changes),
    analysis_ids
  ),
  
  identical(
    rownames(paired_curves$normalised_changes),
    analysis_ids
  )
)

# Verify tariff-specific sample sizes
stopifnot(
  
  length(std_indices) +
    length(tou_indices) ==
    length(analysis_ids),
  
  length(
    intersect(std_indices, tou_indices)
  ) == 0L,
  
  all(
    analysis_households$stdorToU[
      std_indices
    ] == "Std"
  ),
  
  all(
    analysis_households$stdorToU[
      tou_indices
    ] == "ToU"
  )
)

# Verify the analytical time grid
stopifnot(
  
  identical(
    paired_curves$time_grid,
    time_grid
  ),
  
  ncol(paired_curves$absolute_changes) ==
    length(time_grid),
  
  ncol(paired_curves$normalised_changes) ==
    length(time_grid),
  
  all(
    abs(diff(time_grid) - time_step) <
      analysis_tolerance
  )
)

# Verify the selection diagnostics against the final sample
stopifnot(
  
  selection_validation_summary$N_final ==
    length(analysis_ids),
  
  sum(selection_population$Retained) ==
    length(analysis_ids),
  
  setequal(
    selection_population$LCLid[
      selection_population$Retained == 1L
    ],
    analysis_ids
  )
)

# Summarise the validated analytical sample
baseline_final_sample_summary <- data.frame(
  
  N_households = length(analysis_ids),
  
  N_Std = length(std_indices),
  
  N_ToU = length(tou_indices),
  
  N_valid_shape_pairs = sum(
    paired_curves$valid_shape_pairs
  ),
  
  N_time_intervals = length(time_grid),
  
  Baseline_year = baseline_year,
  
  Intervention_year = intervention_year,
  
  First_month = min(analysis_months),
  
  Last_month = max(analysis_months)
)

print(baseline_final_sample_summary)

message(
  "Analytical protocol consistency checks passed."
)

# ------------------------------------------------------------
# C. Verify scalar and functional consistency
# ------------------------------------------------------------

# Reconstruct scalar outcomes from absolute functional data
baseline_reconstructed_scalar <- rowSums(
  paired_curves$absolute_baseline
)

intervention_reconstructed_scalar <- rowSums(
  paired_curves$absolute_intervention
)

change_reconstructed_scalar <- rowSums(
  paired_curves$absolute_changes
)

# Calculate maximum scalar-functional discrepancies
baseline_scalar_functional_error <- max(
  abs(
    baseline_reconstructed_scalar -
      paired_scalar_outcomes[[
        primary_baseline_column
      ]]
  )
)

intervention_scalar_functional_error <- max(
  abs(
    intervention_reconstructed_scalar -
      paired_scalar_outcomes[[
        primary_intervention_column
      ]]
  )
)

change_scalar_functional_error <- max(
  abs(
    change_reconstructed_scalar -
      paired_scalar_outcomes[[
        primary_change_column
      ]]
  )
)

# Identify valid normalised functional pairs
baseline_valid_shape_pairs <-
  paired_curves$valid_shape_pairs

# Verify normalised baseline profiles
baseline_normalisation_error <- max(
  abs(
    rowSums(
      paired_curves$normalised_baseline[
        baseline_valid_shape_pairs,
        ,
        drop = FALSE
      ]
    ) - 100
  )
)

# Verify normalised intervention profiles
intervention_normalisation_error <- max(
  abs(
    rowSums(
      paired_curves$normalised_intervention[
        baseline_valid_shape_pairs,
        ,
        drop = FALSE
      ]
    ) - 100
  )
)

# Verify the zero-sum property of normalised changes
change_normalisation_error <- max(
  abs(
    rowSums(
      paired_curves$normalised_changes[
        baseline_valid_shape_pairs,
        ,
        drop = FALSE
      ]
    )
  )
)

# Construct the final consistency summary
baseline_final_consistency_summary <- data.frame(
  
  Check = c(
    "Baseline scalar-functional consistency",
    "Intervention scalar-functional consistency",
    "Change scalar-functional consistency",
    "Baseline normalisation",
    "Intervention normalisation",
    "Normalised change zero-sum property"
  ),
  
  Maximum_error = c(
    baseline_scalar_functional_error,
    intervention_scalar_functional_error,
    change_scalar_functional_error,
    baseline_normalisation_error,
    intervention_normalisation_error,
    change_normalisation_error
  )
)

baseline_final_consistency_summary$Tolerance <-
  analysis_tolerance

baseline_final_consistency_summary$Passed <-
  baseline_final_consistency_summary$Maximum_error <
  analysis_tolerance

stopifnot(
  all(
    baseline_final_consistency_summary$Passed
  )
)

print(baseline_final_consistency_summary)

message(
  "Scalar and functional consistency checks passed."
)

# ------------------------------------------------------------
# D. Verify the main inferential estimates
# ------------------------------------------------------------

# Identify the primary baseline scalar result
baseline_primary_result <- baseline_scalar_summary[
  baseline_scalar_summary$Outcome ==
    primary_scalar_outcome,
  ,
  drop = FALSE
]

# Identify the primary control-group scalar result
control_primary_result <- control_scalar_summary[
  control_scalar_summary$Outcome ==
    primary_scalar_outcome,
  ,
  drop = FALSE
]

stopifnot(
  nrow(baseline_primary_result) == 1L,
  nrow(control_primary_result) == 1L
)

# Reconstruct the baseline mean difference
baseline_direct_difference <-
  mean(
    paired_scalar_outcomes[[
      primary_baseline_column
    ]][tou_indices]
  ) -
  mean(
    paired_scalar_outcomes[[
      primary_baseline_column
    ]][std_indices]
  )

# Reconstruct the functional baseline difference
baseline_direct_functional_difference <- sum(
  
  colMeans(
    paired_curves$absolute_baseline[
      tou_indices,
      ,
      drop = FALSE
    ]
  ) -
    
    colMeans(
      paired_curves$absolute_baseline[
        std_indices,
        ,
        drop = FALSE
      ]
    )
)

# Reconstruct the control-group temporal change
control_direct_change <- mean(
  paired_scalar_outcomes[[
    primary_change_column
  ]][std_indices]
)

# Reconstruct the functional control-group temporal change
control_direct_functional_change <- sum(
  colMeans(
    paired_curves$absolute_changes[
      std_indices,
      ,
      drop = FALSE
    ]
  )
)

# Compare stored and reconstructed estimates
baseline_estimate_validation <- data.frame(
  
  Analysis = c(
    "Baseline ToU - Std",
    "Control temporal change"
  ),
  
  Stored_scalar_estimate = c(
    baseline_primary_result$Mean_difference,
    control_primary_result$Mean_change
  ),
  
  Reconstructed_scalar_estimate = c(
    baseline_direct_difference,
    control_direct_change
  ),
  
  Reconstructed_functional_estimate = c(
    baseline_direct_functional_difference,
    control_direct_functional_change
  )
)

baseline_estimate_validation$Maximum_error <- pmax(
  
  abs(
    baseline_estimate_validation$
      Stored_scalar_estimate -
      baseline_estimate_validation$
      Reconstructed_scalar_estimate
  ),
  
  abs(
    baseline_estimate_validation$
      Stored_scalar_estimate -
      baseline_estimate_validation$
      Reconstructed_functional_estimate
  )
)

baseline_estimate_validation$Passed <-
  baseline_estimate_validation$Maximum_error <
  analysis_tolerance

stopifnot(
  all(baseline_estimate_validation$Passed)
)

print(baseline_estimate_validation)

# ------------------------------------------------------------
# E. Construct the complete statistical output
# ------------------------------------------------------------

baseline_analysis_outputs <- list(
  
  # Section 1: Socioeconomic comparability
  baseline_acorn_results = list(
    
    counts = baseline_acorn_counts,
    
    expected = baseline_acorn_expected,
    
    proportions = baseline_acorn_proportions,
    
    balance = baseline_acorn_balance,
    
    residuals = baseline_acorn_residuals,
    
    contributions = baseline_acorn_contributions,
    
    test_summary = baseline_acorn_test_summary,
    
    permutation_statistics =
      baseline_acorn_permutation_statistics
  ),
  
  # Section 2: Scalar baseline comparability
  baseline_scalar_results = list(
    
    availability = baseline_scalar_availability,
    
    summary = baseline_scalar_summary,
    
    descriptive_summary =
      baseline_scalar_descriptive_summary,
    
    test_summary = baseline_scalar_test_summary,
    
    effect_summary = baseline_scalar_effect_summary,
    
    outcome_results = baseline_scalar_results
  ),
  
  # Section 3: Functional baseline comparability
  baseline_functional_results = list(
    
    availability = baseline_functional_availability,
    
    global_summary =
      baseline_functional_global_summary,
    
    local_summary =
      baseline_functional_local_summary,
    
    regions = baseline_functional_regions,
    
    profile_results = baseline_functional_results
  ),
  
  # Section 4: Scalar control-group temporal change
  control_scalar_results = list(
    
    availability = control_scalar_availability,
    
    summary = control_scalar_summary,
    
    descriptive_summary =
      control_scalar_descriptive_summary,
    
    direction_summary =
      control_scalar_direction_summary,
    
    test_summary = control_scalar_test_summary,
    
    effect_summary = control_scalar_effect_summary,
    
    outcome_results = control_scalar_results
  ),
  
  # Section 5: Functional control-group temporal change
  control_functional_results = list(
    
    availability = control_functional_availability,
    
    global_summary =
      control_functional_global_summary,
    
    local_summary =
      control_functional_local_summary,
    
    regions = control_functional_regions,
    
    peak_summary = control_functional_peak_summary,
    
    consistency = control_functional_consistency,
    
    profile_results = control_functional_results
  ),
  
  # Section 6: Pre-trend diagnostics
  placebo_results = list(
    
    household_ids = placebo_ids,
    
    sample_summary = placebo_sample_summary,
    
    acorn_table = placebo_acorn_table,
    
    monthly_summary = placebo_monthly_summary,
    
    monthly_gap = placebo_monthly_gap,
    
    scalar_availability = placebo_scalar_availability,
    
    scalar_summary = placebo_scalar_summary,
    
    scalar_results = placebo_scalar_results,
    
    acorn_summary = placebo_acorn_summary,
    
    acorn_results = placebo_acorn_results,
    
    acorn_weights = placebo_acorn_weights,
    
    standardisation_summary =
      placebo_standardisation_summary,
    
    standardised_bootstrap =
      placebo_standardised_bootstrap,
    
    functional_availability =
      placebo_functional_availability,
    
    functional_global_summary =
      placebo_functional_global_summary,
    
    functional_local_summary =
      placebo_functional_local_summary,
    
    functional_regions =
      placebo_functional_regions,
    
    functional_results =
      placebo_functional_results,
    
    consistency_summary =
      placebo_consistency_summary
  ),
  
  # Section 7: Attrition and selection diagnostics
  selection_results = list(
    
    population = selection_population,
    
    eligible_population = selection_eligible,
    
    stage_summary = selection_stage_summary,
    
    exclusion_reasons = selection_reason_table,
    
    exclusion_percentages =
      selection_reason_percentages,
    
    tariff_summary = selection_tariff_summary,
    
    tariff_test = selection_tariff_test,
    
    acorn_test = selection_acorn_test,
    
    association_summary =
      selection_association_summary,
    
    retention_effect_summary =
      selection_retention_effect_summary,
    
    original_contrast =
      selection_original_contrast,
    
    eligible_contrast =
      selection_eligible_contrast,
    
    acorn_retention_summary =
      selection_acorn_retention_summary,
    
    acorn_contrast_summary =
      selection_acorn_contrast_summary,
    
    acorn_results = selection_acorn_results,
    
    acorn_weights = selection_acorn_weights,
    
    standardisation_summary =
      selection_standardisation_summary,
    
    standardised_bootstrap =
      selection_standardised_bootstrap,
    
    baseline_availability =
      selection_baseline_availability_summary,
    
    baseline_data = selection_baseline_data,
    
    baseline_summary = selection_baseline_summary,
    
    baseline_results = selection_baseline_results,
    
    validation_summary =
      selection_validation_summary
  )
)

# Inspect the output structure
print(names(baseline_analysis_outputs))

print(
  vapply(
    baseline_analysis_outputs,
    length,
    integer(1)
  )
)

stopifnot(
  length(baseline_analysis_outputs) == 7L
)

# ------------------------------------------------------------
# F. Document inference settings and limitations
# ------------------------------------------------------------

baseline_methodological_limitations <- c(
  
  "Tariff assignment is not assumed to be random.",
  
  paste(
    "Baseline comparability does not establish",
    "the parallel trends assumption."
  ),
  
  paste(
    "Non-significant tests do not establish",
    "equivalence between groups."
  ),
  
  paste(
    "Control-group temporal changes are not",
    "interpreted as causal year effects."
  ),
  
  paste(
    "Permutation validity depends on the relevant",
    "exchangeability assumptions."
  ),
  
  paste(
    "Signed-rank and paired functional sign-flip",
    "inference require the relevant symmetry",
    "assumptions."
  ),
  
  paste(
    "Household-level bootstrap inference assumes",
    "independence between households."
  ),
  
  paste(
    "Bootstrap confidence intervals are marginal",
    "unless explicitly stated otherwise."
  ),
  
  paste(
    "Multiplicity adjustment is performed within",
    "the defined hypothesis families."
  ),
  
  paste(
    "Functional inference is conducted on the",
    "observed discrete half-hourly time grid."
  ),
  
  paste(
    "Placebo diagnostics cannot establish",
    "parallel counterfactual trends."
  ),
  
  paste(
    "The placebo sample may differ from the",
    "primary analytical sample."
  ),
  
  paste(
    "Similar aggregate retention rates do not",
    "establish the absence of selection bias."
  ),
  
  paste(
    "Baseline selection comparisons are restricted",
    "to households with sufficiently observed baselines."
  ),
  
  paste(
    "ACORN captures area-level socioeconomic",
    "characteristics rather than individual income."
  ),
  
  paste(
    "Exact temporal alignment between consumption",
    "and tariff intervals has not been independently",
    "verified."
  ),
  
  paste(
    "The primary analytical outcomes were selected",
    "after exploratory data analysis."
  ),
  
  paste(
    "Inference is conditional on the observed",
    "analytical calendar."
  )
)

# Construct the analysis metadata
baseline_inference_metadata <- list(
  
  script = "07_baseline_and_year_effect.R",
  
  statistical_unit = "Individual household",
  
  household_ids = analysis_ids,
  
  sample_summary = baseline_final_sample_summary,
  
  baseline_year = baseline_year,
  
  intervention_year = intervention_year,
  
  analysis_months = analysis_months,
  
  tariff_groups = tariff_groups,
  
  acorn_groups = valid_acorn_groups,
  
  primary_scalar_outcome = primary_scalar_outcome,
  
  secondary_scalar_outcomes =
    secondary_scalar_outcomes,
  
  time_grid = time_grid,
  
  time_step = time_step,
  
  evening_peak_window = evening_peak_window,
  
  alpha = alpha,
  
  confidence_level = confidence_level,
  
  n_permutations = n_permutations,
  
  n_bootstrap = n_bootstrap,
  
  random_seed = inference_seed,
  
  inference_settings = inference_settings,
  
  analysis_tolerance = analysis_tolerance,
  
  placebo_household_ids = placebo_ids,
  
  placebo_pre_months = placebo_pre_months,
  
  placebo_post_months = placebo_post_months,
  
  placebo_minimum_coverage =
    placebo_minimum_coverage,
  
  selection_baseline_monthly_coverage =
    selection_baseline_monthly_coverage,
  
  scalar_functional_validation =
    baseline_final_consistency_summary,
  
  estimate_validation =
    baseline_estimate_validation,
  
  methodological_limitations =
    baseline_methodological_limitations,
  
  analysis_protocol = analysis_protocol,
  
  session_information = sessionInfo(),
  
  creation_time = Sys.time()
)

# Add metadata to the analysis outputs
baseline_analysis_outputs$
  baseline_inference_metadata <-
  baseline_inference_metadata

print(
  names(baseline_inference_metadata)
)

print(
  baseline_methodological_limitations
)

# ------------------------------------------------------------
# G. Construct summary tables
# ------------------------------------------------------------

# Convert nested functional region lists into exportable tables
flatten_functional_regions <- function(regions) {
  
  region_tables <- list()
  
  for (profile in names(regions)) {
    
    for (method in names(regions[[profile]])) {
      
      region_data <- regions[[profile]][[method]]
      
      # Verify the structure of each region table
      stopifnot(
        is.data.frame(region_data),
        identical(
          names(region_data),
          c(
            "Start",
            "End",
            "Intervals",
            "Duration_hours"
          )
        )
      )
      
      # Add profile and method identifiers
      region_table <- data.frame(
        Profile = rep(profile, nrow(region_data)),
        Method = rep(method, nrow(region_data)),
        region_data,
        stringsAsFactors = FALSE
      )
      
      region_tables[[length(region_tables) + 1L]] <-
        region_table
    }
  }
  
  # Combine all region tables
  result <- do.call(rbind, region_tables)
  
  rownames(result) <- NULL
  
  # Verify that no identified regions have been lost
  expected_rows <- sum(
    vapply(
      regions,
      function(profile_regions) {
        sum(
          vapply(
            profile_regions,
            nrow,
            integer(1)
          )
        )
      },
      integer(1)
    )
  )
  
  stopifnot(
    nrow(result) == expected_rows
  )
  
  result
}

# Construct the complete collection of summary tables
baseline_summary_tables <- list(
  
  # General sample information
  inference_sample_summary =
    inference_sample_summary,
  
  final_sample_summary =
    baseline_final_sample_summary,
  
  # Section 1: Socioeconomic comparability
  baseline_acorn_counts =
    as.data.frame.matrix(baseline_acorn_counts),
  
  baseline_acorn_balance =
    baseline_acorn_balance,
  
  baseline_acorn_tests =
    baseline_acorn_test_summary,
  
  # Section 2: Scalar baseline comparability
  baseline_scalar_availability =
    baseline_scalar_availability,
  
  baseline_scalar_descriptive =
    baseline_scalar_descriptive_summary,
  
  baseline_scalar_tests =
    baseline_scalar_test_summary,
  
  baseline_scalar_effects =
    baseline_scalar_effect_summary,
  
  # Section 3: Functional baseline comparability
  baseline_functional_availability =
    baseline_functional_availability,
  
  baseline_functional_global =
    baseline_functional_global_summary,
  
  baseline_functional_local =
    baseline_functional_local_summary,
  
  baseline_functional_regions =
    flatten_functional_regions(
      baseline_functional_regions
    ),
  
  # Section 4: Scalar control-group temporal change
  control_scalar_availability =
    control_scalar_availability,
  
  control_scalar_descriptive =
    control_scalar_descriptive_summary,
  
  control_scalar_direction =
    control_scalar_direction_summary,
  
  control_scalar_tests =
    control_scalar_test_summary,
  
  control_scalar_effects =
    control_scalar_effect_summary,
  
  # Section 5: Functional control-group temporal change
  control_functional_availability =
    control_functional_availability,
  
  control_functional_global =
    control_functional_global_summary,
  
  control_functional_local =
    control_functional_local_summary,
  
  control_functional_regions =
    flatten_functional_regions(
      control_functional_regions
    ),
  
  control_functional_peak =
    control_functional_peak_summary,
  
  # Section 6: Pre-trend diagnostics
  placebo_sample =
    placebo_sample_summary,
  
  placebo_monthly =
    placebo_monthly_summary,
  
  placebo_monthly_gap =
    placebo_monthly_gap,
  
  placebo_scalar =
    placebo_scalar_summary,
  
  placebo_acorn =
    placebo_acorn_summary,
  
  placebo_standardisation =
    placebo_standardisation_summary,
  
  placebo_functional_global =
    placebo_functional_global_summary,
  
  placebo_functional_local =
    placebo_functional_local_summary,
  
  placebo_functional_regions =
    flatten_functional_regions(
      placebo_functional_regions
    ),
  
  # Section 7: Attrition and selection diagnostics
  selection_stages =
    selection_stage_summary,
  
  selection_exclusion_reasons =
    as.data.frame.matrix(selection_reason_table),
  
  selection_tariff =
    selection_tariff_summary,
  
  selection_association_tests =
    selection_association_summary,
  
  selection_retention_effects =
    selection_retention_effect_summary,
  
  selection_acorn_retention =
    selection_acorn_retention_summary,
  
  selection_acorn_contrasts =
    selection_acorn_contrast_summary,
  
  selection_standardisation =
    selection_standardisation_summary,
  
  selection_baseline_availability =
    selection_baseline_availability_summary,
  
  selection_baseline_descriptive =
    selection_baseline_descriptive_summary,
  
  selection_baseline_tests =
    selection_baseline_test_summary,
  
  selection_baseline_effects =
    selection_baseline_effect_summary,
  
  selection_validation =
    selection_validation_summary,
  
  # Section 8: Final validation
  scalar_functional_validation =
    baseline_final_consistency_summary,
  
  estimate_validation =
    baseline_estimate_validation
)

# Verify that every summary can be exported as a table
baseline_table_format_checks <- vapply(
  
  baseline_summary_tables,
  
  function(x) {
    is.data.frame(x) || is.matrix(x)
  },
  
  logical(1)
)

# Identify any remaining invalid tables
baseline_invalid_table_names <- names(
  baseline_table_format_checks
)[!baseline_table_format_checks]

if (length(baseline_invalid_table_names) > 0L) {
  
  stop(
    "Invalid summary table format: ",
    paste(
      baseline_invalid_table_names,
      collapse = ", "
    )
  )
}

stopifnot(
  all(baseline_table_format_checks)
)

# Verify the converted functional region tables
baseline_region_table_names <- c(
  "baseline_functional_regions",
  "control_functional_regions",
  "placebo_functional_regions"
)

baseline_region_expected_columns <- c(
  "Profile",
  "Method",
  "Start",
  "End",
  "Intervals",
  "Duration_hours"
)

for (table_name in baseline_region_table_names) {
  
  region_table <- baseline_summary_tables[[table_name]]
  
  stopifnot(
    
    identical(
      names(region_table),
      baseline_region_expected_columns
    ),
    
    all(
      region_table$End > region_table$Start
    ),
    
    all(
      region_table$Intervals > 0
    ),
    
    all(
      abs(
        region_table$Duration_hours -
          (region_table$End - region_table$Start)
      ) < analysis_tolerance
    ),
    
    all(
      abs(
        region_table$Duration_hours -
          region_table$Intervals * time_step
      ) < analysis_tolerance
    )
  )
}

# Verify that the original nested lists remain unchanged
stopifnot(
  is.list(baseline_functional_regions),
  is.list(control_functional_regions),
  is.list(placebo_functional_regions)
)

# Inspect the converted functional region tables
print(
  baseline_summary_tables$baseline_functional_regions
)

print(
  baseline_summary_tables$control_functional_regions
)

print(
  baseline_summary_tables$placebo_functional_regions
)

# Inspect the dimensions of all summary tables
baseline_table_dimensions <- data.frame(
  
  Table = names(baseline_summary_tables),
  
  N_rows = vapply(
    baseline_summary_tables,
    nrow,
    integer(1)
  ),
  
  N_columns = vapply(
    baseline_summary_tables,
    ncol,
    integer(1)
  )
)

rownames(baseline_table_dimensions) <- NULL

print(baseline_table_dimensions)

# Report the number of validated summary tables
cat(
  "\n",
  "Summary tables constructed: ",
  length(baseline_summary_tables),
  "\n",
  "Table format checks passed: ",
  sum(baseline_table_format_checks),
  "/",
  length(baseline_table_format_checks),
  "\n",
  sep = ""
)

message(
  "All summary tables constructed and validated successfully."
)

# ------------------------------------------------------------
# H. Save statistical objects and summary tables
# ------------------------------------------------------------

# Ensure that output directories exist
dir.create(
  baseline_objects_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  baseline_tables_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  baseline_figures_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Define statistical object file paths
baseline_saved_object_files <- setNames(
  
  file.path(
    baseline_objects_dir,
    paste0(
      names(baseline_analysis_outputs),
      ".rds"
    )
  ),
  
  names(baseline_analysis_outputs)
)

# Save the statistical objects
for (
  object_name in names(baseline_analysis_outputs)
) {
  
  saveRDS(
    
    baseline_analysis_outputs[[object_name]],
    
    file = baseline_saved_object_files[
      object_name
    ],
    
    compress = TRUE
  )
}

# Define summary table file paths
baseline_saved_table_files <- setNames(
  
  file.path(
    baseline_tables_dir,
    paste0(
      names(baseline_summary_tables),
      ".csv"
    )
  ),
  
  names(baseline_summary_tables)
)

# Identify tables whose row names contain information
baseline_tables_with_row_names <- c(
  "baseline_acorn_counts",
  "selection_exclusion_reasons"
)

# Export all summary tables
for (
  table_name in names(baseline_summary_tables)
) {
  
  write.csv(
    
    baseline_summary_tables[[table_name]],
    
    file = baseline_saved_table_files[
      table_name
    ],
    
    row.names =
      table_name %in%
      baseline_tables_with_row_names
  )
}

message(
  "Statistical objects and summary tables saved."
)

# ------------------------------------------------------------
# I. Validate saved files and reproducibility
# ------------------------------------------------------------

# Verify that all statistical objects were saved
stopifnot(
  
  all(
    file.exists(baseline_saved_object_files)
  ),
  
  all(
    file.info(
      baseline_saved_object_files
    )$size > 0
  )
)

# Reload and verify each statistical object
baseline_object_readback <- vapply(
  
  names(baseline_analysis_outputs),
  
  function(object_name) {
    
    restored_object <- readRDS(
      baseline_saved_object_files[
        object_name
      ]
    )
    
    identical(
      restored_object,
      baseline_analysis_outputs[[object_name]]
    )
  },
  
  logical(1)
)

stopifnot(
  all(baseline_object_readback)
)

print(baseline_object_readback)

# Verify that all summary tables were saved
stopifnot(
  
  all(
    file.exists(baseline_saved_table_files)
  ),
  
  all(
    file.info(
      baseline_saved_table_files
    )$size > 0
  )
)

# Reload and verify summary table dimensions
baseline_table_readback <- vapply(
  
  names(baseline_summary_tables),
  
  function(table_name) {
    
    restored_table <- read.csv(
      
      baseline_saved_table_files[
        table_name
      ],
      
      row.names = if (
        table_name %in%
        baseline_tables_with_row_names
      ) 1 else NULL,
      
      check.names = FALSE
    )
    
    identical(
      
      dim(restored_table),
      
      dim(
        baseline_summary_tables[[table_name]]
      )
    )
  },
  
  logical(1)
)

stopifnot(
  all(baseline_table_readback)
)

print(baseline_table_readback)

message(
  "All saved statistical objects and table dimensions validated."
)

# ------------------------------------------------------------
# J. Construct the final output inventory
# ------------------------------------------------------------

# Identify the generated figures
baseline_saved_figure_files <- list.files(
  
  baseline_figures_dir,
  
  pattern = "\\.png$",
  
  full.names = TRUE
)

# Verify figure availability
stopifnot(
  
  length(baseline_saved_figure_files) > 0L,
  
  all(
    file.info(
      baseline_saved_figure_files
    )$size > 0
  )
)

# Define an output inventory function
construct_baseline_file_inventory <- function(
    paths,
    file_type
) {
  
  data.frame(
    
    File_type = file_type,
    
    File_name = basename(paths),
    
    File_path = unname(paths),
    
    Size_KB = round(
      file.info(paths)$size / 1024,
      2
    ),
    
    Exists = file.exists(paths),
    
    stringsAsFactors = FALSE
  )
}

# Combine statistical objects, tables and figures
baseline_output_inventory <- rbind(
  
  construct_baseline_file_inventory(
    baseline_saved_object_files,
    "Statistical object"
  ),
  
  construct_baseline_file_inventory(
    baseline_saved_table_files,
    "Summary table"
  ),
  
  construct_baseline_file_inventory(
    baseline_saved_figure_files,
    "Figure"
  )
)

rownames(baseline_output_inventory) <- NULL

stopifnot(
  all(baseline_output_inventory$Exists),
  all(baseline_output_inventory$Size_KB >= 0)
)

# Save the output inventory
baseline_inventory_file <- file.path(
  baseline_tables_dir,
  "baseline_output_inventory.csv"
)

write.csv(
  
  baseline_output_inventory,
  
  file = baseline_inventory_file,
  
  row.names = FALSE
)

# Summarise the generated outputs
baseline_output_summary <- data.frame(
  
  Output_type = c(
    "Statistical objects",
    "Summary tables",
    "Figures"
  ),
  
  N_files = c(
    length(baseline_saved_object_files),
    length(baseline_saved_table_files),
    length(baseline_saved_figure_files)
  ),
  
  Total_size_MB = round(
    
    c(
      
      sum(
        file.info(
          baseline_saved_object_files
        )$size
      ),
      
      sum(
        file.info(
          baseline_saved_table_files
        )$size
      ),
      
      sum(
        file.info(
          baseline_saved_figure_files
        )$size
      )
      
    ) / 1024^2,
    
    3
  )
)

print(baseline_output_inventory)

print(baseline_output_summary)

# ------------------------------------------------------------
# K. Final script validation
# ------------------------------------------------------------

baseline_script_validation <- data.frame(
  
  Check = c(
    "Required analysis objects available",
    "Analytical sample preserved",
    "Scalar-functional consistency",
    "Main estimates consistent",
    "Selection diagnostics consistent",
    "Statistical objects saved",
    "Statistical object readback",
    "Summary tables saved",
    "Summary table dimension readback",
    "Figure files available",
    "Output inventory saved"
  ),
  
  Passed = c(
    
    length(baseline_missing_objects) == 0L,
    
    identical(
      analysis_households$LCLid,
      analysis_ids
    ),
    
    all(
      baseline_final_consistency_summary$Passed
    ),
    
    all(
      baseline_estimate_validation$Passed
    ),
    
    selection_validation_summary$N_final ==
      length(analysis_ids),
    
    all(
      file.exists(baseline_saved_object_files)
    ),
    
    all(baseline_object_readback),
    
    all(
      file.exists(baseline_saved_table_files)
    ),
    
    all(baseline_table_readback),
    
    length(baseline_saved_figure_files) > 0L &&
      all(
        file.exists(baseline_saved_figure_files)
      ),
    
    file.exists(baseline_inventory_file)
  )
)

stopifnot(
  all(baseline_script_validation$Passed)
)

print(baseline_script_validation)

# Save the final validation report
write.csv(
  
  baseline_script_validation,
  
  file = file.path(
    baseline_tables_dir,
    "baseline_script_validation.csv"
  ),
  
  row.names = FALSE
)

cat(
  "\n",
  "============================================================\n",
  "07. BASELINE AND YEAR EFFECT - COMPLETED SUCCESSFULLY\n",
  "============================================================\n",
  "Analytical households: ", length(analysis_ids), "\n",
  "Std households: ", length(std_indices), "\n",
  "ToU households: ", length(tou_indices), "\n",
  "Monte Carlo permutations: ", n_permutations, "\n",
  "Bootstrap replicates: ", n_bootstrap, "\n",
  "Statistical objects: ",
  length(baseline_saved_object_files), "\n",
  "Summary tables (excluding inventory and validation report): ",
  length(baseline_saved_table_files), "\n",
  "Figures: ",
  length(baseline_saved_figure_files), "\n",
  "Validation checks passed: ",
  sum(baseline_script_validation$Passed),
  "/", nrow(baseline_script_validation), "\n",
  "============================================================\n",
  sep = ""
)

# Findings:
#
# All required statistical objects were successfully constructed
# and the analytical sample defined in the analysis protocol
# was preserved throughout the inferential analysis.
#
# The final sample includes 3,930 households, consisting of
# 3,135 standard-tariff households and 795 dynamic-tariff
# households. A total of 3,929 households have valid paired
# normalised consumption profiles.
#
# Scalar and functional outcomes are numerically consistent.
# Absolute consumption profiles reproduce the corresponding
# daily consumption indicators, while normalised profiles
# satisfy the required unit-sum constraints on the percentage
# scale. Normalised changes satisfy the zero-sum property.
#
# The primary baseline consumption difference and the
# control-group temporal change were independently
# reconstructed from scalar and functional data, confirming
# the consistency of the main estimated contrasts.
#
# All functional region tables were successfully converted
# into exportable data frames without losing any identified
# significant regions. The original nested structures were
# preserved within the statistical objects.
#
# Eight statistical objects, 47 summary tables and 20 figures
# were successfully saved. All statistical objects were
# reloaded without discrepancies, and all exported summary
# tables retained their original dimensions.
#
# All eleven final validation checks were passed.
# The analysis settings, random seeds, methodological
# limitations and output inventory were documented.
#
# These checks establish computational consistency and
# successful output storage, but do not establish the
# validity of the causal identification assumptions.
#
# The baseline and year-effect analysis provides the
# methodological foundation for the subsequent scalar and
# functional Difference-in-Differences analysis.
# Baseline socioeconomic differences, pre-treatment trend
# discrepancies and potential selection mechanisms must
# remain explicit considerations when interpreting the
# estimated dynamic tariff effect.

