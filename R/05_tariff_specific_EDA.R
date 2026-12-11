# ============================================================
# NONPARAMETRIC STATISTICS - PROJECT ON THE ENERGY MARKET
# 05. TARIFF SPECIFIC EDA
# ============================================================

# ============================================================
# 0. SETUP
# ============================================================
# Objective:
# Load the cleaned analytical dataset and the tariff
# information required for the tariff-specific EDA.
#
# Prepare the output directories and verify the
# availability of the main analytical objects.

# ------------------------------------------------------------
# A. Load the cleaned data
# ------------------------------------------------------------
# Load the general project settings
source("R/00_setup.R")

# Define the cleaned data directory
cleaned_dir <- file.path(data_dir, "Cleaned")

# Load the final household sample
household_final <- readRDS(
  file.path(cleaned_dir, "household_final.rds")
)

# Load the final half-hourly consumption profiles
hh_final <- readRDS(
  file.path(cleaned_dir, "hh_final.rds")
)

# Load the cleaning metadata
cleaning_metadata <- readRDS(
  file.path(cleaned_dir, "cleaning_metadata.rds")
)

# ------------------------------------------------------------
# B. Retrieve the tariff and analytical information
# ------------------------------------------------------------
# Extract the tariff analysis objects
tariff_objects <- cleaning_metadata$tariff

# Extract the half-hourly consumption columns
hh_columns <- cleaning_metadata$hh_columns

# Retrieve the primary analysis period
analysis_years <- cleaning_metadata$validation$analysis_years
analysis_months <- cleaning_metadata$validation$analysis_months
preferred_window <- cleaning_metadata$validation$preferred_window

# Retrieve the valid socio-economic groups
valid_acorn_groups <- cleaning_metadata$valid_acorn_groups

# Retrieve the tariff schedule
tariff_schedule <- tariff_objects$tariff_schedule

# Retrieve the tariff prices
dynamic_prices <- tariff_objects$official_tariff_prices
standard_price <- tariff_objects$official_standard_price

# Retrieve the alternative temporal alignment matrices
tariff_alignment_matrices <-
  tariff_objects$tariff_alignment_matrices

price_alignment_matrices <-
  tariff_objects$price_alignment_matrices

# Retrieve the common interval mask
common_alignment_mask <-
  tariff_objects$common_alignment_mask

# Retrieve the temporal alignment verification status
exact_interval_alignment_verified <-
  tariff_objects$exact_interval_alignment_verified

# ------------------------------------------------------------
# C. Prepare the graphical and numerical outputs
# ------------------------------------------------------------
# Define the output directories
tariff_figures_dir <- file.path(
  results_dir, "Figures", "Tariff_EDA"
)

tariff_tables_dir <- file.path(
  results_dir, "Tables", "Tariff_EDA"
)

# Create the output directories
dir.create(
  tariff_figures_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  tariff_tables_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Define consistent tariff group colours
tariff_colours <- c(
  Std = "#E78AAE",
  ToU = "#7952B3"
)

# Define the colours of the tariff signals
signal_colours <- c(
  High = "#C94C4C",
  Normal = "#AAAAAA",
  Low = "#27877D"
)

# Define consistent ACORN group colours
acorn_colours <- c(
  Affluent = "#7952B3",
  Comfortable = "#E78AAE",
  Adversity = "#27877D"
)

# ------------------------------------------------------------
# D. Validate the analytical objects
# ------------------------------------------------------------
# Display the dimensions of the main datasets
print(dim(household_final))
print(dim(hh_final))
print(dim(tariff_schedule))

# Display the available tariff objects
print(names(tariff_objects))

# Display the analysis period
print(preferred_window)
print(analysis_years)
print(analysis_months)

# Display the tariff prices
print(dynamic_prices)
print(standard_price)

# Display the available alignment scenarios
print(names(tariff_alignment_matrices))
print(names(price_alignment_matrices))

# Display the alignment verification status
print(exact_interval_alignment_verified)

# Verify the main analytical requirements
stopifnot(
  nrow(household_final) == 3930,
  nrow(hh_final) == 1437082,
  length(hh_columns) == 48,
  all(hh_columns %in% names(hh_final)),
  nrow(tariff_schedule) == 17520,
  length(tariff_alignment_matrices) == 3,
  length(price_alignment_matrices) == 3,
  all(dim(common_alignment_mask) == c(365, 48)),
  all(c("High", "Normal", "Low") %in% names(dynamic_prices)),
  is.finite(standard_price),
  standard_price > 0
)

# Confirm successful setup
message("Tariff-specific EDA setup completed.")

# Findings:
# All cleaned datasets and tariff-related objects
# were successfully loaded and validated.
#
# The analytical sample includes 3,930 households
# and 1,437,082 daily consumption profiles.
# The analysis covers July-December of 2012 and 2013.
#
# The tariff schedule contains 17,520 half-hourly
# intervals for 2013.
#
# Three temporal alignment scenarios are available:
# nominal alignment and shifts of -30 and +30 minutes.
# The exact temporal alignment remains unverified.
#
# All output directories were successfully prepared.

# ============================================================
# 1. TEMPORAL ALIGNMENT
# ============================================================
# Objective:
# Assess the temporal correspondence between consumption
# profiles and dynamic tariff signals using official
# documentation and the available alignment scenarios.

# ------------------------------------------------------------
# A. Document the official sources
# ------------------------------------------------------------
# Record the official documentation sources
alignment_sources <- c(
  London_Datastore = paste0(
    "https://data.london.gov.uk/dataset/",
    "smartmeter-energy-consumption-data-in-london-households-vqm0d"
  ),
  UK_Data_Service = paste0(
    "https://doc.ukdataservice.ac.uk/doc/7857/",
    "mrdoc/pdf/7857_userguide.pdf"
  ),
  TU_Delft = paste0(
    "https://doi.org/10.4121/",
    "FBBE775B-48D8-469F-A39B-B64488BFD6FD"
  )
)

# Verify the documented tariff prices
stopifnot(
  dynamic_prices["High"] == 67.20,
  dynamic_prices["Normal"] == 11.76,
  dynamic_prices["Low"] == 3.99,
  standard_price == 14.228
)

# ------------------------------------------------------------
# B. Inspect the existing alignment information
# ------------------------------------------------------------
# Display the temporal convention references
print(tariff_objects$temporal_convention_reference)

# Display the current working convention
print(tariff_objects$working_alignment_convention)

# Display the definition of the alignment shifts
print(tariff_objects$alignment_shifts)

# Display the alignment comparison
print(tariff_objects$alignment_comparison_summary)

# Display the common interval summary
print(tariff_objects$common_alignment_summary)

# Display unavailable boundary intervals
print(tariff_objects$unavailable_alignment_intervals)

# ------------------------------------------------------------
# C. Inspect the temporal structure
# ------------------------------------------------------------
# Display the first and last tariff timestamps
print(head(tariff_schedule, 3))
print(tail(tariff_schedule, 3))

# Display the consumption interval labels
print(hh_columns)

# Display the tariff matrix dimensions and labels
print(dim(tariff_alignment_matrices$Nominal))
print(head(rownames(tariff_alignment_matrices$Nominal)))
print(colnames(tariff_alignment_matrices$Nominal))

# Display the common analysis interval count
print(sum(tariff_objects$analysis_common_alignment_mask))

# Findings:
# Consumption profiles and tariff matrices share
# the same 48 nominal half-hourly interval labels.
#
# A 30-minute shift changes the tariff classification
# of 133 intervals within the primary analysis window,
# corresponding to approximately 1.51% of intervals.
#
# A total of 8,831 out of 8,832 intervals are available
# under all three temporal alignment scenarios.
#
# Nominal alignment is retained as the working
# convention, while alternative shifts will be used
# to assess the sensitivity of tariff-related results.
#
# Exact temporal correspondence remains unverified.
# The alternative shifts address half-hour uncertainty
# but do not rule out possible daylight-saving issues.

# ============================================================
# 2. CONSUMPTION BY TARIFF SIGNAL
# ============================================================
# Objective:
# Explore household electricity consumption during
# High, Normal and Low tariff intervals in 2013.
#
# Compare consumption patterns between tariff groups
# while retaining households as the analytical units.

# ============================================================
# 2.1 Household consumption by tariff signal
# ============================================================

# ------------------------------------------------------------
# A. Prepare the post-intervention consumption data
# ------------------------------------------------------------
# Select consumption profiles from 2013
post_data <- hh_final[hh_final$year == 2013, ]

# Extract the half-hourly consumption matrix
post_consumption <- as.matrix(
  post_data[, hh_columns]
)

# Match consumption dates with tariff matrix dates
post_tariff_rows <- match(
  as.character(post_data$day),
  rownames(tariff_alignment_matrices$Nominal)
)

# Verify that all consumption dates are matched
stopifnot(
  !anyNA(post_tariff_rows),
  ncol(post_consumption) == 48
)

# Define the tariff signal categories
signal_levels <- c("High", "Normal", "Low")

# ------------------------------------------------------------
# B. Calculate household-level signal indicators
# ------------------------------------------------------------
# Define a function for alternative alignment scenarios
calculate_signal_indicators <- function(scenario) {
  
  # Retrieve the tariff classification matrix
  signal_matrix <- tariff_alignment_matrices[[scenario]]
  
  # Restrict the analysis to common available intervals
  signal_matrix[!common_alignment_mask] <- NA_character_
  
  # Initialise the output list
  signal_results <- vector("list", length(signal_levels))
  
  # Calculate consumption indicators for each signal
  for (i in seq_along(signal_levels)) {
    
    signal <- signal_levels[i]
    
    # Identify intervals associated with the signal
    signal_mask <- signal_matrix == signal
    signal_mask[is.na(signal_mask)] <- FALSE
    
    # Match the signal mask to household-day profiles
    observation_mask <- signal_mask[
      post_tariff_rows, , drop = FALSE
    ]
    
    # Calculate daily consumption during the signal
    signal_energy <- rowSums(
      post_consumption * observation_mask
    )
    
    # Count the available signal intervals
    signal_intervals <- rowSums(observation_mask)
    
    # Aggregate consumption and intervals by household
    household_signal <- aggregate(
      cbind(
        energy = signal_energy,
        intervals = signal_intervals
      ),
      by = list(LCLid = post_data$LCLid),
      FUN = sum
    )
    
    # Calculate mean consumption per half-hour
    household_signal$mean_consumption <- ifelse(
      household_signal$intervals > 0,
      household_signal$energy /
        household_signal$intervals,
      NA_real_
    )
    
    # Identify the tariff signal
    household_signal$Signal <- signal
    
    # Store the household-level results
    signal_results[[i]] <- household_signal
  }
  
  # Combine the three signal categories
  output <- do.call(rbind, signal_results)
  
  # Match household characteristics
  household_idx <- match(
    output$LCLid,
    household_final$LCLid
  )
  
  # Attach tariff and socio-economic groups
  output$stdorToU <-
    household_final$stdorToU[household_idx]
  
  output$Acorn_grouped <-
    household_final$Acorn_grouped[household_idx]
  
  # Return the household-level indicators
  return(output)
}

# Calculate indicators under nominal alignment
household_signal_indicators <-
  calculate_signal_indicators("Nominal")

# ------------------------------------------------------------
# C. Summarise consumption by tariff group and signal
# ------------------------------------------------------------
# Define the descriptive summary function
signal_summary_function <- function(x) {
  c(
    N = sum(!is.na(x)),
    Mean = mean(x, na.rm = TRUE),
    SD = sd(x, na.rm = TRUE),
    Median = median(x, na.rm = TRUE),
    IQR = IQR(x, na.rm = TRUE)
  )
}

# Calculate descriptive statistics
signal_consumption_summary <- aggregate(
  mean_consumption ~ stdorToU + Signal,
  data = household_signal_indicators,
  FUN = signal_summary_function
)

# Convert the summary matrix into separate columns
signal_consumption_summary <- do.call(
  data.frame,
  signal_consumption_summary
)

# Display the results
print(signal_consumption_summary)

# ------------------------------------------------------------
# D. Validate and save the household-level indicators
# ------------------------------------------------------------
# Display the dimensions
print(dim(household_signal_indicators))

# Display the number of households by signal and group
print(with(
  household_signal_indicators,
  table(stdorToU, Signal)
))

# Display the distribution of signal exposure
print(summary(household_signal_indicators$intervals))

# Verify the household-level indicators
stopifnot(
  nrow(household_signal_indicators) ==
    nrow(household_final) * 3,
  !anyDuplicated(
    household_signal_indicators[, c("LCLid", "Signal")]
  ),
  all(household_signal_indicators$intervals > 0),
  all(is.finite(
    household_signal_indicators$mean_consumption
  )),
  all(household_signal_indicators$mean_consumption >= 0)
)

# Save the household-level indicators
saveRDS(
  household_signal_indicators,
  file.path(
    cleaned_dir,
    "household_signal_indicators.rds"
  )
)

# Save the descriptive summary
write.csv(
  signal_consumption_summary,
  file.path(
    tariff_tables_dir,
    "signal_consumption_summary.csv"
  ),
  row.names = FALSE
)

# Findings:
# All households are represented in each of the
# three tariff signal categories.
# All validation checks were successfully passed.
#
# ToU households exhibit lower mean consumption
# than Std households across all tariff signals.
#
# The relative difference is largest during High
# intervals (11.82%), followed by Normal (9.75%)
# and Low intervals (5.90%).
#
# ToU households also exhibit lower consumption
# variability across all three signal categories.
#
# These patterns are consistent with a potential
# response to dynamic price signals.
#
# However, the comparison does not account for
# pre-existing differences between tariff groups
# or the natural temporal variation in demand.
#
# The results are descriptive and conditional
# on the nominal temporal alignment convention.

# ============================================================
# 2.2 BASELINE-ADJUSTED TARIFF RESPONSE
# ============================================================
# Objective:
# Compare changes in household consumption between
# 2012 and 2013 for each tariff signal.
#
# Match observations across years using a 52-week
# lag to preserve weekdays and half-hour positions.

# ------------------------------------------------------------
# A. Match consumption observations across years
# ------------------------------------------------------------
# Select baseline consumption profiles
baseline_data <- hh_final[hh_final$year == 2012, ]

# Define the temporal matching lag
matching_lag <- 364L

# Construct baseline household-date identifiers
baseline_keys <- paste(
  baseline_data$LCLid,
  as.Date(baseline_data$day)
)

# Construct the corresponding baseline dates
matched_baseline_dates <-
  as.Date(post_data$day) - matching_lag

# Match intervention observations to baseline observations
matched_baseline_rows <- match(
  paste(post_data$LCLid, matched_baseline_dates),
  baseline_keys
)

# Identify available paired daily observations
valid_pairs <- !is.na(matched_baseline_rows)

# Extract matched row indices
paired_post_rows <- which(valid_pairs)

paired_baseline_rows <-
  matched_baseline_rows[valid_pairs]

# Verify household and weekday correspondence
stopifnot(
  identical(
    post_data$LCLid[paired_post_rows],
    baseline_data$LCLid[paired_baseline_rows]
  ),
  all(
    post_data$weekday_number[paired_post_rows] ==
      baseline_data$weekday_number[paired_baseline_rows]
  ),
  all(
    as.Date(post_data$day[paired_post_rows]) -
      as.Date(baseline_data$day[paired_baseline_rows]) ==
      matching_lag
  )
)

# Display the number of matched daily profiles
print(sum(valid_pairs))

# Display the percentage of matched observations
print(100 * mean(valid_pairs))

# Inspect the matched baseline and intervention periods
print(range(
  baseline_data$day[paired_baseline_rows]
))

print(range(
  post_data$day[paired_post_rows]
))

# ------------------------------------------------------------
# B. Construct paired consumption matrices
# ------------------------------------------------------------
# Extract matched baseline consumption
paired_baseline_consumption <- as.matrix(
  baseline_data[paired_baseline_rows, hh_columns]
)

# Extract matched intervention consumption
paired_post_consumption <- post_consumption[
  paired_post_rows, , drop = FALSE
]

# Calculate paired half-hourly consumption changes
paired_consumption_changes <-
  paired_post_consumption -
  paired_baseline_consumption

# Retrieve matched household identifiers
paired_household_ids <-
  post_data$LCLid[paired_post_rows]

# Retrieve the corresponding tariff matrix rows
paired_tariff_rows <-
  post_tariff_rows[paired_post_rows]

# Release temporary baseline objects
rm(baseline_data, baseline_keys)
gc()

# ------------------------------------------------------------
# C. Calculate baseline-adjusted signal indicators
# ------------------------------------------------------------
# Define a function for alternative alignment scenarios
calculate_signal_changes <- function(scenario) {
  
  # Retrieve the selected tariff classification
  signal_matrix <- tariff_alignment_matrices[[scenario]]
  
  # Restrict the analysis to common available intervals
  signal_matrix[!common_alignment_mask] <- NA_character_
  
  # Initialise the signal results
  signal_results <- vector("list", length(signal_levels))
  
  # Calculate household changes for each tariff signal
  for (i in seq_along(signal_levels)) {
    
    signal <- signal_levels[i]
    
    # Identify intervals associated with the signal
    signal_mask <- signal_matrix == signal
    signal_mask[is.na(signal_mask)] <- FALSE
    
    # Match the signal mask to paired observations
    observation_mask <- signal_mask[
      paired_tariff_rows, , drop = FALSE
    ]
    
    # Calculate baseline energy during reference intervals
    baseline_energy <- rowSums(
      paired_baseline_consumption * observation_mask
    )
    
    # Calculate intervention energy during signal intervals
    intervention_energy <- rowSums(
      paired_post_consumption * observation_mask
    )
    
    # Count the matched signal intervals
    signal_intervals <- rowSums(observation_mask)
    
    # Aggregate matched observations by household
    household_signal <- aggregate(
      cbind(
        baseline_energy,
        intervention_energy,
        intervals = signal_intervals
      ),
      by = list(LCLid = paired_household_ids),
      FUN = sum
    )
    
    # Calculate baseline mean consumption
    household_signal$baseline_mean <-
      household_signal$baseline_energy /
      household_signal$intervals
    
    # Calculate intervention mean consumption
    household_signal$intervention_mean <-
      household_signal$intervention_energy /
      household_signal$intervals
    
    # Calculate the household-level consumption change
    household_signal$consumption_change <-
      household_signal$intervention_mean -
      household_signal$baseline_mean
    
    # Identify the tariff signal
    household_signal$Signal <- signal
    
    # Store the household-level results
    signal_results[[i]] <- household_signal
  }
  
  # Combine all signal categories
  output <- do.call(rbind, signal_results)
  
  # Match household characteristics
  household_idx <- match(
    output$LCLid,
    household_final$LCLid
  )
  
  # Attach tariff and socio-economic groups
  output$stdorToU <-
    household_final$stdorToU[household_idx]
  
  output$Acorn_grouped <-
    household_final$Acorn_grouped[household_idx]
  
  # Verify the household-level structure
  stopifnot(
    nrow(output) == nrow(household_final) * 3,
    all(output$intervals > 0),
    all(is.finite(output$consumption_change)),
    !anyDuplicated(output[, c("LCLid", "Signal")])
  )
  
  return(output)
}

# Calculate changes under nominal alignment
household_signal_changes <-
  calculate_signal_changes("Nominal")

# ------------------------------------------------------------
# D. Summarise baseline-adjusted tariff responses
# ------------------------------------------------------------
# Calculate group-level consumption summaries
signal_change_summary <- aggregate(
  cbind(
    baseline_mean,
    intervention_mean,
    consumption_change
  ) ~ stdorToU + Signal,
  data = household_signal_changes,
  FUN = mean
)

# Display baseline and intervention consumption
print(signal_change_summary)

# Calculate the descriptive DiD contrast for each signal
signal_did_summary <- do.call(
  rbind,
  lapply(signal_levels, function(signal) {
    
    # Select the corresponding signal observations
    selected <- household_signal_changes[
      household_signal_changes$Signal == signal,
    ]
    
    # Extract the two tariff groups
    std <- selected[selected$stdorToU == "Std", ]
    tou <- selected[selected$stdorToU == "ToU", ]
    
    # Calculate the descriptive contrast
    did <- mean(tou$consumption_change) -
      mean(std$consumption_change)
    
    # Construct the signal summary
    data.frame(
      Signal = signal,
      Std_N = nrow(std),
      ToU_N = nrow(tou),
      Std_baseline = mean(std$baseline_mean),
      ToU_baseline = mean(tou$baseline_mean),
      Std_change = mean(std$consumption_change),
      ToU_change = mean(tou$consumption_change),
      DiD = did,
      Relative_DiD_pct =
        100 * did / mean(tou$baseline_mean)
    )
  })
)

# Display the descriptive DiD results
print(signal_did_summary)

# Verify the household-level sample sizes
print(with(
  household_signal_changes,
  table(stdorToU, Signal)
))

# ------------------------------------------------------------
# E. Visualise baseline-adjusted tariff responses
# ------------------------------------------------------------
# Construct the group-level change matrix
signal_change_matrix <- rbind(
  Std = signal_did_summary$Std_change,
  ToU = signal_did_summary$ToU_change
)

# Assign the tariff signal labels
colnames(signal_change_matrix) <- signal_levels

# Open the graphical output
png(
  file.path(
    tariff_figures_dir,
    "baseline_adjusted_tariff_response.png"
  ),
  width = 2400,
  height = 1300,
  res = 180
)

# Define the graphical layout
layout(
  matrix(c(1, 2, 3, 3), nrow = 2, byrow = TRUE),
  heights = c(9, 1)
)

par(mar = c(5, 5, 4, 2))

# Plot changes by tariff group and signal
barplot(
  signal_change_matrix,
  beside = TRUE,
  col = tariff_colours[c("Std", "ToU")],
  border = NA,
  ylim = extendrange(
    c(0, signal_change_matrix),
    f = 0.15
  ),
  main = "Consumption changes by tariff signal",
  xlab = "Tariff signal",
  ylab = "2013 - 2012 (kWh / 30 min)"
)

abline(h = 0, col = "grey40")

# Plot the descriptive DiD contrasts
barplot(
  signal_did_summary$DiD,
  names.arg = signal_levels,
  col = signal_colours[signal_levels],
  border = NA,
  ylim = extendrange(
    c(0, signal_did_summary$DiD),
    f = 0.15
  ),
  main = "Baseline-adjusted tariff response",
  xlab = "Tariff signal",
  ylab = "ToU - Std change (kWh / 30 min)"
)

abline(h = 0, col = "grey40")

# Create a dedicated legend panel
par(mar = c(0, 0, 0, 0))

plot.new()

legend(
  "center",
  legend = c("Std", "ToU"),
  fill = tariff_colours[c("Std", "ToU")],
  border = NA,
  horiz = TRUE,
  bty = "n"
)

# Close the graphical output
dev.off()

# ------------------------------------------------------------
# F. Save baseline-adjusted tariff results
# ------------------------------------------------------------
# Save household-level consumption changes
saveRDS(
  household_signal_changes,
  file.path(
    cleaned_dir,
    "household_signal_changes.rds"
  )
)

# Save the descriptive group summaries
write.csv(
  signal_change_summary,
  file.path(
    tariff_tables_dir,
    "signal_change_summary.csv"
  ),
  row.names = FALSE
)

# Save the descriptive DiD contrasts
write.csv(
  signal_did_summary,
  file.path(
    tariff_tables_dir,
    "signal_did_summary.csv"
  ),
  row.names = FALSE
)

# Confirm successful baseline-adjusted analysis
message("Baseline-adjusted tariff response completed.")

# Findings:
# The 52-week matching procedure retained 710,270
# paired daily profiles, corresponding to 98.78%
# of the intervention observations.
#
# All 3,930 households were retained, preserving
# the household as the analytical unit.
#
# The largest baseline-adjusted reduction was
# observed during High tariff intervals, with
# a relative contrast of -8.06%.
#
# Normal tariff intervals also showed a negative
# contrast, corresponding to -3.65%.
#
# Low tariff intervals showed a positive relative
# contrast of 1.22%, indicating a smaller reduction
# among ToU households than among Std households.
#
# These findings are consistent with both overall
# energy savings and a relative redistribution
# of consumption towards cheaper tariff intervals.
#
# The results remain descriptive and depend on
# the nominal temporal alignment assumption.
# Statistical inference and alignment sensitivity
# are required before drawing stronger conclusions.

# ============================================================
# 3. ENERGY SAVING VS LOAD SHIFTING
# ============================================================
# Objective:
# Distinguish changes in total electricity consumption
# from changes in its allocation across tariff signals.
#
# Compare absolute energy changes and normalised energy
# shares using matched household-level observations.

# ------------------------------------------------------------
# A. Calculate total household energy consumption
# ------------------------------------------------------------
# Create a copy of the matched signal indicators
energy_allocation <- household_signal_changes

# Calculate total baseline energy by household
energy_allocation$baseline_total <- ave(
  energy_allocation$baseline_energy,
  energy_allocation$LCLid,
  FUN = sum
)

# Calculate total intervention energy by household
energy_allocation$intervention_total <- ave(
  energy_allocation$intervention_energy,
  energy_allocation$LCLid,
  FUN = sum
)

# Calculate the total number of matched intervals
energy_allocation$total_intervals <- ave(
  energy_allocation$intervals,
  energy_allocation$LCLid,
  FUN = sum
)

# Retain one observation per household
household_energy_saving <- energy_allocation[
  !duplicated(energy_allocation$LCLid),
]

# Calculate equivalent daily consumption changes
household_energy_saving$daily_energy_change <-
  48 * (
    household_energy_saving$intervention_total -
      household_energy_saving$baseline_total
  ) / household_energy_saving$total_intervals

# Calculate mean daily energy changes by tariff group
energy_saving_summary <- aggregate(
  daily_energy_change ~ stdorToU,
  data = household_energy_saving,
  FUN = mean
)

# Calculate the descriptive energy-saving contrast
energy_saving_did <-
  energy_saving_summary$daily_energy_change[
    energy_saving_summary$stdorToU == "ToU"
  ] -
  energy_saving_summary$daily_energy_change[
    energy_saving_summary$stdorToU == "Std"
  ]

# Display the energy-saving results
print(energy_saving_summary)
print(energy_saving_did)

# ------------------------------------------------------------
# B. Calculate normalised energy shares
# ------------------------------------------------------------
# Identify households with positive energy in both years
valid_energy_shares <-
  energy_allocation$baseline_total > 0 &
  energy_allocation$intervention_total > 0

# Display the number of excluded households
print(length(unique(
  energy_allocation$LCLid[!valid_energy_shares]
)))

# Retain households with defined energy shares
load_shifting_data <- energy_allocation[
  valid_energy_shares,
]

# Calculate baseline energy shares
load_shifting_data$baseline_share <-
  100 * load_shifting_data$baseline_energy /
  load_shifting_data$baseline_total

# Calculate intervention energy shares
load_shifting_data$intervention_share <-
  100 * load_shifting_data$intervention_energy /
  load_shifting_data$intervention_total

# Calculate changes in percentage points
load_shifting_data$share_change <-
  load_shifting_data$intervention_share -
  load_shifting_data$baseline_share

# Verify that household energy shares sum to 100%
stopifnot(
  all(abs(tapply(
    load_shifting_data$baseline_share,
    load_shifting_data$LCLid,
    sum
  ) - 100) < 1e-6),
  all(abs(tapply(
    load_shifting_data$intervention_share,
    load_shifting_data$LCLid,
    sum
  ) - 100) < 1e-6)
)

# ------------------------------------------------------------
# C. Summarise relative load redistribution
# ------------------------------------------------------------
# Calculate mean energy shares by group and signal
load_shifting_summary <- aggregate(
  cbind(
    baseline_share,
    intervention_share,
    share_change
  ) ~ stdorToU + Signal,
  data = load_shifting_data,
  FUN = mean
)

# Calculate baseline-adjusted share changes
load_shifting_did <- do.call(
  rbind,
  lapply(signal_levels, function(signal) {
    
    # Select observations for the corresponding signal
    selected <- load_shifting_data[
      load_shifting_data$Signal == signal,
    ]
    
    # Separate the tariff groups
    std <- selected[selected$stdorToU == "Std", ]
    tou <- selected[selected$stdorToU == "ToU", ]
    
    # Calculate the descriptive share contrast
    data.frame(
      Signal = signal,
      Std_N = nrow(std),
      ToU_N = nrow(tou),
      Std_change = mean(std$share_change),
      ToU_change = mean(tou$share_change),
      Share_DiD = mean(tou$share_change) -
        mean(std$share_change)
    )
  })
)

# Display the energy allocation results
print(load_shifting_summary)
print(load_shifting_did)

# Verify that the share contrasts sum to zero
print(sum(load_shifting_did$Share_DiD))

stopifnot(
  abs(sum(load_shifting_did$Share_DiD)) < 1e-6
)

# ------------------------------------------------------------
# D. Visualise energy saving and load shifting
# ------------------------------------------------------------
# Open the graphical output
png(
  file.path(
    tariff_figures_dir,
    "energy_saving_vs_load_shifting.png"
  ),
  width = 2400,
  height = 1200,
  res = 180
)

# Define the graphical layout
par(mfrow = c(1, 2), mar = c(5, 5, 4, 2))

# Plot equivalent daily energy changes
barplot(
  energy_saving_summary$daily_energy_change,
  names.arg = energy_saving_summary$stdorToU,
  col = tariff_colours[
    energy_saving_summary$stdorToU
  ],
  border = NA,
  ylim = extendrange(
    c(0, energy_saving_summary$daily_energy_change),
    f = 0.15
  ),
  main = "Overall energy saving",
  xlab = "Tariff group",
  ylab = "Daily-equivalent change (kWh)"
)

abline(h = 0, col = "grey40")

# Plot baseline-adjusted energy share changes
barplot(
  load_shifting_did$Share_DiD,
  names.arg = load_shifting_did$Signal,
  col = signal_colours[load_shifting_did$Signal],
  border = NA,
  ylim = extendrange(
    c(0, load_shifting_did$Share_DiD),
    f = 0.15
  ),
  main = "Relative load redistribution",
  xlab = "Tariff signal",
  ylab = "ToU - Std share change (pp)"
)

abline(h = 0, col = "grey40")

# Close the graphical output
dev.off()

# ------------------------------------------------------------
# E. Save the analytical results
# ------------------------------------------------------------
# Save household-level energy allocation indicators
saveRDS(
  load_shifting_data,
  file.path(cleaned_dir, "load_shifting_data.rds")
)

# Save the energy-saving summary
write.csv(
  energy_saving_summary,
  file.path(tariff_tables_dir, "energy_saving_summary.csv"),
  row.names = FALSE
)

# Save the energy allocation summary
write.csv(
  load_shifting_summary,
  file.path(tariff_tables_dir, "load_shifting_summary.csv"),
  row.names = FALSE
)

# Save the load-shifting contrasts
write.csv(
  load_shifting_did,
  file.path(tariff_tables_dir, "load_shifting_did.csv"),
  row.names = FALSE
)

# Confirm successful completion
message("Energy saving and load shifting analysis completed.")

# Findings:
# Both tariff groups reduced their overall electricity
# consumption between 2012 and 2013.
#
# The average daily consumption reduction was
# 0.325 kWh for Std households and 0.638 kWh
# for ToU households.
#
# The baseline-adjusted contrast was -0.313 kWh/day,
# closely matching the result obtained in the
# Classical EDA (-0.315 kWh/day).
#
# One household was excluded from the normalised
# analysis because its energy shares were undefined.
# It was retained in the absolute consumption analysis.
#
# Std households maintained an almost unchanged
# allocation of consumption across tariff signals.
#
# The baseline-adjusted energy share contrasts
# were -0.216 percentage points for High,
# -0.341 for Normal and +0.557 for Low intervals.
#
# All normalisation checks were successfully passed,
# and the share contrasts summed to zero.
#
# These findings are consistent with both overall
# energy savings and relative load redistribution
# towards cheaper tariff intervals.
#
# However, changes in energy shares do not directly
# demonstrate physical energy transfers.
# The results remain descriptive and conditional
# on the nominal temporal alignment assumption.

# ============================================================
# 4. ECONOMIC AND ACORN ANALYSIS
# ============================================================
# Objective:
# Assess the estimated economic benefits of dynamic
# pricing and explore socio-economic heterogeneity.

# ============================================================
# 4.1 Economic benefits
# ============================================================
# Objective:
# Compare electricity costs under Standard and dynamic
# tariffs using observed household consumption profiles.

# ------------------------------------------------------------
# A. Calculate household electricity costs
# ------------------------------------------------------------
# Define a function for alternative alignment scenarios
calculate_economic_benefits <- function(scenario) {
  
  # Retrieve household-level signal consumption
  if (scenario == "Nominal") {
    signal_data <- household_signal_indicators
  } else {
    signal_data <- calculate_signal_indicators(scenario)
  }
  
  # Match each signal to its dynamic electricity price
  signal_data$dynamic_price <-
    unname(dynamic_prices[signal_data$Signal]) / 100
  
  # Convert the Standard price from pence to pounds
  standard_price_gbp <- standard_price / 100
  
  # Calculate energy costs under the Standard tariff
  signal_data$standard_cost <-
    signal_data$energy * standard_price_gbp
  
  # Calculate energy costs under the dynamic tariff
  signal_data$dynamic_cost <-
    signal_data$energy * signal_data$dynamic_price
  
  # Aggregate energy and costs by household
  economic_data <- aggregate(
    cbind(
      energy,
      intervals,
      standard_cost,
      dynamic_cost
    ) ~ LCLid,
    data = signal_data,
    FUN = sum
  )
  
  # Calculate the observed-period monetary savings
  economic_data$monetary_saving <-
    economic_data$standard_cost -
    economic_data$dynamic_cost
  
  # Calculate daily-equivalent electricity costs
  economic_data$daily_standard_cost <-
    48 * economic_data$standard_cost /
    economic_data$intervals
  
  economic_data$daily_dynamic_cost <-
    48 * economic_data$dynamic_cost /
    economic_data$intervals
  
  # Calculate daily-equivalent monetary savings
  economic_data$daily_saving <-
    economic_data$daily_standard_cost -
    economic_data$daily_dynamic_cost
  
  # Calculate percentage savings for positive costs
  economic_data$relative_saving_pct <- ifelse(
    economic_data$standard_cost > 0,
    100 * economic_data$monetary_saving /
      economic_data$standard_cost,
    NA_real_
  )
  
  # Identify households benefiting from dynamic pricing
  economic_data$benefits_from_dynamic <-
    economic_data$monetary_saving > 1e-8
  
  # Match household characteristics
  household_idx <- match(
    economic_data$LCLid,
    household_final$LCLid
  )
  
  # Attach tariff and socio-economic groups
  economic_data$stdorToU <-
    household_final$stdorToU[household_idx]
  
  economic_data$Acorn_grouped <-
    household_final$Acorn_grouped[household_idx]
  
  # Return household-level economic indicators
  return(economic_data)
}

# Calculate economic indicators under nominal alignment
household_economic_data <-
  calculate_economic_benefits("Nominal")

# ------------------------------------------------------------
# B. Summarise economic benefits by tariff group
# ------------------------------------------------------------
# Define the economic summary function
summarise_economic_benefits <- function(data) {
  
  data.frame(
    N = nrow(data),
    Mean_standard_cost =
      mean(data$daily_standard_cost),
    Mean_dynamic_cost =
      mean(data$daily_dynamic_cost),
    Mean_daily_saving =
      mean(data$daily_saving),
    Median_daily_saving =
      median(data$daily_saving),
    Mean_relative_saving_pct =
      mean(data$relative_saving_pct, na.rm = TRUE),
    Median_relative_saving_pct =
      median(data$relative_saving_pct, na.rm = TRUE),
    Benefiting_pct =
      100 * mean(data$benefits_from_dynamic),
    Losing_pct =
      100 * mean(data$monetary_saving < -1e-8),
    Unchanged_pct =
      100 * mean(abs(data$monetary_saving) <= 1e-8)
  )
}

# Calculate economic summaries by tariff group
economic_summary <- do.call(
  rbind,
  lapply(c("Std", "ToU"), function(group) {
    
    # Select households belonging to the tariff group
    selected <- household_economic_data[
      household_economic_data$stdorToU == group,
    ]
    
    # Combine the group label and economic summary
    cbind(
      Tariff_group = group,
      summarise_economic_benefits(selected)
    )
  })
)

# Display the economic summary
print(economic_summary)

# Display the distribution of percentage savings
print(summary(
  household_economic_data$relative_saving_pct
))

# ------------------------------------------------------------
# C. Visualise household economic benefits
# ------------------------------------------------------------
# Open the graphical output
png(
  file.path(
    tariff_figures_dir,
    "economic_benefits.png"
  ),
  width = 2400,
  height = 1200,
  res = 180
)

# Define the graphical layout
par(mfrow = c(1, 2), mar = c(5, 5, 4, 2))

# Plot the distribution of relative monetary savings
boxplot(
  relative_saving_pct ~ stdorToU,
  data = household_economic_data,
  col = tariff_colours[c("Std", "ToU")],
  main = "Distribution of estimated savings",
  xlab = "Tariff group",
  ylab = "Relative electricity cost saving (%)"
)

abline(h = 0, col = "grey40", lty = 2)

# Construct the economic outcome matrix
economic_outcome_matrix <- rbind(
  Benefiting = economic_summary$Benefiting_pct,
  Losing = economic_summary$Losing_pct,
  Unchanged = economic_summary$Unchanged_pct
)

# Plot the percentage of households by economic outcome
barplot(
  economic_outcome_matrix,
  names.arg = economic_summary$Tariff_group,
  col = c("#27877D", "#C94C4C", "#AAAAAA"),
  border = NA,
  ylim = c(0, 115),
  main = "Economic outcomes under dynamic pricing",
  xlab = "Tariff group",
  ylab = "Households (%)"
)

# Add the economic outcome legend
legend(
  "top",
  legend = c("Benefiting", "Losing", "Unchanged"),
  fill = c("#27877D", "#C94C4C", "#AAAAAA"),
  border = NA,
  horiz = TRUE,
  bty = "n",
  cex = 0.85
)

# Close the graphical output
dev.off()

# ------------------------------------------------------------
# D. Validate and save the economic results
# ------------------------------------------------------------
# Verify household coverage and cost consistency
stopifnot(
  nrow(household_economic_data) ==
    nrow(household_final),
  !anyDuplicated(household_economic_data$LCLid),
  all(household_economic_data$intervals > 0),
  all(household_economic_data$standard_cost >= 0),
  all(household_economic_data$dynamic_cost >= 0),
  all(is.finite(household_economic_data$daily_saving)),
  all(abs(
    economic_summary$Benefiting_pct +
      economic_summary$Losing_pct +
      economic_summary$Unchanged_pct - 100
  ) < 1e-6)
)

# Display the number of undefined percentage savings
print(sum(is.na(
  household_economic_data$relative_saving_pct
)))

# Save household-level economic indicators
saveRDS(
  household_economic_data,
  file.path(cleaned_dir, "household_economic_data.rds")
)

# Save the economic summary
write.csv(
  economic_summary,
  file.path(tariff_tables_dir, "economic_summary.csv"),
  row.names = FALSE
)

# Confirm successful completion
message("Economic benefit analysis completed.")

# Findings:
# All 3,930 households were retained in the economic
# analysis, and all validation checks were passed.
#
# The estimated mean relative electricity cost saving
# was 4.33% for Std households and 5.07% for ToU
# households.
#
# Mean daily-equivalent monetary savings were
# approximately GBP 0.057 and GBP 0.059, respectively.
#
# The boxplots show a slightly higher median saving
# for ToU households, with substantial overlap
# between the two distributions.
#
# The central 50% of both distributions lies above
# zero, indicating generally positive savings.
#
# Both groups exhibit positive and negative outliers,
# highlighting considerable individual heterogeneity.
# Relative savings range from -18.03% to +23.06%.
#
# Dynamic pricing was economically beneficial for
# 92.19% of Std households and 93.96% of ToU households
# under their observed consumption profiles.
#
# Conversely, 7.81% of Std households and 6.04%
# of ToU households experienced estimated cost
# increases. No unchanged outcomes were observed
# under the adopted numerical tolerance.
#
# These findings highlight the importance of
# individual consumption patterns and customer
# segmentation from an energy broker perspective.
#
# A generally advantageous tariff structure does
# not necessarily benefit every household.
#
# The estimated savings reflect tariff comparisons
# under fixed observed consumption profiles rather
# than causal behavioural effects or actual bills.
#
# Results are specific to the historical prices,
# selected analysis period and nominal alignment.

# ============================================================
# 4.2 SOCIO-ECONOMIC HETEROGENEITY
# ============================================================
# Objective:
# Explore differences in tariff response, relative
# load redistribution and estimated economic benefits
# across socio-economic groups.

# ------------------------------------------------------------
# A. Compare tariff responses across ACORN groups
# ------------------------------------------------------------
# Define the socio-economic group order
acorn_levels <- c(
  "Affluent", "Comfortable", "Adversity"
)

# Define a function for ACORN-specific contrasts
calculate_acorn_contrasts <- function(data, variable) {
  
  # Calculate contrasts separately for each ACORN group
  output <- do.call(
    rbind,
    lapply(acorn_levels, function(acorn) {
      
      # Calculate contrasts for each tariff signal
      do.call(
        rbind,
        lapply(signal_levels, function(signal) {
          
          # Select the corresponding ACORN group and signal
          selected <- data[
            data$Acorn_grouped == acorn &
              data$Signal == signal,
          ]
          
          # Separate Standard and ToU households
          std <- selected[selected$stdorToU == "Std", ]
          tou <- selected[selected$stdorToU == "ToU", ]
          
          # Calculate the group-specific contrast
          data.frame(
            Acorn_grouped = acorn,
            Signal = signal,
            Std_N = nrow(std),
            ToU_N = nrow(tou),
            Std_change = mean(std[[variable]]),
            ToU_change = mean(tou[[variable]]),
            DiD = mean(tou[[variable]]) -
              mean(std[[variable]])
          )
        })
      )
    })
  )
  
  return(output)
}

# Calculate ACORN-specific consumption contrasts
acorn_signal_response <- calculate_acorn_contrasts(
  household_signal_changes,
  "consumption_change"
)

# Display the tariff response results
print(acorn_signal_response)

# ------------------------------------------------------------
# B. Compare load shifting across ACORN groups
# ------------------------------------------------------------
# Calculate ACORN-specific energy share contrasts
acorn_load_shifting <- calculate_acorn_contrasts(
  load_shifting_data,
  "share_change"
)

# Display the load redistribution results
print(acorn_load_shifting)

# Verify that share contrasts sum to zero within ACORN
acorn_share_validation <- tapply(
  acorn_load_shifting$DiD,
  acorn_load_shifting$Acorn_grouped,
  sum
)

print(acorn_share_validation)

stopifnot(
  all(abs(acorn_share_validation) < 1e-6)
)

# ------------------------------------------------------------
# C. Compare economic benefits across ACORN groups
# ------------------------------------------------------------
# Calculate economic summaries by ACORN and tariff group
acorn_economic_summary <- do.call(
  rbind,
  lapply(acorn_levels, function(acorn) {
    
    # Summarise each tariff group separately
    do.call(
      rbind,
      lapply(c("Std", "ToU"), function(group) {
        
        # Select the corresponding households
        selected <- household_economic_data[
          household_economic_data$Acorn_grouped == acorn &
            household_economic_data$stdorToU == group,
        ]
        
        # Retrieve the economic summary
        cbind(
          Acorn_grouped = acorn,
          Tariff_group = group,
          summarise_economic_benefits(selected)
        )
      })
    )
  })
)

# Display the economic results
print(acorn_economic_summary)

# ------------------------------------------------------------
# D. Visualise socio-economic heterogeneity
# ------------------------------------------------------------
# Construct matrices for the graphical comparisons
acorn_response_matrix <- sapply(
  acorn_levels,
  function(acorn) {
    selected <- acorn_signal_response[
      acorn_signal_response$Acorn_grouped == acorn,
    ]
    
    selected$DiD[
      match(signal_levels, selected$Signal)
    ]
  }
)

acorn_shifting_matrix <- sapply(
  acorn_levels,
  function(acorn) {
    selected <- acorn_load_shifting[
      acorn_load_shifting$Acorn_grouped == acorn,
    ]
    
    selected$DiD[
      match(signal_levels, selected$Signal)
    ]
  }
)

# Construct the mean relative savings matrix
acorn_saving_matrix <- sapply(
  acorn_levels,
  function(acorn) {
    selected <- acorn_economic_summary[
      acorn_economic_summary$Acorn_grouped == acorn,
    ]
    
    selected$Mean_relative_saving_pct[
      match(c("Std", "ToU"), selected$Tariff_group)
    ]
  }
)

# Construct the benefiting households matrix
acorn_benefiting_matrix <- sapply(
  acorn_levels,
  function(acorn) {
    selected <- acorn_economic_summary[
      acorn_economic_summary$Acorn_grouped == acorn,
    ]
    
    selected$Benefiting_pct[
      match(c("Std", "ToU"), selected$Tariff_group)
    ]
  }
)

# Open the graphical output
png(
  file.path(
    tariff_figures_dir,
    "acorn_tariff_heterogeneity.png"
  ),
  width = 2400,
  height = 2200,
  res = 180
)

# Define the graphical layout with dedicated legends
layout(
  matrix(
    c(1, 2,
      3, 3,
      4, 5,
      6, 6),
    ncol = 2,
    byrow = TRUE
  ),
  heights = c(9, 1, 9, 1)
)

par(mar = c(5, 5, 4, 2))

# Plot baseline-adjusted tariff responses
barplot(
  t(acorn_response_matrix),
  beside = TRUE,
  names.arg = signal_levels,
  col = acorn_colours[acorn_levels],
  border = NA,
  ylim = extendrange(
    c(0, acorn_response_matrix),
    f = 0.15
  ),
  main = "Tariff response by ACORN",
  xlab = "Tariff signal",
  ylab = "DiD (kWh / 30 min)"
)

abline(h = 0, col = "grey40")

# Plot baseline-adjusted energy share changes
barplot(
  t(acorn_shifting_matrix),
  beside = TRUE,
  names.arg = signal_levels,
  col = acorn_colours[acorn_levels],
  border = NA,
  ylim = extendrange(
    c(0, acorn_shifting_matrix),
    f = 0.15
  ),
  main = "Load redistribution by ACORN",
  xlab = "Tariff signal",
  ylab = "Share DiD (pp)"
)

abline(h = 0, col = "grey40")

# Create the ACORN legend
par(mar = c(0, 0, 0, 0))

plot.new()

legend(
  "center",
  legend = acorn_levels,
  fill = acorn_colours[acorn_levels],
  border = NA,
  horiz = TRUE,
  bty = "n"
)

# Restore the graphical margins
par(mar = c(5, 5, 4, 2))

# Plot mean relative economic savings
barplot(
  acorn_saving_matrix,
  beside = TRUE,
  names.arg = acorn_levels,
  col = tariff_colours[c("Std", "ToU")],
  border = NA,
  ylim = extendrange(
    c(0, acorn_saving_matrix),
    f = 0.15
  ),
  main = "Estimated savings by ACORN",
  xlab = "Socio-economic group",
  ylab = "Mean relative saving (%)"
)

abline(h = 0, col = "grey40")

# Plot the proportion of benefiting households
barplot(
  acorn_benefiting_matrix,
  beside = TRUE,
  names.arg = acorn_levels,
  col = tariff_colours[c("Std", "ToU")],
  border = NA,
  ylim = c(0, 100),
  main = "Benefiting households by ACORN",
  xlab = "Socio-economic group",
  ylab = "Households (%)"
)

# Create the tariff group legend
par(mar = c(0, 0, 0, 0))

plot.new()

legend(
  "center",
  legend = c("Std", "ToU"),
  fill = tariff_colours[c("Std", "ToU")],
  border = NA,
  horiz = TRUE,
  bty = "n"
)

# Close the graphical output
dev.off()

# ------------------------------------------------------------
# E. Validate and save the ACORN results
# ------------------------------------------------------------
# Verify the analytical structure
stopifnot(
  nrow(acorn_signal_response) == 9,
  nrow(acorn_load_shifting) == 9,
  nrow(acorn_economic_summary) == 6,
  sum(acorn_economic_summary$N) ==
    nrow(household_final),
  all(is.finite(acorn_signal_response$DiD)),
  all(is.finite(acorn_load_shifting$DiD)),
  all(is.finite(
    acorn_economic_summary$Mean_relative_saving_pct
  )),
  all(abs(
    acorn_economic_summary$Benefiting_pct +
      acorn_economic_summary$Losing_pct +
      acorn_economic_summary$Unchanged_pct - 100
  ) < 1e-6)
)

# Save the ACORN-specific tariff responses
write.csv(
  acorn_signal_response,
  file.path(
    tariff_tables_dir,
    "acorn_signal_response.csv"
  ),
  row.names = FALSE
)

# Save the ACORN-specific load redistribution results
write.csv(
  acorn_load_shifting,
  file.path(
    tariff_tables_dir,
    "acorn_load_shifting.csv"
  ),
  row.names = FALSE
)

# Save the ACORN-specific economic results
write.csv(
  acorn_economic_summary,
  file.path(
    tariff_tables_dir,
    "acorn_economic_summary.csv"
  ),
  row.names = FALSE
)

# Confirm successful completion
message("Socio-economic heterogeneity analysis completed.")

# Findings:
# All validation checks were successfully passed.
# The absolute consumption and economic analyses
# retained all 3,930 households.
#
# One Std household belonging to the Adversity
# group was excluded from the normalised analysis
# because its energy shares were undefined.
#
# All three ACORN groups showed negative consumption
# contrasts during High and Normal tariff intervals
# and positive contrasts during Low intervals.
#
# Affluent households exhibited the largest absolute
# reduction during High intervals, whereas Comfortable
# households showed the largest positive Low contrast.
#
# Differences during Normal intervals were relatively
# small across socio-economic groups.
#
# All ACORN groups showed relative load redistribution
# towards Low tariff intervals.
#
# The Low energy share contrasts were +0.576 pp for
# Affluent, +0.611 pp for Comfortable and +0.478 pp
# for Adversity households.
#
# Energy share contrasts summed to zero within
# each socio-economic group.
#
# Estimated mean relative savings among ToU households
# were 4.90% for Affluent, 5.17% for Comfortable
# and 5.30% for Adversity.
#
# Adversity exhibited the highest relative savings
# and the largest proportion of benefiting households
# in both tariff groups.
#
# Affluent households, however, exhibited the highest
# mean absolute monetary savings.
#
# The graphical analysis highlights differences
# in tariff response, load redistribution and
# economic benefits across socio-economic groups.
#
# Greater behavioural responsiveness does not
# necessarily correspond to greater relative
# economic benefits.
#
# These findings highlight the relevance of customer
# segmentation from an energy broker perspective.
#
# ACORN is an area-based socio-economic classification
# rather than a direct measure of household income.
#
# The results remain descriptive and conditional
# on historical prices and nominal temporal alignment.
# Statistical inference is required to assess
# the significance of socio-economic differences.

# ============================================================
# 5. TEMPORAL ALIGNMENT SENSITIVITY ANALYSIS
# ============================================================
# Objective:
# Assess the robustness of tariff response, relative
# load redistribution and estimated economic benefits
# to alternative temporal alignment conventions.

# ------------------------------------------------------------
# A. Recalculate indicators under alternative alignments
# ------------------------------------------------------------
# Define the temporal alignment scenarios
alignment_scenarios <- c(
  "Minus30", "Nominal", "Plus30"
)

# Initialise the output lists
alignment_response_results <- list()
alignment_shifting_results <- list()
alignment_economic_results <- list()
alignment_acorn_results <- list()

# Recalculate indicators for each alignment scenario
for (scenario in alignment_scenarios) {
  
  # Display the current scenario
  message("Processing alignment: ", scenario)
  
  # Retrieve or recalculate household consumption changes
  if (scenario == "Nominal") {
    changes <- household_signal_changes
    economic <- household_economic_data
  } else {
    changes <- calculate_signal_changes(scenario)
    economic <- calculate_economic_benefits(scenario)
  }
  
  # Verify that the household-signal sample is unchanged
  reference_keys <- paste(
    household_signal_changes$LCLid,
    household_signal_changes$Signal
  )
  
  scenario_keys <- paste(
    changes$LCLid,
    changes$Signal
  )
  
  stopifnot(
    !anyDuplicated(scenario_keys),
    setequal(reference_keys, scenario_keys)
  )
  
  # Verify that total matched intervals are unchanged
  reference_intervals <- tapply(
    household_signal_changes$intervals,
    household_signal_changes$LCLid,
    sum
  )
  
  scenario_intervals <- tapply(
    changes$intervals,
    changes$LCLid,
    sum
  )
  
  stopifnot(
    identical(
      names(reference_intervals),
      names(scenario_intervals)
    ),
    all(reference_intervals == scenario_intervals)
  )
  
  # Calculate consumption contrasts by tariff signal
  alignment_response_results[[scenario]] <- do.call(
    rbind,
    lapply(signal_levels, function(signal) {
      
      selected <- changes[
        changes$Signal == signal,
      ]
      
      data.frame(
        Scenario = scenario,
        Signal = signal,
        DiD = mean(selected$consumption_change[
          selected$stdorToU == "ToU"
        ]) -
          mean(selected$consumption_change[
            selected$stdorToU == "Std"
          ])
      )
    })
  )
  
  # Calculate total baseline and intervention energy
  changes$baseline_total <- ave(
    changes$baseline_energy,
    changes$LCLid,
    FUN = sum
  )
  
  changes$intervention_total <- ave(
    changes$intervention_energy,
    changes$LCLid,
    FUN = sum
  )
  
  # Retain households with defined energy shares
  shifting <- changes[
    changes$baseline_total > 0 &
      changes$intervention_total > 0,
  ]
  
  # Verify that the normalised sample is unchanged
  stopifnot(
    setequal(
      shifting$LCLid,
      load_shifting_data$LCLid
    )
  )
  
  # Calculate household energy share changes
  shifting$share_change <- 100 * (
    shifting$intervention_energy /
      shifting$intervention_total -
      shifting$baseline_energy /
      shifting$baseline_total
  )
  
  # Calculate energy share contrasts by tariff signal
  alignment_shifting_results[[scenario]] <- do.call(
    rbind,
    lapply(signal_levels, function(signal) {
      
      selected <- shifting[
        shifting$Signal == signal,
      ]
      
      data.frame(
        Scenario = scenario,
        Signal = signal,
        Share_DiD = mean(selected$share_change[
          selected$stdorToU == "ToU"
        ]) -
          mean(selected$share_change[
            selected$stdorToU == "Std"
          ])
      )
    })
  )
  
  # Calculate economic summaries by tariff group
  alignment_economic_results[[scenario]] <- do.call(
    rbind,
    lapply(c("Std", "ToU"), function(group) {
      
      selected <- economic[
        economic$stdorToU == group,
      ]
      
      cbind(
        Scenario = scenario,
        Tariff_group = group,
        summarise_economic_benefits(selected)
      )
    })
  )
  
  # Calculate ACORN-specific consumption contrasts
  acorn_response <- calculate_acorn_contrasts(
    changes,
    "consumption_change"
  )
  
  # Calculate ACORN-specific energy share contrasts
  acorn_shifting <- calculate_acorn_contrasts(
    shifting,
    "share_change"
  )
  
  # Store the socio-economic sensitivity results
  alignment_acorn_results[[scenario]] <- list(
    response = acorn_response,
    shifting = acorn_shifting,
    economic = aggregate(
      cbind(
        relative_saving_pct,
        benefits_from_dynamic
      ) ~ Acorn_grouped + stdorToU,
      data = economic,
      FUN = mean
    )
  )
}

# ------------------------------------------------------------
# B. Combine and validate the sensitivity results
# ------------------------------------------------------------
# Combine consumption contrasts
alignment_response_summary <- do.call(
  rbind,
  alignment_response_results
)

# Combine energy share contrasts
alignment_shifting_summary <- do.call(
  rbind,
  alignment_shifting_results
)

# Combine economic summaries
alignment_economic_summary <- do.call(
  rbind,
  alignment_economic_results
)

# Display consumption sensitivity results
print(alignment_response_summary)

# Display load redistribution sensitivity results
print(alignment_shifting_summary)

# Display the main economic sensitivity results
print(alignment_economic_summary[, c(
  "Scenario",
  "Tariff_group",
  "N",
  "Mean_daily_saving",
  "Mean_relative_saving_pct",
  "Benefiting_pct"
)])

# Verify that share contrasts sum to zero
alignment_share_validation <- tapply(
  alignment_shifting_summary$Share_DiD,
  alignment_shifting_summary$Scenario,
  sum
)

print(alignment_share_validation)

# Verify the analytical structure
stopifnot(
  nrow(alignment_response_summary) == 9,
  nrow(alignment_shifting_summary) == 9,
  nrow(alignment_economic_summary) == 6,
  all(abs(alignment_share_validation) < 1e-6),
  all(is.finite(alignment_response_summary$DiD)),
  all(is.finite(alignment_shifting_summary$Share_DiD))
)

# Verify the nominal energy share results
nominal_share <- alignment_shifting_summary[
  alignment_shifting_summary$Scenario == "Nominal",
]

nominal_share_difference <- max(abs(
  nominal_share$Share_DiD -
    load_shifting_did$Share_DiD[
      match(nominal_share$Signal, load_shifting_did$Signal)
    ]
))

print(nominal_share_difference)

stopifnot(nominal_share_difference < 1e-6)

# ------------------------------------------------------------
# C. Visualise temporal alignment sensitivity
# ------------------------------------------------------------
# Define the alignment scenario colours
alignment_colours <- c(
  Minus30 = "#B8A2D8",
  Nominal = "#7952B3",
  Plus30 = "#48316F"
)

# Construct the consumption contrast matrix
alignment_response_matrix <- sapply(
  signal_levels,
  function(signal) {
    selected <- alignment_response_summary[
      alignment_response_summary$Signal == signal,
    ]
    
    selected$DiD[
      match(alignment_scenarios, selected$Scenario)
    ]
  }
)

# Construct the energy share contrast matrix
alignment_shifting_matrix <- sapply(
  signal_levels,
  function(signal) {
    selected <- alignment_shifting_summary[
      alignment_shifting_summary$Signal == signal,
    ]
    
    selected$Share_DiD[
      match(alignment_scenarios, selected$Scenario)
    ]
  }
)

# Construct the relative economic savings matrix
alignment_saving_matrix <- sapply(
  c("Std", "ToU"),
  function(group) {
    selected <- alignment_economic_summary[
      alignment_economic_summary$Tariff_group == group,
    ]
    
    selected$Mean_relative_saving_pct[
      match(alignment_scenarios, selected$Scenario)
    ]
  }
)

# Construct the benefiting households matrix
alignment_benefiting_matrix <- sapply(
  c("Std", "ToU"),
  function(group) {
    selected <- alignment_economic_summary[
      alignment_economic_summary$Tariff_group == group,
    ]
    
    selected$Benefiting_pct[
      match(alignment_scenarios, selected$Scenario)
    ]
  }
)

# Open the graphical output
png(
  file.path(
    tariff_figures_dir,
    "temporal_alignment_sensitivity.png"
  ),
  width = 2400,
  height = 2200,
  res = 180
)

# Define the layout with a dedicated legend
layout(
  matrix(
    c(1, 2,
      3, 4,
      5, 5),
    ncol = 2,
    byrow = TRUE
  ),
  heights = c(9, 9, 1)
)

par(mar = c(5, 5, 4, 2))

# Plot consumption response sensitivity
barplot(
  alignment_response_matrix,
  beside = TRUE,
  names.arg = signal_levels,
  col = alignment_colours[alignment_scenarios],
  border = NA,
  ylim = extendrange(
    c(0, alignment_response_matrix),
    f = 0.15
  ),
  main = "Tariff response sensitivity",
  xlab = "Tariff signal",
  ylab = "DiD (kWh / 30 min)"
)

abline(h = 0, col = "grey40")

# Plot load redistribution sensitivity
barplot(
  alignment_shifting_matrix,
  beside = TRUE,
  names.arg = signal_levels,
  col = alignment_colours[alignment_scenarios],
  border = NA,
  ylim = extendrange(
    c(0, alignment_shifting_matrix),
    f = 0.15
  ),
  main = "Load redistribution sensitivity",
  xlab = "Tariff signal",
  ylab = "Share DiD (pp)"
)

abline(h = 0, col = "grey40")

# Plot estimated economic savings
barplot(
  alignment_saving_matrix,
  beside = TRUE,
  names.arg = c("Std", "ToU"),
  col = alignment_colours[alignment_scenarios],
  border = NA,
  ylim = extendrange(
    c(0, alignment_saving_matrix),
    f = 0.15
  ),
  main = "Economic savings sensitivity",
  xlab = "Tariff group",
  ylab = "Mean relative saving (%)"
)

abline(h = 0, col = "grey40")

# Plot the proportion of benefiting households
barplot(
  alignment_benefiting_matrix,
  beside = TRUE,
  names.arg = c("Std", "ToU"),
  col = alignment_colours[alignment_scenarios],
  border = NA,
  ylim = c(0, 100),
  main = "Benefiting households sensitivity",
  xlab = "Tariff group",
  ylab = "Households (%)"
)

# Create the alignment scenario legend
par(mar = c(0, 0, 0, 0))

plot.new()

legend(
  "center",
  legend = c("-30 minutes", "Nominal", "+30 minutes"),
  fill = alignment_colours[alignment_scenarios],
  border = NA,
  horiz = TRUE,
  bty = "n"
)

# Close the graphical output
dev.off()

# ------------------------------------------------------------
# D. Save the sensitivity results
# ------------------------------------------------------------
# Save the consumption sensitivity summary
write.csv(
  alignment_response_summary,
  file.path(
    tariff_tables_dir,
    "alignment_response_summary.csv"
  ),
  row.names = FALSE
)

# Save the load redistribution sensitivity summary
write.csv(
  alignment_shifting_summary,
  file.path(
    tariff_tables_dir,
    "alignment_shifting_summary.csv"
  ),
  row.names = FALSE
)

# Save the economic sensitivity summary
write.csv(
  alignment_economic_summary,
  file.path(
    tariff_tables_dir,
    "alignment_economic_summary.csv"
  ),
  row.names = FALSE
)

# Save all temporal alignment sensitivity results
saveRDS(
  list(
    response = alignment_response_summary,
    shifting = alignment_shifting_summary,
    economic = alignment_economic_summary,
    acorn = alignment_acorn_results
  ),
  file.path(
    cleaned_dir,
    "tariff_alignment_sensitivity.rds"
  )
)

# Confirm successful completion
message("Temporal alignment sensitivity completed.")

# Findings:
# All three temporal alignment scenarios were
# successfully evaluated, and all implemented
# validation checks were passed.
#
# The household sample and total number of matched
# intervals remained unchanged across scenarios.
#
# Consumption contrasts remained negative during
# High and Normal intervals and positive during
# Low intervals under all alignment scenarios.
#
# The magnitude of the consumption contrasts
# remained relatively stable, particularly during
# Normal tariff intervals.
#
# Relative load redistribution towards Low tariff
# intervals was consistently observed.
#
# The Low energy share contrast ranged from
# +0.545 to +0.558 percentage points.
#
# Energy share contrasts summed to zero under
# all three alignment scenarios.
#
# Estimated mean relative economic savings ranged
# from 4.22% to 4.59% for Std households and
# from 4.99% to 5.28% for ToU households.
#
# Economic indicators showed slightly greater
# sensitivity to temporal alignment, but their
# overall interpretation remained unchanged.
#
# More than 91% of Std households and 93% of ToU
# households benefited from dynamic pricing under
# their observed consumption profiles in all
# three scenarios.
#
# The graphical analysis confirms the stability
# of the main descriptive findings across the
# alternative alignment conventions.
#
# The nominal alignment was therefore retained
# as the primary analytical specification.
#
# ACORN-specific sensitivity results were also
# calculated and saved for subsequent examination.
#
# This analysis supports the descriptive robustness
# of the main aggregate findings to half-hour
# alignment shifts.
#
# However, it does not establish the correct
# temporal convention or rule out other potential
# timing discrepancies, including GMT/BST issues.
#
# Statistical significance and causal interpretation
# remain subject to subsequent inferential analysis.
