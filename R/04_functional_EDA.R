# ============================================================
# NONPARAMETRIC STATISTICS - PROJECT ON THE ENERGY MARKET
# 04. FUNCTIONAL EDA
# ============================================================

# ============================================================
# 0. SETUP
# ============================================================
# Objective:
# Load the cleaned analytical datasets and prepare
# the environment for functional exploratory analysis.
#
# Maintain consistent methodological and graphical
# settings with the classical exploratory analysis.

# ------------------------------------------------------------
# A. Initialise the analysis environment
# ------------------------------------------------------------
# Load the general project settings
source("R/00_setup.R")

# Define the cleaned data directory
cleaned_dir <- file.path(data_dir, "Cleaned")

# Define the required analytical files
required_files <- file.path(
  cleaned_dir,
  c(
    "household_final.rds",
    "hh_final.rds",
    "cleaning_metadata.rds"
  )
)

# Verify that all required files exist
stopifnot(all(file.exists(required_files)))

# ------------------------------------------------------------
# B. Load the cleaned analytical datasets
# ------------------------------------------------------------
# Load the final household sample
household_final <- readRDS(required_files[1])

# Load the final half-hourly consumption profiles
hh_final <- readRDS(required_files[2])

# Load the cleaning and methodological information
cleaning_metadata <- readRDS(required_files[3])

# Inspect the dimensions of the analytical datasets
print(dim(household_final))
print(dim(hh_final))

# ------------------------------------------------------------
# C. Define functional analysis settings
# ------------------------------------------------------------
# Extract the half-hourly consumption column names
hh_columns <- cleaning_metadata$hh_columns

# Extract the selected analytical period
preferred_window <-
  cleaning_metadata$validation$preferred_window

analysis_years <-
  cleaning_metadata$validation$analysis_years

analysis_months <-
  cleaning_metadata$validation$analysis_months

# Extract the valid socioeconomic groups
valid_acorn_groups <-
  cleaning_metadata$valid_acorn_groups

# Define the four analytical design cells
design_cells <- c(
  "Std_2012",
  "Std_2013",
  "ToU_2012",
  "ToU_2013"
)

# Define the nominal half-hourly functional grid
time_grid <- seq(0, 23.5, by = 0.5)

# Verify the functional grid and consumption columns
stopifnot(
  length(time_grid) == 48,
  length(hh_columns) == 48,
  all(hh_columns %in% names(hh_final))
)

# Display the functional analysis settings
print(preferred_window)
print(analysis_years)
print(analysis_months)
print(valid_acorn_groups)
print(time_grid)

# ------------------------------------------------------------
# D. Define graphical settings
# ------------------------------------------------------------
# Maintain consistent tariff group colours
tariff_colours <- c(
  Std = "#E78AAE",
  ToU = "#7952B3"
)

# Assign colours to the four design cells
design_colours <- setNames(
  rep(unname(tariff_colours), each = 2),
  design_cells
)

# ------------------------------------------------------------
# E. Prepare output directories
# ------------------------------------------------------------
# Define the functional graphical output directory
functional_figures_dir <- file.path(
  results_dir,
  "Figures",
  "Functional_EDA"
)

# Define the functional numerical output directory
functional_tables_dir <- file.path(
  results_dir,
  "Tables",
  "Functional_EDA"
)

# Create the output directories
dir.create(
  functional_figures_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  functional_tables_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Verify that the output directories exist
stopifnot(
  dir.exists(functional_figures_dir),
  dir.exists(functional_tables_dir)
)

# Confirm successful initialisation
message("Functional EDA setup completed successfully.")

# Findings:
# All cleaned analytical datasets were successfully
# loaded, including 3,930 households and 1,437,082
# daily consumption profiles.
#
# The functional analysis considers 48 equally
# spaced half-hourly observations per daily profile.
#
# The analytical period, socioeconomic categories
# and graphical settings are consistent with the
# classical exploratory analysis.
#
# All output directories were successfully prepared.

# ============================================================
# 1. FUNCTIONAL DATA CONSTRUCTION
# ============================================================
# Objective:
# Represent each household-year observation as a
# functional consumption profile defined over
# 48 half-hourly intervals.
#
# Construct absolute and normalised profiles to
# distinguish consumption magnitude from shape.

# ============================================================
# 1.1 ABSOLUTE AND NORMALISED CONSUMPTION PROFILES
# ============================================================
# Objective:
# Construct representative daily consumption curves
# for each household and year, preserving the
# household as the independent sampling unit.

# ------------------------------------------------------------
# A. Construct household-year functional profiles
# ------------------------------------------------------------
# Group daily observations by household and year
household_year_indices <- split(
  seq_len(nrow(hh_final)),
  list(hh_final$LCLid, hh_final$year),
  drop = TRUE
)

# Calculate the mean consumption at each time point
absolute_profiles <- t(
  vapply(
    household_year_indices,
    function(idx) {
      colMeans(hh_final[idx, hh_columns])
    },
    FUN.VALUE = numeric(length(hh_columns))
  )
)

# Assign the half-hourly column names
colnames(absolute_profiles) <- hh_columns

# Reset the matrix row names
rownames(absolute_profiles) <- NULL

# ------------------------------------------------------------
# B. Construct functional profile metadata
# ------------------------------------------------------------
# Identify the first observation of each household-year
first_indices <- vapply(
  household_year_indices,
  function(idx) idx[1],
  FUN.VALUE = integer(1)
)

# Extract the corresponding household information
functional_metadata <- hh_final[
  first_indices,
  c(
    "LCLid",
    "year",
    "stdorToU",
    "Acorn_grouped",
    "design_cell"
  )
]

# Reset metadata row names
rownames(functional_metadata) <- NULL

# Record the number of available daily profiles
functional_metadata$n_days <-
  lengths(household_year_indices)

# Calculate mean daily consumption from each curve
functional_metadata$mean_daily_consumption <-
  rowSums(absolute_profiles)

# Remove temporary grouping objects
rm(household_year_indices, first_indices)

# ------------------------------------------------------------
# C. Construct normalised functional profiles
# ------------------------------------------------------------
# Identify profiles with positive total consumption
valid_shape_profiles <-
  functional_metadata$mean_daily_consumption > 0

# Initialise the normalised profile matrix
normalised_profiles <- matrix(
  NA_real_,
  nrow = nrow(absolute_profiles),
  ncol = ncol(absolute_profiles),
  dimnames = dimnames(absolute_profiles)
)

# Express each interval as a percentage of daily consumption
normalised_profiles[valid_shape_profiles, ] <-
  100 * sweep(
    absolute_profiles[valid_shape_profiles, , drop = FALSE],
    1,
    functional_metadata$mean_daily_consumption[
      valid_shape_profiles
    ],
    FUN = "/"
  )

# Record whether each profile can be normalised
functional_metadata$valid_shape_profile <-
  valid_shape_profiles

# ------------------------------------------------------------
# D. Inspect and validate functional profiles
# ------------------------------------------------------------
# Inspect the dimensions of the functional matrices
print(dim(absolute_profiles))
print(dim(normalised_profiles))
print(dim(functional_metadata))

# Inspect the first functional metadata observations
print(head(functional_metadata))

# Inspect the first absolute consumption profiles
print(round(absolute_profiles[1:3, 1:8], 4))

# Inspect the first normalised consumption profiles
print(round(normalised_profiles[1:3, 1:8], 4))

# Count functional profiles by design cell
print(table(functional_metadata$design_cell))

# Inspect the number of available days
summary(functional_metadata$n_days)

# Inspect mean daily consumption
summary(functional_metadata$mean_daily_consumption)

# Count profiles that cannot be normalised
print(table(functional_metadata$valid_shape_profile))

# Identify entirely zero household-year profiles
print(
  functional_metadata[
    !valid_shape_profiles,
  ]
)

# Verify the household-year structure
stopifnot(
  nrow(absolute_profiles) ==
    nrow(household_final) * length(analysis_years),
  ncol(absolute_profiles) == length(time_grid),
  nrow(functional_metadata) == nrow(absolute_profiles),
  !anyDuplicated(
    functional_metadata[, c("LCLid", "year")]
  )
)

# Verify absolute profile integrity
stopifnot(
  all(is.finite(absolute_profiles)),
  all(absolute_profiles >= 0)
)

# Verify normalised profile integrity
stopifnot(
  all(is.finite(
    normalised_profiles[valid_shape_profiles, ]
  )),
  all(normalised_profiles[valid_shape_profiles, ] >= 0),
  all(
    abs(
      rowSums(
        normalised_profiles[valid_shape_profiles, ]
      ) - 100
    ) < 1e-6
  )
)

# Verify that undefined shape profiles remain missing
stopifnot(
  all(is.na(
    normalised_profiles[!valid_shape_profiles, ]
  ))
)

# ------------------------------------------------------------
# E. Save the functional datasets
# ------------------------------------------------------------
# Combine functional matrices and metadata
functional_data <- list(
  time_grid = time_grid,
  metadata = functional_metadata,
  absolute_profiles = absolute_profiles,
  normalised_profiles = normalised_profiles
)

# Save the functional analytical dataset
saveRDS(
  functional_data,
  file.path(cleaned_dir, "functional_data.rds")
)

# Confirm successful functional data construction
message("Functional data construction completed successfully.")

# Findings:
# A total of 7,860 household-year functional
# profiles were successfully constructed, each
# containing 48 half-hourly consumption values.
#
# Each curve represents the average daily
# consumption profile of a household over
# 175 to 184 available days.
#
# Mean daily consumption statistics are consistent
# with the results of the classical EDA.
#
# Normalisation was successful for 7,859 profiles,
# with each valid profile summing to 100%.
#
# One Standard household belonging to the
# Adversity group exhibits an entirely zero
# consumption profile in 2012.
#
# This profile is retained in the absolute
# analysis but cannot be used for shape analysis.
#
# All functional profile integrity checks
# were successfully completed.

# ============================================================
# 1.2 EXPLORATORY VISUALISATION OF FUNCTIONAL PROFILES
# ============================================================
# Objective:
# Explore individual functional consumption profiles
# across tariff groups and years.
#
# Compare absolute and normalised curves to obtain
# an initial understanding of consumption magnitude,
# shape and temporal heterogeneity.

# ------------------------------------------------------------
# A. Select households for graphical visualisation
# ------------------------------------------------------------
# Set the random seed for reproducibility
set.seed(123)

# Define the number of households per tariff group
n_visualisation <- 100

# Identify households with valid shape profiles in both years
valid_shape_counts <- table(
  functional_metadata$LCLid[
    functional_metadata$valid_shape_profile
  ]
)

# Retain households with two valid normalised profiles
valid_paired_ids <- names(valid_shape_counts)[
  valid_shape_counts == length(analysis_years)
]

# Randomly select households within each tariff group
visualisation_ids <- lapply(
  names(tariff_colours),
  function(group) {
    
    # Identify eligible households in the tariff group
    eligible_ids <- unique(
      functional_metadata$LCLid[
        functional_metadata$stdorToU == group &
          functional_metadata$LCLid %in% valid_paired_ids
      ]
    )
    
    # Randomly select households for visualisation
    sample(
      eligible_ids,
      size = n_visualisation,
      replace = FALSE
    )
  }
)

# Assign tariff group names
names(visualisation_ids) <- names(tariff_colours)

# Identify the selected functional observations
visualisation_indices <- which(
  functional_metadata$LCLid %in%
    unlist(visualisation_ids)
)

# Inspect the number of selected curves by design cell
print(
  table(
    functional_metadata$design_cell[
      visualisation_indices
    ]
  )
)

# Verify the graphical sample structure
stopifnot(
  length(visualisation_indices) ==
    n_visualisation * length(design_cells),
  all(
    functional_metadata$valid_shape_profile[
      visualisation_indices
    ]
  )
)

# ------------------------------------------------------------
# B. Define common graphical settings
# ------------------------------------------------------------
# Define nominal time axis positions and labels
time_ticks <- c(0, 4, 8, 12, 16, 20, 23.5)

time_labels <- c(
  "00:00", "04:00", "08:00", "12:00",
  "16:00", "20:00", "23:30"
)

# Define a common vertical scale for absolute profiles
absolute_ylim <- c(
  0,
  max(absolute_profiles[visualisation_indices, ]) * 1.05
)

# Define a common vertical scale for normalised profiles
normalised_ylim <- c(
  0,
  max(normalised_profiles[visualisation_indices, ]) * 1.05
)

# ------------------------------------------------------------
# C. Visualise absolute consumption profiles
# ------------------------------------------------------------
# Open the graphical output file
png(
  file.path(
    functional_figures_dir,
    "individual_absolute_profiles.png"
  ),
  width = 2200,
  height = 1600,
  res = 180
)

# Set a two-by-two graphical layout
par(mfrow = c(2, 2))

# Plot individual curves for each design cell
for (cell in design_cells) {
  
  # Identify selected observations in the design cell
  cell_indices <- visualisation_indices[
    functional_metadata$design_cell[
      visualisation_indices
    ] == cell
  ]
  
  # Identify the corresponding tariff group
  tariff <- as.character(
    functional_metadata$stdorToU[cell_indices[1]]
  )
  
  # Define transparent curve colours
  curve_colour <- adjustcolor(
    tariff_colours[tariff],
    alpha.f = 0.30
  )
  
  # Plot the selected absolute consumption curves
  matplot(
    time_grid,
    t(absolute_profiles[cell_indices, , drop = FALSE]),
    type = "l",
    lty = 1,
    lwd = 1,
    col = curve_colour,
    ylim = absolute_ylim,
    xaxt = "n",
    main = cell,
    xlab = "Time of day",
    ylab = "Consumption (kWh per half-hour)"
  )
  
  # Add nominal time labels
  axis(
    1,
    at = time_ticks,
    labels = time_labels,
    cex.axis = 0.8
  )
}

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# D. Visualise normalised consumption profiles
# ------------------------------------------------------------
# Open the graphical output file
png(
  file.path(
    functional_figures_dir,
    "individual_normalised_profiles.png"
  ),
  width = 2200,
  height = 1600,
  res = 180
)

# Set a two-by-two graphical layout
par(mfrow = c(2, 2))

# Plot individual normalised curves for each design cell
for (cell in design_cells) {
  
  # Identify selected observations in the design cell
  cell_indices <- visualisation_indices[
    functional_metadata$design_cell[
      visualisation_indices
    ] == cell
  ]
  
  # Identify the corresponding tariff group
  tariff <- as.character(
    functional_metadata$stdorToU[cell_indices[1]]
  )
  
  # Define transparent curve colours
  curve_colour <- adjustcolor(
    tariff_colours[tariff],
    alpha.f = 0.30
  )
  
  # Plot the selected normalised consumption curves
  matplot(
    time_grid,
    t(normalised_profiles[cell_indices, , drop = FALSE]),
    type = "l",
    lty = 1,
    lwd = 1,
    col = curve_colour,
    ylim = normalised_ylim,
    xaxt = "n",
    main = cell,
    xlab = "Time of day",
    ylab = "Share of daily consumption (%)"
  )
  
  # Add nominal time labels
  axis(
    1,
    at = time_ticks,
    labels = time_labels,
    cex.axis = 0.8
  )
  
  # Add a reference line for uniform consumption
  abline(
    h = 100 / length(time_grid),
    lty = 2,
    col = "grey40"
  )
}

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# E. Validate graphical outputs
# ------------------------------------------------------------
# Identify the generated graphical files
functional_visualisation_files <- file.path(
  functional_figures_dir,
  c(
    "individual_absolute_profiles.png",
    "individual_normalised_profiles.png"
  )
)

# Verify that both graphical files exist
stopifnot(
  all(file.exists(functional_visualisation_files))
)

# Display the generated graphical files
print(
  file.info(
    functional_visualisation_files
  )[, "size", drop = FALSE]
)

# Findings:
# Individual functional profiles reveal substantial
# heterogeneity in both consumption magnitude
# and temporal shape.
#
# Most households exhibit relatively low night-time
# consumption and a more pronounced evening peak.
# Morning peaks are also visible in several profiles.
#
# Within the visualisation sample, Standard
# households exhibit more pronounced extreme
# absolute consumption values in both years.
#
# Some unusual night-time peaks persist after
# normalisation, suggesting the presence of
# potential shape outliers.
#
# Normalised profiles exhibit broadly similar
# daily consumption patterns across design cells,
# although individual heterogeneity remains.
#
# These observations motivate the subsequent use
# of functional depth, functional boxplots and
# shape outlier detection methods.
#
# The graphical subsample provides preliminary
# descriptive evidence and does not establish
# a tariff-induced change in consumption behaviour.

# ============================================================
# 2. FUNCTIONAL DESCRIPTIVE STATISTICS
# ============================================================
# Objective:
# Describe the central tendency, variability and
# temporal dependence of functional profiles.

# ============================================================
# 2.1 FUNCTIONAL MEAN
# ============================================================
# Objective:
# Compare mean absolute and normalised consumption
# profiles across tariff groups and years.
#
# Explore temporal changes in consumption and
# identify differences in daily consumption patterns.

# ------------------------------------------------------------
# A. Calculate mean functional profiles
# ------------------------------------------------------------
# Identify households with valid shape profiles in both years
paired_shape_indices <- which(
  functional_metadata$LCLid %in% valid_paired_ids
)

# Calculate absolute mean curves by design cell
absolute_mean_profiles <- t(
  vapply(
    design_cells,
    function(cell) {
      colMeans(
        absolute_profiles[
          functional_metadata$design_cell == cell,
          ,
          drop = FALSE
        ]
      )
    },
    FUN.VALUE = numeric(length(time_grid))
  )
)

# Calculate normalised mean curves using paired households
normalised_mean_profiles <- t(
  vapply(
    design_cells,
    function(cell) {
      
      # Identify eligible observations in the design cell
      idx <- paired_shape_indices[
        functional_metadata$design_cell[
          paired_shape_indices
        ] == cell
      ]
      
      # Calculate the mean normalised profile
      colMeans(
        normalised_profiles[idx, , drop = FALSE]
      )
    },
    FUN.VALUE = numeric(length(time_grid))
  )
)

# Assign matrix row and column names
rownames(absolute_mean_profiles) <- design_cells
rownames(normalised_mean_profiles) <- design_cells

colnames(absolute_mean_profiles) <- hh_columns
colnames(normalised_mean_profiles) <- hh_columns

# Inspect the dimensions of the mean profile matrices
print(dim(absolute_mean_profiles))
print(dim(normalised_mean_profiles))

# Inspect the first eight time points
print(round(absolute_mean_profiles[, 1:8], 4))
print(round(normalised_mean_profiles[, 1:8], 4))

# Verify the normalised mean profiles
stopifnot(
  all(
    abs(rowSums(normalised_mean_profiles) - 100) < 1e-6
  )
)

# ------------------------------------------------------------
# B. Calculate functional changes between years
# ------------------------------------------------------------
# Calculate absolute functional changes
absolute_mean_changes <- rbind(
  Std = absolute_mean_profiles["Std_2013", ] -
    absolute_mean_profiles["Std_2012", ],
  
  ToU = absolute_mean_profiles["ToU_2013", ] -
    absolute_mean_profiles["ToU_2012", ]
)

# Calculate normalised functional changes
normalised_mean_changes <- rbind(
  Std = normalised_mean_profiles["Std_2013", ] -
    normalised_mean_profiles["Std_2012", ],
  
  ToU = normalised_mean_profiles["ToU_2013", ] -
    normalised_mean_profiles["ToU_2012", ]
)

# Calculate differences in absolute functional changes
absolute_change_difference <-
  absolute_mean_changes["ToU", ] -
  absolute_mean_changes["Std", ]

# Calculate differences in normalised functional changes
normalised_change_difference <-
  normalised_mean_changes["ToU", ] -
  normalised_mean_changes["Std", ]

# Verify that normalised changes sum to zero
stopifnot(
  all(abs(rowSums(normalised_mean_changes)) < 1e-6),
  abs(sum(normalised_change_difference)) < 1e-6
)

# ------------------------------------------------------------
# C. Summarise functional mean characteristics
# ------------------------------------------------------------
# Construct a summary of the absolute mean curves
functional_mean_summary <- data.frame(
  Design_cell = design_cells,
  
  Households = as.integer(
    table(
      factor(
        functional_metadata$design_cell,
        levels = design_cells
      )
    )
  ),
  
  Shape_households = as.integer(
    table(
      factor(
        functional_metadata$design_cell[
          paired_shape_indices
        ],
        levels = design_cells
      )
    )
  ),
  
  Mean_daily_consumption =
    rowSums(absolute_mean_profiles),
  
  Maximum_mean_consumption =
    apply(absolute_mean_profiles, 1, max),
  
  Peak_time =
    time_grid[
      max.col(
        absolute_mean_profiles,
        ties.method = "first"
      )
    ],
  
  Maximum_mean_share =
    apply(normalised_mean_profiles, 1, max),
  
  Shape_peak_time =
    time_grid[
      max.col(
        normalised_mean_profiles,
        ties.method = "first"
      )
    ]
)

# Display the functional mean summary
print(functional_mean_summary)

# Summarise the overall changes in daily consumption
functional_change_summary <- data.frame(
  Tariff_group = c("Std", "ToU"),
  
  Mean_daily_change =
    rowSums(absolute_mean_changes),
  
  Maximum_interval_reduction =
    apply(absolute_mean_changes, 1, min),
  
  Maximum_reduction_time =
    time_grid[
      max.col(
        -absolute_mean_changes,
        ties.method = "first"
      )
    ],
  
  Maximum_interval_increase =
    apply(absolute_mean_changes, 1, max),
  
  Maximum_increase_time =
    time_grid[
      max.col(
        absolute_mean_changes,
        ties.method = "first"
      )
    ]
)

# Display the functional change summary
print(functional_change_summary)

# Display the overall difference in consumption changes
print(sum(absolute_change_difference))

# Identify the largest negative functional contrast
print(
  data.frame(
    Time = time_grid[
      which.min(absolute_change_difference)
    ],
    Difference = min(absolute_change_difference)
  )
)

# Identify the largest positive functional contrast
print(
  data.frame(
    Time = time_grid[
      which.max(absolute_change_difference)
    ],
    Difference = max(absolute_change_difference)
  )
)

# Rename the maximum change indicators
names(functional_change_summary)[
  names(functional_change_summary) ==
    "Maximum_interval_increase"
] <- "Maximum_interval_change"

names(functional_change_summary)[
  names(functional_change_summary) ==
    "Maximum_increase_time"
] <- "Maximum_change_time"

# ------------------------------------------------------------
# D. Visualise mean functional profiles
# ------------------------------------------------------------
# Define line types for baseline and intervention years
design_line_types <- c(2, 1, 2, 1)

# Open the graphical output file
png(
  file.path(
    functional_figures_dir,
    "mean_functional_profiles.png"
  ),
  width = 2200,
  height = 1000,
  res = 180
)

# Set a two-panel graphical layout
par(mfrow = c(1, 2))

# Plot absolute mean functional profiles
matplot(
  time_grid,
  t(absolute_mean_profiles),
  type = "l",
  lty = design_line_types,
  lwd = 2.5,
  col = design_colours,
  ylim = c(0, max(absolute_mean_profiles) * 1.05),
  xaxt = "n",
  main = "Absolute mean profiles",
  xlab = "Time of day",
  ylab = "Consumption (kWh per half-hour)"
)

# Add nominal time labels
axis(1, at = time_ticks, labels = time_labels,
     cex.axis = 0.8)

# Add the design cell legend
legend(
  "topleft",
  legend = design_cells,
  col = design_colours,
  lty = design_line_types,
  lwd = 2.5,
  bty = "n",
  cex = 0.8
)

# Plot normalised mean functional profiles
matplot(
  time_grid,
  t(normalised_mean_profiles),
  type = "l",
  lty = design_line_types,
  lwd = 2.5,
  col = design_colours,
  ylim = c(0, max(normalised_mean_profiles) * 1.05),
  xaxt = "n",
  main = "Normalised mean profiles",
  xlab = "Time of day",
  ylab = "Share of daily consumption (%)"
)

# Add nominal time labels
axis(1, at = time_ticks, labels = time_labels,
     cex.axis = 0.8)

# Add the uniform consumption reference line
abline(h = 100 / 48, lty = 3, col = "grey40")

# Add the design cell legend
legend(
  "topleft",
  legend = design_cells,
  col = design_colours,
  lty = design_line_types,
  lwd = 2.5,
  bty = "n",
  cex = 0.8
)

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# E. Visualise mean functional changes
# ------------------------------------------------------------
# Open the graphical output file
png(
  file.path(
    functional_figures_dir,
    "mean_functional_changes.png"
  ),
  width = 2200,
  height = 1000,
  res = 180
)

# Set a two-panel graphical layout
par(mfrow = c(1, 2))

# Plot absolute functional changes
matplot(
  time_grid,
  t(absolute_mean_changes),
  type = "l",
  lty = 1,
  lwd = 2.5,
  col = tariff_colours,
  ylim = range(c(0, absolute_mean_changes)),
  xaxt = "n",
  main = "Absolute changes: 2013 - 2012",
  xlab = "Time of day",
  ylab = "Change in consumption (kWh)"
)

# Add nominal time labels and the zero reference line
axis(1, at = time_ticks, labels = time_labels,
     cex.axis = 0.8)

abline(h = 0, lty = 2, col = "grey40")

# Add the tariff group legend
legend(
  "bottomleft",
  legend = names(tariff_colours),
  col = tariff_colours,
  lty = 1,
  lwd = 2.5,
  bty = "n"
)

# Plot normalised functional changes
matplot(
  time_grid,
  t(normalised_mean_changes),
  type = "l",
  lty = 1,
  lwd = 2.5,
  col = tariff_colours,
  ylim = range(c(0, normalised_mean_changes)),
  xaxt = "n",
  main = "Normalised changes: 2013 - 2012",
  xlab = "Time of day",
  ylab = "Change in consumption share (pp)"
)

# Add nominal time labels and the zero reference line
axis(1, at = time_ticks, labels = time_labels,
     cex.axis = 0.8)

abline(h = 0, lty = 2, col = "grey40")

# Add the tariff group legend
legend(
  "bottomleft",
  legend = names(tariff_colours),
  col = tariff_colours,
  lty = 1,
  lwd = 2.5,
  bty = "n"
)

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# F. Visualise differences in functional changes
# ------------------------------------------------------------
# Open the graphical output file
png(
  file.path(
    functional_figures_dir,
    "difference_in_functional_changes.png"
  ),
  width = 2200,
  height = 1000,
  res = 180
)

# Set a two-panel graphical layout
par(mfrow = c(1, 2))

# Plot the absolute difference in functional changes
plot(
  time_grid,
  absolute_change_difference,
  type = "l",
  lwd = 2.5,
  col = tariff_colours["ToU"],
  ylim = range(c(0, absolute_change_difference)),
  xaxt = "n",
  main = "Absolute difference in changes",
  xlab = "Time of day",
  ylab = "ToU - Std change (kWh)"
)

# Add nominal time labels and the zero reference line
axis(1, at = time_ticks, labels = time_labels,
     cex.axis = 0.8)

abline(h = 0, lty = 2, col = "grey40")

# Plot the normalised difference in functional changes
plot(
  time_grid,
  normalised_change_difference,
  type = "l",
  lwd = 2.5,
  col = tariff_colours["ToU"],
  ylim = range(c(0, normalised_change_difference)),
  xaxt = "n",
  main = "Normalised difference in changes",
  xlab = "Time of day",
  ylab = "ToU - Std change (pp)"
)

# Add nominal time labels and the zero reference line
axis(1, at = time_ticks, labels = time_labels,
     cex.axis = 0.8)

abline(h = 0, lty = 2, col = "grey40")

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# G. Save functional mean results
# ------------------------------------------------------------
# Construct a time-specific summary of functional changes
functional_interval_summary <- data.frame(
  Time = time_grid,
  Std_absolute_change = absolute_mean_changes["Std", ],
  ToU_absolute_change = absolute_mean_changes["ToU", ],
  Absolute_difference = absolute_change_difference,
  Std_shape_change = normalised_mean_changes["Std", ],
  ToU_shape_change = normalised_mean_changes["ToU", ],
  Shape_difference = normalised_change_difference
)

# Save the functional mean summary
write.csv(
  functional_mean_summary,
  file.path(
    functional_tables_dir,
    "functional_mean_summary.csv"
  ),
  row.names = FALSE
)

# Save the functional change summary
write.csv(
  functional_change_summary,
  file.path(
    functional_tables_dir,
    "functional_change_summary.csv"
  ),
  row.names = FALSE
)

# Save the interval-specific functional results
write.csv(
  functional_interval_summary,
  file.path(
    functional_tables_dir,
    "functional_interval_summary.csv"
  ),
  row.names = FALSE
)

# Confirm successful functional mean analysis
message("Functional mean analysis completed successfully.")

# Findings:
# All four absolute mean profiles exhibit a similar
# daily consumption pattern, characterised by low
# night-time consumption, a morning increase and
# a pronounced evening peak at nominal 19:00.
#
# Differences between tariff groups are already
# present in 2012, before the introduction of
# the dynamic tariff.
#
# ToU households exhibit a more pronounced
# reduction in mean daily consumption and
# evening peak intensity between 2012 and 2013.
#
# The normalised mean profiles are highly similar
# across design cells, suggesting that differences
# in consumption magnitude are more pronounced
# than differences in average temporal shape.
#
# Mean absolute consumption decreases across all
# 48 intervals for ToU households, with the largest
# reduction occurring at nominal 18:00.
#
# The overall difference in mean daily changes
# is -0.3153 kWh, consistently with the results
# obtained in the classical EDA.
#
# Absolute functional contrasts are predominantly
# negative during daytime and evening hours,
# indicating a greater consumption reduction
# among ToU households during these periods.
#
# Normalised functional contrasts suggest a
# relative redistribution of consumption towards
# night-time and early morning intervals.
#
# However, increases in relative consumption
# shares do not necessarily imply increases in
# absolute consumption or actual load shifting.
#
# The pronounced negative contrast observed at
# the nominal midnight interval is mainly driven
# by increased consumption among Standard
# households and requires further investigation.
#
# These findings suggest that overall consumption
# reduction is more evident than changes in
# average daily consumption shape.
#
# The results remain descriptive and do not
# establish a causal effect of the dynamic tariff.

# ============================================================
# 2.2 FUNCTIONAL VARIANCE AND COVARIANCE
# ============================================================
# Objective:
# Investigate between-household variability and
# temporal covariance across consumption profiles.
#
# Compare absolute and normalised functional
# variability across tariff groups and years.

# ------------------------------------------------------------
# A. Calculate functional covariance matrices
# ------------------------------------------------------------
# Calculate absolute covariance matrices by design cell
absolute_covariance <- lapply(
  design_cells,
  function(cell) {
    cov(
      absolute_profiles[
        functional_metadata$design_cell == cell,
        ,
        drop = FALSE
      ]
    )
  }
)

# Assign design cell names
names(absolute_covariance) <- design_cells

# Calculate normalised covariance matrices
normalised_covariance <- lapply(
  design_cells,
  function(cell) {
    
    # Identify eligible paired shape observations
    idx <- paired_shape_indices[
      functional_metadata$design_cell[
        paired_shape_indices
      ] == cell
    ]
    
    # Calculate the covariance matrix
    cov(normalised_profiles[idx, , drop = FALSE])
  }
)

# Assign design cell names
names(normalised_covariance) <- design_cells

# Inspect covariance matrix dimensions
print(lapply(absolute_covariance, dim))
print(lapply(normalised_covariance, dim))

# ------------------------------------------------------------
# B. Extract functional variance curves
# ------------------------------------------------------------
# Extract the diagonal of each absolute covariance matrix
absolute_variance <- t(
  vapply(
    absolute_covariance,
    diag,
    FUN.VALUE = numeric(length(time_grid))
  )
)

# Extract the diagonal of each normalised covariance matrix
normalised_variance <- t(
  vapply(
    normalised_covariance,
    diag,
    FUN.VALUE = numeric(length(time_grid))
  )
)

# Assign half-hourly column names
colnames(absolute_variance) <- hh_columns
colnames(normalised_variance) <- hh_columns

# Inspect the first eight functional variance values
print(round(absolute_variance[, 1:8], 5))
print(round(normalised_variance[, 1:8], 5))

# Verify that all variance values are non-negative
stopifnot(
  all(absolute_variance >= 0),
  all(normalised_variance >= 0)
)

# Verify covariance matrix symmetry
stopifnot(
  all(vapply(
    absolute_covariance,
    isSymmetric,
    FUN.VALUE = logical(1)
  )),
  all(vapply(
    normalised_covariance,
    isSymmetric,
    FUN.VALUE = logical(1)
  ))
)

# Verify the constant-sum constraint of normalised profiles
stopifnot(
  all(vapply(
    normalised_covariance,
    function(x) {
      max(abs(rowSums(x))) < 1e-6
    },
    FUN.VALUE = logical(1)
  ))
)

# ------------------------------------------------------------
# C. Summarise functional variability
# ------------------------------------------------------------
# Construct a functional variance summary
functional_variance_summary <- data.frame(
  Design_cell = design_cells,
  
  Mean_absolute_variance =
    rowMeans(absolute_variance),
  
  Maximum_absolute_variance =
    apply(absolute_variance, 1, max),
  
  Absolute_maximum_variance_time =
    time_grid[
      max.col(
        absolute_variance,
        ties.method = "first"
      )
    ],
  
  Mean_normalised_variance =
    rowMeans(normalised_variance),
  
  Maximum_normalised_variance =
    apply(normalised_variance, 1, max),
  
  Normalised_maximum_variance_time =
    time_grid[
      max.col(
        normalised_variance,
        ties.method = "first"
      )
    ]
)

# Display the functional variance summary
print(functional_variance_summary)

# Calculate percentage changes in average absolute variance
absolute_variance_changes <- c(
  Std = 100 * (
    mean(absolute_variance["Std_2013", ]) /
      mean(absolute_variance["Std_2012", ]) - 1
  ),
  
  ToU = 100 * (
    mean(absolute_variance["ToU_2013", ]) /
      mean(absolute_variance["ToU_2012", ]) - 1
  )
)

# Calculate percentage changes in average shape variance
normalised_variance_changes <- c(
  Std = 100 * (
    mean(normalised_variance["Std_2013", ]) /
      mean(normalised_variance["Std_2012", ]) - 1
  ),
  
  ToU = 100 * (
    mean(normalised_variance["ToU_2013", ]) /
      mean(normalised_variance["ToU_2012", ]) - 1
  )
)

# Combine the functional variance changes
functional_variance_change_summary <- data.frame(
  Tariff_group = names(tariff_colours),
  Absolute_variance_change_pct =
    absolute_variance_changes,
  Normalised_variance_change_pct =
    normalised_variance_changes
)

# Display the changes in functional variability
print(functional_variance_change_summary)

# ------------------------------------------------------------
# D. Visualise functional variance curves
# ------------------------------------------------------------
# Open the graphical output file
png(
  file.path(
    functional_figures_dir,
    "functional_variance_curves.png"
  ),
  width = 2200,
  height = 1000,
  res = 180
)

# Set a two-panel graphical layout
par(mfrow = c(1, 2))

# Plot absolute functional variance
matplot(
  time_grid,
  t(absolute_variance),
  type = "l",
  lty = design_line_types,
  lwd = 2.5,
  col = design_colours,
  ylim = c(0, max(absolute_variance) * 1.05),
  xaxt = "n",
  main = "Absolute functional variance",
  xlab = "Time of day",
  ylab = expression(Variance~(kWh^2))
)

# Add nominal time labels
axis(
  1, at = time_ticks, labels = time_labels,
  cex.axis = 0.8
)

# Add the design cell legend
legend(
  "topright",
  legend = design_cells,
  col = design_colours,
  lty = design_line_types,
  lwd = 2.5,
  bty = "n",
  cex = 0.8
)

# Plot normalised functional variance
matplot(
  time_grid,
  t(normalised_variance),
  type = "l",
  lty = design_line_types,
  lwd = 2.5,
  col = design_colours,
  ylim = c(0, max(normalised_variance) * 1.05),
  xaxt = "n",
  main = "Normalised functional variance",
  xlab = "Time of day",
  ylab = expression(Variance~(pp^2))
)

# Add nominal time labels
axis(
  1, at = time_ticks, labels = time_labels,
  cex.axis = 0.8
)

# Add the design cell legend
legend(
  "topright",
  legend = design_cells,
  col = design_colours,
  lty = design_line_types,
  lwd = 2.5,
  bty = "n",
  cex = 0.8
)

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# E. Define covariance heatmap settings
# ------------------------------------------------------------
# Define a diverging covariance colour palette
covariance_colours <- colorRampPalette(
  c("#E78AAE", "white", "#7952B3")
)(101)

# Define common symmetric scales across design cells
absolute_covariance_limit <- max(
  abs(unlist(absolute_covariance))
)

normalised_covariance_limit <- max(
  abs(unlist(normalised_covariance))
)

# Define a reusable covariance plotting function
plot_functional_covariance <- function(
    covariance_list,
    covariance_limit,
    filename,
    covariance_unit) {
  
  # Open the graphical output file
  png(
    file.path(functional_figures_dir, filename),
    width = 2200,
    height = 1800,
    res = 180
  )
  
  # Define four panels and a shared colour scale
  layout(
    matrix(
      c(1, 2, 5,
        3, 4, 5),
      nrow = 2,
      byrow = TRUE
    ),
    widths = c(1, 1, 0.25)
  )
  
  # Define symmetric covariance limits
  covariance_zlim <- c(
    -covariance_limit,
    covariance_limit
  )
  
  # Plot the covariance matrix of each design cell
  for (cell in design_cells) {
    
    # Define graphical margins
    par(mar = c(4, 4, 3, 1))
    
    # Draw the functional covariance heatmap
    image(
      time_grid,
      time_grid,
      covariance_list[[cell]],
      col = covariance_colours,
      zlim = covariance_zlim,
      axes = FALSE,
      main = cell,
      xlab = "Time t",
      ylab = "Time s",
      asp = 1
    )
    
    # Add nominal time labels
    axis(
      1,
      at = time_ticks,
      labels = time_labels,
      cex.axis = 0.7
    )
    
    axis(
      2,
      at = time_ticks,
      labels = time_labels,
      las = 1,
      cex.axis = 0.7
    )
    
    # Highlight the variance diagonal
    abline(a = 0, b = 1, lty = 2, col = "grey40")
    
    # Add the plot border
    box()
  }
  
  # Prepare the shared colour scale
  par(mar = c(5, 0, 5, 4))
  
  covariance_scale <- seq(
    -covariance_limit,
    covariance_limit,
    length.out = 101
  )
  
  # Draw the shared covariance colour scale
  image(
    x = c(0, 1),
    y = covariance_scale,
    z = matrix(
      rep(covariance_scale, each = 2),
      nrow = 2
    ),
    col = covariance_colours,
    zlim = covariance_zlim,
    axes = FALSE,
    xlab = "",
    ylab = ""
  )
  
  # Add covariance scale labels
  axis(
    4,
    at = seq(
      -covariance_limit,
      covariance_limit,
      length.out = 5
    ),
    las = 1,
    cex.axis = 0.8
  )
  
  # Add the covariance unit
  mtext(covariance_unit, side = 3, line = 1)
  
  # Add the colour scale border
  box()
  
  # Close and save the graphical output
  dev.off()
}

# ------------------------------------------------------------
# F. Visualise functional covariance matrices
# ------------------------------------------------------------
# Plot absolute functional covariance matrices
plot_functional_covariance(
  covariance_list = absolute_covariance,
  covariance_limit = absolute_covariance_limit,
  filename = "absolute_functional_covariance.png",
  covariance_unit = expression(kWh^2)
)

# Plot normalised functional covariance matrices
plot_functional_covariance(
  covariance_list = normalised_covariance,
  covariance_limit = normalised_covariance_limit,
  filename = "normalised_functional_covariance.png",
  covariance_unit = expression(pp^2)
)

# ------------------------------------------------------------
# G. Save functional variability results
# ------------------------------------------------------------
# Save the functional variance summary
write.csv(
  functional_variance_summary,
  file.path(
    functional_tables_dir,
    "functional_variance_summary.csv"
  ),
  row.names = FALSE
)

# Save the functional variance change summary
write.csv(
  functional_variance_change_summary,
  file.path(
    functional_tables_dir,
    "functional_variance_change_summary.csv"
  ),
  row.names = FALSE
)

# Combine the functional variability objects
functional_variability <- list(
  time_grid = time_grid,
  absolute_variance = absolute_variance,
  normalised_variance = normalised_variance,
  absolute_covariance = absolute_covariance,
  normalised_covariance = normalised_covariance,
  variance_summary = functional_variance_summary,
  variance_change_summary =
    functional_variance_change_summary
)

# Save the functional variability objects
saveRDS(
  functional_variability,
  file.path(cleaned_dir, "functional_variability.rds")
)

# Confirm successful functional variability analysis
message("Functional variability analysis completed successfully.")

# Findings:
# Standard households exhibit greater absolute
# functional variability than ToU households
# in both years.
#
# Absolute variability is particularly pronounced
# during evening hours, when consumption levels
# are generally higher.
#
# Average absolute functional variance decreases
# by 1.93% for Standard households and by 16.42%
# for ToU households between 2012 and 2013.
#
# Average normalised functional variance increases
# by 5.11% for Standard households and decreases
# by 1.91% for ToU households.
#
# Changes in absolute variability are more
# pronounced than changes in shape variability
# among ToU households.
#
# Absolute covariance matrices exhibit predominantly
# positive associations across daily intervals.
#
# After normalisation, positive covariances become
# more concentrated around the diagonal, while
# some negative associations emerge.
#
# Negative normalised covariances may partly
# reflect the constant-sum constraint rather
# than actual load shifting.
#
# Pronounced variance peaks around midnight and
# isolated peaks around late morning motivate
# further investigation of atypical profiles.
#
# Variance and covariance estimates are sensitive
# to extreme observations and consumption levels.
#
# These findings remain descriptive and do not
# establish a causal effect of the dynamic tariff.

# ============================================================
# 2.3 SOCIOECONOMIC FUNCTIONAL COMPARISON
# ============================================================
# Objective:
# Investigate socioeconomic heterogeneity in
# functional consumption profiles and changes.
#
# Compare absolute and normalised consumption
# patterns across the three ACORN categories.

# ------------------------------------------------------------
# A. Calculate functional means by ACORN category
# ------------------------------------------------------------
# Calculate absolute mean profiles within each ACORN group
acorn_absolute_means <- lapply(
  valid_acorn_groups,
  function(group) {
    
    # Calculate mean curves for the four design cells
    result <- t(
      vapply(
        design_cells,
        function(cell) {
          
          # Identify observations in the ACORN-design cell
          idx <- which(
            functional_metadata$Acorn_grouped == group &
              functional_metadata$design_cell == cell
          )
          
          # Calculate the absolute mean profile
          colMeans(
            absolute_profiles[idx, , drop = FALSE]
          )
        },
        FUN.VALUE = numeric(length(time_grid))
      )
    )
    
    # Assign matrix names
    rownames(result) <- design_cells
    colnames(result) <- hh_columns
    
    result
  }
)

# Assign ACORN category names
names(acorn_absolute_means) <- valid_acorn_groups

# Calculate normalised mean profiles within each ACORN group
acorn_normalised_means <- lapply(
  valid_acorn_groups,
  function(group) {
    
    # Calculate mean curves for the four design cells
    result <- t(
      vapply(
        design_cells,
        function(cell) {
          
          # Identify eligible paired shape observations
          idx <- paired_shape_indices[
            functional_metadata$Acorn_grouped[
              paired_shape_indices
            ] == group &
              functional_metadata$design_cell[
                paired_shape_indices
              ] == cell
          ]
          
          # Calculate the normalised mean profile
          colMeans(
            normalised_profiles[idx, , drop = FALSE]
          )
        },
        FUN.VALUE = numeric(length(time_grid))
      )
    )
    
    # Assign matrix names
    rownames(result) <- design_cells
    colnames(result) <- hh_columns
    
    result
  }
)

# Assign ACORN category names
names(acorn_normalised_means) <- valid_acorn_groups

# Inspect the dimensions of the functional mean matrices
print(lapply(acorn_absolute_means, dim))
print(lapply(acorn_normalised_means, dim))

# Verify the integrity of the functional means
stopifnot(
  all(is.finite(unlist(acorn_absolute_means))),
  all(is.finite(unlist(acorn_normalised_means))),
  all(vapply(
    acorn_normalised_means,
    function(x) {
      all(abs(rowSums(x) - 100) < 1e-6)
    },
    FUN.VALUE = logical(1)
  ))
)

# ------------------------------------------------------------
# B. Calculate socioeconomic functional contrasts
# ------------------------------------------------------------
# Define a function for differences in functional changes
calculate_functional_contrast <- function(x) {
  
  # Calculate the Standard functional change
  std_change <- x["Std_2013", ] - x["Std_2012", ]
  
  # Calculate the ToU functional change
  tou_change <- x["ToU_2013", ] - x["ToU_2012", ]
  
  # Return the difference between functional changes
  tou_change - std_change
}

# Calculate absolute functional contrasts by ACORN
acorn_absolute_contrasts <- t(
  vapply(
    acorn_absolute_means,
    calculate_functional_contrast,
    FUN.VALUE = numeric(length(time_grid))
  )
)

# Calculate normalised functional contrasts by ACORN
acorn_normalised_contrasts <- t(
  vapply(
    acorn_normalised_means,
    calculate_functional_contrast,
    FUN.VALUE = numeric(length(time_grid))
  )
)

# Assign half-hourly column names
colnames(acorn_absolute_contrasts) <- hh_columns
colnames(acorn_normalised_contrasts) <- hh_columns

# Verify the constant-sum constraint
stopifnot(
  all(abs(rowSums(acorn_normalised_contrasts)) < 1e-6)
)

# Inspect the overall absolute functional contrasts
print(rowSums(acorn_absolute_contrasts))

# ------------------------------------------------------------
# C. Summarise socioeconomic functional differences
# ------------------------------------------------------------
# Construct a summary of the ACORN mean profiles
acorn_functional_mean_summary <- do.call(
  rbind,
  lapply(
    valid_acorn_groups,
    function(group) {
      
      # Extract the corresponding mean profile matrices
      abs_mean <- acorn_absolute_means[[group]]
      norm_mean <- acorn_normalised_means[[group]]
      
      # Construct the group-specific summary
      data.frame(
        ACORN_group = group,
        Design_cell = design_cells,
        
        Households = as.integer(
          table(
            factor(
              functional_metadata$design_cell[
                functional_metadata$Acorn_grouped == group
              ],
              levels = design_cells
            )
          )
        ),
        
        Shape_households = as.integer(
          table(
            factor(
              functional_metadata$design_cell[
                paired_shape_indices[
                  functional_metadata$Acorn_grouped[
                    paired_shape_indices
                  ] == group
                ]
              ],
              levels = design_cells
            )
          )
        ),
        
        Mean_daily_consumption = rowSums(abs_mean),
        
        Maximum_mean_consumption =
          apply(abs_mean, 1, max),
        
        Peak_time = time_grid[
          max.col(abs_mean, ties.method = "first")
        ],
        
        Maximum_mean_share =
          apply(norm_mean, 1, max),
        
        Shape_peak_time = time_grid[
          max.col(norm_mean, ties.method = "first")
        ]
      )
    }
  )
)

# Reset summary row names
rownames(acorn_functional_mean_summary) <- NULL

# Display the socioeconomic functional mean summary
print(acorn_functional_mean_summary)

# Construct a summary of the functional contrasts
acorn_functional_contrast_summary <- data.frame(
  ACORN_group = valid_acorn_groups,
  
  Difference_in_daily_changes =
    rowSums(acorn_absolute_contrasts),
  
  Minimum_absolute_contrast =
    apply(acorn_absolute_contrasts, 1, min),
  
  Minimum_absolute_contrast_time =
    time_grid[
      max.col(
        -acorn_absolute_contrasts,
        ties.method = "first"
      )
    ],
  
  Maximum_absolute_contrast =
    apply(acorn_absolute_contrasts, 1, max),
  
  Maximum_absolute_contrast_time =
    time_grid[
      max.col(
        acorn_absolute_contrasts,
        ties.method = "first"
      )
    ],
  
  Minimum_shape_contrast =
    apply(acorn_normalised_contrasts, 1, min),
  
  Minimum_shape_contrast_time =
    time_grid[
      max.col(
        -acorn_normalised_contrasts,
        ties.method = "first"
      )
    ],
  
  Maximum_shape_contrast =
    apply(acorn_normalised_contrasts, 1, max),
  
  Maximum_shape_contrast_time =
    time_grid[
      max.col(
        acorn_normalised_contrasts,
        ties.method = "first"
      )
    ]
)

# Display the socioeconomic functional contrast summary
print(acorn_functional_contrast_summary)

# ------------------------------------------------------------
# D. Visualise absolute mean profiles by ACORN
# ------------------------------------------------------------
# Define a common vertical scale across ACORN categories
acorn_absolute_ylim <- c(
  0,
  max(unlist(acorn_absolute_means)) * 1.05
)

# Open the graphical output file
png(
  file.path(
    functional_figures_dir,
    "acorn_absolute_mean_profiles.png"
  ),
  width = 3000,
  height = 1100,
  res = 180
)

# Set a three-panel graphical layout
par(mfrow = c(1, 3))

# Plot the absolute mean profiles for each ACORN category
for (group in valid_acorn_groups) {
  
  # Draw the four design cell mean profiles
  matplot(
    time_grid,
    t(acorn_absolute_means[[group]]),
    type = "l",
    lty = design_line_types,
    lwd = 2.5,
    col = design_colours,
    ylim = acorn_absolute_ylim,
    xaxt = "n",
    main = group,
    xlab = "Time of day",
    ylab = "Consumption (kWh per half-hour)"
  )
  
  # Add nominal time labels
  axis(
    1,
    at = time_ticks,
    labels = time_labels,
    cex.axis = 0.8
  )
  
  # Add the design cell legend
  legend(
    "topleft",
    legend = design_cells,
    col = design_colours,
    lty = design_line_types,
    lwd = 2.5,
    bty = "n",
    cex = 0.8
  )
}

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# E. Visualise normalised mean profiles by ACORN
# ------------------------------------------------------------
# Define a common vertical scale across ACORN categories
acorn_normalised_ylim <- c(
  0,
  max(unlist(acorn_normalised_means)) * 1.05
)

# Open the graphical output file
png(
  file.path(
    functional_figures_dir,
    "acorn_normalised_mean_profiles.png"
  ),
  width = 3000,
  height = 1100,
  res = 180
)

# Set a three-panel graphical layout
par(mfrow = c(1, 3))

# Plot the normalised mean profiles for each ACORN category
for (group in valid_acorn_groups) {
  
  # Draw the four design cell mean profiles
  matplot(
    time_grid,
    t(acorn_normalised_means[[group]]),
    type = "l",
    lty = design_line_types,
    lwd = 2.5,
    col = design_colours,
    ylim = acorn_normalised_ylim,
    xaxt = "n",
    main = group,
    xlab = "Time of day",
    ylab = "Share of daily consumption (%)"
  )
  
  # Add nominal time labels
  axis(
    1,
    at = time_ticks,
    labels = time_labels,
    cex.axis = 0.8
  )
  
  # Add the uniform consumption reference line
  abline(h = 100 / 48, lty = 3, col = "grey40")
  
  # Add the design cell legend
  legend(
    "topleft",
    legend = design_cells,
    col = design_colours,
    lty = design_line_types,
    lwd = 2.5,
    bty = "n",
    cex = 0.8
  )
}

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# F. Visualise socioeconomic functional contrasts
# ------------------------------------------------------------
# Define distinct colours for socioeconomic categories
acorn_colours <- c(
  Affluent = "#7952B3",
  Comfortable = "#E78AAE",
  Adversity = "#27877D"
)

# Open the graphical output file
png(
  file.path(
    functional_figures_dir,
    "acorn_functional_contrasts.png"
  ),
  width = 2200,
  height = 1000,
  res = 180
)

# Set a two-panel graphical layout
par(mfrow = c(1, 2))

# Plot absolute functional contrasts
matplot(
  time_grid,
  t(acorn_absolute_contrasts),
  type = "l",
  lty = 1,
  lwd = 2.5,
  col = acorn_colours[valid_acorn_groups],
  ylim = range(c(0, acorn_absolute_contrasts)),
  xaxt = "n",
  main = "Absolute contrasts by ACORN",
  xlab = "Time of day",
  ylab = "ToU - Std change (kWh)"
)

# Add nominal time labels and the zero reference line
axis(
  1, at = time_ticks, labels = time_labels,
  cex.axis = 0.8
)

abline(h = 0, lty = 2, col = "grey40")

# Add the ACORN legend
legend(
  "topright",
  legend = valid_acorn_groups,
  col = acorn_colours[valid_acorn_groups],
  lty = 1,
  lwd = 2.5,
  bty = "n",
  cex = 0.8
)

# Plot normalised functional contrasts
matplot(
  time_grid,
  t(acorn_normalised_contrasts),
  type = "l",
  lty = 1,
  lwd = 2.5,
  col = acorn_colours[valid_acorn_groups],
  ylim = range(c(0, acorn_normalised_contrasts)),
  xaxt = "n",
  main = "Normalised contrasts by ACORN",
  xlab = "Time of day",
  ylab = "ToU - Std change (pp)"
)

# Add nominal time labels and the zero reference line
axis(
  1, at = time_ticks, labels = time_labels,
  cex.axis = 0.8
)

abline(h = 0, lty = 2, col = "grey40")

# Add the ACORN legend
legend(
  "topright",
  legend = valid_acorn_groups,
  col = acorn_colours[valid_acorn_groups],
  lty = 1,
  lwd = 2.5,
  bty = "n",
  cex = 0.8
)

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# G. Save socioeconomic functional results
# ------------------------------------------------------------
# Construct an interval-specific contrast table
acorn_functional_interval_summary <- do.call(
  rbind,
  lapply(
    valid_acorn_groups,
    function(group) {
      data.frame(
        ACORN_group = group,
        Time = time_grid,
        Absolute_contrast =
          acorn_absolute_contrasts[group, ],
        Normalised_contrast =
          acorn_normalised_contrasts[group, ]
      )
    }
  )
)

# Save the functional mean summary
write.csv(
  acorn_functional_mean_summary,
  file.path(
    functional_tables_dir,
    "acorn_functional_mean_summary.csv"
  ),
  row.names = FALSE
)

# Save the functional contrast summary
write.csv(
  acorn_functional_contrast_summary,
  file.path(
    functional_tables_dir,
    "acorn_functional_contrast_summary.csv"
  ),
  row.names = FALSE
)

# Save the interval-specific functional contrasts
write.csv(
  acorn_functional_interval_summary,
  file.path(
    functional_tables_dir,
    "acorn_functional_interval_summary.csv"
  ),
  row.names = FALSE
)

# Combine socioeconomic functional results
acorn_functional_results <- list(
  time_grid = time_grid,
  absolute_means = acorn_absolute_means,
  normalised_means = acorn_normalised_means,
  absolute_contrasts = acorn_absolute_contrasts,
  normalised_contrasts = acorn_normalised_contrasts,
  mean_summary = acorn_functional_mean_summary,
  contrast_summary = acorn_functional_contrast_summary
)

# Save the socioeconomic functional results
saveRDS(
  acorn_functional_results,
  file.path(cleaned_dir, "acorn_functional_results.rds")
)

# Confirm successful socioeconomic functional analysis
message("Socioeconomic functional analysis completed successfully.")

# Findings:
# Affluent households exhibit the highest absolute
# consumption levels, followed by Comfortable and
# Adversity households, across all four design cells.
#
# Normalised mean profiles are substantially more
# similar across socioeconomic categories, suggesting
# that many differences concern consumption magnitude
# rather than daily consumption shape.
#
# Affluent households exhibit a later normalised
# evening peak at 19:30, compared with 18:30 for
# Comfortable and Adversity households. These nominal
# peak times remain stable across years and tariffs.
#
# All three socioeconomic categories exhibit negative
# differences in daily consumption changes between
# ToU and Standard households.
#
# The differences are -0.3264 kWh/day for Affluent,
# -0.2537 for Comfortable and -0.2973 for Adversity,
# consistently with the Classical EDA results.
#
# Affluent households exhibit a particularly
# pronounced negative contrast during the evening.
# Normalised contrasts suggest modest socioeconomic
# heterogeneity in the redistribution of consumption
# throughout the day.
#
# A pronounced contrast at the first half-hourly
# interval is observed across all ACORN categories
# and requires cautious interpretation.
#
# These findings are descriptive and do not establish
# statistically significant or causal differences
# in tariff responsiveness across ACORN categories.

# ============================================================
# 3. FUNCTIONAL DISTANCES
# ============================================================
# Objective:
# Quantify household-level changes in functional
# consumption profiles between 2012 and 2013.
#
# Distinguish overall consumption changes from
# changes in the temporal distribution of consumption.

# ------------------------------------------------------------
# A. Match household profiles across years
# ------------------------------------------------------------
# Identify baseline functional observations
baseline_indices <- which(
  functional_metadata$year == 2012
)

# Identify intervention-year functional observations
post_indices <- which(
  functional_metadata$year == 2013
)

# Match intervention-year profiles to baseline households
matched_post_indices <- post_indices[
  match(
    functional_metadata$LCLid[baseline_indices],
    functional_metadata$LCLid[post_indices]
  )
]

# Verify the household matching
stopifnot(
  !anyNA(matched_post_indices),
  length(baseline_indices) == nrow(household_final),
  identical(
    functional_metadata$LCLid[baseline_indices],
    functional_metadata$LCLid[matched_post_indices]
  )
)

# ------------------------------------------------------------
# B. Calculate household-level functional changes
# ------------------------------------------------------------
# Calculate absolute changes between paired profiles
absolute_change_profiles <-
  absolute_profiles[matched_post_indices, , drop = FALSE] -
  absolute_profiles[baseline_indices, , drop = FALSE]

# Identify households with valid shape profiles in both years
valid_shape_pairs <-
  functional_metadata$valid_shape_profile[baseline_indices] &
  functional_metadata$valid_shape_profile[matched_post_indices]

# Calculate normalised changes between paired profiles
normalised_change_profiles <-
  normalised_profiles[matched_post_indices, , drop = FALSE] -
  normalised_profiles[baseline_indices, , drop = FALSE]

# Inspect the dimensions of the change matrices
print(dim(absolute_change_profiles))
print(dim(normalised_change_profiles))

# Inspect the number of eligible shape pairs
print(table(valid_shape_pairs))

# Verify the constant-sum constraint for shape changes
stopifnot(
  all(
    abs(
      rowSums(
        normalised_change_profiles[
          valid_shape_pairs, , drop = FALSE
        ]
      )
    ) < 1e-6
  )
)

# ------------------------------------------------------------
# C. Calculate functional L2 distances
# ------------------------------------------------------------
# Define the temporal grid spacing in hours
time_step <- 0.5

# Calculate absolute functional distances
absolute_functional_distance <- sqrt(
  time_step * rowSums(absolute_change_profiles^2)
)

# Initialise normalised functional distances
normalised_functional_distance <- rep(
  NA_real_,
  length(baseline_indices)
)

# Calculate distances for eligible shape pairs
normalised_functional_distance[valid_shape_pairs] <- sqrt(
  time_step * rowSums(
    normalised_change_profiles[
      valid_shape_pairs, , drop = FALSE
    ]^2
  )
)

# Construct the household-level distance dataset
functional_distances <- functional_metadata[
  baseline_indices,
  c("LCLid", "stdorToU", "Acorn_grouped")
]

# Reset row names
rownames(functional_distances) <- NULL

# Attach the absolute functional distances
functional_distances$absolute_distance <-
  absolute_functional_distance

# Attach the normalised functional distances
functional_distances$normalised_distance <-
  normalised_functional_distance

# Attach the signed change in daily consumption
functional_distances$daily_consumption_change <-
  rowSums(absolute_change_profiles)

# Record shape eligibility
functional_distances$valid_shape_pair <-
  valid_shape_pairs

# Inspect the household-level distance dataset
print(head(functional_distances))

# Inspect the absolute distance distribution
summary(functional_distances$absolute_distance)

# Inspect the normalised distance distribution
summary(functional_distances$normalised_distance)

# Verify the distance calculations
stopifnot(
  all(is.finite(absolute_functional_distance)),
  all(absolute_functional_distance >= 0),
  all(is.finite(
    normalised_functional_distance[valid_shape_pairs]
  )),
  all(
    normalised_functional_distance[valid_shape_pairs] >= 0
  ),
  all(is.na(
    normalised_functional_distance[!valid_shape_pairs]
  ))
)

# ------------------------------------------------------------
# D. Summarise functional distances by tariff group
# ------------------------------------------------------------
# Define a descriptive distance summary function
distance_summary <- function(x) {
  
  # Remove undefined distances
  x <- x[is.finite(x)]
  
  # Calculate descriptive statistics
  c(
    N = length(x),
    Mean = mean(x),
    Variance = var(x),
    SD = sd(x),
    Median = median(x),
    Q1 = unname(quantile(x, 0.25)),
    Q3 = unname(quantile(x, 0.75)),
    IQR = IQR(x),
    Min = min(x),
    Max = max(x)
  )
}

# Define the functional distance variables
distance_variables <- c(
  "absolute_distance",
  "normalised_distance"
)

# Calculate descriptive statistics by tariff group
functional_distance_summary <- do.call(
  rbind,
  lapply(
    distance_variables,
    function(variable) {
      do.call(
        rbind,
        lapply(
          names(tariff_colours),
          function(group) {
            
            # Extract group-specific distances
            x <- functional_distances[
              functional_distances$stdorToU == group,
              variable
            ]
            
            # Construct the descriptive summary
            data.frame(
              Distance = variable,
              Tariff_group = group,
              as.list(distance_summary(x))
            )
          }
        )
      )
    }
  )
)

# Reset summary row names
rownames(functional_distance_summary) <- NULL

# Display the tariff-specific distance summary
print(functional_distance_summary)

# ------------------------------------------------------------
# E. Summarise functional distances by ACORN category
# ------------------------------------------------------------
# Calculate distances by tariff and socioeconomic group
acorn_functional_distance_summary <- do.call(
  rbind,
  lapply(
    distance_variables,
    function(variable) {
      do.call(
        rbind,
        lapply(
          valid_acorn_groups,
          function(acorn) {
            do.call(
              rbind,
              lapply(
                names(tariff_colours),
                function(group) {
                  
                  # Extract group-specific distances
                  x <- functional_distances[
                    functional_distances$Acorn_grouped == acorn &
                      functional_distances$stdorToU == group,
                    variable
                  ]
                  
                  # Construct the descriptive summary
                  data.frame(
                    Distance = variable,
                    ACORN_group = acorn,
                    Tariff_group = group,
                    as.list(distance_summary(x))
                  )
                }
              )
            )
          }
        )
      )
    }
  )
)

# Reset summary row names
rownames(acorn_functional_distance_summary) <- NULL

# Display the socioeconomic distance summary
print(acorn_functional_distance_summary)

# ------------------------------------------------------------
# F. Visualise functional distance distributions
# ------------------------------------------------------------
# Open the graphical output file
png(
  file.path(
    functional_figures_dir,
    "functional_distance_distributions.png"
  ),
  width = 2200,
  height = 1800,
  res = 180
)

# Define a four-panel graphical layout
par(mfrow = c(2, 2))

# Define the distance plot titles
distance_titles <- c(
  absolute_distance = "Absolute functional distance",
  normalised_distance = "Normalised functional distance"
)

# Define the distance axis labels
distance_axis_labels <- c(
  absolute_distance = "L2 distance (kWh * sqrt(h))",
  normalised_distance = "L2 distance (pp * sqrt(h))"
)

# Plot full distance distributions
for (variable in distance_variables) {
  
  # Construct the tariff-specific distance boxplots
  boxplot(
    functional_distances[[variable]] ~
      factor(
        functional_distances$stdorToU,
        levels = names(tariff_colours)
      ),
    col = tariff_colours,
    main = distance_titles[variable],
    xlab = "Tariff group",
    ylab = distance_axis_labels[variable],
    outline = TRUE
  )
}

# Plot zoomed distance distributions
for (variable in distance_variables) {
  
  # Define the pooled 95th percentile
  upper_limit <- quantile(
    functional_distances[[variable]],
    0.95,
    na.rm = TRUE
  )
  
  # Display the central part of the distribution
  boxplot(
    functional_distances[[variable]] ~
      factor(
        functional_distances$stdorToU,
        levels = names(tariff_colours)
      ),
    col = tariff_colours,
    main = paste(
      distance_titles[variable],
      "(zoomed)"
    ),
    xlab = "Tariff group",
    ylab = distance_axis_labels[variable],
    ylim = c(0, upper_limit),
    outline = TRUE
  )
}

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# G. Visualise functional distances by ACORN category
# ------------------------------------------------------------
# Open the graphical output file
png(
  file.path(
    functional_figures_dir,
    "acorn_functional_distances.png"
  ),
  width = 3000,
  height = 1800,
  res = 180
)

# Define a six-panel graphical layout
par(mfrow = c(2, 3))

# Plot functional distances by socioeconomic category
for (variable in distance_variables) {
  
  # Define a common vertical scale across ACORN groups
  upper_limit <- quantile(
    functional_distances[[variable]],
    0.95,
    na.rm = TRUE
  )
  
  # Plot each socioeconomic category
  for (acorn in valid_acorn_groups) {
    
    # Extract the socioeconomic subsample
    group_data <- functional_distances[
      functional_distances$Acorn_grouped == acorn,
    ]
    
    # Construct tariff-specific distance boxplots
    boxplot(
      group_data[[variable]] ~
        factor(
          group_data$stdorToU,
          levels = names(tariff_colours)
        ),
      col = tariff_colours,
      main = paste(
        acorn,
        ifelse(
          variable == "absolute_distance",
          "- Absolute",
          "- Normalised"
        )
      ),
      xlab = "Tariff group",
      ylab = distance_axis_labels[variable],
      ylim = c(0, upper_limit),
      outline = TRUE
    )
  }
}

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# H. Save functional distance results
# ------------------------------------------------------------
# Save household-level functional distances
saveRDS(
  functional_distances,
  file.path(
    cleaned_dir,
    "functional_distances.rds"
  )
)

# Combine household-level functional changes
functional_change_data <- list(
  time_grid = time_grid,
  metadata = functional_distances,
  absolute_changes = absolute_change_profiles,
  normalised_changes = normalised_change_profiles
)

# Save the functional change dataset
saveRDS(
  functional_change_data,
  file.path(
    cleaned_dir,
    "functional_change_data.rds"
  )
)

# Save the tariff-specific distance summary
write.csv(
  functional_distance_summary,
  file.path(
    functional_tables_dir,
    "functional_distance_summary.csv"
  ),
  row.names = FALSE
)

# Save the socioeconomic distance summary
write.csv(
  acorn_functional_distance_summary,
  file.path(
    functional_tables_dir,
    "acorn_functional_distance_summary.csv"
  ),
  row.names = FALSE
)

# Confirm successful functional distance analysis
message("Functional distance analysis completed successfully.")

# Findings:
# Absolute functional distances were calculated for
# all 3,930 households, while normalised distances
# were available for 3,929 households.
#
# Both absolute and normalised distances exhibit
# right-skewed distributions, with some households
# experiencing substantial changes in their profiles.
#
# ToU households show slightly lower median distances
# and less variability than Std households, suggesting
# more homogeneous magnitudes of individual changes.
#
# Affluent households exhibit larger absolute
# functional distances, while socioeconomic
# differences become less pronounced after
# normalisation.
#
# Functional distances measure the magnitude of
# individual changes, but not their direction.
# These descriptive results do not establish
# a causal effect of the dynamic tariff.

# ============================================================
# 4. FUNCTIONAL DEPTH MEASURES
# ============================================================

# ============================================================
# 4.1 MODIFIED BAND DEPTH
# ============================================================
# Objective:
# Measure the functional centrality of household
# consumption profiles using Modified Band Depth.
#
# Rank absolute and normalised profiles within each
# tariff-year design cell.

# ------------------------------------------------------------
# A. Define the Modified Band Depth function
# ------------------------------------------------------------
# Calculate empirical MBD on an equally spaced grid
calculate_mbd <- function(profiles) {
  
  # Verify the functional input matrix
  stopifnot(
    is.matrix(profiles),
    nrow(profiles) >= 2,
    all(is.finite(profiles))
  )
  
  # Extract the number of functional observations
  n <- nrow(profiles)
  
  # Calculate the total number of possible bands
  total_bands <- choose(n, 2)
  
  # Calculate pointwise band inclusion proportions
  pointwise_depth <- vapply(
    seq_len(ncol(profiles)),
    function(j) {
      
      # Extract observations at the current time point
      x <- profiles[, j]
      
      # Count observations strictly below each value
      n_below <- rank(
        x,
        ties.method = "min"
      ) - 1
      
      # Count observations strictly above each value
      n_above <- n - rank(
        x,
        ties.method = "max"
      )
      
      # Count bands lying entirely below each value
      bands_below <- choose(n_below, 2)
      
      # Count bands lying entirely above each value
      bands_above <- choose(n_above, 2)
      
      # Calculate the proportion of containing bands
      1 - (bands_below + bands_above) / total_bands
    },
    FUN.VALUE = numeric(n)
  )
  
  # Average pointwise depths over the functional grid
  rowMeans(pointwise_depth)
}

# ------------------------------------------------------------
# B. Validate the MBD implementation
# ------------------------------------------------------------
# Construct a simple functional example
test_profiles <- rbind(
  c(1, 1, 1),
  c(2, 2, 2),
  c(3, 3, 3)
)

# Calculate depths for the example curves
test_depths <- calculate_mbd(test_profiles)

# Display the resulting depths
print(test_depths)

# Verify that the middle curve has maximum depth
stopifnot(
  isTRUE(
    all.equal(
      test_depths,
      c(2 / 3, 1, 2 / 3)
    )
  )
)

# Construct an example containing tied observations
test_tied_profiles <- rbind(
  c(1, 2, 3),
  c(1, 2, 3),
  c(2, 3, 4),
  c(3, 1, 2)
)

# Calculate MBD using explicit pairwise bands
calculate_mbd_reference <- function(profiles) {
  
  # Generate all possible pairs of curves
  pairs <- combn(nrow(profiles), 2)
  
  # Calculate depth directly for each curve
  vapply(
    seq_len(nrow(profiles)),
    function(i) {
      
      # Calculate inclusion proportions across bands
      inclusion <- apply(
        pairs,
        2,
        function(pair) {
          
          # Define the lower and upper band boundaries
          lower <- pmin(
            profiles[pair[1], ],
            profiles[pair[2], ]
          )
          
          upper <- pmax(
            profiles[pair[1], ],
            profiles[pair[2], ]
          )
          
          # Calculate the proportion inside the band
          mean(
            profiles[i, ] >= lower &
              profiles[i, ] <= upper
          )
        }
      )
      
      # Average inclusion proportions across bands
      mean(inclusion)
    },
    FUN.VALUE = numeric(1)
  )
}

# Verify the rank-based calculation against direct MBD
stopifnot(
  isTRUE(
    all.equal(
      calculate_mbd(test_tied_profiles),
      calculate_mbd_reference(test_tied_profiles)
    )
  )
)

# Confirm successful implementation validation
message("MBD implementation validated successfully.")

# ------------------------------------------------------------
# C. Calculate functional depths by design cell
# ------------------------------------------------------------
# Initialise the functional depth dataset
functional_depth_data <- functional_metadata

# Initialise absolute and normalised depth variables
functional_depth_data$absolute_mbd <- NA_real_
functional_depth_data$normalised_mbd <- NA_real_

# Initialise functional depth rankings
functional_depth_data$absolute_rank <- NA_real_
functional_depth_data$normalised_rank <- NA_real_

# Calculate functional depths within each design cell
for (cell in design_cells) {
  
  # Identify observations in the current design cell
  absolute_idx <- which(
    functional_metadata$design_cell == cell
  )
  
  # Identify valid normalised functional observations
  normalised_idx <- which(
    functional_metadata$design_cell == cell &
      functional_metadata$valid_shape_profile
  )
  
  # Calculate absolute functional depths
  functional_depth_data$absolute_mbd[absolute_idx] <-
    calculate_mbd(
      absolute_profiles[
        absolute_idx, , drop = FALSE
      ]
    )
  
  # Calculate normalised functional depths
  functional_depth_data$normalised_mbd[normalised_idx] <-
    calculate_mbd(
      normalised_profiles[
        normalised_idx, , drop = FALSE
      ]
    )
  
  # Rank absolute curves from centre to periphery
  functional_depth_data$absolute_rank[absolute_idx] <-
    rank(
      -functional_depth_data$absolute_mbd[absolute_idx],
      ties.method = "min"
    )
  
  # Rank normalised curves from centre to periphery
  functional_depth_data$normalised_rank[normalised_idx] <-
    rank(
      -functional_depth_data$normalised_mbd[normalised_idx],
      ties.method = "min"
    )
}

# Inspect the functional depth dataset
print(head(functional_depth_data))

# Inspect absolute functional depths
summary(functional_depth_data$absolute_mbd)

# Inspect normalised functional depths
summary(functional_depth_data$normalised_mbd)

# ------------------------------------------------------------
# D. Validate functional depth calculations
# ------------------------------------------------------------
# Verify absolute depth integrity
stopifnot(
  all(is.finite(
    functional_depth_data$absolute_mbd
  )),
  all(functional_depth_data$absolute_mbd >= 0),
  all(functional_depth_data$absolute_mbd <= 1)
)

# Verify normalised depth integrity
stopifnot(
  all(is.finite(
    functional_depth_data$normalised_mbd[
      valid_shape_profiles
    ]
  )),
  all(
    functional_depth_data$normalised_mbd[
      valid_shape_profiles
    ] >= 0
  ),
  all(
    functional_depth_data$normalised_mbd[
      valid_shape_profiles
    ] <= 1
  ),
  all(is.na(
    functional_depth_data$normalised_mbd[
      !valid_shape_profiles
    ]
  ))
)

# Verify that each design cell has a central curve
stopifnot(
  all(
    tapply(
      functional_depth_data$absolute_rank,
      functional_depth_data$design_cell,
      min
    ) == 1
  ),
  all(
    tapply(
      functional_depth_data$normalised_rank,
      functional_depth_data$design_cell,
      min,
      na.rm = TRUE
    ) == 1
  )
)

# ------------------------------------------------------------
# E. Summarise functional depth distributions
# ------------------------------------------------------------
# Define the functional depth variables
depth_variables <- c(
  "absolute_mbd",
  "normalised_mbd"
)

# Define a descriptive depth summary function
functional_depth_summary_function <- function(x) {
  
  # Remove undefined functional depths
  x <- x[is.finite(x)]
  
  # Calculate descriptive statistics
  c(
    N = length(x),
    Mean = mean(x),
    SD = sd(x),
    Median = median(x),
    Q1 = unname(quantile(x, 0.25)),
    Q3 = unname(quantile(x, 0.75)),
    IQR = IQR(x),
    Min = min(x),
    Max = max(x)
  )
}

# Summarise functional depths by design cell
functional_depth_summary <- do.call(
  rbind,
  lapply(
    depth_variables,
    function(variable) {
      do.call(
        rbind,
        lapply(
          design_cells,
          function(cell) {
            
            # Extract the corresponding functional depths
            x <- functional_depth_data[
              functional_depth_data$design_cell == cell,
              variable
            ]
            
            # Construct the descriptive summary
            data.frame(
              Depth = variable,
              Design_cell = cell,
              as.list(
                functional_depth_summary_function(x)
              )
            )
          }
        )
      )
    }
  )
)

# Reset summary row names
rownames(functional_depth_summary) <- NULL

# Display functional depth summaries
print(functional_depth_summary)

# ------------------------------------------------------------
# F. Identify the most central functional profiles
# ------------------------------------------------------------
# Extract the deepest absolute profiles
central_absolute_profiles <- functional_depth_data[
  functional_depth_data$absolute_rank == 1,
  c(
    "LCLid",
    "design_cell",
    "Acorn_grouped",
    "mean_daily_consumption",
    "absolute_mbd",
    "absolute_rank"
  )
]

# Extract the deepest normalised profiles
central_normalised_profiles <- functional_depth_data[
  which(functional_depth_data$normalised_rank == 1),
  c(
    "LCLid",
    "design_cell",
    "Acorn_grouped",
    "mean_daily_consumption",
    "normalised_mbd",
    "normalised_rank"
  )
]

# Display the most central absolute profiles
print(central_absolute_profiles)

# Display the most central normalised profiles
print(central_normalised_profiles)

# ------------------------------------------------------------
# G. Visualise functional depth distributions
# ------------------------------------------------------------
# Open the graphical output file
png(
  file.path(
    functional_figures_dir,
    "functional_depth_distributions.png"
  ),
  width = 2400,
  height = 1200,
  res = 180
)

# Define the graphical layout
par(
  mfrow = c(1, 2),
  mar = c(5, 5, 4, 2)
)

# Plot absolute functional depth distributions
boxplot(
  absolute_mbd ~ factor(
    design_cell,
    levels = design_cells
  ),
  data = functional_depth_data,
  col = design_colours,
  main = "Absolute Modified Band Depth",
  xlab = "Design cell",
  ylab = "Modified Band Depth",
  ylim = c(0, 0.6),
  names = c(
    "Std\n2012",
    "Std\n2013",
    "ToU\n2012",
    "ToU\n2013"
  )
)

# Plot normalised functional depth distributions
boxplot(
  normalised_mbd ~ factor(
    design_cell,
    levels = design_cells
  ),
  data = functional_depth_data,
  col = design_colours,
  main = "Normalised Modified Band Depth",
  xlab = "Design cell",
  ylab = "Modified Band Depth",
  ylim = c(0, 0.6),
  names = c(
    "Std\n2012",
    "Std\n2013",
    "ToU\n2012",
    "ToU\n2013"
  )
)

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# H. Visualise the deepest functional profiles
# ------------------------------------------------------------
# Open the graphical output file
png(
  file.path(
    functional_figures_dir,
    "deepest_functional_profiles.png"
  ),
  width = 2400,
  height = 1200,
  res = 180
)

# Define the graphical layout
par(
  mfrow = c(1, 2),
  mar = c(5, 5, 4, 2)
)

# Define the nominal time axis
time_ticks <- c(seq(0, 20, by = 4), 23.5)

time_labels <- c(
  "00:00", "04:00", "08:00",
  "12:00", "16:00", "20:00",
  "23:30"
)

# Define line types for baseline and post-period
design_lty <- c(2, 1, 2, 1)

# Define the profile matrices
depth_profile_matrices <- list(
  absolute_mbd = absolute_profiles,
  normalised_mbd = normalised_profiles
)

# Define the corresponding ranking variables
rank_variables <- c(
  absolute_mbd = "absolute_rank",
  normalised_mbd = "normalised_rank"
)

# Plot the deepest profiles for each representation
for (variable in depth_variables) {
  
  # Extract the corresponding functional matrix
  profiles <- depth_profile_matrices[[variable]]
  
  # Extract the corresponding functional rankings
  ranks <- functional_depth_data[
    rank_variables[[variable]]]
  
  # Identify all maximum-depth curves
  central_idx <- which(ranks == 1)
  
  # Initialise the functional plot
  plot(
    time_grid,
    rep(NA_real_, length(time_grid)),
    type = "n",
    ylim = c(
      0,
      max(profiles[central_idx, , drop = FALSE])
    ),
    xaxt = "n",
    xlab = "Time of day",
    ylab = ifelse(
      variable == "absolute_mbd",
      "Consumption (kWh per half-hour)",
      "Share of daily consumption (%)"
    ),
    main = ifelse(
      variable == "absolute_mbd",
      "Absolute functional medians",
      "Normalised functional medians"
    )
  )
  
  # Add the nominal time axis
  axis(
    1,
    at = time_ticks,
    labels = time_labels
  )
  
  # Add the deepest curves for each design cell
  for (j in seq_along(design_cells)) {
    
    # Identify maximum-depth curves in the design cell
    idx <- which(
      functional_depth_data$design_cell ==
        design_cells[j] &
        ranks == 1
    )
    
    # Plot each maximum-depth curve
    for (i in idx) {
      lines(
        time_grid,
        profiles[i, ],
        col = design_colours[j],
        lty = design_lty[j],
        lwd = 2.5
      )
    }
  }
  
  # Add the uniform consumption reference for shapes
  if (variable == "normalised_mbd") {
    abline(
      h = 100 / 48,
      col = "grey50",
      lty = 3
    )
  }
  
  # Add the design cell legend
  legend(
    "topleft",
    legend = design_cells,
    col = design_colours,
    lty = design_lty,
    lwd = 2.5,
    bty = "n"
  )
}

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# I. Save functional depth results
# ------------------------------------------------------------
# Save household-level depths and rankings
saveRDS(
  functional_depth_data,
  file.path(
    cleaned_dir,
    "functional_depth_data.rds"
  )
)

# Save the descriptive functional depth summary
write.csv(
  functional_depth_summary,
  file.path(
    functional_tables_dir,
    "functional_depth_summary.csv"
  ),
  row.names = FALSE
)

# Confirm successful functional depth analysis
message("Modified Band Depth analysis completed successfully.")

# Findings:
# Modified Band Depth was successfully calculated for
# all 7,860 absolute profiles and 7,859 normalised
# profiles. All implementation and integrity checks
# were passed.
#
# Functional depth distributions are similar across
# tariff groups and years. Normalised depths exhibit
# narrower interquartile ranges than absolute depths.
# Several profiles have particularly low centrality.
#
# Absolute functional medians preserve the typical
# daily consumption pattern, with lower consumption
# during the night and a pronounced evening peak.
# The ToU 2013 median exhibits lower consumption
# levels and a less pronounced evening peak.
#
# Normalised functional medians reveal broadly
# similar temporal consumption patterns despite
# substantial differences in total daily consumption.
# For example, the deepest normalised Std 2012
# profile consumes 32.71 kWh per day, compared with
# 7.74 kWh for the deepest absolute profile.
#
# This highlights the importance of distinguishing
# consumption magnitude from temporal shape.
#
# Depths are calculated within each design cell.
# Similar depth distributions do not establish
# equality of the underlying functional distributions.
# Moreover, functional medians may represent
# different households across years.
#
# Low-depth profiles are potentially atypical curves
# and will be further investigated through functional
# boxplots and outliergrams.

# ============================================================
# 4.2 MODIFIED EPIGRAPH INDEX
# ============================================================
# Objective:
# Measure the relative vertical position of household
# consumption curves using the Modified Epigraph Index.
#
# Complement Modified Band Depth and prepare the
# functional data for subsequent outliergram analysis.

# ------------------------------------------------------------
# A. Define the Modified Epigraph Index function
# ------------------------------------------------------------
# Calculate empirical MEI on an equally spaced grid
calculate_mei <- function(profiles) {
  
  # Verify the functional input matrix
  stopifnot(
    is.matrix(profiles),
    nrow(profiles) >= 2,
    all(is.finite(profiles))
  )
  
  # Extract the number of functional observations
  n <- nrow(profiles)
  
  # Calculate pointwise proportions of curves above
  pointwise_mei <- vapply(
    seq_len(ncol(profiles)),
    function(j) {
      
      # Extract observations at the current time point
      x <- profiles[, j]
      
      # Count observations strictly below each value
      n_below <- rank(
        x,
        ties.method = "min"
      ) - 1
      
      # Calculate the proportion of curves above or equal
      (n - n_below) / n
    },
    FUN.VALUE = numeric(n)
  )
  
  # Average the proportions over the functional grid
  rowMeans(pointwise_mei)
}

# ------------------------------------------------------------
# B. Validate the MEI implementation
# ------------------------------------------------------------
# Construct a simple functional example
test_mei_profiles <- rbind(
  c(1, 1, 1),
  c(2, 2, 2),
  c(3, 3, 3)
)

# Calculate the Modified Epigraph Index
test_mei <- calculate_mei(test_mei_profiles)

# Display the resulting MEI values
print(test_mei)

# Verify the expected vertical ordering
stopifnot(
  isTRUE(
    all.equal(
      test_mei,
      c(1, 2 / 3, 1 / 3)
    )
  )
)

# Define a direct reference implementation
calculate_mei_reference <- function(profiles) {
  
  # Calculate MEI directly for each curve
  vapply(
    seq_len(nrow(profiles)),
    function(i) {
      
      # Compare the selected curve with every curve
      mean(
        vapply(
          seq_len(nrow(profiles)),
          function(j) {
            mean(profiles[j, ] >= profiles[i, ])
          },
          FUN.VALUE = numeric(1)
        )
      )
    },
    FUN.VALUE = numeric(1)
  )
}

# Verify the implementation with tied observations
stopifnot(
  isTRUE(
    all.equal(
      calculate_mei(test_tied_profiles),
      calculate_mei_reference(test_tied_profiles)
    )
  )
)

# Confirm successful implementation validation
message("MEI implementation validated successfully.")

# ------------------------------------------------------------
# C. Calculate MEI by design cell
# ------------------------------------------------------------
# Initialise absolute and normalised MEI variables
functional_depth_data$absolute_mei <- NA_real_
functional_depth_data$normalised_mei <- NA_real_

# Calculate MEI within each design cell
for (cell in design_cells) {
  
  # Identify absolute functional observations
  absolute_idx <- which(
    functional_metadata$design_cell == cell
  )
  
  # Identify valid normalised functional observations
  normalised_idx <- which(
    functional_metadata$design_cell == cell &
      functional_metadata$valid_shape_profile
  )
  
  # Calculate absolute MEI
  functional_depth_data$absolute_mei[absolute_idx] <-
    calculate_mei(
      absolute_profiles[
        absolute_idx, , drop = FALSE
      ]
    )
  
  # Calculate normalised MEI
  functional_depth_data$normalised_mei[normalised_idx] <-
    calculate_mei(
      normalised_profiles[
        normalised_idx, , drop = FALSE
      ]
    )
}

# Inspect the updated functional depth dataset
print(head(functional_depth_data))

# Inspect absolute MEI values
summary(functional_depth_data$absolute_mei)

# Inspect normalised MEI values
summary(functional_depth_data$normalised_mei)

# ------------------------------------------------------------
# D. Validate and summarise MEI values
# ------------------------------------------------------------
# Verify absolute MEI integrity
stopifnot(
  all(is.finite(
    functional_depth_data$absolute_mei
  )),
  all(functional_depth_data$absolute_mei >= 0),
  all(functional_depth_data$absolute_mei <= 1)
)

# Verify normalised MEI integrity
stopifnot(
  all(is.finite(
    functional_depth_data$normalised_mei[
      valid_shape_profiles
    ]
  )),
  all(
    functional_depth_data$normalised_mei[
      valid_shape_profiles
    ] >= 0
  ),
  all(
    functional_depth_data$normalised_mei[
      valid_shape_profiles
    ] <= 1
  ),
  all(is.na(
    functional_depth_data$normalised_mei[
      !valid_shape_profiles
    ]
  ))
)

# Define the MEI variables
mei_variables <- c(
  "absolute_mei",
  "normalised_mei"
)

# Summarise MEI values by design cell
functional_mei_summary <- do.call(
  rbind,
  lapply(
    mei_variables,
    function(variable) {
      do.call(
        rbind,
        lapply(
          design_cells,
          function(cell) {
            
            # Extract the corresponding MEI values
            x <- functional_depth_data[
              functional_depth_data$design_cell == cell,
              variable
            ]
            
            # Construct the descriptive summary
            data.frame(
              Index = variable,
              Design_cell = cell,
              as.list(
                functional_depth_summary_function(x)
              )
            )
          }
        )
      )
    }
  )
)

# Reset summary row names
rownames(functional_mei_summary) <- NULL

# Display MEI summaries
print(functional_mei_summary)

# ------------------------------------------------------------
# E. Visualise MEI distributions
# ------------------------------------------------------------
# Open the graphical output file
png(
  file.path(
    functional_figures_dir,
    "functional_mei_distributions.png"
  ),
  width = 2400,
  height = 1200,
  res = 180
)

# Define the graphical layout
par(
  mfrow = c(1, 2),
  mar = c(6, 5, 4, 2)
)

# Plot absolute MEI distributions
boxplot(
  absolute_mei ~ factor(
    design_cell,
    levels = design_cells
  ),
  data = functional_depth_data,
  col = design_colours,
  main = "Absolute Modified Epigraph Index",
  xlab = "",
  ylab = "Modified Epigraph Index",
  ylim = c(0, 1),
  names = c(
    "Std\n2012",
    "Std\n2013",
    "ToU\n2012",
    "ToU\n2013"
  )
)

# Add the intermediate vertical position reference
abline(h = 0.5, col = "grey50", lty = 2)

# Plot normalised MEI distributions
boxplot(
  normalised_mei ~ factor(
    design_cell,
    levels = design_cells
  ),
  data = functional_depth_data,
  col = design_colours,
  main = "Normalised Modified Epigraph Index",
  xlab = "",
  ylab = "Modified Epigraph Index",
  ylim = c(0, 1),
  names = c(
    "Std\n2012",
    "Std\n2013",
    "ToU\n2012",
    "ToU\n2013"
  )
)

# Add the intermediate vertical position reference
abline(h = 0.5, col = "grey50", lty = 2)

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# F. Save functional MEI results
# ------------------------------------------------------------
# Save the updated functional depth dataset
saveRDS(
  functional_depth_data,
  file.path(
    cleaned_dir,
    "functional_depth_data.rds"
  )
)

# Save the descriptive MEI summary
write.csv(
  functional_mei_summary,
  file.path(
    functional_tables_dir,
    "functional_mei_summary.csv"
  ),
  row.names = FALSE
)

# Confirm successful MEI analysis
message("Modified Epigraph Index analysis completed successfully.")

# Findings:
# The absolute MEI distributions are similar across
# the four design cells, with median values close
# to 0.5 and a wide range of vertical positions.
#
# Normalisation substantially reduces MEI dispersion.
# The interquartile range decreases from approximately
# 0.41-0.44 to 0.06-0.07, suggesting that overall
# consumption levels explain much of the variation
# in the vertical positioning of absolute profiles.
#
# Normalised MEI distributions exhibit an upper tail,
# indicating households with potentially unusual
# temporal consumption patterns.
#
# No substantial differences in relative vertical
# positioning emerge across tariff groups or years.
# However, MEI is calculated within each design cell
# and does not directly measure temporal changes.
#
# The combination of MEI and Modified Band Depth
# will support the subsequent identification of
# functional shape outliers through outliergrams.

# ============================================================
# 5.1 FUNCTIONAL BOXPLOTS
# ============================================================
# Objective:
# Construct functional boxplots using Modified Band
# Depth to represent central consumption patterns
# and identify potentially atypical household profiles.
#
# Compare absolute and normalised functional profiles
# across tariff groups and years.

# ------------------------------------------------------------
# A. Define the functional boxplot function
# ------------------------------------------------------------
# Construct a functional boxplot from depth values
calculate_functional_boxplot <- function(
    profiles,
    depth,
    inflation_factor = 1.5
) {
  
  # Verify the functional input
  stopifnot(
    is.matrix(profiles),
    nrow(profiles) == length(depth),
    nrow(profiles) >= 2,
    all(is.finite(profiles)),
    all(is.finite(depth))
  )
  
  # Extract the number of functional observations
  n <- nrow(profiles)
  
  # Order curves from highest to lowest depth
  depth_order <- order(
    depth,
    decreasing = TRUE
  )
  
  # Identify the functional median
  median_index <- depth_order[1]
  
  # Select the deepest 50% of functional observations
  n_central <- ceiling(n / 2)
  
  central_indices <- depth_order[
    seq_len(n_central)
  ]
  
  # Construct the 50% central region
  central_lower <- apply(
    profiles[central_indices, , drop = FALSE],
    2,
    min
  )
  
  central_upper <- apply(
    profiles[central_indices, , drop = FALSE],
    2,
    max
  )
  
  # Calculate the pointwise central region width
  central_width <- central_upper - central_lower
  
  # Construct the inflated outlier detection fences
  lower_fence <-
    central_lower - inflation_factor * central_width
  
  upper_fence <-
    central_upper + inflation_factor * central_width
  
  # Identify curves crossing either functional fence
  below_fence <- sweep(
    profiles,
    2,
    lower_fence,
    FUN = "<"
  )
  
  above_fence <- sweep(
    profiles,
    2,
    upper_fence,
    FUN = ">"
  )
  
  # Flag curves crossing a fence at any time point
  is_outlier <- rowSums(
    below_fence | above_fence
  ) > 0
  
  # Identify non-outlying functional observations
  non_outlying_indices <- which(!is_outlier)
  
  # Construct the non-outlying envelope
  envelope_lower <- apply(
    profiles[
      non_outlying_indices, , drop = FALSE
    ],
    2,
    min
  )
  
  envelope_upper <- apply(
    profiles[
      non_outlying_indices, , drop = FALSE
    ],
    2,
    max
  )
  
  # Verify the central region and outlier classification
  stopifnot(
    all(central_lower <= central_upper),
    all(envelope_lower <= central_lower),
    all(envelope_upper >= central_upper),
    !any(is_outlier[central_indices])
  )
  
  # Return the functional boxplot components
  list(
    n = n,
    n_central = n_central,
    median_index = median_index,
    median_curve = profiles[median_index, ],
    central_indices = central_indices,
    central_lower = central_lower,
    central_upper = central_upper,
    lower_fence = lower_fence,
    upper_fence = upper_fence,
    envelope_lower = envelope_lower,
    envelope_upper = envelope_upper,
    is_outlier = is_outlier,
    outlier_indices = which(is_outlier),
    inflation_factor = inflation_factor
  )
}

# ------------------------------------------------------------
# B. Validate the functional boxplot implementation
# ------------------------------------------------------------
# Construct a simple functional example
test_boxplot_profiles <- rbind(
  c(1, 1, 1),
  c(2, 2, 2),
  c(3, 3, 3),
  c(4, 4, 4),
  c(20, 20, 20)
)

# Assign illustrative depth values
test_boxplot_depth <- c(
  0.2, 0.4, 0.5, 0.3, 0.1
)

# Calculate the functional boxplot components
test_functional_boxplot <-
  calculate_functional_boxplot(
    test_boxplot_profiles,
    test_boxplot_depth
  )

# Verify the functional median and central region
stopifnot(
  test_functional_boxplot$median_index == 3,
  test_functional_boxplot$n_central == 3,
  all(test_functional_boxplot$central_lower == 2),
  all(test_functional_boxplot$central_upper == 4),
  identical(
    test_functional_boxplot$outlier_indices,
    5L
  )
)

# Confirm successful implementation validation
message(
  "Functional boxplot implementation validated."
)

# ------------------------------------------------------------
# C. Calculate functional boxplots by design cell
# ------------------------------------------------------------
# Initialise the functional boxplot result lists
absolute_functional_boxplots <- list()
normalised_functional_boxplots <- list()

# Initialise household-level outlier indicators
functional_depth_data$absolute_fbox_outlier <-
  NA

functional_depth_data$normalised_fbox_outlier <-
  NA

# Calculate functional boxplots within each design cell
for (cell in design_cells) {
  
  # Identify the absolute functional observations
  absolute_idx <- which(
    functional_metadata$design_cell == cell
  )
  
  # Identify the valid normalised observations
  normalised_idx <- which(
    functional_metadata$design_cell == cell &
      functional_metadata$valid_shape_profile
  )
  
  # Calculate the absolute functional boxplot
  absolute_functional_boxplots[[cell]] <-
    calculate_functional_boxplot(
      absolute_profiles[
        absolute_idx, , drop = FALSE
      ],
      functional_depth_data$absolute_mbd[
        absolute_idx
      ]
    )
  
  # Calculate the normalised functional boxplot
  normalised_functional_boxplots[[cell]] <-
    calculate_functional_boxplot(
      normalised_profiles[
        normalised_idx, , drop = FALSE
      ],
      functional_depth_data$normalised_mbd[
        normalised_idx
      ]
    )
  
  # Store absolute outlier classifications
  functional_depth_data$absolute_fbox_outlier[
    absolute_idx
  ] <- absolute_functional_boxplots[[cell]]$is_outlier
  
  # Store normalised outlier classifications
  functional_depth_data$normalised_fbox_outlier[
    normalised_idx
  ] <- normalised_functional_boxplots[[cell]]$is_outlier
}

# ------------------------------------------------------------
# D. Summarise functional outlier classifications
# ------------------------------------------------------------
# Define a functional boxplot summary function
summarise_functional_boxplot <- function(
    result,
    cell,
    profile_type
) {
  
  # Calculate the number of flagged curves
  n_outliers <- sum(result$is_outlier)
  
  # Construct the numerical summary
  data.frame(
    Profile_type = profile_type,
    Design_cell = cell,
    N = result$n,
    Central_curves = result$n_central,
    Non_outliers = result$n - n_outliers,
    Outliers = n_outliers,
    Outlier_percentage =
      100 * n_outliers / result$n,
    Mean_central_width = mean(
      result$central_upper -
        result$central_lower
    )
  )
}

# Construct absolute functional boxplot summaries
absolute_fbox_summary <- do.call(
  rbind,
  lapply(
    design_cells,
    function(cell) {
      summarise_functional_boxplot(
        absolute_functional_boxplots[[cell]],
        cell,
        "Absolute"
      )
    }
  )
)

# Construct normalised functional boxplot summaries
normalised_fbox_summary <- do.call(
  rbind,
  lapply(
    design_cells,
    function(cell) {
      summarise_functional_boxplot(
        normalised_functional_boxplots[[cell]],
        cell,
        "Normalised"
      )
    }
  )
)

# Combine the functional boxplot summaries
functional_boxplot_summary <- rbind(
  absolute_fbox_summary,
  normalised_fbox_summary
)

# Reset summary row names
rownames(functional_boxplot_summary) <- NULL

# Display functional boxplot summaries
print(functional_boxplot_summary)

# Inspect the overlap between outlier classifications
print(
  table(
    Absolute =
      functional_depth_data$absolute_fbox_outlier,
    Normalised =
      functional_depth_data$normalised_fbox_outlier,
    useNA = "ifany"
  )
)

# Verify the completeness of outlier classifications
stopifnot(
  !anyNA(
    functional_depth_data$absolute_fbox_outlier
  ),
  !anyNA(
    functional_depth_data$normalised_fbox_outlier[
      valid_shape_profiles
    ]
  ),
  all(is.na(
    functional_depth_data$normalised_fbox_outlier[
      !valid_shape_profiles
    ]
  ))
)

# ------------------------------------------------------------
# E. Define the functional boxplot graphical function
# ------------------------------------------------------------
# Define a function to visualise functional boxplots
plot_functional_boxplot <- function(
    profiles,
    result,
    colour,
    main,
    ylab,
    ylim
) {
  
  # Initialise the graphical panel
  plot(
    time_grid,
    result$median_curve,
    type = "n",
    ylim = ylim,
    xaxt = "n",
    xlab = "Time of day",
    ylab = ylab,
    main = main
  )
  
  # Add nominal time labels
  axis(
    1,
    at = c(0, 4, 8, 12, 16, 20, 23.5),
    labels = c(
      "00:00", "04:00", "08:00",
      "12:00", "16:00", "20:00",
      "23:30"
    )
  )
  
  # Draw the non-outlying functional envelope
  polygon(
    c(time_grid, rev(time_grid)),
    c(
      result$envelope_lower,
      rev(result$envelope_upper)
    ),
    col = adjustcolor(
      colour,
      alpha.f = 0.15
    ),
    border = NA
  )
  
  # Draw the 50% central region
  polygon(
    c(time_grid, rev(time_grid)),
    c(
      result$central_lower,
      rev(result$central_upper)
    ),
    col = adjustcolor(
      colour,
      alpha.f = 0.50
    ),
    border = NA
  )
  
  # Draw the non-outlying envelope boundaries
  lines(
    time_grid,
    result$envelope_lower,
    col = colour,
    lwd = 1
  )
  
  lines(
    time_grid,
    result$envelope_upper,
    col = colour,
    lwd = 1
  )
  
  # Draw the flagged functional outliers
  if (length(result$outlier_indices) > 0) {
    
    matlines(
      time_grid,
      t(
        profiles[
          result$outlier_indices,
          ,
          drop = FALSE
        ]
      ),
      col = adjustcolor(
        "firebrick",
        alpha.f = 0.25
      ),
      lty = 2,
      lwd = 0.8
    )
  }
  
  # Draw the functional median
  lines(
    time_grid,
    result$median_curve,
    col = "black",
    lwd = 2.5
  )
  
  # Add the functional boxplot legend
  legend(
    "topright",
    legend = c(
      "Functional median",
      "50% central region",
      "Non-outlying envelope",
      "Outliers"
    ),
    col = c(
      "black",
      adjustcolor(colour, alpha.f = 0.50),
      adjustcolor(colour, alpha.f = 0.15),
      "firebrick"
    ),
    lty = c(1, 1, 1, 2),
    lwd = c(2.5, 7, 7, 1),
    cex = 0.65,
    bty = "n"
  )
}

# ------------------------------------------------------------
# F. Visualise absolute and normalised boxplots
# ------------------------------------------------------------
# Define a common absolute graphical scale
absolute_fbox_ylim <- c(
  0,
  max(absolute_profiles)
)

# Define a common normalised graphical scale
normalised_fbox_ylim <- c(
  0,
  max(normalised_profiles, na.rm = TRUE)
)

# Open the absolute functional boxplot output
png(
  file.path(
    functional_figures_dir,
    "absolute_functional_boxplots.png"
  ),
  width = 2400,
  height = 1800,
  res = 180
)

# Define the four-panel graphical layout
par(
  mfrow = c(2, 2),
  mar = c(4, 5, 4, 2)
)

# Plot absolute functional boxplots
for (cell in design_cells) {
  
  # Extract the corresponding functional observations
  idx <- which(
    functional_metadata$design_cell == cell
  )
  
  # Plot the functional boxplot
  plot_functional_boxplot(
    profiles = absolute_profiles[
      idx, , drop = FALSE
    ],
    result = absolute_functional_boxplots[[cell]],
    colour = design_colours[cell],
    main = cell,
    ylab = "Consumption (kWh per half-hour)",
    ylim = absolute_fbox_ylim
  )
}

# Close the absolute graphical output
dev.off()

# Open the normalised functional boxplot output
png(
  file.path(
    functional_figures_dir,
    "normalised_functional_boxplots.png"
  ),
  width = 2400,
  height = 1800,
  res = 180
)

# Define the four-panel graphical layout
par(
  mfrow = c(2, 2),
  mar = c(4, 5, 4, 2)
)

# Plot normalised functional boxplots
for (cell in design_cells) {
  
  # Extract the valid normalised observations
  idx <- which(
    functional_metadata$design_cell == cell &
      functional_metadata$valid_shape_profile
  )
  
  # Plot the functional boxplot
  plot_functional_boxplot(
    profiles = normalised_profiles[
      idx, , drop = FALSE
    ],
    result = normalised_functional_boxplots[[cell]],
    colour = design_colours[cell],
    main = cell,
    ylab = "Share of daily consumption (%)",
    ylim = normalised_fbox_ylim
  )
}

# Close the normalised graphical output
dev.off()

# ------------------------------------------------------------
# G. Save functional boxplot results
# ------------------------------------------------------------
# Save the functional boxplot components
saveRDS(
  list(
    absolute = absolute_functional_boxplots,
    normalised = normalised_functional_boxplots
  ),
  file.path(
    cleaned_dir,
    "functional_boxplot_results.rds"
  )
)

# Save the updated household-level depth dataset
saveRDS(
  functional_depth_data,
  file.path(
    cleaned_dir,
    "functional_depth_data.rds"
  )
)

# Save the numerical functional boxplot summaries
write.csv(
  functional_boxplot_summary,
  file.path(
    functional_tables_dir,
    "functional_boxplot_summary.csv"
  ),
  row.names = FALSE
)

# Confirm successful functional boxplot analysis
message(
  "Functional boxplot analysis completed successfully."
)

# Findings:
# Functional boxplots reveal substantial heterogeneity
# in household consumption profiles, with wider central
# regions in the Standard group than in the ToU group.
#
# Absolute functional outlier percentages range from
# 1.37% to 2.33%, while normalised functional outlier
# percentages range from 1.38% to 2.71%.
#
# A total of 145 absolute and 186 normalised functional
# outliers are identified, with 77 household-year
# profiles flagged under both representations.
#
# The incomplete overlap highlights the importance of
# analysing both consumption magnitude and the temporal
# distribution of electricity consumption.
#
# Differences in central region widths are already
# present in 2012 and cannot therefore be attributed
# directly to the introduction of the dynamic tariff.
#
# Functional outliers are retained in the analysis,
# since atypical consumption patterns do not necessarily
# indicate erroneous observations.

# ============================================================
# 5.2 OUTLIERGRAM
# ============================================================
# Objective:
# Identify potential shape outliers through the
# relationship between Modified Band Depth and
# Modified Epigraph Index.
#
# Compare absolute and normalised functional profiles
# across tariff groups and years.

# ------------------------------------------------------------
# A. Define the outliergram function
# ------------------------------------------------------------
# Calculate the parabolic upper bound
outliergram_bound <- function(x, n) {
  -2 / (n * (n - 1)) +
    2 * (n + 1) / (n - 1) * x -
    2 * n / (n - 1) * x^2
}

# Define the outliergram calculation function
calculate_outliergram <- function(
    profiles,
    mbd,
    mei,
    inflation_factor = 1.5
) {
  
  # Extract the number of functional observations
  n <- nrow(profiles)
  
  # Verify the functional input
  stopifnot(
    n >= 2,
    length(mbd) == n,
    length(mei) == n,
    all(is.finite(profiles)),
    all(is.finite(mbd)),
    all(is.finite(mei))
  )
  
  # Count observations above or equal to each curve
  above_equal <- apply(
    profiles,
    2,
    function(x) {
      n - rank(x, ties.method = "min") + 1
    }
  )
  
  # Count observations strictly above each curve
  above_strict <- apply(
    profiles,
    2,
    function(x) {
      n - rank(x, ties.method = "max")
    }
  )
  
  # Verify the inclusive MEI convention
  mei_reference <- rowMeans(above_equal / n)
  
  stopifnot(
    max(abs(mei - mei_reference)) < 1e-8
  )
  
  # Calculate the correction for tied observations
  tie_correction <- rowMeans(
    (
      choose(above_equal - 1, 2) -
        choose(above_strict, 2)
    ) / choose(n, 2)
  )
  
  # Obtain depth values adjusted for ties
  adjusted_mbd <- mbd - tie_correction
  
  # Calculate the parabolic upper bound
  upper_bound <- outliergram_bound(mei, n)
  
  # Calculate vertical distances from the parabola
  distances <- upper_bound - adjusted_mbd
  
  # Verify non-negative distances
  stopifnot(
    all(distances >= -1e-8)
  )
  
  # Remove negligible numerical errors
  distances <- pmax(distances, 0)
  
  # Calculate the upper outlier detection threshold
  threshold <- as.numeric(
    quantile(distances, 0.75)
  ) + inflation_factor * IQR(distances)
  
  # Identify potential shape outliers
  is_shape_outlier <- distances > threshold
  
  # Return the outliergram components
  list(
    n = n,
    mbd = mbd,
    mei = mei,
    adjusted_mbd = adjusted_mbd,
    tie_correction = tie_correction,
    upper_bound = upper_bound,
    distances = distances,
    threshold = threshold,
    is_shape_outlier = is_shape_outlier,
    outlier_indices = which(is_shape_outlier)
  )
}

# ------------------------------------------------------------
# B. Calculate outliergrams by design cell
# ------------------------------------------------------------
# Initialise the outliergram result lists
absolute_outliergrams <- list()
normalised_outliergrams <- list()

# Initialise the shape outlier indicators
functional_depth_data$absolute_shape_outlier <- NA
functional_depth_data$normalised_shape_outlier <- NA

# Calculate outliergrams within each design cell
for (cell in design_cells) {
  
  # Identify absolute functional observations
  absolute_idx <- which(
    functional_metadata$design_cell == cell
  )
  
  # Identify valid normalised observations
  normalised_idx <- which(
    functional_metadata$design_cell == cell &
      functional_metadata$valid_shape_profile
  )
  
  # Calculate the absolute outliergram
  absolute_outliergrams[[cell]] <-
    calculate_outliergram(
      absolute_profiles[
        absolute_idx, , drop = FALSE
      ],
      functional_depth_data$absolute_mbd[
        absolute_idx
      ],
      functional_depth_data$absolute_mei[
        absolute_idx
      ]
    )
  
  # Calculate the normalised outliergram
  normalised_outliergrams[[cell]] <-
    calculate_outliergram(
      normalised_profiles[
        normalised_idx, , drop = FALSE
      ],
      functional_depth_data$normalised_mbd[
        normalised_idx
      ],
      functional_depth_data$normalised_mei[
        normalised_idx
      ]
    )
  
  # Store absolute shape outlier classifications
  functional_depth_data$absolute_shape_outlier[
    absolute_idx
  ] <- absolute_outliergrams[[cell]]$is_shape_outlier
  
  # Store normalised shape outlier classifications
  functional_depth_data$normalised_shape_outlier[
    normalised_idx
  ] <- normalised_outliergrams[[cell]]$is_shape_outlier
}

# ------------------------------------------------------------
# C. Summarise shape outlier classifications
# ------------------------------------------------------------
# Define an outliergram summary function
summarise_outliergram <- function(
    result,
    cell,
    profile_type
) {
  
  # Calculate the number of shape outliers
  n_outliers <- sum(result$is_shape_outlier)
  
  # Construct the numerical summary
  data.frame(
    Profile_type = profile_type,
    Design_cell = cell,
    N = result$n,
    Mean_distance = mean(result$distances),
    Median_distance = median(result$distances),
    Threshold = result$threshold,
    Shape_outliers = n_outliers,
    Shape_outlier_percentage =
      100 * n_outliers / result$n
  )
}

# Summarise absolute outliergrams
absolute_outliergram_summary <- do.call(
  rbind,
  lapply(
    design_cells,
    function(cell) {
      summarise_outliergram(
        absolute_outliergrams[[cell]],
        cell,
        "Absolute"
      )
    }
  )
)

# Summarise normalised outliergrams
normalised_outliergram_summary <- do.call(
  rbind,
  lapply(
    design_cells,
    function(cell) {
      summarise_outliergram(
        normalised_outliergrams[[cell]],
        cell,
        "Normalised"
      )
    }
  )
)

# Combine the numerical summaries
outliergram_summary <- rbind(
  absolute_outliergram_summary,
  normalised_outliergram_summary
)

# Reset summary row names
rownames(outliergram_summary) <- NULL

# Display the outliergram summary
print(outliergram_summary)

# Verify the completeness of classifications
stopifnot(
  !anyNA(
    functional_depth_data$absolute_shape_outlier
  ),
  !anyNA(
    functional_depth_data$normalised_shape_outlier[
      valid_shape_profiles
    ]
  ),
  all(is.na(
    functional_depth_data$normalised_shape_outlier[
      !valid_shape_profiles
    ]
  ))
)

# ------------------------------------------------------------
# D. Define the outliergram graphical function
# ------------------------------------------------------------
# Define a function to visualise the outliergram
plot_outliergram <- function(
    result,
    colour,
    main
) {
  
  # Plot the functional observations
  plot(
    result$mei,
    result$adjusted_mbd,
    pch = 16,
    cex = 0.55,
    col = adjustcolor(colour, alpha.f = 0.35),
    xlim = c(0, 1),
    ylim = c(0, 0.55),
    xlab = "Modified Epigraph Index",
    ylab = "Tie-adjusted Modified Band Depth",
    main = main
  )
  
  # Construct a grid for the theoretical parabola
  mei_grid <- seq(1 / result$n, 1, length.out = 500)
  
  # Calculate the parabolic upper bound
  bound <- outliergram_bound(
    mei_grid,
    result$n
  )
  
  # Draw the theoretical parabola
  lines(
    mei_grid,
    bound,
    col = "black",
    lwd = 2
  )
  
  # Draw the shape outlier detection boundary
  lines(
    mei_grid,
    bound - result$threshold,
    col = "firebrick",
    lty = 2,
    lwd = 1.5
  )
  
  # Highlight potential shape outliers
  points(
    result$mei[result$is_shape_outlier],
    result$adjusted_mbd[result$is_shape_outlier],
    pch = 16,
    col = "firebrick",
    cex = 0.75
  )
  
  # Add the graphical legend
  legend(
    "topright",
    legend = c(
      "Functional profiles",
      "Parabolic bound",
      "Detection boundary",
      "Shape outliers"
    ),
    col = c(
      colour,
      "black",
      "firebrick",
      "firebrick"
    ),
    pch = c(16, NA, NA, 16),
    lty = c(NA, 1, 2, NA),
    cex = 0.7,
    bty = "n"
  )
}

# ------------------------------------------------------------
# E. Visualise absolute and normalised outliergrams
# ------------------------------------------------------------
# Open the absolute outliergram output
png(
  file.path(
    functional_figures_dir,
    "absolute_outliergrams.png"
  ),
  width = 2400,
  height = 1800,
  res = 180
)

# Define the four-panel graphical layout
par(
  mfrow = c(2, 2),
  mar = c(4, 5, 4, 2)
)

# Plot absolute outliergrams
for (cell in design_cells) {
  
  plot_outliergram(
    result = absolute_outliergrams[[cell]],
    colour = design_colours[cell],
    main = cell
  )
}

# Close the graphical output
dev.off()

# Open the normalised outliergram output
png(
  file.path(
    functional_figures_dir,
    "normalised_outliergrams.png"
  ),
  width = 2400,
  height = 1800,
  res = 180
)

# Define the four-panel graphical layout
par(
  mfrow = c(2, 2),
  mar = c(4, 5, 4, 2)
)

# Plot normalised outliergrams
for (cell in design_cells) {
  
  plot_outliergram(
    result = normalised_outliergrams[[cell]],
    colour = design_colours[cell],
    main = cell
  )
}

# Close the graphical output
dev.off()

# ------------------------------------------------------------
# F. Save outliergram results
# ------------------------------------------------------------
# Save the outliergram components
saveRDS(
  list(
    absolute = absolute_outliergrams,
    normalised = normalised_outliergrams
  ),
  file.path(
    cleaned_dir,
    "functional_outliergram_results.rds"
  )
)

# Save the updated functional depth dataset
saveRDS(
  functional_depth_data,
  file.path(
    cleaned_dir,
    "functional_depth_data.rds"
  )
)

# Save the numerical outliergram summaries
write.csv(
  outliergram_summary,
  file.path(
    functional_tables_dir,
    "outliergram_summary.csv"
  ),
  row.names = FALSE
)

# Confirm successful outliergram analysis
message(
  "Outliergram analysis completed successfully."
)

# Findings:
# All outliergram calculations and validation checks
# were completed successfully.
#
# Absolute profiles are largely distributed close
# to the theoretical parabolic upper bound,
# suggesting that consumption magnitude contributes
# substantially to functional variability.
#
# Normalised profiles exhibit a more concentrated
# MEI distribution and greater vertical distances
# from the parabolic bound, highlighting differences
# in the temporal distribution of consumption.
#
# The percentage of potential shape outliers ranges
# from 5.66% to 6.86% for absolute profiles and from
# 0.88% to 1.50% for normalised profiles.
#
# Shape outlier percentages increase slightly among
# ToU households between 2012 and 2013 for both
# profile representations.
#
# However, detection thresholds are calculated
# separately within each design cell and profile
# representation. Differences in outlier percentages
# should therefore be interpreted cautiously.
#
# All identified outliers are retained in the
# analytical dataset, as atypical consumption
# patterns may represent genuine household behaviour.
#
# These findings are exploratory and do not establish
# a causal effect of the dynamic tariff.

# ============================================================
# 5.3 JOINT OUTLIER CLASSIFICATION
# ============================================================
# Objective:
# Combine functional boxplot and outliergram results
# to distinguish different types of atypical profiles.
#
# Compare the overlap between the two detection
# methods across tariff groups and years.

# ------------------------------------------------------------
# A. Define the joint classification function
# ------------------------------------------------------------
# Define the four possible outlier categories
outlier_categories <- c(
  "Regular",
  "Boxplot only",
  "Shape only",
  "Both"
)

# Define a function combining the two classifications
classify_joint_outliers <- function(
    boxplot_outlier,
    shape_outlier
) {
  
  # Initialise the classification vector
  classification <- rep(
    NA_character_,
    length(boxplot_outlier)
  )
  
  # Identify observations with valid classifications
  valid <- !is.na(boxplot_outlier) &
    !is.na(shape_outlier)
  
  # Identify regular profiles
  classification[
    valid & !boxplot_outlier & !shape_outlier
  ] <- "Regular"
  
  # Identify profiles detected only by the boxplot
  classification[
    valid & boxplot_outlier & !shape_outlier
  ] <- "Boxplot only"
  
  # Identify profiles detected only by the outliergram
  classification[
    valid & !boxplot_outlier & shape_outlier
  ] <- "Shape only"
  
  # Identify profiles detected by both methods
  classification[
    valid & boxplot_outlier & shape_outlier
  ] <- "Both"
  
  # Return the classification as a factor
  factor(
    classification,
    levels = outlier_categories
  )
}

# ------------------------------------------------------------
# B. Classify absolute and normalised profiles
# ------------------------------------------------------------
# Combine absolute outlier classifications
functional_depth_data$absolute_outlier_class <-
  classify_joint_outliers(
    functional_depth_data$absolute_fbox_outlier,
    functional_depth_data$absolute_shape_outlier
  )

# Combine normalised outlier classifications
functional_depth_data$normalised_outlier_class <-
  classify_joint_outliers(
    functional_depth_data$normalised_fbox_outlier,
    functional_depth_data$normalised_shape_outlier
  )

# Display absolute classification frequencies
print(
  table(
    functional_depth_data$absolute_outlier_class,
    useNA = "ifany"
  )
)

# Display normalised classification frequencies
print(
  table(
    functional_depth_data$normalised_outlier_class,
    useNA = "ifany"
  )
)

# Verify the completeness of the classifications
stopifnot(
  !anyNA(
    functional_depth_data$absolute_outlier_class
  ),
  !anyNA(
    functional_depth_data$normalised_outlier_class[
      valid_shape_profiles
    ]
  ),
  all(is.na(
    functional_depth_data$normalised_outlier_class[
      !valid_shape_profiles
    ]
  ))
)

# ------------------------------------------------------------
# C. Summarise joint classifications by design cell
# ------------------------------------------------------------
# Define a classification summary function
summarise_joint_outliers <- function(
    classification,
    profile_type
) {
  
  # Construct the classification frequency table
  counts <- table(
    factor(
      functional_metadata$design_cell,
      levels = design_cells
    ),
    classification
  )
  
  # Calculate percentages within each design cell
  percentages <- 100 * prop.table(
    counts,
    margin = 1
  )
  
  # Convert frequencies into a data frame
  summary <- as.data.frame(counts)
  
  # Assign informative column names
  names(summary) <- c(
    "Design_cell",
    "Classification",
    "N"
  )
  
  # Add percentages and profile representation
  summary$Percentage <- as.vector(percentages)
  summary$Profile_type <- profile_type
  
  # Verify that percentages sum to 100
  stopifnot(
    all(abs(rowSums(percentages) - 100) < 1e-8)
  )
  
  # Return the numerical summary
  summary
}

# Summarise absolute classifications
absolute_joint_summary <- summarise_joint_outliers(
  functional_depth_data$absolute_outlier_class,
  "Absolute"
)

# Summarise normalised classifications
normalised_joint_summary <- summarise_joint_outliers(
  functional_depth_data$normalised_outlier_class,
  "Normalised"
)

# Combine the two summaries
joint_outlier_summary <- rbind(
  absolute_joint_summary,
  normalised_joint_summary
)

# Reset summary row names
rownames(joint_outlier_summary) <- NULL

# Display the joint classification summary
print(joint_outlier_summary)

# ------------------------------------------------------------
# D. Visualise joint outlier classifications
# ------------------------------------------------------------
# Define colours for the four categories
outlier_colours <- c(
  "Regular" = "#D9D9D9",
  "Boxplot only" = "#E78AAE",
  "Shape only" = "#7952B3",
  "Both" = "#B22222"
)

# Define a function for stacked percentage barplots
plot_joint_outliers <- function(summary, main) {
  
  # Construct the percentage matrix
  percentage_matrix <- xtabs(
    Percentage ~ Classification + Design_cell,
    data = summary
  )
  
  # Preserve the category and design cell ordering
  percentage_matrix <- percentage_matrix[
    outlier_categories,
    design_cells,
    drop = FALSE
  ]
  
  # Draw the stacked percentage barplot
  barplot(
    percentage_matrix,
    col = outlier_colours[outlier_categories],
    border = NA,
    ylim = c(0, 100),
    ylab = "Percentage of profiles (%)",
    main = main,
    names.arg = gsub("_", "\n", design_cells)
  )
}

# Open the graphical output
png(
  file.path(
    functional_figures_dir,
    "joint_outlier_classification.png"
  ),
  width = 2400,
  height = 1400,
  res = 180
)

# Define the two-panel graphical layout
par(
  mfrow = c(1, 2),
  mar = c(5, 5, 4, 2),
  oma = c(4, 0, 0, 0)
)

# Plot absolute classifications
plot_joint_outliers(
  absolute_joint_summary,
  "Absolute outlier classification"
)

# Plot normalised classifications
plot_joint_outliers(
  normalised_joint_summary,
  "Normalised outlier classification"
)

# Add a shared legend below the two panels
par(
  fig = c(0, 1, 0, 1),
  new = TRUE,
  mar = c(0, 0, 0, 0)
)

# Create an empty plotting region for the legend
plot.new()

# Display the classification legend
legend(
  "bottom",
  legend = outlier_categories,
  fill = outlier_colours[outlier_categories],
  border = NA,
  horiz = TRUE,
  bty = "n",
  cex = 0.9,
  inset = 0.02
)

# Close the graphical output
dev.off()

# ------------------------------------------------------------
# E. Save joint outlier classification results
# ------------------------------------------------------------
# Save the updated functional depth dataset
saveRDS(
  functional_depth_data,
  file.path(
    cleaned_dir,
    "functional_depth_data.rds"
  )
)

# Save the joint classification summary
write.csv(
  joint_outlier_summary,
  file.path(
    functional_tables_dir,
    "joint_outlier_summary.csv"
  ),
  row.names = FALSE
)

# Confirm successful joint classification
message(
  "Joint outlier classification completed successfully."
)

# Findings:
# All joint classification and validation checks
# were completed successfully.
#
# Most household-year profiles are classified as
# regular by both functional outlier detection
# methods.
#
# The overall percentage of profiles flagged by
# at least one method decreases from 7.67% for
# absolute profiles to 3.18% for normalised profiles.
#
# For absolute profiles, the outliergram identifies
# 458 potential shape outliers that are not detected
# by the functional boxplot.
#
# The limited overlap between the two methods
# highlights their complementary roles in detecting
# atypical functional observations.
#
# Outlier proportions remain relatively stable
# across years and tariff groups.
#
# No normalised ToU profiles are simultaneously
# classified as outliers by both methods.
#
# One household-year profile cannot be normalised
# because its total consumption is zero.
#
# Differences in detection rates should be
# interpreted cautiously because the thresholds
# depend on the reference distribution.
#
# All identified outliers are retained in the
# analytical dataset for subsequent analyses.

# ============================================================
# 6. FUNCTIONAL SENSITIVITY ANALYSIS
# ============================================================

# ============================================================
# 6.1 SAMPLE SELECTION SENSITIVITY
# ============================================================
# Objective:
# Assess whether the main functional contrasts
# are sensitive to alternative sample selection
# criteria and observation windows.
#
# Preserve the household as the statistical unit
# and use the same profile construction method
# adopted in the primary functional analysis.

# ------------------------------------------------------------
# A. Load alternative analytical samples
# ------------------------------------------------------------
# Load the broader cleaned half-hourly dataset
hh_sensitivity <- readRDS(
  file.path(cleaned_dir, "hh_clean.rds")
)

# Retrieve the sensitivity sample definitions
sensitivity_ids <-
  cleaning_metadata$sensitivity$sensitivity_sample_ids

sensitivity_dates <-
  cleaning_metadata$sensitivity$sensitivity_sample_dates

# Define the sensitivity scenarios
functional_scenarios <- c(
  "Primary",
  "Relaxed_coverage",
  "September_December",
  "October_December",
  "Exclude_persistent_zeros"
)

# Define readable scenario labels
functional_scenario_labels <- c(
  "Primary",
  "Relaxed coverage",
  "September-December",
  "October-December",
  "Exclude persistent zeros"
)

# Verify the availability of all scenarios
stopifnot(
  all(functional_scenarios %in% names(sensitivity_ids)),
  all(functional_scenarios %in% names(sensitivity_dates))
)

# ------------------------------------------------------------
# B. Define the functional sensitivity calculation
# ------------------------------------------------------------
# Define a function to reconstruct functional profiles
calculate_sensitivity_contrasts <- function(
    household_ids,
    selected_dates
) {
  
  # Select the households and dates of the scenario
  selected_rows <-
    hh_sensitivity$LCLid %in% household_ids &
    hh_sensitivity$day %in% selected_dates
  
  # Extract the selected household-day observations
  selected_data <- hh_sensitivity[
    selected_rows,
    c("LCLid", "year", "stdorToU", hh_columns)
  ]
  
  # Construct one mean profile per household-year
  profiles <- aggregate(
    selected_data[, hh_columns],
    by = list(
      LCLid = selected_data$LCLid,
      year = selected_data$year,
      stdorToU = selected_data$stdorToU
    ),
    FUN = mean
  )
  
  # Separate baseline and intervention observations
  baseline <- profiles[profiles$year == 2012, ]
  intervention <- profiles[profiles$year == 2013, ]
  
  # Align households across the two years
  intervention <- intervention[
    match(baseline$LCLid, intervention$LCLid),
  ]
  
  # Verify the paired household structure
  stopifnot(
    nrow(baseline) == length(household_ids),
    identical(baseline$LCLid, intervention$LCLid),
    identical(baseline$stdorToU, intervention$stdorToU)
  )
  
  # Extract the absolute profile matrices
  baseline_absolute <- as.matrix(
    baseline[, hh_columns]
  )
  
  intervention_absolute <- as.matrix(
    intervention[, hh_columns]
  )
  
  # Calculate household-level absolute changes
  absolute_changes <-
    intervention_absolute - baseline_absolute
  
  # Calculate total consumption of each mean profile
  baseline_total <- rowSums(baseline_absolute)
  intervention_total <- rowSums(intervention_absolute)
  
  # Identify households with valid normalised profiles
  valid_normalised <-
    baseline_total > 0 & intervention_total > 0
  
  # Normalise the baseline mean profiles
  baseline_normalised <- sweep(
    baseline_absolute[valid_normalised, , drop = FALSE],
    1,
    baseline_total[valid_normalised],
    "/"
  ) * 100
  
  # Normalise the intervention mean profiles
  intervention_normalised <- sweep(
    intervention_absolute[
      valid_normalised, , drop = FALSE
    ],
    1,
    intervention_total[valid_normalised],
    "/"
  ) * 100
  
  # Calculate household-level normalised changes
  normalised_changes <-
    intervention_normalised - baseline_normalised
  
  # Identify tariff groups
  tariff_group <- baseline$stdorToU
  
  normalised_tariff_group <-
    tariff_group[valid_normalised]
  
  # Calculate the absolute functional contrast
  absolute_contrast <-
    colMeans(
      absolute_changes[tariff_group == "ToU", ,
                       drop = FALSE]
    ) -
    colMeans(
      absolute_changes[tariff_group == "Std", ,
                       drop = FALSE]
    )
  
  # Calculate the normalised functional contrast
  normalised_contrast <-
    colMeans(
      normalised_changes[
        normalised_tariff_group == "ToU", ,
        drop = FALSE
      ]
    ) -
    colMeans(
      normalised_changes[
        normalised_tariff_group == "Std", ,
        drop = FALSE
      ]
    )
  
  # Verify the normalisation constraints
  stopifnot(
    all(abs(rowSums(baseline_normalised) - 100) < 1e-8),
    all(abs(rowSums(intervention_normalised) - 100) < 1e-8),
    abs(sum(normalised_contrast)) < 1e-8
  )
  
  # Return the functional sensitivity results
  list(
    households = nrow(baseline),
    normalised_households = sum(valid_normalised),
    absolute_contrast = absolute_contrast,
    normalised_contrast = normalised_contrast
  )
}

# ------------------------------------------------------------
# C. Calculate contrasts for all scenarios
# ------------------------------------------------------------
# Initialise the sensitivity results list
functional_sensitivity_results <- list()

# Reconstruct and compare the functional profiles
for (scenario in functional_scenarios) {
  
  message("Processing scenario: ", scenario)
  
  functional_sensitivity_results[[scenario]] <-
    calculate_sensitivity_contrasts(
      sensitivity_ids[[scenario]],
      sensitivity_dates[[scenario]]
    )
}

# Extract the absolute contrast curves
absolute_sensitivity_matrix <- sapply(
  functional_sensitivity_results,
  function(x) x$absolute_contrast
)

# Extract the normalised contrast curves
normalised_sensitivity_matrix <- sapply(
  functional_sensitivity_results,
  function(x) x$normalised_contrast
)

# Display the matrix dimensions
print(dim(absolute_sensitivity_matrix))
print(dim(normalised_sensitivity_matrix))

# ------------------------------------------------------------
# D. Summarise functional sensitivity
# ------------------------------------------------------------
# Extract the primary reference contrasts
primary_absolute <-
  absolute_sensitivity_matrix[, "Primary"]

primary_normalised <-
  normalised_sensitivity_matrix[, "Primary"]

# Define the half-hour duration in hours
interval_duration <- 0.5

# Construct the numerical sensitivity summary
functional_sensitivity_summary <- do.call(
  rbind,
  lapply(functional_scenarios, function(scenario) {
    
    result <- functional_sensitivity_results[[scenario]]
    
    data.frame(
      Scenario = scenario,
      Households = result$households,
      Normalised_households = result$normalised_households,
      Daily_consumption_contrast =
        sum(result$absolute_contrast),
      Absolute_L2_deviation = sqrt(
        interval_duration *
          sum(
            (result$absolute_contrast -
               primary_absolute)^2
          )
      ),
      Normalised_L2_deviation = sqrt(
        interval_duration *
          sum(
            (result$normalised_contrast -
               primary_normalised)^2
          )
      ),
      Negative_absolute_intervals_pct =
        100 * mean(result$absolute_contrast < 0)
    )
  })
)

# Display the sensitivity summary
print(functional_sensitivity_summary)

# Verify the primary absolute contrast
primary_absolute_difference <- max(
  abs(
    primary_absolute -
      absolute_change_difference
  )
)

print(primary_absolute_difference)

stopifnot(primary_absolute_difference < 1e-8)

# ------------------------------------------------------------
# E. Visualise functional sensitivity
# ------------------------------------------------------------
# Define the nominal half-hour time grid
sensitivity_time <- seq(0, 23.5, by = 0.5)

# Define common time-axis positions
sensitivity_ticks <- c(0, 4, 8, 12, 16, 20, 23.5)

sensitivity_tick_labels <- c(
  "00:00", "04:00", "08:00", "12:00",
  "16:00", "20:00", "23:30"
)

# Define scenario colours
sensitivity_colours <- c(
  "#7952B3",
  "#E78AAE",
  "#27877D",
  "#D99036",
  "#555555"
)

# Define scenario line types and widths
sensitivity_lty <- c(1, 2, 3, 4, 5)
sensitivity_lwd <- c(3, 2, 2, 2, 2)

# Open the graphical output
png(
  file.path(
    functional_figures_dir,
    "functional_sample_selection_sensitivity.png"
  ),
  width = 2400,
  height = 1500,
  res = 180
)

# Reserve a separate panel for the shared legend
layout(
  matrix(c(1, 2, 3, 3), nrow = 2, byrow = TRUE),
  heights = c(9, 1)
)

# Define the margins for the two main panels
par(
  mar = c(5, 5, 4, 2),
  oma = c(0, 0, 0, 0)
)

# Plot absolute sensitivity contrasts
matplot(
  sensitivity_time,
  absolute_sensitivity_matrix,
  type = "l",
  col = sensitivity_colours,
  lty = sensitivity_lty,
  lwd = sensitivity_lwd,
  xaxt = "n",
  xlab = "Time of day",
  ylab = "ToU - Std change (kWh)",
  main = "Absolute functional sensitivity"
)

axis(
  1,
  at = sensitivity_ticks,
  labels = sensitivity_tick_labels
)

abline(h = 0, col = "grey50", lty = 2)

# Plot normalised sensitivity contrasts
matplot(
  sensitivity_time,
  normalised_sensitivity_matrix,
  type = "l",
  col = sensitivity_colours,
  lty = sensitivity_lty,
  lwd = sensitivity_lwd,
  xaxt = "n",
  xlab = "Time of day",
  ylab = "ToU - Std change (pp)",
  main = "Normalised functional sensitivity"
)

axis(
  1,
  at = sensitivity_ticks,
  labels = sensitivity_tick_labels
)

abline(h = 0, col = "grey50", lty = 2)

# Create a dedicated panel for the shared legend
par(mar = c(0, 0, 0, 0))

plot.new()

legend(
  "center",
  legend = functional_scenario_labels,
  col = sensitivity_colours,
  lty = sensitivity_lty,
  lwd = sensitivity_lwd,
  horiz = TRUE,
  bty = "n",
  cex = 0.8
)

# Close the graphical output
dev.off()
# ------------------------------------------------------------
# F. Save functional sensitivity results
# ------------------------------------------------------------
# Save the numerical sensitivity summary
write.csv(
  functional_sensitivity_summary,
  file.path(
    functional_tables_dir,
    "functional_sample_selection_sensitivity.csv"
  ),
  row.names = FALSE
)

# Save the functional contrast curves
saveRDS(
  functional_sensitivity_results,
  file.path(
    cleaned_dir,
    "functional_sensitivity_results.rds"
  )
)

# Release the broader half-hourly dataset
rm(hh_sensitivity)
gc()

# Confirm successful sensitivity analysis
message(
  "Functional sample selection sensitivity completed."
)

# Findings:
# The absolute and normalised functional contrasts
# exhibit similar temporal patterns across all five
# sensitivity scenarios.
#
# Relaxing the coverage requirements or excluding
# households with persistent zero consumption has
# a limited impact on the main functional results.
#
# Shorter observation windows produce larger
# deviations, particularly during evening hours,
# while preserving the overall temporal pattern.
#
# The daily consumption contrast remains negative
# across all scenarios, ranging from -0.3654 to
# -0.3153 kWh per day.
#
# Between 75% and 81.25% of half-hourly intervals
# exhibit a negative absolute contrast.
#
# These findings support the descriptive robustness
# of both consumption reduction and temporal
# redistribution patterns.
#
# Shorter observation windows modify both the
# household composition and the reference period.
# The results remain exploratory and do not
# establish statistical significance or causality.

# ============================================================
# 6.2 OUTLIER SENSITIVITY
# ============================================================
# Objective:
# Assess whether the main functional contrasts
# are sensitive to the presence of functional
# outliers.
#
# Exclude flagged households from both years
# to preserve the paired study design.
# Keep the original sample as the primary analysis.

# ------------------------------------------------------------
# A. Define the outlier sensitivity scenarios
# ------------------------------------------------------------
# Define the alternative scenarios
outlier_scenarios <- c(
  "Primary",
  "Exclude_boxplot",
  "Exclude_shape",
  "Exclude_all"
)

# Define readable scenario labels
outlier_scenario_labels <- c(
  "Primary",
  "Exclude boxplot outliers",
  "Exclude shape outliers",
  "Exclude all outliers"
)

# Verify the alignment of profiles and metadata
stopifnot(
  nrow(absolute_profiles) == nrow(functional_depth_data),
  nrow(normalised_profiles) == nrow(functional_depth_data),
  ncol(absolute_profiles) == 48,
  ncol(normalised_profiles) == 48
)

# ------------------------------------------------------------
# B. Define the outlier sensitivity calculation
# ------------------------------------------------------------
# Define a function to calculate paired contrasts
calculate_outlier_sensitivity <- function(
    profiles,
    boxplot_flags,
    shape_flags
) {
  
  # Identify profiles with valid functional observations
  valid_profiles <- apply(
    profiles,
    1,
    function(x) all(is.finite(x))
  )
  
  # Identify baseline and intervention rows
  baseline_idx <- which(
    functional_depth_data$year == 2012 &
      valid_profiles
  )
  
  intervention_idx <- which(
    functional_depth_data$year == 2013 &
      valid_profiles
  )
  
  # Identify households with valid profiles in both years
  paired_ids <- intersect(
    functional_depth_data$LCLid[baseline_idx],
    functional_depth_data$LCLid[intervention_idx]
  )
  
  # Align baseline and intervention profiles
  baseline_idx <- baseline_idx[
    match(
      paired_ids,
      functional_depth_data$LCLid[baseline_idx]
    )
  ]
  
  intervention_idx <- intervention_idx[
    match(
      paired_ids,
      functional_depth_data$LCLid[intervention_idx]
    )
  ]
  
  # Verify the paired household structure
  stopifnot(
    !anyDuplicated(paired_ids),
    identical(
      functional_depth_data$LCLid[baseline_idx],
      functional_depth_data$LCLid[intervention_idx]
    ),
    identical(
      functional_depth_data$stdorToU[baseline_idx],
      functional_depth_data$stdorToU[intervention_idx]
    )
  )
  
  # Identify households flagged in either year
  boxplot_households <-
    boxplot_flags[baseline_idx] |
    boxplot_flags[intervention_idx]
  
  shape_households <-
    shape_flags[baseline_idx] |
    shape_flags[intervention_idx]
  
  # Verify the availability of outlier classifications
  stopifnot(
    !anyNA(boxplot_households),
    !anyNA(shape_households)
  )
  
  # Define household inclusion criteria
  scenario_inclusion <- list(
    Primary = rep(TRUE, length(paired_ids)),
    Exclude_boxplot = !boxplot_households,
    Exclude_shape = !shape_households,
    Exclude_all = !(boxplot_households | shape_households)
  )
  
  # Calculate household-level functional changes
  changes <-
    profiles[intervention_idx, , drop = FALSE] -
    profiles[baseline_idx, , drop = FALSE]
  
  # Retrieve the tariff group of each household
  tariff_group <-
    functional_depth_data$stdorToU[baseline_idx]
  
  # Calculate the contrast for each scenario
  results <- lapply(
    scenario_inclusion,
    function(keep) {
      
      # Identify retained households by tariff group
      std_idx <- keep & tariff_group == "Std"
      tou_idx <- keep & tariff_group == "ToU"
      
      # Verify that both tariff groups remain represented
      stopifnot(any(std_idx), any(tou_idx))
      
      # Calculate the mean functional contrast
      contrast <-
        colMeans(changes[tou_idx, , drop = FALSE]) -
        colMeans(changes[std_idx, , drop = FALSE])
      
      # Return the sample size and functional contrast
      list(
        households = sum(keep),
        Std_N = sum(std_idx),
        ToU_N = sum(tou_idx),
        excluded = sum(!keep),
        retained_ids = paired_ids[keep],
        contrast = contrast
      )
    }
  )
  
  return(results)
}

# ------------------------------------------------------------
# C. Calculate absolute and normalised sensitivity
# ------------------------------------------------------------
# Calculate sensitivity for absolute profiles
absolute_outlier_sensitivity <-
  calculate_outlier_sensitivity(
    absolute_profiles,
    functional_depth_data$absolute_fbox_outlier,
    functional_depth_data$absolute_shape_outlier
  )

# Calculate sensitivity for normalised profiles
normalised_outlier_sensitivity <-
  calculate_outlier_sensitivity(
    normalised_profiles,
    functional_depth_data$normalised_fbox_outlier,
    functional_depth_data$normalised_shape_outlier
  )

# Extract the absolute functional contrasts
absolute_outlier_matrix <- sapply(
  absolute_outlier_sensitivity,
  function(x) x$contrast
)

# Extract the normalised functional contrasts
normalised_outlier_matrix <- sapply(
  normalised_outlier_sensitivity,
  function(x) x$contrast
)

# Verify the primary absolute contrast
absolute_outlier_validation <- max(
  abs(
    absolute_outlier_matrix[, "Primary"] -
      primary_absolute
  )
)

# Verify the primary normalised contrast
normalised_outlier_validation <- max(
  abs(
    normalised_outlier_matrix[, "Primary"] -
      primary_normalised
  )
)

# Display the validation results
print(absolute_outlier_validation)
print(normalised_outlier_validation)

# Confirm consistency with the primary analysis
stopifnot(
  absolute_outlier_validation < 1e-8,
  normalised_outlier_validation < 1e-8,
  all(abs(colSums(normalised_outlier_matrix)) < 1e-8)
)

# ------------------------------------------------------------
# D. Summarise outlier sensitivity
# ------------------------------------------------------------
# Define a function to summarise the sensitivity results
summarise_outlier_sensitivity <- function(
    results,
    profile_type
) {
  
  # Extract the primary reference contrast
  reference <- results[["Primary"]]$contrast
  
  # Extract the original sample size
  primary_n <- results[["Primary"]]$households
  
  # Construct the numerical sensitivity summary
  do.call(
    rbind,
    lapply(names(results), function(scenario) {
      
      result <- results[[scenario]]
      
      data.frame(
        Profile_type = profile_type,
        Scenario = scenario,
        Households = result$households,
        Std_N = result$Std_N,
        ToU_N = result$ToU_N,
        Excluded = result$excluded,
        Excluded_pct =
          100 * result$excluded / primary_n,
        Daily_consumption_contrast =
          if (profile_type == "Absolute") {
            sum(result$contrast)
          } else {
            NA_real_
          },
        L2_deviation = sqrt(
          0.5 * sum((result$contrast - reference)^2)
        ),
        Negative_intervals_pct =
          100 * mean(result$contrast < 0)
      )
    })
  )
}

# Summarise absolute and normalised sensitivity
outlier_sensitivity_summary <- rbind(
  summarise_outlier_sensitivity(
    absolute_outlier_sensitivity,
    "Absolute"
  ),
  summarise_outlier_sensitivity(
    normalised_outlier_sensitivity,
    "Normalised"
  )
)

# Display the numerical results
print(outlier_sensitivity_summary)

# ------------------------------------------------------------
# E. Visualise outlier sensitivity
# ------------------------------------------------------------
# Define scenario colours
outlier_sensitivity_colours <- c(
  "#7952B3",
  "#E78AAE",
  "#27877D",
  "#555555"
)

# Define scenario line types and widths
outlier_sensitivity_lty <- c(1, 2, 3, 4)
outlier_sensitivity_lwd <- c(3, 2, 2, 2)

# Open the graphical output
png(
  file.path(
    functional_figures_dir,
    "functional_outlier_sensitivity.png"
  ),
  width = 2400,
  height = 1500,
  res = 180
)

# Reserve a separate panel for the shared legend
layout(
  matrix(c(1, 2, 3, 3), nrow = 2, byrow = TRUE),
  heights = c(9, 1)
)

# Define the margins for the main panels
par(
  mar = c(5, 5, 4, 2),
  oma = c(0, 0, 0, 0)
)

# Plot absolute functional sensitivity
matplot(
  sensitivity_time,
  absolute_outlier_matrix,
  type = "l",
  col = outlier_sensitivity_colours,
  lty = outlier_sensitivity_lty,
  lwd = outlier_sensitivity_lwd,
  xaxt = "n",
  xlab = "Time of day",
  ylab = "ToU - Std change (kWh)",
  main = "Absolute outlier sensitivity"
)

axis(
  1,
  at = sensitivity_ticks,
  labels = sensitivity_tick_labels
)

abline(h = 0, col = "grey50", lty = 2)

# Plot normalised functional sensitivity
matplot(
  sensitivity_time,
  normalised_outlier_matrix,
  type = "l",
  col = outlier_sensitivity_colours,
  lty = outlier_sensitivity_lty,
  lwd = outlier_sensitivity_lwd,
  xaxt = "n",
  xlab = "Time of day",
  ylab = "ToU - Std change (pp)",
  main = "Normalised outlier sensitivity"
)

axis(
  1,
  at = sensitivity_ticks,
  labels = sensitivity_tick_labels
)

abline(h = 0, col = "grey50", lty = 2)

# Create a dedicated panel for the shared legend
par(mar = c(0, 0, 0, 0))

plot.new()

legend(
  "center",
  legend = outlier_scenario_labels,
  col = outlier_sensitivity_colours,
  lty = outlier_sensitivity_lty,
  lwd = outlier_sensitivity_lwd,
  horiz = TRUE,
  bty = "n",
  cex = 0.8
)

# Close the graphical output
dev.off()

# ------------------------------------------------------------
# F. Save outlier sensitivity results
# ------------------------------------------------------------
# Save the numerical sensitivity summary
write.csv(
  outlier_sensitivity_summary,
  file.path(
    functional_tables_dir,
    "functional_outlier_sensitivity.csv"
  ),
  row.names = FALSE
)

# Save the functional sensitivity results
saveRDS(
  list(
    absolute = absolute_outlier_sensitivity,
    normalised = normalised_outlier_sensitivity,
    summary = outlier_sensitivity_summary
  ),
  file.path(
    cleaned_dir,
    "functional_outlier_sensitivity.rds"
  )
)

# Confirm successful outlier sensitivity analysis
message("Functional outlier sensitivity completed.")

# Findings:
# All validation checks were successfully passed.
# The primary functional contrasts were reproduced
# up to numerical precision.
#
# The absolute daily consumption contrast remains
# negative across all outlier sensitivity scenarios,
# ranging from -0.3153 to -0.1913 kWh per day.
#
# Excluding all absolute functional outliers removes
# 387 households (9.85%) and reduces the magnitude
# of the primary contrast by approximately 39.3%.
# The direction of the result is therefore robust,
# although its magnitude is sensitive to outliers.
#
# The normalised contrasts preserve their general
# temporal pattern across the alternative scenarios,
# suggesting that the observed relative redistribution
# of consumption is not entirely driven by outliers.
#
# The pronounced negative contrast at midnight
# becomes substantially smaller after excluding
# functional outliers, indicating that this local
# feature is strongly influenced by atypical profiles.
#
# The original sample is retained as the primary
# analysis. Outlier exclusions are used exclusively
# for sensitivity assessment, since conditioning on
# post-intervention behaviour may introduce bias.
#
# These findings are descriptive and do not establish
# statistical significance or a causal tariff effect.