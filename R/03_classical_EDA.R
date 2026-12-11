# ============================================================
# NONPARAMETRIC STATISTICS - PROJECT ON THE ENERGY MARKET
# 03. CLASSICAL EDA
# ============================================================

# ============================================================
# 0. SETUP
# ============================================================
# Objective:
# Load the validated analytical datasets and
# methodological information required for
# classical exploratory data analysis.
#
# Prepare the directories for storing
# exploratory figures and summary tables.

# ------------------------------------------------------------
# A. Load project settings
# ------------------------------------------------------------
# Load the general project configuration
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

# Verify the availability of the required files
stopifnot(all(file.exists(required_files)))

# ------------------------------------------------------------
# B. Load analytical datasets
# ------------------------------------------------------------
# Load the primary household sample
household_final <- readRDS(
  file.path(cleaned_dir, "household_final.rds")
)

# Load the primary consumption dataset
hh_final <- readRDS(
  file.path(cleaned_dir, "hh_final.rds")
)

# Load methodological and auxiliary information
cleaning_metadata <- readRDS(
  file.path(cleaned_dir, "cleaning_metadata.rds")
)

# Inspect the dimensions of the analytical datasets
dim(household_final)
dim(hh_final)

# Inspect the available metadata
names(cleaning_metadata)

# ------------------------------------------------------------
# C. Define analytical settings
# ------------------------------------------------------------
# Extract the half-hourly consumption variables
hh_columns <- cleaning_metadata$hh_columns

# Extract the primary analytical window
preferred_window <-
  cleaning_metadata$validation$preferred_window

# Extract the analytical years
analysis_years <-
  cleaning_metadata$validation$analysis_years

# Extract the analytical months
analysis_months <-
  cleaning_metadata$validation$analysis_months

# Extract the valid socioeconomic groups
valid_acorn_groups <-
  cleaning_metadata$valid_acorn_groups

# Define the order of the four design cells
design_cells <- c(
  "Std_2012",
  "Std_2013",
  "ToU_2012",
  "ToU_2013"
)

# Inspect the analytical settings
print(
  list(
    analytical_window = preferred_window,
    analytical_years = analysis_years,
    analytical_months = analysis_months,
    socioeconomic_groups = valid_acorn_groups,
    design_cells = design_cells,
    half_hourly_variables = length(hh_columns)
  )
)

# ------------------------------------------------------------
# D. Prepare output directories
# ------------------------------------------------------------
# Define the directory for exploratory figures
eda_figures_dir <- file.path(
  results_dir,
  "Figures",
  "Classical_EDA"
)

# Define the directory for exploratory tables
eda_tables_dir <- file.path(
  results_dir,
  "Tables",
  "Classical_EDA"
)

# Create the output directories if necessary
dir.create(
  eda_figures_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  eda_tables_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Verify the availability of the output directories
stopifnot(
  dir.exists(eda_figures_dir),
  dir.exists(eda_tables_dir)
)

# Confirm successful completion of the setup
message("Classical EDA setup successfully completed.")

# Findings:
# All cleaned analytical datasets and methodological
# information were successfully loaded.
#
# The primary sample includes 3,930 households and
# 1,437,082 daily consumption profiles, each containing
# 48 half-hourly measurements.
#
# The analysis focuses on July-December 2012 and 2013,
# considering four design cells and three socioeconomic
# groups.
#
# The output directories were successfully prepared.

# ============================================================
# 1. SAMPLE DESCRIPTION
# ============================================================
# Objective:
# Provide a concise overview of the primary analytical
# sample in terms of household characteristics,
# socioeconomic composition and available daily profiles.
#
# Describe the structure of the four design cells
# before investigating electricity consumption.

# ------------------------------------------------------------
# A. Household composition by tariff group
# ------------------------------------------------------------
# Count households by tariff group
household_counts <- table(household_final$stdorToU)

# Calculate the relative frequencies
household_percentages <- prop.table(household_counts) * 100

# Combine counts and percentages
household_sample_summary <- data.frame(
  Tariff_group = names(household_counts),
  Households = as.integer(household_counts),
  Percentage = round(as.numeric(household_percentages), 2)
)

# Display the household sample composition
print(household_sample_summary)

# ------------------------------------------------------------
# B. Socioeconomic composition
# ------------------------------------------------------------
# Count households by tariff and socioeconomic group
acorn_counts <- table(
  household_final$stdorToU,
  factor(
    household_final$Acorn_grouped,
    levels = valid_acorn_groups
  )
)

# Calculate socioeconomic proportions within tariff groups
acorn_percentages <- prop.table(acorn_counts, margin = 1) * 100

# Display absolute and relative frequencies
print(acorn_counts)
print(round(acorn_percentages, 2))

# Combine counts and percentages into a summary table
acorn_sample_summary <- as.data.frame(acorn_counts)

# Assign informative column names
names(acorn_sample_summary) <- c(
  "Tariff_group",
  "ACORN_group",
  "Households"
)

# Add within-group percentages
acorn_sample_summary$Percentage <- round(
  as.vector(acorn_percentages),
  2
)

# Display the socioeconomic sample summary
print(acorn_sample_summary)

# ------------------------------------------------------------
# C. Composition of the four design cells
# ------------------------------------------------------------
# Count daily profiles in each design cell
profile_counts <- table(
  factor(hh_final$design_cell, levels = design_cells)
)

# Count distinct households in each design cell
design_household_counts <- sapply(
  design_cells,
  function(cell) {
    length(unique(
      hh_final$LCLid[hh_final$design_cell == cell]
    ))
  }
)

# Construct the design cell summary
design_cell_summary <- data.frame(
  Design_cell = design_cells,
  Households = as.integer(design_household_counts),
  Daily_profiles = as.integer(profile_counts)
)

# Calculate the average number of profiles per household
design_cell_summary$Mean_profiles_per_household <- round(
  design_cell_summary$Daily_profiles /
    design_cell_summary$Households,
  2
)

# Display the design cell summary
print(design_cell_summary)

# ------------------------------------------------------------
# D. Export summary tables
# ------------------------------------------------------------
# Save the household sample summary
write.csv(
  household_sample_summary,
  file.path(eda_tables_dir, "household_sample_summary.csv"),
  row.names = FALSE
)

# Save the socioeconomic sample summary
write.csv(
  acorn_sample_summary,
  file.path(eda_tables_dir, "acorn_sample_summary.csv"),
  row.names = FALSE
)

# Save the design cell summary
write.csv(
  design_cell_summary,
  file.path(eda_tables_dir, "design_cell_summary.csv"),
  row.names = FALSE
)

# Findings:
# The primary sample includes 3,135 Standard
# households (79.77%) and 795 ToU households (20.23%).
#
# The socioeconomic composition differs between
# tariff groups. The ToU group has a higher
# proportion of Affluent households and a lower
# proportion of Adversity households, while the
# Comfortable group is similarly represented.
#
# These differences motivate socioeconomic
# stratification in the subsequent analyses.
#
# The same households are observed in both years.
# All four design cells contain approximately
# 183 daily profiles per household, indicating
# comparable temporal coverage.

# ============================================================
# 2. DESCRIPTIVE STATISTICS
# ============================================================
# Objective:
# Investigate the main characteristics of household
# electricity consumption using classical descriptive
# statistics.
#
# Distinguish within-household variability from
# between-households variability and compare
# consumption across tariff groups, years and
# socioeconomic categories.

# ============================================================
# 2.1 HOUSEHOLD-LEVEL INDICATORS
# ============================================================
# Objective:
# Construct household-year consumption indicators
# to describe consumption levels, variability
# and peak concentration.
#
# Preserve the household as the statistical unit
# and prepare the data for subsequent multivariate
# exploratory analysis.

# ------------------------------------------------------------
# A. Define daily peak concentration
# ------------------------------------------------------------
# Initialise the peak-to-total ratio as missing
hh_final$peak_to_total_ratio <- NA_real_

# Identify days with positive total consumption
positive_days <- hh_final$daily_total > 0

# Calculate the percentage of daily consumption
# concentrated in the maximum half-hourly interval
hh_final$peak_to_total_ratio[positive_days] <-
  100 * hh_final$daily_peak[positive_days] /
  hh_final$daily_total[positive_days]

# Inspect the distribution of the daily ratio
summary(hh_final$peak_to_total_ratio)

# ------------------------------------------------------------
# B. Construct household-year indicators
# ------------------------------------------------------------
# Group daily profiles by household and year
household_year_indices <- split(
  seq_len(nrow(hh_final)),
  list(hh_final$LCLid, hh_final$year),
  drop = TRUE
)

# Calculate descriptive indicators for each household-year
household_year_results <- lapply(
  household_year_indices,
  function(idx) {
    
    # Extract daily consumption and peak values
    daily_values <- hh_final$daily_total[idx]
    peak_values <- hh_final$daily_peak[idx]
    peak_ratios <- hh_final$peak_to_total_ratio[idx]
    
    # Construct household-year descriptive indicators
    data.frame(
      LCLid = hh_final$LCLid[idx[1]],
      year = hh_final$year[idx[1]],
      stdorToU = hh_final$stdorToU[idx[1]],
      Acorn_grouped = hh_final$Acorn_grouped[idx[1]],
      design_cell = hh_final$design_cell[idx[1]],
      n_days = length(idx),
      mean_daily_consumption = mean(daily_values),
      median_daily_consumption = median(daily_values),
      variance_daily_consumption = var(daily_values),
      sd_daily_consumption = sd(daily_values),
      iqr_daily_consumption = IQR(daily_values),
      mean_daily_peak = mean(peak_values),
      mean_peak_to_total_ratio = if (
        all(is.na(peak_ratios))
      ) {
        NA_real_
      } else {
        mean(peak_ratios, na.rm = TRUE)
      }
    )
  }
)

# Combine the household-year results
household_year_indicators <- do.call(
  rbind,
  household_year_results
)

# Reset row names
rownames(household_year_indicators) <- NULL

# Remove temporary objects
rm(household_year_indices, household_year_results)

# ------------------------------------------------------------
# C. Inspect household-year indicators
# ------------------------------------------------------------
# Inspect the dimensions of the new dataset
dim(household_year_indicators)

# Inspect the first household-year observations
head(household_year_indicators)

# Inspect the distributions of the indicators
summary(household_year_indicators[, 6:13])

# Count household-year observations by design cell
print(table(household_year_indicators$design_cell))

# Identify missing values in the indicators
print(colSums(is.na(household_year_indicators)))

# Verify the household-year structure
stopifnot(
  nrow(household_year_indicators) ==
    nrow(household_final) * length(analysis_years),
  !anyDuplicated(
    household_year_indicators[, c("LCLid", "year")]
  )
)

# ------------------------------------------------------------
# D. Save household-year indicators
# ------------------------------------------------------------
# Save the indicators for subsequent exploratory analyses
saveRDS(
  household_year_indicators,
  file.path(cleaned_dir, "household_year_indicators.rds")
)

# Findings:
# A total of 7,860 household-year observations were
# constructed, preserving the household as the
# statistical unit and distinguishing the two years.
#
# The daily peak-to-total ratio ranges from 2.08%
# to 100%, with a median of 7.68%. The 4,783 missing
# ratios correspond to entirely zero-consumption days.
#
# Mean values consistently exceed median values
# across consumption indicators, suggesting
# right-skewed distributions.
#
# Within-household consumption variability shows
# substantial heterogeneity, motivating the use of
# robust statistics and depth-based methods.
#
# Only one household-year has an undefined mean
# peak-to-total ratio due to entirely zero
# consumption throughout the observed period.
#
# All household-year indicators were successfully
# constructed and saved for subsequent analyses.

# ============================================================
# 2.2 DESCRIPTIVE STATISTICS BY TARIFF GROUP AND YEAR
# ============================================================
# Objective:
# Compare household consumption levels, variability
# and peak concentration across the four design cells.
#
# Investigate descriptive differences between tariff
# groups and changes between 2012 and 2013.

# ------------------------------------------------------------
# A. Define the indicators to summarise
# ------------------------------------------------------------
# Select the household-level consumption indicators
descriptive_indicators <- c(
  "mean_daily_consumption",
  "median_daily_consumption",
  "variance_daily_consumption",
  "sd_daily_consumption",
  "iqr_daily_consumption",
  "mean_daily_peak",
  "mean_peak_to_total_ratio"
)

# Define a function to calculate descriptive statistics
descriptive_summary <- function(x) {
  
  # Remove undefined indicator values
  x <- x[!is.na(x)]
  
  # Calculate classical and robust statistics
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

# ------------------------------------------------------------
# B. Calculate statistics by design cell
# ------------------------------------------------------------
# Calculate descriptive statistics for each indicator
# within each design cell
design_descriptive_results <- lapply(
  design_cells,
  function(cell) {
    
    # Select the household-year observations
    cell_data <- household_year_indicators[
      household_year_indicators$design_cell == cell,
    ]
    
    # Calculate statistics for the selected indicators
    indicator_results <- lapply(
      descriptive_indicators,
      function(indicator) {
        
        # Construct the descriptive summary
        data.frame(
          Design_cell = cell,
          Indicator = indicator,
          as.list(
            descriptive_summary(cell_data[[indicator]])
          )
        )
      }
    )
    
    # Combine the indicator summaries
    do.call(rbind, indicator_results)
  }
)

# Combine the four design cell summaries
design_descriptive_summary <- do.call(
  rbind,
  design_descriptive_results
)

# Reset row names
rownames(design_descriptive_summary) <- NULL

# Display the complete descriptive summary
print(design_descriptive_summary, digits = 4)

# ------------------------------------------------------------
# C. Compare the main consumption characteristics
# ------------------------------------------------------------
# Select the main indicators for interpretation
main_indicators <- c(
  "mean_daily_consumption",
  "sd_daily_consumption",
  "mean_daily_peak",
  "mean_peak_to_total_ratio"
)

# Construct a compact descriptive comparison
main_descriptive_comparison <-
  design_descriptive_summary[
    design_descriptive_summary$Indicator %in%
      main_indicators,
    c(
      "Design_cell",
      "Indicator",
      "N",
      "Mean",
      "SD",
      "Median",
      "IQR"
    )
  ]

# Display the main descriptive comparison
print(main_descriptive_comparison, digits = 4)

# ------------------------------------------------------------
# D. Compare changes between 2012 and 2013
# ------------------------------------------------------------
# Extract the group means for each year and tariff group
descriptive_changes <- lapply(
  main_indicators,
  function(indicator) {
    
    # Extract the mean of the selected indicator
    cell_means <- setNames(
      design_descriptive_summary$Mean[
        design_descriptive_summary$Indicator == indicator
      ],
      design_descriptive_summary$Design_cell[
        design_descriptive_summary$Indicator == indicator
      ]
    )
    
    # Calculate the changes within each tariff group
    std_change <-
      cell_means["Std_2013"] - cell_means["Std_2012"]
    
    tou_change <-
      cell_means["ToU_2013"] - cell_means["ToU_2012"]
    
    # Construct the descriptive change comparison
    data.frame(
      Indicator = indicator,
      Std_2012 = unname(cell_means["Std_2012"]),
      Std_2013 = unname(cell_means["Std_2013"]),
      Std_change = unname(std_change),
      ToU_2012 = unname(cell_means["ToU_2012"]),
      ToU_2013 = unname(cell_means["ToU_2013"]),
      ToU_change = unname(tou_change),
      Difference_in_changes = unname(
        tou_change - std_change
      )
    )
  }
)

# Combine the descriptive change comparisons
descriptive_change_summary <- do.call(
  rbind,
  descriptive_changes
)

# Display the changes between years
print(descriptive_change_summary, digits = 4)

# ------------------------------------------------------------
# E. Export descriptive statistics
# ------------------------------------------------------------
# Save the complete descriptive summary
write.csv(
  design_descriptive_summary,
  file.path(
    eda_tables_dir,
    "design_descriptive_summary.csv"
  ),
  row.names = FALSE
)

# Save the main descriptive comparison
write.csv(
  main_descriptive_comparison,
  file.path(
    eda_tables_dir,
    "main_descriptive_comparison.csv"
  ),
  row.names = FALSE
)

# Save the descriptive changes between years
write.csv(
  descriptive_change_summary,
  file.path(
    eda_tables_dir,
    "descriptive_change_summary.csv"
  ),
  row.names = FALSE
)

# Findings:
# Mean daily consumption decreases in both tariff
# groups between 2012 and 2013, with a larger
# reduction in the ToU group (6.80%) than in the
# Standard group (3.15%).
#
# The descriptive difference in changes corresponds
# to an additional reduction of approximately
# 0.315 kWh per household per day in the ToU group.
#
# Between-households consumption variance remains
# stable in the Standard group but decreases in
# the ToU group. Within-household variability also
# decreases more substantially in the ToU group.
#
# Absolute daily peaks decrease more in the ToU
# group, while relative peak concentration remains
# approximately stable in both groups.
#
# These findings suggest differences in consumption
# behaviour but do not establish statistical
# significance, causality or load shifting.
#
# Baseline differences motivate the use of a
# Difference-in-Differences framework.

# ============================================================
# 2.3 DESCRIPTIVE STATISTICS BY SOCIOECONOMIC GROUP
# ============================================================
# Objective:
# Investigate socioeconomic differences in consumption
# levels, variability and peak concentration.
#
# Explore whether changes between 2012 and 2013
# differ across ACORN groups.

# ------------------------------------------------------------
# A. Define socioeconomic design cells
# ------------------------------------------------------------
# Construct all tariff-year and ACORN combinations
acorn_design_cells <- expand.grid(
  Design_cell = design_cells,
  ACORN_group = valid_acorn_groups,
  stringsAsFactors = FALSE
)

# Display the socioeconomic design cells
print(acorn_design_cells)

# ------------------------------------------------------------
# B. Calculate socioeconomic descriptive statistics
# ------------------------------------------------------------
# Calculate descriptive statistics within each
# socioeconomic design cell
acorn_descriptive_results <- lapply(
  seq_len(nrow(acorn_design_cells)),
  function(i) {
    
    # Identify the design cell and ACORN group
    cell <- acorn_design_cells$Design_cell[i]
    group <- acorn_design_cells$ACORN_group[i]
    
    # Select the corresponding household-year observations
    group_data <- household_year_indicators[
      household_year_indicators$design_cell == cell &
        household_year_indicators$Acorn_grouped == group,
    ]
    
    # Summarise the main consumption indicators
    indicator_results <- lapply(
      main_indicators,
      function(indicator) {
        
        # Construct the descriptive summary
        data.frame(
          Design_cell = cell,
          ACORN_group = group,
          Indicator = indicator,
          as.list(
            descriptive_summary(group_data[[indicator]])
          )
        )
      }
    )
    
    # Combine the indicator summaries
    do.call(rbind, indicator_results)
  }
)

# Combine the socioeconomic descriptive summaries
acorn_descriptive_summary <- do.call(
  rbind,
  acorn_descriptive_results
)

# Reset row names
rownames(acorn_descriptive_summary) <- NULL

# Display the main descriptive statistics
print(
  acorn_descriptive_summary[
    , c(
      "Design_cell",
      "ACORN_group",
      "Indicator",
      "N",
      "Mean",
      "SD",
      "Median",
      "IQR"
    )
  ],
  digits = 4
)

# ------------------------------------------------------------
# C. Compare socioeconomic changes between years
# ------------------------------------------------------------
# Calculate descriptive changes separately by ACORN group
acorn_change_results <- lapply(
  valid_acorn_groups,
  function(group) {
    
    # Select the socioeconomic group
    group_summary <- acorn_descriptive_summary[
      acorn_descriptive_summary$ACORN_group == group,
    ]
    
    # Compare temporal changes for each indicator
    indicator_changes <- lapply(
      main_indicators,
      function(indicator) {
        
        # Extract the four design cell means
        indicator_data <- group_summary[
          group_summary$Indicator == indicator,
        ]
        
        cell_means <- setNames(
          indicator_data$Mean,
          indicator_data$Design_cell
        )
        
        # Calculate changes within tariff groups
        std_change <-
          cell_means["Std_2013"] - cell_means["Std_2012"]
        
        tou_change <-
          cell_means["ToU_2013"] - cell_means["ToU_2012"]
        
        # Construct the socioeconomic change comparison
        data.frame(
          ACORN_group = group,
          Indicator = indicator,
          Std_2012 = unname(cell_means["Std_2012"]),
          Std_2013 = unname(cell_means["Std_2013"]),
          Std_change = unname(std_change),
          ToU_2012 = unname(cell_means["ToU_2012"]),
          ToU_2013 = unname(cell_means["ToU_2013"]),
          ToU_change = unname(tou_change),
          Difference_in_changes = unname(
            tou_change - std_change
          )
        )
      }
    )
    
    # Combine the indicator comparisons
    do.call(rbind, indicator_changes)
  }
)

# Combine the socioeconomic change comparisons
acorn_change_summary <- do.call(
  rbind,
  acorn_change_results
)

# Reset row names
rownames(acorn_change_summary) <- NULL

# Display the socioeconomic changes
print(acorn_change_summary, digits = 4)

# ------------------------------------------------------------
# D. Compare relative consumption changes
# ------------------------------------------------------------
# Select the mean daily consumption indicator
acorn_consumption_changes <- acorn_change_summary[
  acorn_change_summary$Indicator ==
    "mean_daily_consumption",
]

# Calculate percentage changes within tariff groups
acorn_consumption_changes$Std_change_pct <-
  100 * acorn_consumption_changes$Std_change /
  acorn_consumption_changes$Std_2012

acorn_consumption_changes$ToU_change_pct <-
  100 * acorn_consumption_changes$ToU_change /
  acorn_consumption_changes$ToU_2012

# Display the absolute and relative consumption changes
print(acorn_consumption_changes, digits = 4)

# ------------------------------------------------------------
# E. Export socioeconomic descriptive statistics
# ------------------------------------------------------------
# Save the socioeconomic descriptive summary
write.csv(
  acorn_descriptive_summary,
  file.path(
    eda_tables_dir,
    "acorn_descriptive_summary.csv"
  ),
  row.names = FALSE
)

# Save the socioeconomic change comparison
write.csv(
  acorn_change_summary,
  file.path(
    eda_tables_dir,
    "acorn_change_summary.csv"
  ),
  row.names = FALSE
)

# Save the absolute and relative consumption changes
write.csv(
  acorn_consumption_changes,
  file.path(
    eda_tables_dir,
    "acorn_consumption_changes.csv"
  ),
  row.names = FALSE
)

# Findings:
# A socioeconomic gradient in mean daily consumption
# is observed in both tariff groups, with Affluent
# households consuming more on average, followed by
# Comfortable and Adversity households.
#
# Baseline consumption differences between tariff
# groups persist within each socioeconomic category.
#
# All three ACORN groups exhibit a larger consumption
# reduction among ToU households than among Standard
# households between 2012 and 2013.
#
# The descriptive differences in changes are negative
# across all socioeconomic categories, ranging from
# approximately -0.254 to -0.326 kWh per household
# per day.
#
# Within-household variability and absolute daily
# peaks also decrease more in the ToU group across
# all socioeconomic categories.
#
# Relative peak concentration shows limited changes
# and no consistent socioeconomic pattern.
#
# These findings motivate further investigation of
# socioeconomic heterogeneity, without establishing
# statistically significant differences or causal
# effects.

# ============================================================
# 3. CLASSICAL GRAPHICAL ANALYSIS
# ============================================================
# Objective:
# Explore consumption distributions, individual changes
# and relationships between household-level indicators
# using classical graphical methods.

# ============================================================
# 3.1 BOXPLOTS AND DENSITY PLOTS
# ============================================================
# Objective:
# Compare household consumption distributions across
# tariff groups and years, investigating asymmetry,
# dispersion and potential extreme observations.

# ------------------------------------------------------------
# A. Define graphical settings
# ------------------------------------------------------------
# Define consistent colours for the tariff groups
tariff_colours <- c(
  Std = "#E78AAE",
  ToU = "#7952B3"
)

# Assign colours to the four design cells
design_colours <- setNames(
  rep(unname(tariff_colours), each = 2),
  design_cells
)

# Ensure the correct ordering of the design cells
household_year_indicators$design_cell <- factor(
  household_year_indicators$design_cell,
  levels = design_cells
)

# ------------------------------------------------------------
# B. Boxplots of mean daily consumption
# ------------------------------------------------------------
# Open the graphical output file
png(
  file.path(
    eda_figures_dir,
    "mean_daily_consumption_boxplots.png"
  ),
  width = 1800,
  height = 1000,
  res = 180
)

# Set a two-panel graphical layout
par(mfrow = c(1, 2))

# Plot the complete consumption distributions
boxplot(
  mean_daily_consumption ~ design_cell,
  data = household_year_indicators,
  col = unname(design_colours),
  main = "Full consumption distributions",
  xlab = "Design cell",
  ylab = "Mean daily consumption (kWh)",
  outline = TRUE,
  names = c("Std 2012", "Std 2013",
            "ToU 2012", "ToU 2013"),
  cex.axis = 0.8
)

# Display a zoomed version of the same boxplots
boxplot(
  mean_daily_consumption ~ design_cell,
  data = household_year_indicators,
  col = unname(design_colours),
  main = "Central consumption distributions",
  xlab = "Design cell",
  ylab = "Mean daily consumption (kWh)",
  ylim = c(0, 30),
  outline = TRUE,
  names = c("Std 2012", "Std 2013",
            "ToU 2012", "ToU 2013"),
  cex.axis = 0.8
)

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# C. Density plots of mean daily consumption
# ------------------------------------------------------------
# Extract consumption values for each design cell
consumption_by_cell <- split(
  household_year_indicators$mean_daily_consumption,
  household_year_indicators$design_cell
)

# Select a common bandwidth for comparable densities
common_bandwidth <- bw.nrd0(
  household_year_indicators$mean_daily_consumption
)

# Estimate the densities using the same bandwidth
consumption_densities <- lapply(
  consumption_by_cell,
  function(x) {
    density(
      x,
      bw = common_bandwidth,
      from = 0,
      to = max(
        household_year_indicators$mean_daily_consumption
      )
    )
  }
)

# Define a common vertical scale
density_ymax <- max(
  sapply(
    consumption_densities,
    function(d) max(d$y)
  )
)

# Open the graphical output file
png(
  file.path(
    eda_figures_dir,
    "mean_daily_consumption_densities.png"
  ),
  width = 1800,
  height = 1000,
  res = 180
)

# Set a two-panel graphical layout
par(mfrow = c(1, 2))

# Compare tariff groups separately for each year
for (y in analysis_years) {
  
  # Identify the corresponding design cells
  std_cell <- paste0("Std_", y)
  tou_cell <- paste0("ToU_", y)
  
  # Plot the Standard consumption density
  plot(
    consumption_densities[[std_cell]],
    col = tariff_colours["Std"],
    lwd = 2,
    xlim = c(0, 40),
    ylim = c(0, density_ymax * 1.05),
    main = paste("Consumption distributions", y),
    xlab = "Mean daily consumption (kWh)",
    ylab = "Density"
  )
  
  # Add the ToU consumption density
  lines(
    consumption_densities[[tou_cell]],
    col = tariff_colours["ToU"],
    lwd = 2
  )
  
  # Add the tariff group legend
  legend(
    "topright",
    legend = c("Standard", "ToU"),
    col = unname(tariff_colours),
    lwd = 2,
    bty = "n"
  )
}

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# D. Validate graphical outputs
# ------------------------------------------------------------
# Identify the generated graphical files
generated_figures <- file.path(
  eda_figures_dir,
  c(
    "mean_daily_consumption_boxplots.png",
    "mean_daily_consumption_densities.png"
  )
)

# Verify that both graphical files exist
stopifnot(all(file.exists(generated_figures)))

# Display the generated graphical files
print(file.info(generated_figures)[, "size", drop = FALSE])

# Display the common density bandwidth
print(common_bandwidth)

# Findings:
# Boxplots and density plots reveal right-skewed
# consumption distributions across all design cells.
#
# Several potential upper-tail outliers are observed,
# particularly extreme in the Standard group.
# These observations are retained in the analysis.
#
# Median consumption decreases in both tariff groups,
# with a larger reduction in the ToU group.
#
# The estimated densities show substantial overlap
# between tariff groups, especially in 2012.
# In 2013, the ToU distribution appears more
# concentrated towards lower consumption levels.
#
# A common bandwidth of approximately 0.749 kWh
# ensures a consistent smoothing scale across
# the four estimated densities.
#
# The graphical results support the previous
# descriptive findings and motivate the use of
# robust and nonparametric methods.

# ============================================================
# 3.2 INDIVIDUAL CONSUMPTION CHANGES
# ============================================================
# Objective:
# Investigate individual consumption changes between
# 2012 and 2013, preserving the paired structure
# of the household observations.
#
# Explore heterogeneity in household responses
# across the two tariff groups.

# ------------------------------------------------------------
# A. Construct paired household observations
# ------------------------------------------------------------
# Select baseline household consumption
baseline_consumption <- household_year_indicators[
  household_year_indicators$year == 2012,
  c(
    "LCLid",
    "stdorToU",
    "Acorn_grouped",
    "mean_daily_consumption"
  )
]

# Rename the baseline consumption indicator
names(baseline_consumption)[4] <- "consumption_2012"

# Select intervention-year household consumption
post_consumption <- household_year_indicators[
  household_year_indicators$year == 2013,
  c("LCLid", "mean_daily_consumption")
]

# Rename the intervention-year consumption indicator
names(post_consumption)[2] <- "consumption_2013"

# Match the same households across years
household_changes <- merge(
  baseline_consumption,
  post_consumption,
  by = "LCLid"
)

# Verify the paired household structure
stopifnot(
  nrow(household_changes) == nrow(household_final),
  !anyDuplicated(household_changes$LCLid)
)

# Calculate individual absolute consumption changes
household_changes$consumption_change <-
  household_changes$consumption_2013 -
  household_changes$consumption_2012

# Inspect individual consumption changes
head(household_changes)
summary(household_changes$consumption_change)

# ------------------------------------------------------------
# B. Summarise individual consumption changes
# ------------------------------------------------------------
# Calculate descriptive statistics by tariff group
individual_change_summary <- do.call(
  rbind,
  lapply(
    names(tariff_colours),
    function(group) {
      
      # Select individual changes in the tariff group
      x <- household_changes$consumption_change[
        household_changes$stdorToU == group
      ]
      
      # Summarise the distribution of individual changes
      data.frame(
        Tariff_group = group,
        as.list(descriptive_summary(x)),
        Reduction_pct = 100 * mean(x < 0),
        Increase_pct = 100 * mean(x > 0),
        Unchanged_pct = 100 * mean(x == 0)
      )
    }
  )
)

# Display individual change statistics
print(individual_change_summary, digits = 4)

# ------------------------------------------------------------
# C. Plot individual consumption changes
# ------------------------------------------------------------
# Ensure consistent tariff group ordering
household_changes$stdorToU <- factor(
  household_changes$stdorToU,
  levels = names(tariff_colours)
)

# Open the graphical output file
png(
  file.path(
    eda_figures_dir,
    "individual_consumption_changes.png"
  ),
  width = 1800,
  height = 1000,
  res = 180
)

# Set a two-panel graphical layout
par(mfrow = c(1, 2))

# Plot the complete distributions of individual changes
boxplot(
  consumption_change ~ stdorToU,
  data = household_changes,
  col = unname(tariff_colours),
  main = "Full individual changes",
  xlab = "Tariff group",
  ylab = "Consumption change (kWh/day)"
)

# Add a reference line for unchanged consumption
abline(h = 0, lty = 2, col = "grey40")

# Plot the central distributions of individual changes
boxplot(
  consumption_change ~ stdorToU,
  data = household_changes,
  col = unname(tariff_colours),
  main = "Central individual changes",
  xlab = "Tariff group",
  ylab = "Consumption change (kWh/day)",
  ylim = c(-10, 10)
)

# Add a reference line for unchanged consumption
abline(h = 0, lty = 2, col = "grey40")

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# D. Export individual change results
# ------------------------------------------------------------
# Save the descriptive summary
write.csv(
  individual_change_summary,
  file.path(
    eda_tables_dir,
    "individual_change_summary.csv"
  ),
  row.names = FALSE
)

# Save the paired household dataset
saveRDS(
  household_changes,
  file.path(cleaned_dir, "household_changes.rds")
)

# Verify the graphical output
stopifnot(
  file.exists(
    file.path(
      eda_figures_dir,
      "individual_consumption_changes.png"
    )
  )
)

# Findings:
# Individual consumption changes were successfully
# calculated for all 3,930 households, preserving
# the paired structure of the observations.
#
# Both mean and median consumption changes are
# more negative in the ToU group, supporting
# the previous descriptive findings.
#
# Approximately 68.05% of ToU households reduce
# their consumption, compared with 59.11% of
# Standard households.
#
# Individual consumption changes exhibit lower
# variance and a slightly smaller IQR in the
# ToU group.
#
# Boxplots reveal substantial overlap between
# groups and potential outliers in both tails,
# with more extreme changes in the Standard group.
#
# These findings highlight heterogeneous household
# responses and motivate robust nonparametric
# inference based on individual consumption changes.

# ============================================================
# 3.3 SOCIOECONOMIC COMPARISON
# ============================================================
# Objective:
# Explore the distribution of individual consumption
# changes across socioeconomic categories.
#
# Investigate whether consumption reductions are
# similarly widespread across ACORN groups.

# ------------------------------------------------------------
# A. Summarise individual changes by ACORN group
# ------------------------------------------------------------
# Construct tariff and socioeconomic combinations
acorn_change_groups <- expand.grid(
  Tariff_group = names(tariff_colours),
  ACORN_group = valid_acorn_groups,
  stringsAsFactors = FALSE
)

# Calculate individual change statistics
acorn_individual_change_summary <- do.call(
  rbind,
  lapply(
    seq_len(nrow(acorn_change_groups)),
    function(i) {
      
      # Identify the tariff and socioeconomic groups
      tariff <- acorn_change_groups$Tariff_group[i]
      group <- acorn_change_groups$ACORN_group[i]
      
      # Extract the corresponding individual changes
      x <- household_changes$consumption_change[
        household_changes$stdorToU == tariff &
          household_changes$Acorn_grouped == group
      ]
      
      # Construct the descriptive summary
      data.frame(
        Tariff_group = tariff,
        ACORN_group = group,
        as.list(descriptive_summary(x)),
        Reduction_pct = 100 * mean(x < 0),
        Increase_pct = 100 * mean(x > 0),
        Unchanged_pct = 100 * mean(x == 0)
      )
    }
  )
)

# Display socioeconomic individual change statistics
print(acorn_individual_change_summary, digits = 4)

# ------------------------------------------------------------
# B. Plot individual changes by socioeconomic group
# ------------------------------------------------------------
# Open the graphical output file
png(
  file.path(
    eda_figures_dir,
    "acorn_individual_changes.png"
  ),
  width = 2400,
  height = 1000,
  res = 180
)

# Set a three-panel graphical layout
par(mfrow = c(1, 3))

# Compare tariff groups within each ACORN category
for (group in valid_acorn_groups) {
  
  # Select households in the socioeconomic group
  group_data <- household_changes[
    household_changes$Acorn_grouped == group,
  ]
  
  # Plot individual consumption changes
  boxplot(
    consumption_change ~ stdorToU,
    data = group_data,
    col = unname(tariff_colours),
    main = group,
    xlab = "Tariff group",
    ylab = "Consumption change (kWh/day)",
    ylim = c(-10, 10)
  )
  
  # Add a reference line for unchanged consumption
  abline(h = 0, lty = 2, col = "grey40")
}

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# C. Plot the proportion of households reducing consumption
# ------------------------------------------------------------
# Construct a matrix of reduction percentages
reduction_matrix <- with(
  acorn_individual_change_summary,
  tapply(
    Reduction_pct,
    list(Tariff_group, ACORN_group),
    identity
  )
)

# Ensure consistent tariff and ACORN ordering
reduction_matrix <- reduction_matrix[
  names(tariff_colours),
  valid_acorn_groups
]

# Display the reduction percentages
print(round(reduction_matrix, 2))

# Open the graphical output file
png(
  file.path(
    eda_figures_dir,
    "acorn_reduction_percentages.png"
  ),
  width = 1600,
  height = 1000,
  res = 180
)

# Plot the percentage of households reducing consumption
bar_positions <- barplot(
  reduction_matrix,
  beside = TRUE,
  col = unname(tariff_colours),
  border = NA,
  ylim = c(0, 100),
  main = "Households reducing electricity consumption",
  xlab = "Socioeconomic group",
  ylab = "Households (%)",
  names.arg = valid_acorn_groups
)

# Add percentage labels above the bars
text(
  x = bar_positions,
  y = reduction_matrix + 3,
  labels = paste0(round(reduction_matrix, 1), "%"),
  cex = 0.9
)

# Add the tariff group legend
legend(
  "topright",
  legend = c("Standard", "ToU"),
  fill = unname(tariff_colours),
  border = NA,
  bty = "n"
)

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# D. Export socioeconomic individual change results
# ------------------------------------------------------------
# Save the descriptive statistics
write.csv(
  acorn_individual_change_summary,
  file.path(
    eda_tables_dir,
    "acorn_individual_change_summary.csv"
  ),
  row.names = FALSE
)

# Verify the graphical outputs
stopifnot(
  all(
    file.exists(
      file.path(
        eda_figures_dir,
        c(
          "acorn_individual_changes.png",
          "acorn_reduction_percentages.png"
        )
      )
    )
  )
)

# Findings:
# Mean and median individual consumption changes
# are more negative in the ToU group across all
# three socioeconomic categories.
#
# The proportion of households reducing consumption
# is consistently higher in the ToU group.
#
# The largest difference in reduction percentages
# is observed in the Adversity group, reaching
# approximately 10.86 percentage points.
#
# Affluent households exhibit the largest absolute
# mean consumption reduction and the greatest
# variability in individual changes.
#
# The IQR of individual changes is lower in the
# ToU group across all socioeconomic categories,
# while variance does not follow a uniform pattern.
#
# Boxplots reveal substantial overlap between
# tariff groups and heterogeneous individual
# consumption changes.
#
# These findings motivate further investigation of
# socioeconomic heterogeneity using nonparametric
# inferential methods.

# ============================================================
# 3.4 SCATTERPLOTS AND CORRELATIONS
# ============================================================
# Objective:
# Investigate associations between household-level
# consumption indicators using scatterplots and
# classical and rank-based correlation measures.
#
# Identify potential redundancy among indicators
# before the multivariate exploratory analysis.

# ------------------------------------------------------------
# A. Select the baseline observations
# ------------------------------------------------------------
# Select household-level indicators from 2012
baseline_indicators <- household_year_indicators[
  household_year_indicators$year == 2012,
]

# Extract the main consumption indicators
correlation_data <- baseline_indicators[
  , main_indicators
]

# Inspect the selected variables
summary(correlation_data)

# ------------------------------------------------------------
# B. Calculate correlation matrices
# ------------------------------------------------------------
# Calculate Pearson correlations
pearson_correlations <- cor(
  correlation_data,
  method = "pearson",
  use = "complete.obs"
)

# Calculate Spearman rank correlations
spearman_correlations <- cor(
  correlation_data,
  method = "spearman",
  use = "complete.obs"
)

# Display Pearson correlations
print(round(pearson_correlations, 3))

# Display Spearman correlations
print(round(spearman_correlations, 3))

# Calculate differences between correlation measures
correlation_differences <-
  spearman_correlations - pearson_correlations

# Display the correlation differences
print(round(correlation_differences, 3))

# ------------------------------------------------------------
# C. Construct a scatterplot matrix
# ------------------------------------------------------------
# Define shorter variable labels
indicator_labels <- c(
  "Mean daily\nconsumption",
  "Daily consumption\nSD",
  "Mean daily\npeak",
  "Peak-to-total\nratio"
)

# Assign transparent colours by tariff group
point_colours <- adjustcolor(
  tariff_colours[
    as.character(baseline_indicators$stdorToU)
  ],
  alpha.f = 0.35
)

# Open the graphical output file
png(
  file.path(
    eda_figures_dir,
    "baseline_scatterplot_matrix.png"
  ),
  width = 2000,
  height = 2000,
  res = 180
)

# Plot pairwise relationships between indicators
pairs(
  correlation_data,
  labels = indicator_labels,
  col = point_colours,
  pch = 16,
  cex = 0.5,
  main = "Household consumption indicators - 2012"
)

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# D. Compare correlations by tariff group
# ------------------------------------------------------------
# Calculate Spearman correlations separately by group
group_spearman_correlations <- lapply(
  names(tariff_colours),
  function(group) {
    
    # Select the corresponding baseline households
    group_data <- baseline_indicators[
      baseline_indicators$stdorToU == group,
      main_indicators
    ]
    
    # Calculate rank-based correlations
    cor(
      group_data,
      method = "spearman",
      use = "complete.obs"
    )
  }
)

# Assign tariff group names to the matrices
names(group_spearman_correlations) <-
  names(tariff_colours)

# Display group-specific correlation matrices
print(
  lapply(
    group_spearman_correlations,
    round,
    digits = 3
  )
)

# ------------------------------------------------------------
# E. Export correlation results
# ------------------------------------------------------------
# Save the Pearson correlation matrix
write.csv(
  pearson_correlations,
  file.path(
    eda_tables_dir,
    "baseline_pearson_correlations.csv"
  )
)

# Save the Spearman correlation matrix
write.csv(
  spearman_correlations,
  file.path(
    eda_tables_dir,
    "baseline_spearman_correlations.csv"
  )
)

# Save group-specific Spearman correlation matrices
for (group in names(group_spearman_correlations)) {
  
  write.csv(
    group_spearman_correlations[[group]],
    file.path(
      eda_tables_dir,
      paste0(
        "baseline_spearman_",
        group,
        ".csv"
      )
    )
  )
}

# Verify the graphical output
stopifnot(
  file.exists(
    file.path(
      eda_figures_dir,
      "baseline_scatterplot_matrix.png"
    )
  )
)

# Findings:
# Mean daily consumption, daily consumption SD
# and mean daily peak exhibit strong positive
# associations at baseline.
#
# Pearson and Spearman correlations provide
# broadly consistent results, although some
# differences are observed.
#
# The peak-to-total ratio exhibits relatively
# weak associations with the other indicators,
# providing complementary information about
# consumption concentration.
#
# Scatterplots reveal increasing dispersion
# at higher consumption levels and several
# potential extreme observations.
#
# Group-specific Spearman correlations reveal
# broadly similar association patterns in
# the Standard and ToU groups.
#
# These findings inform indicator selection
# for the subsequent multivariate analysis.

# ============================================================
# 4. MULTIVARIATE EXPLORATORY ANALYSIS
# ============================================================
# Objective:
# Investigate household consumption characteristics
# jointly using multivariate distances, depth measures
# and depth-based graphical tools.
#
# Construct a parsimonious representation of household
# consumption behaviour while limiting redundancy
# among the selected indicators.

# ============================================================
# 4.1 INDICATOR SELECTION AND STANDARDISATION
# ============================================================
# Objective:
# Select complementary household consumption indicators
# and establish a common measurement scale for the
# subsequent multivariate analysis.
#
# Indicator selection rationale:
#
# Variance is excluded because it is mathematically
# redundant with the standard deviation.
#
# Median and IQR are excluded because they provide
# alternative measures of location and dispersion,
# already represented by the mean and SD.
#
# Mean daily peak is excluded because the previous
# correlation analysis revealed strong associations
# with mean daily consumption and consumption SD.
# Including it could overrepresent consumption
# magnitude in distance-based analyses.
#
# The peak-to-total ratio is retained because its
# relatively weak correlations with other indicators
# suggest complementary information about consumption
# concentration.
#
# The selected indicators represent three dimensions:
# consumption level, variability and concentration.
#
# Excluded indicators remain available in the original
# household-year dataset.

# ------------------------------------------------------------
# A. Select multivariate indicators
# ------------------------------------------------------------
# Define the selected consumption indicators
multivariate_indicators <- c(
  "mean_daily_consumption",
  "sd_daily_consumption",
  "mean_peak_to_total_ratio"
)

# Define household identification variables
multivariate_identifiers <- c(
  "LCLid",
  "year",
  "stdorToU",
  "Acorn_grouped",
  "design_cell"
)

# Construct the multivariate household-year dataset
multivariate_data <- household_year_indicators[
  , c(
    multivariate_identifiers,
    multivariate_indicators
  )
]

# Inspect the selected variables
head(multivariate_data)
dim(multivariate_data)

# ------------------------------------------------------------
# B. Handle undefined consumption indicators
# ------------------------------------------------------------
# Identify incomplete multivariate observations
incomplete_multivariate <- !complete.cases(
  multivariate_data[, multivariate_indicators]
)

# Inspect observations with missing indicators
print(
  multivariate_data[incomplete_multivariate, ]
)

# Identify households with incomplete observations
multivariate_excluded_ids <- unique(
  multivariate_data$LCLid[incomplete_multivariate]
)

# Exclude these households from both years
# to preserve the paired multivariate structure
multivariate_data <- multivariate_data[
  !multivariate_data$LCLid %in%
    multivariate_excluded_ids,
]

# Reset row names
rownames(multivariate_data) <- NULL

# Inspect the resulting sample
dim(multivariate_data)
print(table(multivariate_data$design_cell))

# Verify the absence of missing indicators
stopifnot(
  all(
    complete.cases(
      multivariate_data[, multivariate_indicators]
    )
  )
)

# Verify that each household is observed in both years
stopifnot(
  all(table(multivariate_data$LCLid) == 2)
)

# ------------------------------------------------------------
# C. Define baseline standardisation parameters
# ------------------------------------------------------------
# Extract the baseline multivariate observations
multivariate_baseline <- multivariate_data[
  multivariate_data$year == 2012,
  multivariate_indicators
]

# Calculate baseline means
baseline_centres <- colMeans(
  multivariate_baseline
)

# Calculate baseline standard deviations
baseline_scales <- apply(
  multivariate_baseline,
  2,
  sd
)

# Verify that all indicators have positive dispersion
stopifnot(
  all(is.finite(baseline_scales)),
  all(baseline_scales > 0)
)

# Construct the standardisation reference table
standardisation_reference <- data.frame(
  Indicator = multivariate_indicators,
  Baseline_mean = unname(baseline_centres),
  Baseline_SD = unname(baseline_scales)
)

# Display the standardisation parameters
print(standardisation_reference)

# ------------------------------------------------------------
# D. Standardise the multivariate indicators
# ------------------------------------------------------------
# Apply the same baseline parameters to both years
standardised_indicators <- scale(
  multivariate_data[, multivariate_indicators],
  center = baseline_centres,
  scale = baseline_scales
)

# Assign names to the standardised indicators
standardised_names <- paste0(
  "z_",
  multivariate_indicators
)

colnames(standardised_indicators) <-
  standardised_names

# Combine original and standardised indicators
multivariate_data <- cbind(
  multivariate_data,
  as.data.frame(standardised_indicators)
)

# Inspect the resulting dataset
head(multivariate_data)
dim(multivariate_data)

# ------------------------------------------------------------
# E. Validate the standardisation
# ------------------------------------------------------------
# Extract the standardised baseline observations
standardised_baseline <- multivariate_data[
  multivariate_data$year == 2012,
  standardised_names
]

# Verify baseline means
print(
  round(
    colMeans(standardised_baseline),
    6
  )
)

# Verify baseline standard deviations
print(
  round(
    apply(standardised_baseline, 2, sd),
    6
  )
)

# Verify that baseline means are approximately zero
stopifnot(
  all(
    abs(colMeans(standardised_baseline)) < 1e-8
  )
)

# Verify that baseline SDs are approximately one
stopifnot(
  all(
    abs(
      apply(standardised_baseline, 2, sd) - 1
    ) < 1e-8
  )
)

# Inspect standardised indicator distributions
summary(
  multivariate_data[, standardised_names]
)

# ------------------------------------------------------------
# F. Export multivariate data and reference parameters
# ------------------------------------------------------------
# Save the multivariate household-year dataset
saveRDS(
  multivariate_data,
  file.path(
    cleaned_dir,
    "multivariate_data.rds"
  )
)

# Save the baseline standardisation parameters
write.csv(
  standardisation_reference,
  file.path(
    eda_tables_dir,
    "standardisation_reference.csv"
  ),
  row.names = FALSE
)

# Findings:
# Three complementary indicators were selected
# to represent consumption level, variability
# and concentration.
#
# One Standard household was excluded from both
# years due to an undefined peak-to-total ratio.
# The paired multivariate sample includes 3,929
# households and 7,858 household-year observations.
#
# All indicators were successfully standardised
# using common baseline means and standard
# deviations.
#
# Baseline standardised indicators have zero
# mean and unit standard deviation.
#
# Applying the same reference parameters to both
# years preserves temporal differences in
# consumption characteristics.
#
# Extreme standardised values remain present,
# motivating the subsequent use of robust
# multivariate exploratory methods.

# ============================================================
# 4.2 MULTIVARIATE DISTANCES
# ============================================================
# Objective:
# Investigate multivariate household consumption
# characteristics using Euclidean and Mahalanobis
# distances.
#
# Compare household centrality relative to the
# baseline distribution and quantify individual
# multivariate changes between years.
#
# Euclidean distance provides a geometric reference,
# while Mahalanobis distance accounts for the
# covariance structure of the selected indicators.

# ------------------------------------------------------------
# A. Define the baseline reference
# ------------------------------------------------------------
# Extract the standardised baseline indicators
baseline_matrix <- as.matrix(
  multivariate_data[
    multivariate_data$year == 2012,
    standardised_names
  ]
)

# Calculate the baseline mean vector
baseline_mean_vector <- colMeans(baseline_matrix)

# Calculate the baseline covariance matrix
baseline_covariance <- cov(baseline_matrix)

# Inspect the baseline reference parameters
print(round(baseline_mean_vector, 4))
print(round(baseline_covariance, 4))

# Verify that the covariance matrix is positive definite
stopifnot(
  all(
    eigen(
      baseline_covariance,
      symmetric = TRUE
    )$values > 0
  )
)

# ------------------------------------------------------------
# B. Calculate distances from the baseline centre
# ------------------------------------------------------------
# Extract all standardised household-year indicators
multivariate_matrix <- as.matrix(
  multivariate_data[, standardised_names]
)

# Centre observations relative to the baseline mean
centred_matrix <- sweep(
  multivariate_matrix,
  2,
  baseline_mean_vector,
  FUN = "-"
)

# Calculate Euclidean distances
multivariate_data$euclidean_distance <-
  sqrt(rowSums(centred_matrix^2))

# Calculate Mahalanobis distances
multivariate_data$mahalanobis_distance <-
  sqrt(
    mahalanobis(
      multivariate_matrix,
      center = baseline_mean_vector,
      cov = baseline_covariance
    )
  )

# Inspect the distance distributions
summary(
  multivariate_data[
    , c(
      "euclidean_distance",
      "mahalanobis_distance"
    )
  ]
)

# ------------------------------------------------------------
# C. Calculate individual multivariate changes
# ------------------------------------------------------------
# Extract baseline household observations
baseline_multivariate <- multivariate_data[
  multivariate_data$year == 2012,
]

# Extract intervention-year household observations
post_multivariate <- multivariate_data[
  multivariate_data$year == 2013,
]

# Match intervention observations to baseline households
post_multivariate <- post_multivariate[
  match(
    baseline_multivariate$LCLid,
    post_multivariate$LCLid
  ),
]

# Verify the paired household ordering
stopifnot(
  identical(
    baseline_multivariate$LCLid,
    post_multivariate$LCLid
  )
)

# Calculate individual changes in standardised indicators
multivariate_change_matrix <-
  as.matrix(post_multivariate[, standardised_names]) -
  as.matrix(baseline_multivariate[, standardised_names])

# Construct the household-level change dataset
multivariate_changes <- baseline_multivariate[
  , c("LCLid", "stdorToU", "Acorn_grouped")
]

# Calculate individual Euclidean change distances
multivariate_changes$euclidean_change <-
  sqrt(rowSums(multivariate_change_matrix^2))

# Calculate individual Mahalanobis change distances
multivariate_changes$mahalanobis_change <-
  sqrt(
    mahalanobis(
      multivariate_change_matrix,
      center = rep(0, length(standardised_names)),
      cov = baseline_covariance
    )
  )

# Inspect individual multivariate changes
head(multivariate_changes)

summary(
  multivariate_changes[
    , c("euclidean_change", "mahalanobis_change")
  ]
)

# ------------------------------------------------------------
# D. Summarise multivariate changes by tariff group
# ------------------------------------------------------------
# Define the individual distance measures
distance_indicators <- c(
  "euclidean_change",
  "mahalanobis_change"
)

# Calculate descriptive statistics for each distance
multivariate_distance_summary <- do.call(
  rbind,
  lapply(
    names(tariff_colours),
    function(group) {
      
      # Select households in the tariff group
      group_data <- multivariate_changes[
        multivariate_changes$stdorToU == group,
      ]
      
      # Summarise each distance measure
      do.call(
        rbind,
        lapply(
          distance_indicators,
          function(indicator) {
            
            data.frame(
              Tariff_group = group,
              Distance = indicator,
              as.list(
                descriptive_summary(
                  group_data[[indicator]]
                )
              )
            )
          }
        )
      )
    }
  )
)

# Display the multivariate distance statistics
print(multivariate_distance_summary, digits = 4)

# ------------------------------------------------------------
# E. Plot individual multivariate changes
# ------------------------------------------------------------
# Open the graphical output file
png(
  file.path(
    eda_figures_dir,
    "multivariate_change_distances.png"
  ),
  width = 1800,
  height = 1000,
  res = 180
)

# Set a two-panel graphical layout
par(mfrow = c(1, 2))

# Plot individual Euclidean change distances
boxplot(
  euclidean_change ~ stdorToU,
  data = multivariate_changes,
  col = unname(tariff_colours),
  main = "Euclidean change distance",
  xlab = "Tariff group",
  ylab = "Distance"
)

# Plot individual Mahalanobis change distances
boxplot(
  mahalanobis_change ~ stdorToU,
  data = multivariate_changes,
  col = unname(tariff_colours),
  main = "Mahalanobis change distance",
  xlab = "Tariff group",
  ylab = "Distance"
)

# Close and save the graphical output
dev.off()

# Open an additional graphical output file
png(
  file.path(
    eda_figures_dir,
    "multivariate_change_distances_zoomed.png"
  ),
  width = 1800,
  height = 1000,
  res = 180
)

# Set a two-panel graphical layout
par(mfrow = c(1, 2))

# Display the central Euclidean distance distributions
boxplot(
  euclidean_change ~ stdorToU,
  data = multivariate_changes,
  col = unname(tariff_colours),
  main = "Central Euclidean change distances",
  xlab = "Tariff group",
  ylab = "Distance",
  ylim = c(0, 2)
)

# Display the central Mahalanobis distance distributions
boxplot(
  mahalanobis_change ~ stdorToU,
  data = multivariate_changes,
  col = unname(tariff_colours),
  main = "Central Mahalanobis change distances",
  xlab = "Tariff group",
  ylab = "Distance",
  ylim = c(0, 2)
)

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# F. Export multivariate distance results
# ------------------------------------------------------------
# Save the updated multivariate dataset
saveRDS(
  multivariate_data,
  file.path(cleaned_dir, "multivariate_data.rds")
)

# Save the individual multivariate changes
saveRDS(
  multivariate_changes,
  file.path(cleaned_dir, "multivariate_changes.rds")
)

# Save the descriptive distance statistics
write.csv(
  multivariate_distance_summary,
  file.path(
    eda_tables_dir,
    "multivariate_distance_summary.csv"
  ),
  row.names = FALSE
)

# Verify the graphical output
stopifnot(
  file.exists(
    file.path(
      eda_figures_dir,
      "multivariate_change_distances.png"
    )
  )
)

# Findings:
# Euclidean and Mahalanobis distances were
# successfully calculated using a common
# baseline reference.
#
# The baseline covariance matrix confirms
# a strong positive association between
# consumption level and daily variability.
#
# Both distance measures reveal extreme
# observations relative to the baseline centre.
#
# Individual multivariate changes have similar
# central distributions across tariff groups.
#
# Standard households exhibit slightly larger
# mean and median change distances, together
# with greater dispersion and more extreme
# individual changes.
#
# These findings are consistent across both
# distance measures.
#
# Multivariate distances quantify the magnitude
# of behavioural changes rather than their
# direction or desirability.
#
# The results remain descriptive and cannot
# establish a causal effect of dynamic tariffs.

# ============================================================
# 4.3 MULTIVARIATE DEPTH MEASURES
# ============================================================
# Objective:
# Investigate multivariate household centrality
# using Mahalanobis and Tukey depth.
#
# Use the baseline distribution as a common
# reference to compare household characteristics
# across tariff groups and years.
#
# Explore individual changes in multivariate
# centrality between 2012 and 2013.

# ------------------------------------------------------------
# A. Calculate Mahalanobis depth
# ------------------------------------------------------------
# Transform Mahalanobis distances into depth values
multivariate_data$mahalanobis_depth <-
  1 / (1 + multivariate_data$mahalanobis_distance^2)

# Inspect the distribution of Mahalanobis depth
summary(multivariate_data$mahalanobis_depth)

# ------------------------------------------------------------
# B. Calculate approximate Tukey depth
# ------------------------------------------------------------
# Set the random seed for reproducibility
set.seed(123)

# Define the number of projection directions
n_directions <- 2000

# Identify the number of multivariate indicators
p <- length(standardised_names)

# Generate random projection directions
projection_directions <- matrix(
  rnorm(n_directions * p),
  nrow = n_directions,
  ncol = p
)

# Normalise directions to unit length
projection_directions <- sweep(
  projection_directions,
  1,
  sqrt(rowSums(projection_directions^2)),
  FUN = "/"
)

# Include the coordinate-axis directions
projection_directions <- rbind(
  projection_directions,
  diag(p)
)

# Identify baseline observations
baseline_rows <- multivariate_data$year == 2012

# Extract the standardised multivariate indicators
depth_matrix <- as.matrix(
  multivariate_data[, standardised_names]
)

# Initialise approximate Tukey depth values
tukey_depth <- rep(1, nrow(depth_matrix))

# Evaluate all observations along common directions
for (j in seq_len(nrow(projection_directions))) {
  
  # Project observations onto the current direction
  projected_values <- as.numeric(
    depth_matrix %*% projection_directions[j, ]
  )
  
  # Extract and sort the baseline projections
  reference_values <- sort(
    projected_values[baseline_rows]
  )
  
  # Calculate the reference sample size
  n_reference <- length(reference_values)
  
  # Calculate proportions in the lower halfspace
  lower_proportion <- findInterval(
    projected_values,
    reference_values
  ) / n_reference
  
  # Calculate proportions in the upper halfspace
  upper_proportion <- (
    n_reference -
      findInterval(
        projected_values,
        reference_values,
        left.open = TRUE
      )
  ) / n_reference
  
  # Update the minimum halfspace proportion
  tukey_depth <- pmin(
    tukey_depth,
    lower_proportion,
    upper_proportion
  )
}

# Store the approximate Tukey depth values
multivariate_data$tukey_depth <- tukey_depth

# Inspect the distribution of Tukey depth
summary(multivariate_data$tukey_depth)

# ------------------------------------------------------------
# C. Validate and compare depth measures
# ------------------------------------------------------------
# Verify the admissible depth ranges
stopifnot(
  all(is.finite(multivariate_data$mahalanobis_depth)),
  all(is.finite(multivariate_data$tukey_depth)),
  all(multivariate_data$mahalanobis_depth > 0),
  all(multivariate_data$mahalanobis_depth <= 1),
  all(multivariate_data$tukey_depth >= 0),
  all(multivariate_data$tukey_depth <= 1)
)

# Compare the rankings induced by the two depths
depth_rank_correlation <- cor(
  multivariate_data$mahalanobis_depth[baseline_rows],
  multivariate_data$tukey_depth[baseline_rows],
  method = "spearman"
)

# Display the baseline depth rank correlation
print(depth_rank_correlation)

# Count observations with zero approximate Tukey depth
print(
  table(
    multivariate_data$design_cell,
    multivariate_data$tukey_depth == 0
  )
)

# ------------------------------------------------------------
# D. Summarise depth by design cell
# ------------------------------------------------------------
# Define the selected depth measures
depth_indicators <- c(
  "mahalanobis_depth",
  "tukey_depth"
)

# Calculate descriptive statistics by design cell
multivariate_depth_summary <- do.call(
  rbind,
  lapply(
    design_cells,
    function(cell) {
      
      # Select observations in the design cell
      cell_data <- multivariate_data[
        multivariate_data$design_cell == cell,
      ]
      
      # Summarise each depth measure
      do.call(
        rbind,
        lapply(
          depth_indicators,
          function(indicator) {
            
            data.frame(
              Design_cell = cell,
              Depth = indicator,
              as.list(
                descriptive_summary(
                  cell_data[[indicator]]
                )
              )
            )
          }
        )
      )
    }
  )
)

# Display the depth statistics
print(multivariate_depth_summary, digits = 4)

# ------------------------------------------------------------
# E. Calculate individual depth changes
# ------------------------------------------------------------
# Extract baseline depth values
baseline_depth <- multivariate_data[
  multivariate_data$year == 2012,
  c(
    "LCLid",
    "stdorToU",
    "Acorn_grouped",
    depth_indicators
  )
]

# Extract intervention-year depth values
post_depth <- multivariate_data[
  multivariate_data$year == 2013,
  c("LCLid", depth_indicators)
]

# Match the same households across years
post_depth <- post_depth[
  match(baseline_depth$LCLid, post_depth$LCLid),
]

# Verify the paired household structure
stopifnot(
  identical(baseline_depth$LCLid, post_depth$LCLid)
)

# Construct the individual depth change dataset
individual_depth_changes <- baseline_depth[
  , c("LCLid", "stdorToU", "Acorn_grouped")
]

# Calculate individual Mahalanobis depth changes
individual_depth_changes$mahalanobis_depth_change <-
  post_depth$mahalanobis_depth -
  baseline_depth$mahalanobis_depth

# Calculate individual Tukey depth changes
individual_depth_changes$tukey_depth_change <-
  post_depth$tukey_depth -
  baseline_depth$tukey_depth

# Define the depth change indicators
depth_change_indicators <- c(
  "mahalanobis_depth_change",
  "tukey_depth_change"
)

# Summarise individual depth changes by tariff group
individual_depth_change_summary <- do.call(
  rbind,
  lapply(
    names(tariff_colours),
    function(group) {
      
      # Select households in the tariff group
      group_data <- individual_depth_changes[
        individual_depth_changes$stdorToU == group,
      ]
      
      # Summarise changes for each depth measure
      do.call(
        rbind,
        lapply(
          depth_change_indicators,
          function(indicator) {
            
            # Extract individual depth changes
            x <- group_data[[indicator]]
            
            data.frame(
              Tariff_group = group,
              Depth = indicator,
              as.list(descriptive_summary(x)),
              More_central_pct = 100 * mean(x > 0),
              More_peripheral_pct = 100 * mean(x < 0),
              Unchanged_pct = 100 * mean(x == 0)
            )
          }
        )
      )
    }
  )
)

# Display individual depth change statistics
print(individual_depth_change_summary, digits = 4)

# ------------------------------------------------------------
# F. Plot depth distributions
# ------------------------------------------------------------
# Ensure consistent design cell ordering
multivariate_data$design_cell <- factor(
  multivariate_data$design_cell,
  levels = design_cells
)

# Open the graphical output file
png(
  file.path(
    eda_figures_dir,
    "multivariate_depth_distributions.png"
  ),
  width = 1800,
  height = 1000,
  res = 180
)

# Set a two-panel graphical layout
par(mfrow = c(1, 2))

# Plot Mahalanobis depth distributions
boxplot(
  mahalanobis_depth ~ design_cell,
  data = multivariate_data,
  col = unname(design_colours),
  main = "Mahalanobis depth",
  xlab = "",
  ylab = "Depth",
  las = 2
)

# Plot approximate Tukey depth distributions
boxplot(
  tukey_depth ~ design_cell,
  data = multivariate_data,
  col = unname(design_colours),
  main = "Tukey depth",
  xlab = "",
  ylab = "Approximate depth",
  las = 2
)

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# G. Export multivariate depth results
# ------------------------------------------------------------
# Save the updated multivariate dataset
saveRDS(
  multivariate_data,
  file.path(cleaned_dir, "multivariate_data.rds")
)

# Save individual depth changes
saveRDS(
  individual_depth_changes,
  file.path(cleaned_dir, "individual_depth_changes.rds")
)

# Save the projection directions for reproducibility
saveRDS(
  projection_directions,
  file.path(cleaned_dir, "depth_projection_directions.rds")
)

# Save descriptive depth statistics
write.csv(
  multivariate_depth_summary,
  file.path(
    eda_tables_dir,
    "multivariate_depth_summary.csv"
  ),
  row.names = FALSE
)

# Save individual depth change statistics
write.csv(
  individual_depth_change_summary,
  file.path(
    eda_tables_dir,
    "individual_depth_change_summary.csv"
  ),
  row.names = FALSE
)

# Verify the graphical output
stopifnot(
  file.exists(
    file.path(
      eda_figures_dir,
      "multivariate_depth_distributions.png"
    )
  )
)

# Findings:
# Mahalanobis and approximate Tukey depth were
# calculated using the 2012 distribution as a
# common reference.
#
# The two depth measures show strong agreement
# in household rankings, with a Spearman
# correlation of approximately 0.925.
#
# ToU households exhibit slightly higher
# median centrality in both years, with
# differences already present at baseline.
#
# Depth distributions remain broadly stable
# between 2012 and 2013, although ToU households
# show a slight decrease in median centrality.
#
# Individual depth changes reveal no clear
# systematic movement towards or away from
# the baseline centre in either tariff group.
#
# Twenty-seven households exhibit zero
# approximate Tukey depth in 2013, indicating
# observations outside the baseline convex hull.
# These households are retained in the analysis.
#
# High depth values identified as outliers
# in the Tukey depth boxplots represent highly
# central rather than peripheral observations.
#
# The two depth measures have different numerical
# scales, making their rankings more informative
# than a direct comparison of their values.
#
# Higher centrality does not necessarily imply
# greater energy efficiency.
#
# Tukey depth is approximated using a finite
# set of projection directions. The results
# remain descriptive and do not establish
# a causal effect of dynamic tariffs.

# ============================================================
# 4.4 DEPTH-BASED GRAPHICAL ANALYSIS
# ============================================================
# Objective:
# Investigate multivariate centrality, dispersion
# and potential outliers using bagplots.
#
# Compare the multivariate distributions of
# Standard and ToU households before and after
# the introduction of dynamic tariffs using
# depth-versus-depth plots.

# ------------------------------------------------------------
# A. Prepare the bagplot analysis
# ------------------------------------------------------------
# Load the package required for bagplots
library(aplpack)

# Set the random seed for reproducibility
set.seed(123)

# Select the two bivariate indicator combinations
bagplot_pairs <- list(
  Level_variability = c(
    "mean_daily_consumption",
    "sd_daily_consumption"
  ),
  Level_concentration = c(
    "mean_daily_consumption",
    "mean_peak_to_total_ratio"
  )
)

# Define graphical labels
bagplot_labels <- c(
  mean_daily_consumption = "Mean daily consumption (kWh)",
  sd_daily_consumption = "Daily consumption SD (kWh)",
  mean_peak_to_total_ratio = "Peak-to-total ratio (%)"
)

# ------------------------------------------------------------
# B. Construct bagplots by tariff group and year
# ------------------------------------------------------------
# Construct a graphical output for each indicator pair
for (pair_name in names(bagplot_pairs)) {
  
  # Identify the selected indicators
  variables <- bagplot_pairs[[pair_name]]
  
  # Define common axis limits across design cells
  x_limits <- range(
    multivariate_data[[variables[1]]]
  )
  
  y_limits <- range(
    multivariate_data[[variables[2]]]
  )
  
  # Open the graphical output file
  png(
    file.path(
      eda_figures_dir,
      paste0("bagplots_", pair_name, ".png")
    ),
    width = 2000,
    height = 1800,
    res = 180
  )
  
  # Set a two-by-two graphical layout
  par(mfrow = c(2, 2))
  
  # Compare the four design cells
  for (cell in design_cells) {
    
    # Select observations in the design cell
    cell_data <- multivariate_data[
      multivariate_data$design_cell == cell,
    ]
    
    # Identify the corresponding tariff group
    tariff <- as.character(cell_data$stdorToU[1])
    
    # Construct the bivariate bagplot
    bagplot(
      x = cell_data[[variables[1]]],
      y = cell_data[[variables[2]]],
      factor = 3,
      approx.limit = 300,
      col.baghull = unname(tariff_colours[tariff]),
      col.loophull = adjustcolor(
        unname(tariff_colours[tariff]),
        alpha.f = 0.25
      ),
      col.bagpoints = unname(tariff_colours[tariff]),
      col.looppoints = unname(tariff_colours[tariff]),
      show.outlier = TRUE,
      show.whiskers = TRUE,
      xlim = x_limits,
      ylim = y_limits,
      main = cell,
      xlab = unname(bagplot_labels[variables[1]]),
      ylab = unname(bagplot_labels[variables[2]])
    )
  }
  
  # Close and save the graphical output
  dev.off()
}

# ------------------------------------------------------------
# C. Define the approximate Tukey depth function
# ------------------------------------------------------------
# Calculate depth relative to a specified reference sample
approximate_tukey_depth <- function(
    evaluation_matrix,
    reference_matrix,
    directions
) {
  
  # Initialise depth values
  depth_values <- rep(1, nrow(evaluation_matrix))
  
  # Identify the reference sample size
  n_reference <- nrow(reference_matrix)
  
  # Evaluate all projection directions
  for (j in seq_len(nrow(directions))) {
    
    # Project the evaluation observations
    evaluation_projection <- as.numeric(
      evaluation_matrix %*% directions[j, ]
    )
    
    # Project and sort the reference observations
    reference_projection <- sort(
      as.numeric(
        reference_matrix %*% directions[j, ]
      )
    )
    
    # Calculate lower halfspace proportions
    lower_proportion <- findInterval(
      evaluation_projection,
      reference_projection
    ) / n_reference
    
    # Calculate upper halfspace proportions
    upper_proportion <- (
      n_reference -
        findInterval(
          evaluation_projection,
          reference_projection,
          left.open = TRUE
        )
    ) / n_reference
    
    # Update the minimum halfspace proportion
    depth_values <- pmin(
      depth_values,
      lower_proportion,
      upper_proportion
    )
  }
  
  # Return the approximate depth values
  return(depth_values)
}

# ------------------------------------------------------------
# D. Construct the depth-versus-depth datasets
# ------------------------------------------------------------
# Initialise a list for the yearly DD-plot datasets
dd_results <- vector("list", length(analysis_years))

# Assign year labels to the list
names(dd_results) <- as.character(analysis_years)

# Calculate group-specific depth values for each year
for (y in analysis_years) {
  
  # Select household observations in the current year
  year_data <- multivariate_data[
    multivariate_data$year == y,
  ]
  
  # Extract all standardised indicators
  evaluation_matrix <- as.matrix(
    year_data[, standardised_names]
  )
  
  # Define the Standard reference distribution
  std_reference <- evaluation_matrix[
    year_data$stdorToU == "Std",
    ,
    drop = FALSE
  ]
  
  # Define the ToU reference distribution
  tou_reference <- evaluation_matrix[
    year_data$stdorToU == "ToU",
    ,
    drop = FALSE
  ]
  
  # Calculate depth relative to Standard households
  depth_std <- approximate_tukey_depth(
    evaluation_matrix,
    std_reference,
    projection_directions
  )
  
  # Calculate depth relative to ToU households
  depth_tou <- approximate_tukey_depth(
    evaluation_matrix,
    tou_reference,
    projection_directions
  )
  
  # Construct the yearly DD-plot dataset
  dd_results[[as.character(y)]] <- data.frame(
    LCLid = year_data$LCLid,
    year = year_data$year,
    stdorToU = year_data$stdorToU,
    Acorn_grouped = year_data$Acorn_grouped,
    depth_std = depth_std,
    depth_tou = depth_tou
  )
}

# Combine the yearly DD-plot datasets
dd_data <- do.call(rbind, dd_results)

# Reset row names
rownames(dd_data) <- NULL

# Calculate signed differences between group depths
dd_data$depth_difference <-
  dd_data$depth_tou - dd_data$depth_std

# Calculate absolute differences between group depths
dd_data$absolute_depth_difference <-
  abs(dd_data$depth_difference)

# Inspect the DD-plot dataset
dim(dd_data)
head(dd_data)
summary(dd_data[, 5:8])

# Verify the calculated depth values
stopifnot(
  nrow(dd_data) == nrow(multivariate_data),
  all(is.finite(dd_data$depth_std)),
  all(is.finite(dd_data$depth_tou)),
  all(dd_data$depth_std >= 0),
  all(dd_data$depth_std <= 1),
  all(dd_data$depth_tou >= 0),
  all(dd_data$depth_tou <= 1)
)

# ------------------------------------------------------------
# E. Construct the depth-versus-depth plots
# ------------------------------------------------------------
# Define common axis limits across years
dd_limit <- max(
  dd_data$depth_std,
  dd_data$depth_tou
) * 1.05

# Open the graphical output file
png(
  file.path(
    eda_figures_dir,
    "tariff_depth_depth_plots.png"
  ),
  width = 1800,
  height = 1000,
  res = 180
)

# Set a two-panel graphical layout
par(mfrow = c(1, 2))

# Construct a DD-plot for each year
for (y in analysis_years) {
  
  # Select observations in the current year
  year_data <- dd_data[dd_data$year == y, ]
  
  # Assign transparent colours by tariff group
  dd_colours <- adjustcolor(
    tariff_colours[
      as.character(year_data$stdorToU)
    ],
    alpha.f = 0.4
  )
  
  # Plot depth relative to the two tariff groups
  plot(
    year_data$depth_std,
    year_data$depth_tou,
    col = dd_colours,
    pch = 16,
    cex = 0.6,
    xlim = c(0, dd_limit),
    ylim = c(0, dd_limit),
    asp = 1,
    main = paste("DD-plot", y),
    xlab = "Depth relative to Standard",
    ylab = "Depth relative to ToU"
  )
  
  # Add the equal-depth reference line
  abline(
    a = 0,
    b = 1,
    lty = 2,
    col = "grey30",
    lwd = 2
  )
  
  # Add the tariff group legend
  legend(
    "topleft",
    legend = c("Standard", "ToU"),
    col = unname(tariff_colours),
    pch = 16,
    bty = "n"
  )
}

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# F. Summarise differences between group depths
# ------------------------------------------------------------
# Calculate descriptive DD-plot statistics by year
dd_summary <- do.call(
  rbind,
  lapply(
    analysis_years,
    function(y) {
      
      # Select observations in the current year
      year_data <- dd_data[dd_data$year == y, ]
      
      # Summarise differences between group depths
      data.frame(
        Year = y,
        N = nrow(year_data),
        Mean_absolute_difference = mean(
          year_data$absolute_depth_difference
        ),
        Median_absolute_difference = median(
          year_data$absolute_depth_difference
        ),
        Spearman_correlation = cor(
          year_data$depth_std,
          year_data$depth_tou,
          method = "spearman"
        ),
        More_central_Std_pct = 100 * mean(
          year_data$depth_difference < 0
        ),
        More_central_ToU_pct = 100 * mean(
          year_data$depth_difference > 0
        ),
        Equal_depth_pct = 100 * mean(
          year_data$depth_difference == 0
        )
      )
    }
  )
)

# Display the descriptive DD-plot statistics
print(dd_summary, digits = 4)

# ------------------------------------------------------------
# G. Export depth-based graphical results
# ------------------------------------------------------------
# Save the DD-plot dataset
saveRDS(
  dd_data,
  file.path(cleaned_dir, "dd_data.rds")
)

# Save the descriptive DD-plot statistics
write.csv(
  dd_summary,
  file.path(
    eda_tables_dir,
    "dd_summary.csv"
  ),
  row.names = FALSE
)

# Identify the generated graphical files
depth_graphical_files <- file.path(
  eda_figures_dir,
  c(
    "bagplots_Level_variability.png",
    "bagplots_Level_concentration.png",
    "tariff_depth_depth_plots.png"
  )
)

# Verify that all graphical files exist
stopifnot(all(file.exists(depth_graphical_files)))

# Display the generated graphical files
print(
  file.info(depth_graphical_files)[, "size", drop = FALSE]
)

# Findings:
# The bagplots confirm a strong positive association
# between consumption levels and daily variability.
# Standard households exhibit more extreme
# multivariate observations.
#
# The relationship between consumption levels and
# peak concentration is weaker. Some households
# exhibit exceptionally concentrated consumption
# despite relatively low total electricity usage.
#
# The DD-plots show a strong similarity in the
# multivariate centrality structure of Standard
# and ToU households in both years.
#
# In 2012, the Spearman correlation between group
# depths is 0.9917, suggesting substantial baseline
# similarity in multivariate centrality.
#
# In 2013, the mean absolute depth difference
# increases from 0.01113 to 0.01342, while the
# Spearman correlation decreases to 0.9887.
#
# These results suggest a modest differentiation
# between the two multivariate distributions
# following the introduction of dynamic tariffs.
#
# However, the distributions remain highly similar
# in their centrality structure. Differences in
# reference sample sizes and composition should
# also be considered.
#
# These exploratory findings do not establish
# statistical significance or causal effects.

# ============================================================
# 5. SENSITIVITY ANALYSIS
# ============================================================
# Objective:
# Assess the robustness of the main exploratory
# findings to alternative sample selection criteria
# and analytical time windows.

# ============================================================
# 5.1 SENSITIVITY TO SAMPLE SELECTION
# ============================================================
# Objective:
# Compare individual consumption changes across
# alternative analytical samples defined during
# the data cleaning phase.
#
# Investigate whether the main descriptive results
# depend on coverage requirements, time windows
# or persistent zero-consumption households.

# ------------------------------------------------------------
# A. Load the sensitivity analysis information
# ------------------------------------------------------------
# Extract the sensitivity analysis metadata
sensitivity_metadata <- cleaning_metadata$sensitivity

# Extract the household IDs for each scenario
sensitivity_ids <-
  sensitivity_metadata$sensitivity_sample_ids

# Extract the analytical dates for each scenario
sensitivity_dates <-
  sensitivity_metadata$sensitivity_sample_dates

# Inspect the available scenarios
print(names(sensitivity_ids))

# Display the number of households in each scenario
print(lengths(sensitivity_ids))

# Load the broader cleaned consumption dataset
hh_sensitivity <- readRDS(
  file.path(cleaned_dir, "hh_clean.rds")
)

# Retain only the variables required for this analysis
hh_sensitivity <- hh_sensitivity[
  , c(
    "LCLid",
    "day",
    "year",
    "stdorToU",
    "Acorn_grouped",
    "daily_total"
  )
]

# ------------------------------------------------------------
# B. Construct paired observations for each scenario
# ------------------------------------------------------------
# Define a function to calculate individual changes
calculate_sensitivity_changes <- function(
    household_ids,
    selected_dates
) {
  
  # Select households and dates for the scenario
  scenario_data <- hh_sensitivity[
    hh_sensitivity$LCLid %in% household_ids &
      hh_sensitivity$day %in% selected_dates,
  ]
  
  # Calculate mean daily consumption by household-year
  scenario_means <- aggregate(
    daily_total ~ LCLid + year +
      stdorToU + Acorn_grouped,
    data = scenario_data,
    FUN = mean
  )
  
  # Extract baseline observations
  baseline <- scenario_means[
    scenario_means$year == 2012,
    c(
      "LCLid",
      "stdorToU",
      "Acorn_grouped",
      "daily_total"
    )
  ]
  
  # Rename baseline consumption
  names(baseline)[4] <- "consumption_2012"
  
  # Extract intervention-year observations
  post <- scenario_means[
    scenario_means$year == 2013,
    c("LCLid", "daily_total")
  ]
  
  # Rename intervention-year consumption
  names(post)[2] <- "consumption_2013"
  
  # Match households across years
  changes <- merge(
    baseline,
    post,
    by = "LCLid"
  )
  
  # Calculate individual consumption changes
  changes$consumption_change <-
    changes$consumption_2013 -
    changes$consumption_2012
  
  # Verify the paired household structure
  stopifnot(
    nrow(changes) == length(household_ids),
    !anyDuplicated(changes$LCLid)
  )
  
  # Return the household-level changes
  return(changes)
}

# Calculate individual changes for all scenarios
sensitivity_changes <- lapply(
  names(sensitivity_ids),
  function(scenario) {
    
    calculate_sensitivity_changes(
      household_ids = sensitivity_ids[[scenario]],
      selected_dates = sensitivity_dates[[scenario]]
    )
  }
)

# Assign scenario names to the results
names(sensitivity_changes) <- names(sensitivity_ids)

# Verify the number of households in each scenario
print(sapply(sensitivity_changes, nrow))

# ------------------------------------------------------------
# C. Validate the primary scenario
# ------------------------------------------------------------
# Match the primary scenario to the original results
primary_validation <- merge(
  sensitivity_changes[["Primary"]][
    , c("LCLid", "consumption_change")
  ],
  household_changes[
    , c("LCLid", "consumption_change")
  ],
  by = "LCLid",
  suffixes = c("_sensitivity", "_original")
)

# Calculate the maximum absolute difference
primary_max_difference <- max(
  abs(
    primary_validation$consumption_change_sensitivity -
      primary_validation$consumption_change_original
  )
)

# Display the validation result
print(primary_max_difference)

# Verify consistency with the original analysis
stopifnot(
  nrow(primary_validation) == nrow(household_changes),
  primary_max_difference < 1e-6
)

# ------------------------------------------------------------
# D. Summarise consumption changes by scenario
# ------------------------------------------------------------
# Calculate descriptive statistics for each scenario
sensitivity_summary <- do.call(
  rbind,
  lapply(
    names(sensitivity_changes),
    function(scenario) {
      
      # Select the corresponding scenario
      scenario_data <- sensitivity_changes[[scenario]]
      
      # Extract Standard household changes
      std_changes <- scenario_data$consumption_change[
        scenario_data$stdorToU == "Std"
      ]
      
      # Extract ToU household changes
      tou_changes <- scenario_data$consumption_change[
        scenario_data$stdorToU == "ToU"
      ]
      
      # Construct the scenario summary
      data.frame(
        Scenario = scenario,
        Households = nrow(scenario_data),
        Std_N = length(std_changes),
        ToU_N = length(tou_changes),
        Std_mean_change = mean(std_changes),
        ToU_mean_change = mean(tou_changes),
        Std_median_change = median(std_changes),
        ToU_median_change = median(tou_changes),
        Std_reduction_pct = 100 * mean(std_changes < 0),
        ToU_reduction_pct = 100 * mean(tou_changes < 0),
        Difference_in_mean_changes =
          mean(tou_changes) - mean(std_changes)
      )
    }
  )
)

# Display the sensitivity analysis results
print(sensitivity_summary, digits = 4)

# ------------------------------------------------------------
# E. Compare alternative scenarios with the primary
# ------------------------------------------------------------
# Extract the primary difference in mean changes
primary_difference <-
  sensitivity_summary$Difference_in_mean_changes[
    sensitivity_summary$Scenario == "Primary"
  ]

# Calculate deviations from the primary result
sensitivity_summary$Deviation_from_primary <-
  sensitivity_summary$Difference_in_mean_changes -
  primary_difference

# Display the comparison across scenarios
print(
  sensitivity_summary[
    , c(
      "Scenario",
      "Households",
      "Difference_in_mean_changes",
      "Deviation_from_primary"
    )
  ],
  digits = 4
)

# ------------------------------------------------------------
# F. Plot sensitivity analysis results
# ------------------------------------------------------------
# Define readable scenario labels
scenario_labels <- c(
  Primary = "Primary",
  Relaxed_coverage = "Relaxed coverage",
  September_December = "September-December",
  October_December = "October-December",
  Exclude_persistent_zeros = "Exclude persistent zeros"
)

# Open the graphical output file
png(
  file.path(
    eda_figures_dir,
    "sample_selection_sensitivity.png"
  ),
  width = 1800,
  height = 1000,
  res = 180
)

# Increase the left margin for scenario labels
par(mar = c(5, 12, 4, 2))

# Define the plotting positions
plot_positions <- rev(
  seq_len(nrow(sensitivity_summary))
)

# Extract the scenario estimates
scenario_estimates <-
  sensitivity_summary$Difference_in_mean_changes

# Plot the descriptive differences
plot(
  scenario_estimates,
  plot_positions,
  pch = 19,
  cex = 1.5,
  col = tariff_colours["ToU"],
  yaxt = "n",
  xlim = range(c(0, scenario_estimates)) +
    c(-0.05, 0.05),
  ylim = c(0.5, nrow(sensitivity_summary) + 0.5),
  xlab = "Difference in mean changes (kWh/day)",
  ylab = "",
  main = "Sensitivity to sample selection"
)

# Add scenario labels
axis(
  2,
  at = plot_positions,
  labels = unname(
    scenario_labels[sensitivity_summary$Scenario]
  ),
  las = 1
)

# Add a reference line for no difference
abline(
  v = 0,
  lty = 2,
  col = "grey40"
)

# Add a reference line for the primary estimate
abline(
  v = primary_difference,
  lty = 3,
  col = tariff_colours["ToU"],
  lwd = 2
)

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# G. Export sensitivity analysis results
# ------------------------------------------------------------
# Save the descriptive sensitivity results
write.csv(
  sensitivity_summary,
  file.path(
    eda_tables_dir,
    "sample_selection_sensitivity.csv"
  ),
  row.names = FALSE
)

# Save the scenario-specific household changes
saveRDS(
  sensitivity_changes,
  file.path(
    cleaned_dir,
    "sensitivity_household_changes.rds"
  )
)

# Verify the graphical output
stopifnot(
  file.exists(
    file.path(
      eda_figures_dir,
      "sample_selection_sensitivity.png"
    )
  )
)

# Remove the temporary daily consumption dataset
rm(hh_sensitivity)

# Release unused memory
gc()

# Findings:
# The primary scenario exactly reproduces the
# previously calculated individual consumption
# changes, confirming computational consistency.
#
# Across all five scenarios, ToU households show
# a larger average consumption reduction than
# Standard households.
#
# Differences in mean changes range from -0.3654
# to -0.3153 kWh/day, indicating consistency
# across the alternative analytical specifications.
#
# Relaxing the coverage requirement and excluding
# households with persistent zero consumption
# have a negligible impact on the descriptive
# results.
#
# Shorter observation windows produce slightly
# larger differences, although both the sample
# composition and the observation period change.
#
# Overall, the descriptive findings appear robust
# to the investigated sample selection decisions.
# However, statistical significance and causal
# interpretation require further investigation.

# ============================================================
# 5.2 SENSITIVITY ACROSS SOCIOECONOMIC GROUPS
# ============================================================
# Objective:
# Investigate whether the descriptive differences
# between tariff groups remain stable across
# alternative analytical specifications within
# each socioeconomic category.
#
# Assess whether the overall robustness of the
# results also holds at the socioeconomic level.

# ------------------------------------------------------------
# A. Calculate socioeconomic sensitivity statistics
# ------------------------------------------------------------
# Construct scenario and socioeconomic combinations
sensitivity_acorn_groups <- expand.grid(
  Scenario = names(sensitivity_changes),
  ACORN_group = valid_acorn_groups,
  stringsAsFactors = FALSE
)

# Calculate descriptive statistics for each combination
acorn_sensitivity_summary <- do.call(
  rbind,
  lapply(
    seq_len(nrow(sensitivity_acorn_groups)),
    function(i) {
      
      # Identify the scenario and socioeconomic group
      scenario <- sensitivity_acorn_groups$Scenario[i]
      group <- sensitivity_acorn_groups$ACORN_group[i]
      
      # Select the corresponding household observations
      scenario_data <- sensitivity_changes[[scenario]]
      
      group_data <- scenario_data[
        scenario_data$Acorn_grouped == group,
      ]
      
      # Extract Standard household changes
      std_changes <- group_data$consumption_change[
        group_data$stdorToU == "Std"
      ]
      
      # Extract ToU household changes
      tou_changes <- group_data$consumption_change[
        group_data$stdorToU == "ToU"
      ]
      
      # Construct the socioeconomic sensitivity summary
      data.frame(
        Scenario = scenario,
        ACORN_group = group,
        Households = nrow(group_data),
        Std_N = length(std_changes),
        ToU_N = length(tou_changes),
        Std_mean_change = mean(std_changes),
        ToU_mean_change = mean(tou_changes),
        Std_median_change = median(std_changes),
        ToU_median_change = median(tou_changes),
        Std_reduction_pct = 100 * mean(std_changes < 0),
        ToU_reduction_pct = 100 * mean(tou_changes < 0),
        Difference_in_mean_changes =
          mean(tou_changes) - mean(std_changes)
      )
    }
  )
)

# Display socioeconomic sensitivity results
print(acorn_sensitivity_summary, digits = 4)

# ------------------------------------------------------------
# B. Compare results with the primary scenario
# ------------------------------------------------------------
# Extract primary results for each socioeconomic group
primary_acorn_differences <- setNames(
  acorn_sensitivity_summary$Difference_in_mean_changes[
    acorn_sensitivity_summary$Scenario == "Primary"
  ],
  acorn_sensitivity_summary$ACORN_group[
    acorn_sensitivity_summary$Scenario == "Primary"
  ]
)

# Calculate deviations from group-specific primary results
acorn_sensitivity_summary$Deviation_from_primary <-
  acorn_sensitivity_summary$Difference_in_mean_changes -
  primary_acorn_differences[
    acorn_sensitivity_summary$ACORN_group
  ]

# Display the comparison across scenarios
print(
  acorn_sensitivity_summary[
    , c(
      "Scenario",
      "ACORN_group",
      "Households",
      "Difference_in_mean_changes",
      "Deviation_from_primary"
    )
  ],
  digits = 4
)

# ------------------------------------------------------------
# C. Validate socioeconomic sensitivity results
# ------------------------------------------------------------
# Extract primary socioeconomic sensitivity results
primary_acorn_validation <- acorn_sensitivity_summary[
  acorn_sensitivity_summary$Scenario == "Primary",
]

# Extract the original socioeconomic differences
original_acorn_differences <- sapply(
  valid_acorn_groups,
  function(group) {
    
    # Select the original socioeconomic summary
    group_data <- acorn_individual_change_summary[
      acorn_individual_change_summary$ACORN_group == group,
    ]
    
    # Calculate the difference in mean changes
    group_data$Mean[group_data$Tariff_group == "ToU"] -
      group_data$Mean[group_data$Tariff_group == "Std"]
  }
)

# Calculate the maximum absolute difference
acorn_validation_difference <- max(
  abs(
    primary_acorn_differences[valid_acorn_groups] -
      original_acorn_differences[valid_acorn_groups]
  )
)

# Display the validation result
print(acorn_validation_difference)

# Verify the consistency and completeness of the results
stopifnot(
  nrow(acorn_sensitivity_summary) ==
    length(sensitivity_changes) *
    length(valid_acorn_groups),
  all(acorn_sensitivity_summary$Std_N > 0),
  all(acorn_sensitivity_summary$ToU_N > 0),
  acorn_validation_difference < 1e-6
)

# ------------------------------------------------------------
# D. Plot socioeconomic sensitivity results
# ------------------------------------------------------------
# Define a common horizontal scale
acorn_sensitivity_xlim <- range(
  c(
    0,
    acorn_sensitivity_summary$Difference_in_mean_changes
  )
) + c(-0.05, 0.05)

# Open the graphical output file
png(
  file.path(
    eda_figures_dir,
    "acorn_sample_selection_sensitivity.png"
  ),
  width = 3000,
  height = 1000,
  res = 180
)

# Set a three-panel graphical layout
par(
  mfrow = c(1, 3),
  mar = c(5, 10, 4, 2)
)

# Plot sensitivity results for each socioeconomic group
for (group in valid_acorn_groups) {
  
  # Select the corresponding socioeconomic results
  group_data <- acorn_sensitivity_summary[
    acorn_sensitivity_summary$ACORN_group == group,
  ]
  
  # Ensure consistent scenario ordering
  group_data <- group_data[
    match(names(sensitivity_changes), group_data$Scenario),
  ]
  
  # Define the plotting positions
  plot_positions <- rev(seq_len(nrow(group_data)))
  
  # Plot the descriptive differences
  plot(
    group_data$Difference_in_mean_changes,
    plot_positions,
    pch = 19,
    cex = 1.5,
    col = tariff_colours["ToU"],
    yaxt = "n",
    xlim = acorn_sensitivity_xlim,
    ylim = c(0.5, nrow(group_data) + 0.5),
    main = group,
    xlab = "Difference in mean changes (kWh/day)",
    ylab = ""
  )
  
  # Add scenario labels
  axis(
    2,
    at = plot_positions,
    labels = unname(
      scenario_labels[group_data$Scenario]
    ),
    las = 1,
    cex.axis = 0.8
  )
  
  # Add a reference line for no difference
  abline(
    v = 0,
    lty = 2,
    col = "grey40"
  )
  
  # Add the group-specific primary reference line
  abline(
    v = primary_acorn_differences[group],
    lty = 3,
    col = tariff_colours["ToU"],
    lwd = 2
  )
}

# Close and save the graphical output
dev.off()

# ------------------------------------------------------------
# E. Export socioeconomic sensitivity results
# ------------------------------------------------------------
# Save the socioeconomic sensitivity statistics
write.csv(
  acorn_sensitivity_summary,
  file.path(
    eda_tables_dir,
    "acorn_sample_selection_sensitivity.csv"
  ),
  row.names = FALSE
)

# Verify the graphical output
stopifnot(
  file.exists(
    file.path(
      eda_figures_dir,
      "acorn_sample_selection_sensitivity.png"
    )
  )
)

# Findings:
# The primary scenario exactly reproduces the
# previously calculated socioeconomic differences.
#
# Across all fifteen combinations of analytical
# scenarios and ACORN groups, ToU households show
# a larger average consumption reduction than
# Standard households.
#
# Relaxing the coverage requirement and excluding
# households with persistent zero consumption
# have a limited impact across all ACORN groups.
#
# Shorter observation windows reveal greater
# sensitivity within the Affluent and Comfortable
# groups, while Adversity shows more stable results.
#
# The direction of the descriptive differences
# is robust, although their magnitude depends
# partly on the selected observation window.
#
# Changes in sample composition and temporal
# exposure prevent a separate interpretation
# of these sources of sensitivity.
#
# Statistical significance and causal interpretation
# remain subject to subsequent inferential analysis.
