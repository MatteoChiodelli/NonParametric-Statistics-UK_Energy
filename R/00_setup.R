# ============================================================
# NONPARAMETRIC STATISTICS - PROJECT ON THE ENERGY MARKET
# 00. SETUP
# ============================================================
# This script initializes the project environment and defines
# the general settings required for the subsequent analyses.
#
# A random seed is set to ensure the reproducibility of
# procedures involving randomness, such as sampling,
# permutation tests and bootstrap methods.
#
# Relative paths are used to ensure that the code can be
# executed by all team members on different computers,
# without modifying personal directory paths.
#
# The script checks whether the data directory exists and
# automatically creates the output directories where figures
# and tables will be stored throughout the analysis.
#
# This preliminary step ensures a consistent, organized
# and reproducible workflow across the shared GitHub project.

# Reproducibility
set.seed(123)

# Project directories
data_dir <- "Data"
results_dir <- "Results"

# Check that the data directory exists
if (!dir.exists(data_dir)) {
  stop("Data directory not found. Open the RStudio project.")
}

# Create output directories if they do not exist
dir.create(results_dir, showWarnings = FALSE)
dir.create(file.path(results_dir, "Figures"), showWarnings = FALSE)
dir.create(file.path(results_dir, "Tables"), showWarnings = FALSE)
