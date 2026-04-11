# ==============================================================================
# 00_setup.R
# 
# Beyond Text: Using AI-Generated Visual Conjoints to Study Gender and 
# Housework Attribution
# 
# Léa Pessin & Kevin Munger
#
# Purpose: Install and load all required R packages for the replication.
#          Run this script once before running any other scripts.
#
# R version used: 4.4.2
# ==============================================================================

# --- Required packages --------------------------------------------------------

required_packages <- c(
  "tidyverse",     # Data wrangling and visualization (includes dplyr, ggplot2, etc.)
  "readr",         # CSV reading
  "janitor",       # Column name cleaning
  "stringr",       # String manipulation
  "forcats",       # Factor handling
  "sandwich",      # Robust standard errors
  "lmtest",        # Coefficient testing
  "car",           # Companion to Applied Regression
  "broom",         # Tidy model outputs
  "fixest",        # Fixed effects estimation
  "marginaleffects", # Marginal effects
  "cjoint",        # Conjoint analysis (AMCE estimation)
  "cregg",         # Conjoint analysis (marginal means, ASH adjustment)
  "ashr",          # Adaptive shrinkage for multiple testing correction
  "here"           # Relative file paths
)

# Install any missing packages
new_packages <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) {
  message("Installing missing packages: ", paste(new_packages, collapse = ", "))
  install.packages(new_packages)
}

# Load all packages
invisible(lapply(required_packages, library, character.only = TRUE))

# Set project root using here::here()
# This ensures all file paths are relative to the project root
message("Project root: ", here::here())
message("Setup complete. All packages loaded.")
