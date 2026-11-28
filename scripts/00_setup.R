# ==== 00. PROJECT SET-UP ====
# Purpose: Initialize the analytical environment and install/load dependencies.

# All objects created related to packages will start with "packages_"
# Define required packages
packages_required <- c(
  "DALEX",
  "DALEXtra",
  "PRROC",
  "RColorBrewer",
  "ResourceSelection",
  "broom",
  "car",
  "corrr",
  "cowplot",
  "dcurves",
  "doParallel",
  "dplyr",
  "flextable",
  "ggplot2",
  "glmnet",
  "gt",
  "gtsummary",
  "httr",
  "janitor",
  "jsonlite",
  "kernlab",
  "logistf",
  "magick",
  "naniar",
  "officer",
  "pROC",
  "patchwork",
  "plumber",
  "probably",
  "ranger",
  "shiny",
  "shinythemes",
  "themis",
  "tidymodels",
  "tidyverse",
  "vip",
  "xgboost",
  "yardstick"
)

# Function to check, install, and load packages
packages_setup <- function(packages) {
  missing_packages <- packages[!(packages %in% installed.packages()[, "Package"])]

  if (length(missing_packages) > 0) {
    message("Installing missing packages: ", paste(missing_packages, collapse = ", "))
    install.packages(missing_packages, dependencies = TRUE)
  } else {
    message("All required packages are already installed.")
  }

  # Load packages
  invisible(lapply(packages, library, character.only = TRUE))
}

# Run setup
packages_setup(packages_required)
