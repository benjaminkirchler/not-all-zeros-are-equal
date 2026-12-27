###############################################################################
# 00_setup.R
#
# Prepares the R session for the other scripts:
#   Step 1  check that we are in the right folder
#   Step 2  install the packages that are missing and load all packages
#   Step 3  create the output folders
#
# This is the only place where packages are loaded. Run this file once before the
# scripts 01 to 03. masterfile.R does this automatically.
###############################################################################

# ---- Step 1: working directory ----------------------------------------------
# All paths are relative to the repository root. Opening echoes.Rproj in RStudio
# sets the working directory correctly.
if (!file.exists("masterfile.R")) {
  stop("Please run the scripts from the repository root (open echoes.Rproj).")
}

# ---- Step 2: packages -------------------------------------------------------
packages <- c("haven", "dplyr", "tidyr", "ggplot2", "ragg", "sandwich", "lmtest")

# Install the packages that are missing
missing_packages <- packages[!packages %in% rownames(installed.packages())]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

# Load all packages
library(haven)      # read the SPSS file
library(dplyr)      # data preparation
library(tidyr)      # wide and long format
library(ggplot2)    # figures
library(ragg)       # PNG files
library(sandwich)   # robust and clustered standard errors
library(lmtest)     # Breusch-Pagan and Wald tests

# ---- Step 3: folders --------------------------------------------------------
dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
dir.create("output/tables",  showWarnings = FALSE, recursive = TRUE)
dir.create("paper/figures",  showWarnings = FALSE, recursive = TRUE)

message("00_setup.R done.")
