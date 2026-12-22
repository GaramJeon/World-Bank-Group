#========================================================
# MASTER SCRIPT — VIETNAM TAX REVENUE ECM FORECASTING
# Run this script to execute the full training exercise.
# All user settings are controlled from this file only.
#========================================================

rm(list = ls())
graphics.off()

#========================================================
# 1. INSTALL AND LOAD PACKAGES
#========================================================

required_packages <- c(
  "readxl", "dplyr", "dynlm", "zoo", "janitor",
  "tseries", "urca", "vars", "tidyr",
  "ggplot2", "patchwork", "writexl"
)

missing <- required_packages[!required_packages %in% installed.packages()[, "Package"]]
if (length(missing) > 0) install.packages(missing)

invisible(lapply(required_packages, library, character.only = TRUE))


#========================================================
# 2. ROOT DIRECTORY
#========================================================

root           <- dirname(rstudioapi::getActiveDocumentContext()$path)
data_path      <- file.path(root, "data")
functions_path <- file.path(root, "functions")


#========================================================
# 3. USER SETTINGS
# This is the only section participants need to edit.
#========================================================

#----------------------------
# Chart and forecast options
#----------------------------
plot_start_year <- 2021   # first year shown on charts
forecast_ci     <- 0.90   # confidence interval width (0 to 1)
n_bootstrap     <- 1000   # bootstrap draws (the more draws the slower the code)
last_obs_year   <- 2025   # last year of observed data

#----------------------------
# Parameter overrides
# ECM term:    must be between -1 and 0
#              closer to -1 = faster adjustment to equilibrium
#              set to NULL to use the estimated value
# LR buoyancy: must be positive; typical range 0.7 to 2.0
#              >1 = progressive; <1 = regressive
#              set to NULL to use the estimated value
#----------------------------

# CIT — Corporate Income Tax
override_cit_ecm_term    <- -0.5
override_cit_lr_buoyancy <- 0.6

# PIT — Personal Income Tax
override_pit_ecm_term    <- NULL
override_pit_lr_buoyancy <- NULL

# Excise Tax
override_exc_ecm_term    <- -0.5
override_exc_lr_buoyancy <- NULL

# VAT
override_vat_ecm_term    <- NULL
override_vat_lr_buoyancy <- NULL

# Trade Taxes
override_trd_ecm_term    <- NULL
override_trd_lr_buoyancy <- NULL

# Other Taxes
override_oth_ecm_term    <- -0.75
override_oth_lr_buoyancy <- 1.0

#----------------------------
# Scenario settings
# run_scenario_*:    TRUE = run and plot; FALSE = skip
# scenario_direction: "both" = low and high
#                     "low"  = negative shock only
#                     "high" = positive shock only
#----------------------------

run_scenario_cit   <- FALSE
run_scenario_pit   <- FALSE
run_scenario_exc   <- FALSE
run_scenario_vat   <- FALSE
run_scenario_trd   <- FALSE
run_scenario_oth   <- TRUE

scenario_direction <- "both"


#========================================================
# 4. SOURCE FUNCTIONS AND SCRIPTS
#========================================================

source(file.path(functions_path, "ecm_functions.R"))

source(file.path(data_path, "00_PrepareData.R"))
source(file.path(root,      "01_TestCointegration.R"))
source(file.path(root,      "02_EstimateVNMModel.R"))
source(file.path(root,      "03_ForecastRevenue.R"))
source(file.path(root,      "04_Scenarios.R"))


