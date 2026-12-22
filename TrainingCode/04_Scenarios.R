#========================================================
# 04_Scenarios.R
# Macro base shock scenarios — ±1 SD shift in year 1
# log level of each tax base variable.
# Scenario lines superimposed on baseline forecast charts
# with confidence intervals.
# NOTE: Run via master.R — packages, paths, functions,
#       and user settings are defined there and inherited.
#========================================================

# Load models
load(file.path(data_path, "tax_models.RData"))


#========================================================
# 1. APPLY SAME OVERRIDES AS BASELINE
#========================================================

model_coefs$cit <- apply_overrides(
  model_coefs$cit, "^L\\(lcit", "^L\\(lgos",
  override_cit_ecm_term, override_cit_lr_buoyancy,
  last_obs, "lcit", "lgos"
)
model_coefs$pit <- apply_overrides(
  model_coefs$pit, "^L\\(lpit", "^L\\(llabor",
  override_pit_ecm_term, override_pit_lr_buoyancy,
  last_obs, "lpit", "llabor"
)
model_coefs$excise <- apply_overrides(
  model_coefs$excise, "^L\\(lexc", "^L\\(limports",
  override_exc_ecm_term, override_exc_lr_buoyancy,
  last_obs, "lexc", "limports"
)
model_coefs$vat <- apply_overrides(
  model_coefs$vat, "^L\\(lvat", "^L\\(lcons",
  override_vat_ecm_term, override_vat_lr_buoyancy,
  last_obs, "lvat", "lcons"
)
model_coefs$trade <- apply_overrides(
  model_coefs$trade, "^L\\(ltrade_tax", "^L\\(limports",
  override_trd_ecm_term, override_trd_lr_buoyancy,
  last_obs, "ltrade_tax", "limports"
)
model_coefs$other <- apply_overrides(
  model_coefs$other, "^L\\(lother", "^L\\(lgdp",
  override_oth_ecm_term, override_oth_lr_buoyancy,
  last_obs, "lother", "lgdp"
)


#========================================================
# 2. LOAD MACRO ASSUMPTIONS
#========================================================

df_forecast <- read_excel(file.path(data_path, "TaxBaseForecasts.xlsx"),
                          sheet = "Sheet1") %>%
  mutate(
    lgos     = log(gross_operating_surplus),
    llabor   = log(labor_income),
    lcons    = log(private_consumption_value_million_lcu),
    limports = log(gnfs_imports_value_million_lcu),
    lgdp     = log(gross_operating_surplus + labor_income)
  ) %>%
  filter(year > last_obs_year)


#========================================================
# 3. COMPUTE HISTORICAL SD OF BASE VARIABLES
#========================================================

sd_start_year <- last_obs_year - 10

df_sd <- as.data.frame(df_estimation) %>%
  filter(year > sd_start_year)

sd_lgos     <- sd(diff(df_sd$lgos),     na.rm = TRUE)
sd_llabor   <- sd(diff(df_sd$llabor),   na.rm = TRUE)
sd_lcons    <- sd(diff(df_sd$lcons),    na.rm = TRUE)
sd_limports <- sd(diff(df_sd$limports), na.rm = TRUE)
sd_lgdp     <- sd(diff(df_sd$lgdp),     na.rm = TRUE)


cat("=== 1 SD of annual log changes in macro bases ===\n")
cat("GOS:     ", round(sd_lgos,     3), "| implies ±",
    round((exp(sd_lgos)     - 1) * 100, 1), "% level shock\n")
cat("Labor:   ", round(sd_llabor,   3), "| implies ±",
    round((exp(sd_llabor)   - 1) * 100, 1), "% level shock\n")
cat("Cons:    ", round(sd_lcons,    3), "| implies ±",
    round((exp(sd_lcons)    - 1) * 100, 1), "% level shock\n")
cat("Imports: ", round(sd_limports, 3), "| implies ±",
    round((exp(sd_limports) - 1) * 100, 1), "% level shock\n")
cat("GDP:     ", round(sd_lgdp,     3), "| implies ±",
    round((exp(sd_lgdp)     - 1) * 100, 1), "% level shock\n")


#========================================================
# 4. BUILD SCENARIO PROJECTIONS
#========================================================

make_scenario <- function(df_base, var, shock_size) {
  df_shocked <- df_base
  df_shocked[[var]][1] <- df_base[[var]][1] + shock_size
  df_shocked
}

proj_cit_low  <- make_scenario(df_forecast, "lgos",     -sd_lgos)
proj_cit_high <- make_scenario(df_forecast, "lgos",     +sd_lgos)
proj_pit_low  <- make_scenario(df_forecast, "llabor",   -sd_llabor)
proj_pit_high <- make_scenario(df_forecast, "llabor",   +sd_llabor)
proj_exc_low  <- make_scenario(df_forecast, "limports", -sd_limports)
proj_exc_high <- make_scenario(df_forecast, "limports", +sd_limports)
proj_vat_low  <- make_scenario(df_forecast, "lcons",    -sd_lcons)
proj_vat_high <- make_scenario(df_forecast, "lcons",    +sd_lcons)
proj_trd_low  <- make_scenario(df_forecast, "limports", -sd_limports)
proj_trd_high <- make_scenario(df_forecast, "limports", +sd_limports)
proj_oth_low  <- make_scenario(df_forecast, "lgdp",     -sd_lgdp)
proj_oth_high <- make_scenario(df_forecast, "lgdp",     +sd_lgdp)


#========================================================
# 5. RUN POINT FORECASTS
#========================================================

run_pt <- function(proj) {
  forecast_point(
    proj          = proj,
    model_coefs   = model_coefs,
    last_obs      = last_obs,
    df_estimation = df_estimation
  )
}

# Baseline point forecast — for reference
pt_base <- run_pt(df_forecast)

if (run_scenario_cit) {
  pt_cit_low  <- run_pt(proj_cit_low)
  pt_cit_high <- run_pt(proj_cit_high)
}
if (run_scenario_pit) {
  pt_pit_low  <- run_pt(proj_pit_low)
  pt_pit_high <- run_pt(proj_pit_high)
}
if (run_scenario_exc) {
  pt_exc_low  <- run_pt(proj_exc_low)
  pt_exc_high <- run_pt(proj_exc_high)
}
if (run_scenario_vat) {
  pt_vat_low  <- run_pt(proj_vat_low)
  pt_vat_high <- run_pt(proj_vat_high)
}
if (run_scenario_trd) {
  pt_trd_low  <- run_pt(proj_trd_low)
  pt_trd_high <- run_pt(proj_trd_high)
}
if (run_scenario_oth) {
  pt_oth_low  <- run_pt(proj_oth_low)
  pt_oth_high <- run_pt(proj_oth_high)
}


#========================================================
# 6. REBUILD BASELINE FORECAST PLOTS
# These are the same plots from 03_ForecastRevenue.R
# but recreated here so we can add scenario lines
# Requires fc_pct, fc_trl, and plot objects from 03
# which are still in the environment
#========================================================

# --- % of GDP base plots ---
base_cit <- plot_tax(fc_pct, "cit",    "cit_lo", "cit_hi",
                     "Corporate Income Tax",  last_obs_year, forecast_ci)
base_pit <- plot_tax(fc_pct, "pit",    "pit_lo", "pit_hi",
                     "Personal Income Tax",   last_obs_year, forecast_ci)
base_exc <- plot_tax(fc_pct, "excise", "exc_lo", "exc_hi",
                     "Excise Tax",            last_obs_year, forecast_ci)
base_vat <- plot_tax(fc_pct, "vat",    "vat_lo", "vat_hi",
                     "VAT",                   last_obs_year, forecast_ci)
base_trd <- plot_tax(fc_pct, "trade",  "trd_lo", "trd_hi",
                     "Trade Taxes",           last_obs_year, forecast_ci)
base_oth <- plot_tax(fc_pct, "other",  "oth_lo", "oth_hi",
                     "Other Taxes",           last_obs_year, forecast_ci)
base_tot <- plot_tax(fc_pct, "total",  "tot_lo", "tot_hi",
                     "Total Tax Revenue",     last_obs_year, forecast_ci)


#========================================================
# 7. OVERLAY SCENARIOS AND PLOT
# One window per active tax — individual tax + total
# Each shows baseline CI ribbon with scenario lines on top
#========================================================

plot_with_scenarios <- function(p_tax, p_total,
                                fc_lo, fc_hi,
                                tax_var, tax_label,
                                direction) {
  
  fc_lo_use <- if (direction %in% c("both", "low"))  fc_lo else NULL
  fc_hi_use <- if (direction %in% c("both", "high")) fc_hi else NULL
  
  p_tax   <- add_scenarios(p_tax,   fc_lo_use, fc_hi_use, tax_var,
                           last_obs = last_obs, last_obs_year = last_obs_year)
  p_total <- add_scenarios_total(p_total, fc_lo_use, fc_hi_use,
                                 last_obs = last_obs, last_obs_year = last_obs_year)
  
  (p_tax | p_total) +
    plot_annotation(
      title    = paste(tax_label, "— ±1 SD Macro Base Shock"),
      subtitle = "Ribbon: 90% bootstrap CI   |   Colored lines: low and high scenarios",
      caption  = "Shock: permanent ±1 SD shift to macro base level."
    )
}


if (run_scenario_cit) {
  dev.new(width = 14, height = 6)
  print(plot_with_scenarios(base_cit, base_tot,
                            pt_cit_low, pt_cit_high,
                            "lcit", "Corporate Income Tax",
                            scenario_direction))
}

if (run_scenario_pit) {
  dev.new(width = 14, height = 6)
  print(plot_with_scenarios(base_pit, base_tot,
                            pt_pit_low, pt_pit_high,
                            "lpit", "Personal Income Tax",
                            scenario_direction))
}

if (run_scenario_exc) {
  dev.new(width = 14, height = 6)
  print(plot_with_scenarios(base_exc, base_tot,
                            pt_exc_low, pt_exc_high,
                            "lexc", "Excise Tax",
                            scenario_direction))
}

if (run_scenario_vat) {
  dev.new(width = 14, height = 6)
  print(plot_with_scenarios(base_vat, base_tot,
                            pt_vat_low, pt_vat_high,
                            "lvat", "VAT",
                            scenario_direction))
}

if (run_scenario_trd) {
  dev.new(width = 14, height = 6)
  print(plot_with_scenarios(base_trd, base_tot,
                            pt_trd_low, pt_trd_high,
                            "ltrade_tax", "Trade Taxes",
                            scenario_direction))
}

if (run_scenario_oth) {
  dev.new(width = 14, height = 6)
  print(plot_with_scenarios(base_oth, base_tot,
                            pt_oth_low, pt_oth_high,
                            "lother", "Other Taxes",
                            scenario_direction))
}


#========================================================
# 8. EXPORT SCENARIO TABLE
#========================================================

# Build comparison table — scenario vs baseline in % of GDP
get_scenario_row <- function(pt, tax_var, scenario_label, tax_label) {
  gdp <- exp(pt$lgdp)
  data.frame(
    tax      = tax_label,
    year     = pt$year,
    scenario = scenario_label,
    value    = round((exp(pt[[tax_var]]) / gdp) * 100, 3)
  )
}

scenario_table <- data.frame()

base_rows <- function(tax_var, tax_label) {
  gdp <- exp(pt_base$lgdp)
  data.frame(
    tax      = tax_label,
    year     = pt_base$year,
    scenario = "Baseline",
    value    = round((exp(pt_base[[tax_var]]) / gdp) * 100, 3)
  )
}

if (run_scenario_cit) {
  scenario_table <- bind_rows(scenario_table,
                              base_rows("lcit", "CIT"),
                              get_scenario_row(pt_cit_low,  "lcit", "Low (−1 SD)",  "CIT"),
                              get_scenario_row(pt_cit_high, "lcit", "High (+1 SD)", "CIT"))
}
if (run_scenario_pit) {
  scenario_table <- bind_rows(scenario_table,
                              base_rows("lpit", "PIT"),
                              get_scenario_row(pt_pit_low,  "lpit", "Low (−1 SD)",  "PIT"),
                              get_scenario_row(pt_pit_high, "lpit", "High (+1 SD)", "PIT"))
}
if (run_scenario_exc) {
  scenario_table <- bind_rows(scenario_table,
                              base_rows("lexc", "Excise"),
                              get_scenario_row(pt_exc_low,  "lexc", "Low (−1 SD)",  "Excise"),
                              get_scenario_row(pt_exc_high, "lexc", "High (+1 SD)", "Excise"))
}
if (run_scenario_vat) {
  scenario_table <- bind_rows(scenario_table,
                              base_rows("lvat", "VAT"),
                              get_scenario_row(pt_vat_low,  "lvat", "Low (−1 SD)",  "VAT"),
                              get_scenario_row(pt_vat_high, "lvat", "High (+1 SD)", "VAT"))
}
if (run_scenario_trd) {
  scenario_table <- bind_rows(scenario_table,
                              base_rows("ltrade_tax", "Trade"),
                              get_scenario_row(pt_trd_low,  "ltrade_tax", "Low (−1 SD)",  "Trade"),
                              get_scenario_row(pt_trd_high, "ltrade_tax", "High (+1 SD)", "Trade"))
}
if (run_scenario_oth) {
  scenario_table <- bind_rows(scenario_table,
                              base_rows("lother", "Other"),
                              get_scenario_row(pt_oth_low,  "lother", "Low (−1 SD)",  "Other"),
                              get_scenario_row(pt_oth_high, "lother", "High (+1 SD)", "Other"))
}

scenario_wide <- scenario_table |>
  tidyr::pivot_wider(names_from = scenario, values_from = value) |>
  mutate(
    `Low vs Baseline`  = round(`Low (−1 SD)`  - Baseline, 3),
    `High vs Baseline` = round(`High (+1 SD)` - Baseline, 3)
  )

print(scenario_wide)

write_xlsx(
  list(scenarios = scenario_wide),
  path = file.path(data_path, "TaxScenarios_Output.xlsx")
)

message("04_Scenarios.R complete — output saved to data folder.")
