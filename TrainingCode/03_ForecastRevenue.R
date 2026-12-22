#========================================================
# 03_ForecastRevenue.R
# Runs ECM forecasts for all six tax components and
# produces % of GDP and Trillion LCU plots across six
# separate windows.
# NOTE: Run via master.R — packages, paths, functions,
#       and user settings are defined there and inherited.
#========================================================

# Load estimated models from script 02
load(file.path(data_path, "tax_models.RData"))


#========================================================
# 1. APPLY PARAMETER OVERRIDES
#========================================================

cat("=== Pre-override buoyancies ===\n")
print_lr_buoyancy(model_coefs$cit,    "CIT",    "^L\\(lcit",       "^L\\(lgos")
print_lr_buoyancy(model_coefs$pit,    "PIT",    "^L\\(lpit",       "^L\\(llabor")
print_lr_buoyancy(model_coefs$excise, "Excise", "^L\\(lexc",       "^L\\(limports")
print_lr_buoyancy(model_coefs$vat,    "VAT",    "^L\\(lvat",       "^L\\(lcons")
print_lr_buoyancy(model_coefs$trade,  "Trade",  "^L\\(ltrade_tax", "^L\\(limports")
print_lr_buoyancy(model_coefs$other,  "Other",  "^L\\(lother",     "^L\\(lgdp")

cat("\n=== Applying overrides ===\n")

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

cat("\n=== Post-override buoyancies ===\n")
print_lr_buoyancy(model_coefs$cit,    "CIT",    "^L\\(lcit",       "^L\\(lgos")
print_lr_buoyancy(model_coefs$pit,    "PIT",    "^L\\(lpit",       "^L\\(llabor")
print_lr_buoyancy(model_coefs$excise, "Excise", "^L\\(lexc",       "^L\\(limports")
print_lr_buoyancy(model_coefs$vat,    "VAT",    "^L\\(lvat",       "^L\\(lcons")
print_lr_buoyancy(model_coefs$trade,  "Trade",  "^L\\(ltrade_tax", "^L\\(limports")
print_lr_buoyancy(model_coefs$other,  "Other",  "^L\\(lother",     "^L\\(lgdp")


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
# 3. RUN FORECAST
#========================================================

fc_base <- forecast_taxes(
  proj          = df_forecast,
  model_coefs   = model_coefs,
  model_resid   = model_resid,
  last_obs      = last_obs,
  df_estimation = df_estimation,
  n_boot        = n_bootstrap,
  ci            = forecast_ci
)


#========================================================
# 4. BUILD PLOT DATASETS
#========================================================

s <- 1e6   # million LCU to trillion LCU conversion factor

#----------------------------
# % of GDP
#----------------------------
pct_base <- to_pct_gdp(fc_base, "Baseline")

hist_pct <- df_estimation |>
  mutate(
    gdp      = exp(lgdp),
    cit      = (exp(lcit)       / gdp) * 100,
    pit      = (exp(lpit)       / gdp) * 100,
    excise   = (exp(lexc)       / gdp) * 100,
    vat      = (exp(lvat)       / gdp) * 100,
    trade    = (exp(ltrade_tax) / gdp) * 100,
    other    = (exp(lother)     / gdp) * 100,
    total    = cit + pit + excise + vat + trade + other,
    scenario = "Historical",
    cit_lo = NA, cit_hi = NA, pit_lo = NA, pit_hi = NA,
    exc_lo = NA, exc_hi = NA, vat_lo = NA, vat_hi = NA,
    trd_lo = NA, trd_hi = NA, oth_lo = NA, oth_hi = NA,
    tot_lo = NA, tot_hi = NA
  ) |>
  dplyr::select(year, scenario, cit, pit, excise, vat, trade, other, total,
                cit_lo, cit_hi, pit_lo, pit_hi, exc_lo, exc_hi,
                vat_lo, vat_hi, trd_lo, trd_hi, oth_lo, oth_hi,
                tot_lo, tot_hi)

last_hist_pct <- hist_pct |>
  dplyr::filter(year == max(year)) |>
  mutate(
    scenario = "Baseline",
    cit_lo = cit, cit_hi = cit, pit_lo = pit,    pit_hi = pit,
    exc_lo = excise, exc_hi = excise, vat_lo = vat, vat_hi = vat,
    trd_lo = trade,  trd_hi = trade,  oth_lo = other, oth_hi = other,
    tot_lo = total,  tot_hi = total
  )

fc_pct <- bind_rows(hist_pct, last_hist_pct, pct_base) |>
  dplyr::filter(year >= plot_start_year)

#----------------------------
# Trillion LCU
#----------------------------
trl_base <- to_trillions(fc_base, "Baseline")

hist_trl <- df_estimation |>
  mutate(
    cit      = exp(lcit)       / s,
    pit      = exp(lpit)       / s,
    excise   = exp(lexc)       / s,
    vat      = exp(lvat)       / s,
    trade    = exp(ltrade_tax) / s,
    other    = exp(lother)     / s,
    total    = cit + pit + excise + vat + trade + other,
    scenario = "Historical",
    cit_lo = NA, cit_hi = NA, pit_lo = NA, pit_hi = NA,
    exc_lo = NA, exc_hi = NA, vat_lo = NA, vat_hi = NA,
    trd_lo = NA, trd_hi = NA, oth_lo = NA, oth_hi = NA,
    tot_lo = NA, tot_hi = NA
  ) |>
  dplyr::select(year, scenario, cit, pit, excise, vat, trade, other, total,
                cit_lo, cit_hi, pit_lo, pit_hi, exc_lo, exc_hi,
                vat_lo, vat_hi, trd_lo, trd_hi, oth_lo, oth_hi,
                tot_lo, tot_hi)

last_hist_trl <- hist_trl |>
  dplyr::filter(year == max(year)) |>
  mutate(
    scenario = "Baseline",
    cit_lo = cit, cit_hi = cit, pit_lo = pit,    pit_hi = pit,
    exc_lo = excise, exc_hi = excise, vat_lo = vat, vat_hi = vat,
    trd_lo = trade,  trd_hi = trade,  oth_lo = other, oth_hi = other,
    tot_lo = total,  tot_hi = total
  )

fc_trl <- bind_rows(hist_trl, last_hist_trl, trl_base) |>
  dplyr::filter(year >= plot_start_year)


#========================================================
# 5. PLOTS — % OF GDP
# Each panel opens in its own separate window
#========================================================

# --- Window 1: Main tax components ---
dev.new(width = 12, height = 8)
p1_cit <- plot_tax(fc_pct, "cit",    "cit_lo", "cit_hi",
                   "Corporate Income Tax",  last_obs_year, forecast_ci)
p1_pit <- plot_tax(fc_pct, "pit",    "pit_lo", "pit_hi",
                   "Personal Income Tax",   last_obs_year, forecast_ci)
p1_exc <- plot_tax(fc_pct, "excise", "exc_lo", "exc_hi",
                   "Excise Tax",            last_obs_year, forecast_ci)
p1_vat <- plot_tax(fc_pct, "vat",    "vat_lo", "vat_hi",
                   "VAT",                   last_obs_year, forecast_ci)
print(
  (p1_cit | p1_pit) / (p1_exc | p1_vat) +
    plot_annotation(
      title   = "Vietnam Tax Revenue Forecasts — % of GDP",
      caption = paste0("Shaded area: ", forecast_ci * 100,
                       "% bootstrap confidence interval")
    )
)

# --- Window 2: Trade and other taxes ---
dev.new(width = 12, height = 5)
p2_trd <- plot_tax(fc_pct, "trade", "trd_lo", "trd_hi",
                   "Trade Taxes", last_obs_year, forecast_ci)
p2_oth <- plot_tax(fc_pct, "other", "oth_lo", "oth_hi",
                   "Other Taxes", last_obs_year, forecast_ci)
print(
  (p2_trd | p2_oth) +
    plot_annotation(
      title   = "Vietnam Tax Revenue Forecasts — % of GDP",
      caption = paste0("Shaded area: ", forecast_ci * 100,
                       "% bootstrap confidence interval")
    )
)

# --- Window 3: Total revenue ---
dev.new(width = 8, height = 5)
p3_tot <- plot_tax(fc_pct, "total", "tot_lo", "tot_hi",
                   "Total Tax Revenue", last_obs_year, forecast_ci)
print(
  p3_tot +
    plot_annotation(
      title   = "Vietnam Total Tax Revenue Forecast — % of GDP",
      caption = paste0("Shaded area: ", forecast_ci * 100,
                       "% bootstrap confidence interval")
    )
)


#========================================================
# 6. PLOTS — TRILLION LCU
# Each panel opens in its own separate window
#========================================================

# --- Window 4: Main tax components ---
dev.new(width = 12, height = 8)
p4_cit <- plot_tax(fc_trl, "cit",    "cit_lo", "cit_hi",
                   "Corporate Income Tax",  last_obs_year, forecast_ci,
                   y_label = "Trillion LCU")
p4_pit <- plot_tax(fc_trl, "pit",    "pit_lo", "pit_hi",
                   "Personal Income Tax",   last_obs_year, forecast_ci,
                   y_label = "Trillion LCU")
p4_exc <- plot_tax(fc_trl, "excise", "exc_lo", "exc_hi",
                   "Excise Tax",            last_obs_year, forecast_ci,
                   y_label = "Trillion LCU")
p4_vat <- plot_tax(fc_trl, "vat",    "vat_lo", "vat_hi",
                   "VAT",                   last_obs_year, forecast_ci,
                   y_label = "Trillion LCU")
print(
  (p4_cit | p4_pit) / (p4_exc | p4_vat) +
    plot_annotation(
      title   = "Vietnam Tax Revenue Forecasts — Trillion LCU",
      caption = paste0("Shaded area: ", forecast_ci * 100,
                       "% bootstrap confidence interval")
    )
)

# --- Window 5: Trade and other taxes ---
dev.new(width = 12, height = 5)
p5_trd <- plot_tax(fc_trl, "trade", "trd_lo", "trd_hi",
                   "Trade Taxes", last_obs_year, forecast_ci,
                   y_label = "Trillion LCU")
p5_oth <- plot_tax(fc_trl, "other", "oth_lo", "oth_hi",
                   "Other Taxes", last_obs_year, forecast_ci,
                   y_label = "Trillion LCU")
print(
  (p5_trd | p5_oth) +
    plot_annotation(
      title   = "Vietnam Tax Revenue Forecasts — Trillion LCU",
      caption = paste0("Shaded area: ", forecast_ci * 100,
                       "% bootstrap confidence interval")
    )
)

# --- Window 6: Total revenue ---
dev.new(width = 8, height = 5)
p6_tot <- plot_tax(fc_trl, "total", "tot_lo", "tot_hi",
                   "Total Tax Revenue", last_obs_year, forecast_ci,
                   y_label = "Trillion LCU")
print(
  p6_tot +
    plot_annotation(
      title   = "Vietnam Total Tax Revenue Forecast — Trillion LCU",
      caption = paste0("Shaded area: ", forecast_ci * 100,
                       "% bootstrap confidence interval")
    )
)


#========================================================
# 7. EXPORT RESULTS
#========================================================

fc_table_pct <- pct_base |>
  dplyr::select(year, scenario, cit, pit, excise, vat, trade, other, total) |>
  mutate(across(where(is.numeric), \(x) round(x, 2)))

fc_table_trl <- trl_base |>
  dplyr::select(year, scenario, cit, pit, excise, vat, trade, other, total) |>
  mutate(across(where(is.numeric), \(x) round(x, 3)))

write_xlsx(
  list(
    pct_of_gdp    = fc_table_pct,
    trillion_lcu  = fc_table_trl,
    pct_detail    = pct_base,
    trl_detail    = trl_base
  ),
  path = file.path(data_path, "TaxForecasts_Output.xlsx")
)

message("03_ForecastRevenue.R complete — output saved to data folder.")

