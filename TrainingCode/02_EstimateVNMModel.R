#========================================================
# 02_EstimateVNMModel.R
# Estimates one-step ECMs for all tax revenue categories
# except non-tax revenue (no cointegration found in 01).
# NOTE: Run via master.R — packages, paths, and functions
#       are defined there and inherited by this script.
#========================================================

# Load prepared data
df    <- readRDS(file.path(data_path, "vnm_revenue_processed.rds"))
df_ts <- readRDS(file.path(data_path, "vnm_revenue_ts.rds"))


#========================================================
# 1. ESTIMATE ECM MODELS
#========================================================
# One-step ECM (ARDL form):
#   d(lY) = intercept
#           + alpha * L(lY,1)          [speed of adjustment]
#           + beta  * L(lBase,1)       [long-run base]
#           + gamma * d(lBase)         [short-run base]
#           + delta * L(d(lY),1)       [lagged dynamics]
#           + [dummies if needed]
#
# Long-run elasticity = -beta / alpha
# Speed of adjustment (alpha) must be negative for stability
#========================================================

#----------------------------
# 1.1 Corporate Income Tax
#----------------------------
cit_ecm <- dynlm(
  d(lcit) ~
    L(lcit, 1) +
    L(lgos, 1) +
    d(lgos) +
    dum09 +
    L(d(lcit), 1),
  data      = df_ts,
  na.action = na.exclude
)

summary(cit_ecm)

#----------------------------
# 1.2 Personal Income Tax
#----------------------------
pit_ecm <- dynlm(
  d(lpit) ~
    L(lpit, 1) +
    L(llabor, 1) +
    d(llabor) +
    L(d(lpit), 1),
  data      = df_ts,
  na.action = na.exclude
)

summary(pit_ecm)

#----------------------------
# 1.3 Excise Tax
#----------------------------
excise_ecm <- dynlm(
  d(lexc) ~
    L(lexc, 1) +
    L(limports, 1) +
    d(lcons) +
    d(limports) +
    L(d(lexc), 1),
  data      = df_ts,
  na.action = na.exclude
)

summary(excise_ecm)

#----------------------------
# 1.4 VAT / Goods & Services
#----------------------------
vat_ecm <- dynlm(
  d(lvat) ~
    L(lvat, 1) +
    L(lcons, 1) +
    d(lcons) +
    d(limports) +
    L(d(lvat), 1),
  data      = df_ts,
  na.action = na.exclude
)

summary(vat_ecm)

#----------------------------
# 1.5 Trade Taxes
#----------------------------
trade_ecm <- dynlm(
  d(ltrade_tax) ~
    L(ltrade_tax, 1) +
    L(limports, 1) +
    d(limports) +
    L(d(ltrade_tax), 1),
  data      = df_ts,
  na.action = na.exclude
)

summary(trade_ecm)

#----------------------------
# 1.6 Other Taxes
#----------------------------
other_ecm <- dynlm(
  d(lother) ~
    L(lother, 1) +
    L(lgdp, 1) +
    d(lgdp) +
    L(d(lother), 1),
  data      = df_ts,
  na.action = na.exclude
)

summary(other_ecm)


#========================================================
# 2. DIAGNOSTIC TABLES
#========================================================

#----------------------------
# 2.1 Speed of Adjustment
# Must be negative — confirms error correction mechanism
# Closer to -1 = faster adjustment back to equilibrium
#----------------------------
speed_of_adjustment <- data.frame(
  Tax   = c("CIT", "PIT", "Excise", "VAT", "Trade", "Other"),
  Speed = c(
    compute_speed(cit_ecm,    "L(lcit, 1)"),
    compute_speed(pit_ecm,    "L(lpit, 1)"),
    compute_speed(excise_ecm, "L(lexc, 1)"),
    compute_speed(vat_ecm,    "L(lvat, 1)"),
    compute_speed(trade_ecm,  "L(ltrade_tax, 1)"),
    compute_speed(other_ecm,  "L(lother, 1)")
  )
)

speed_of_adjustment$Speed <- round(speed_of_adjustment$Speed, 3)
print(speed_of_adjustment)

#----------------------------
# 2.2 Long-Run Elasticities
# Interpreted as: 1% increase in base → X% increase in tax revenue
# Values > 1 = progressive (buoyant); < 1 = regressive
#----------------------------
long_run_elasticities <- data.frame(
  Tax         = c("CIT", "PIT", "Excise", "VAT", "Trade", "Other"),
  Base        = c("GOS", "Labor income", "Imports", "Consumption", "Imports", "GDP"),
  Elasticity  = c(
    compute_lr_elasticity(cit_ecm,    "L(lcit, 1)",       "L(lgos, 1)"),
    compute_lr_elasticity(pit_ecm,    "L(lpit, 1)",       "L(llabor, 1)"),
    compute_lr_elasticity(excise_ecm, "L(lexc, 1)",       "L(limports, 1)"),
    compute_lr_elasticity(vat_ecm,    "L(lvat, 1)",       "L(lcons, 1)"),
    compute_lr_elasticity(trade_ecm,  "L(ltrade_tax, 1)", "L(limports, 1)"),
    compute_lr_elasticity(other_ecm,  "L(lother, 1)",     "L(lgdp, 1)")
  )
)

long_run_elasticities$Elasticity <- round(long_run_elasticities$Elasticity, 3)
print(long_run_elasticities)


#========================================================
# 3. IN-SAMPLE FIT
#========================================================

# Pad fitted differences back to full sample length
d_lcit_fitted       <- pad_fitted(cit_ecm,    df_ts)
d_lpit_fitted       <- pad_fitted(pit_ecm,    df_ts)
d_lexc_fitted       <- pad_fitted(excise_ecm, df_ts)
d_lvat_fitted       <- pad_fitted(vat_ecm,    df_ts)
d_ltrade_fitted     <- pad_fitted(trade_ecm,  df_ts)
d_lother_fitted     <- pad_fitted(other_ecm,  df_ts)

df_ts <- cbind(
  df_ts,
  d_lcit_fitted   = d_lcit_fitted,
  d_lpit_fitted   = d_lpit_fitted,
  d_lexc_fitted   = d_lexc_fitted,
  d_lvat_fitted   = d_lvat_fitted,
  d_ltrade_fitted = d_ltrade_fitted,
  d_lother_fitted = d_lother_fitted
)

colnames(df_ts) <- gsub("^df_ts\\.", "", colnames(df_ts))

# Recover level fitted values:
# log(T_t) = log(T_{t-1}) + fitted d(log T_t)
df_ts <- cbind(
  df_ts,
  cit_fitted   = exp(stats::lag(df_ts[, "lcit"],       -1) + df_ts[, "d_lcit_fitted"]),
  pit_fitted   = exp(stats::lag(df_ts[, "lpit"],       -1) + df_ts[, "d_lpit_fitted"]),
  exc_fitted   = exp(stats::lag(df_ts[, "lexc"],       -1) + df_ts[, "d_lexc_fitted"]),
  vat_fitted   = exp(stats::lag(df_ts[, "lvat"],       -1) + df_ts[, "d_lvat_fitted"]),
  trade_fitted = exp(stats::lag(df_ts[, "ltrade_tax"], -1) + df_ts[, "d_ltrade_fitted"]),
  other_fitted = exp(stats::lag(df_ts[, "lother"],     -1) + df_ts[, "d_lother_fitted"])
)

colnames(df_ts) <- sub(".*\\.", "", colnames(df_ts))


#========================================================
# 4. ACTUAL VS FITTED PLOTS
#========================================================

plot_df <- data.frame(
  year         = as.numeric(time(df_ts)),
  cit_actual   = as.numeric(exp(df_ts[, "lcit"])),
  pit_actual   = as.numeric(exp(df_ts[, "lpit"])),
  exc_actual   = as.numeric(exp(df_ts[, "lexc"])),
  vat_actual   = as.numeric(exp(df_ts[, "lvat"])),
  trade_actual = as.numeric(exp(df_ts[, "ltrade_tax"])),
  other_actual = as.numeric(exp(df_ts[, "lother"])),
  cit_fitted   = as.numeric(df_ts[, "cit_fitted"]),
  pit_fitted   = as.numeric(df_ts[, "pit_fitted"]),
  exc_fitted   = as.numeric(df_ts[, "exc_fitted"]),
  vat_fitted   = as.numeric(df_ts[, "vat_fitted"]),
  trade_fitted = as.numeric(df_ts[, "trade_fitted"]),
  other_fitted = as.numeric(df_ts[, "other_fitted"])
)

par(mfrow = c(2, 3), mar = c(3, 3, 2, 1), mgp = c(2, 0.7, 0))


plot_one(plot_df$year, plot_df$cit_actual,   plot_df$cit_fitted,   "Corporate Income Tax")
plot_one(plot_df$year, plot_df$pit_actual,   plot_df$pit_fitted,   "Personal Income Tax")
plot_one(plot_df$year, plot_df$exc_actual,   plot_df$exc_fitted,   "Excise Tax")
plot_one(plot_df$year, plot_df$vat_actual,   plot_df$vat_fitted,   "VAT")
plot_one(plot_df$year, plot_df$trade_actual, plot_df$trade_fitted, "Trade Taxes")
plot_one(plot_df$year, plot_df$other_actual, plot_df$other_fitted, "Other Taxes")

par(mfrow = c(1, 1))


#========================================================
# 5. SAVE MODEL OBJECTS
#========================================================

model_objects <- list(
  cit    = cit_ecm,
  pit    = pit_ecm,
  excise = excise_ecm,
  vat    = vat_ecm,
  trade  = trade_ecm,
  other  = other_ecm
)

model_coefs <- lapply(model_objects, coef)
model_vcov  <- lapply(model_objects, vcov)
model_resid <- lapply(model_objects, residuals)
model_sigma <- lapply(model_objects, function(m) summary(m)$sigma)

last_obs      <- as.list(tail(df, 1))
df_estimation <- df

save(
  model_objects,
  model_coefs,
  model_vcov,
  model_resid,
  model_sigma,
  last_obs,
  df_estimation,
  long_run_elasticities,
  speed_of_adjustment,
  file = file.path(data_path, "tax_models.RData")
)

message("02_EstimateVNMModel.R complete — models saved to data folder.")
