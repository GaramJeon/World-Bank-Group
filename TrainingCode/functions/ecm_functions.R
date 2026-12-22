#========================================================
# ecm_functions.R
# TAX REVENUE ECM FORECASTING FRAMEWORK
# All reusable functions — sourced via master.R
# NOTE: Do not run this script directly
#========================================================


#========================================================
# 1. IN-SAMPLE FIT HELPERS
#========================================================

# Pad fitted values from a dynlm model back to the full
# sample length, inserting NA where the model has no fit
pad_fitted <- function(model, df_ts) {
  y <- rep(NA_real_, nrow(df_ts))
  y[as.numeric(time(fitted(model)))] <- as.numeric(fitted(model))
  ts(y, start = start(df_ts), frequency = frequency(df_ts))
}

# Plot actual vs fitted for a single tax (base R)
plot_one <- function(years, actual, fitted, title) {
  plot(
    years, actual,
    type = "l", lwd = 2,
    xlab = "Year", ylab = "Million LCU",
    main = title
  )
  lines(years, fitted, type = "l", lwd = 2, lty = 2)
  legend(
    "topleft",
    legend = c("Actual", "Fitted"),
    lty    = c(1, 2),
    lwd    = 2,
    bty    = "n"
  )
}


#========================================================
# 2. ECM RESULT HELPERS
#========================================================

# Extract long-run elasticity from a dynlm ECM
# lr = -coef(base_lag) / coef(dep_lag)
compute_lr_elasticity <- function(model, dep_lag_name, base_lag_name) {
  coefs <- coef(model)
  -coefs[base_lag_name] / coefs[dep_lag_name]
}

# Extract speed of adjustment coefficient
compute_speed <- function(model, dep_lag_name) {
  coef(model)[dep_lag_name]
}


#========================================================
# 3. COINTEGRATION TEST HELPERS
#========================================================

# ADF test on a single log-level variable
run_adf <- function(var, data) {
  x   <- na.omit(data[[var]])
  adf <- adf.test(x)
  list(stat = round(adf$statistic, 3), pval = round(adf$p.value, 3))
}

# ADF test on first differences of a variable
# Diffs after na.omit to ensure consistent length regardless of missing values
run_adf_diff <- function(var, data) {
  x   <- diff(na.omit(data[[var]]))
  adf <- adf.test(x)
  list(stat = round(adf$statistic, 3), pval = round(adf$p.value, 3))
}

# Run Engle-Granger: OLS long-run regression + ADF on residuals
run_eg_test <- function(dep, base, data) {
  mat <- na.omit(as.data.frame(cbind(dep = data[[dep]], base = data[[base]])))
  mod <- lm(dep ~ base, data = mat)
  adf <- adf.test(residuals(mod))
  list(model = mod, stat = adf$statistic, pval = adf$p.value)
}

# Run Johansen trace test
run_johansen <- function(vars, data, ecdet = "const", K = 2) {
  mat <- na.omit(as.matrix(data[, vars]))
  jo  <- ca.jo(mat, type = "trace", ecdet = ecdet, K = K)
  list(
    jo      = jo,
    stat_r0 = jo@teststat[length(jo@teststat)],
    cv_r0   = jo@cval[length(jo@teststat), 2],
    stat_r1 = jo@teststat[length(jo@teststat) - 1],
    cv_r1   = jo@cval[length(jo@teststat) - 1, 2]
  )
}


#========================================================
# 4. PARAMETER OVERRIDE HELPERS
#========================================================

# Print estimated ECM term and implied long-run buoyancy
print_lr_buoyancy <- function(coefs, tax_name, ecm_pattern, base_pattern) {
  ecm_coef  <- coefs[grep(ecm_pattern,  names(coefs))]
  base_coef <- coefs[grep(base_pattern, names(coefs))]
  cat(
    tax_name,
    "| Estimated ECM:", round(ecm_coef,  4),
    "| LR buoyancy:",  round(base_coef / abs(ecm_coef), 4),
    "\n"
  )
}

# Find a coefficient by anchored partial regex — stops if
# the pattern matches zero or more than one coefficient
find_coef <- function(coefs, pattern) {
  match <- grep(pattern, names(coefs), value = TRUE)
  if (length(match) == 0) stop(paste("Coefficient not found:", pattern))
  if (length(match) > 1)  stop(paste(
    "Multiple matches for pattern:", pattern,
    "| Matches:", paste(match, collapse = ", ")
  ))
  match
}

# Recalibrate intercept so the implied long-run equilibrium
# stays anchored to the last observed data point after any
# ECM or LR buoyancy override
recalibrate_intercept <- function(coefs, ecm_pattern, lr_base_pattern,
                                  last_obs, dep_var, base_var) {
  ecm_name     <- find_coef(coefs, ecm_pattern)
  lr_base_name <- find_coef(coefs, lr_base_pattern)
  
  dep_last  <- last_obs[[dep_var]]
  base_last <- last_obs[[base_var]]
  
  # At equilibrium: 0 = intercept + ecm*dep + base*base_var
  new_intercept <- -(coefs[ecm_name] * dep_last +
                       coefs[lr_base_name] * base_last)
  
  cat("  Recalibrating intercept from", round(coefs["(Intercept)"], 4),
      "to", round(new_intercept, 4), "\n")
  
  coefs["(Intercept)"] <- new_intercept
  coefs
}

# Apply user overrides to ECM term and/or LR buoyancy,
# then recalibrate the intercept if anything changed
apply_overrides <- function(coefs, ecm_pattern, lr_base_pattern,
                            override_ecm, override_lr,
                            last_obs, dep_var, base_var) {
  
  ecm_name     <- find_coef(coefs, ecm_pattern)
  lr_base_name <- find_coef(coefs, lr_base_pattern)
  
  cat("  ECM coefficient:    ", ecm_name,     "\n")
  cat("  LR base coefficient:", lr_base_name, "\n")
  
  # Validate and apply ECM override
  if (!is.null(override_ecm)) {
    if (override_ecm >= 0)    stop(paste("ECM term must be negative. Got:", override_ecm))
    if (override_ecm < -1)    stop(paste("ECM term below -1 causes explosive forecasts. Got:", override_ecm))
    if (override_ecm <= -0.9) warning("ECM term close to -1 will cause very abrupt adjustment.")
    cat("  Overriding ECM from", round(coefs[ecm_name], 4), "to", override_ecm, "\n")
    coefs[ecm_name] <- override_ecm
  }
  
  # Validate and apply LR buoyancy override
  if (!is.null(override_lr)) {
    if (override_lr <= 0) stop(paste("LR buoyancy must be positive. Got:", override_lr))
    if (override_lr > 3)  warning(paste("LR buoyancy of", override_lr, "is unusually high."))
    implied_base_coef <- override_lr * abs(coefs[ecm_name])
    cat("  Overriding LR base from", round(coefs[lr_base_name], 4),
        "to", round(implied_base_coef, 4),
        "(buoyancy =", override_lr, ")\n")
    coefs[lr_base_name] <- implied_base_coef
  }
  
  # Recalibrate intercept if any override was applied
  if (!is.null(override_ecm) || !is.null(override_lr)) {
    coefs <- recalibrate_intercept(
      coefs, ecm_pattern, lr_base_pattern,
      last_obs, dep_var, base_var
    )
  }
  
  coefs
}


#========================================================
# 5. FORECASTING
#========================================================

# h-step ECM forecast with bootstrap confidence bands
# Covers all six tax models: cit, pit, excise, vat, trade, other
#
# Arguments:
#   proj          — data frame of macro projections (one row per forecast year)
#   model_coefs   — named list of coefficient vectors
#   model_resid   — named list of model residuals
#   last_obs      — named list of last observed log-level values
#   df_estimation — historical data frame (used for lagged differences at t=0)
#   n_boot        — number of bootstrap draws
#   ci            — confidence interval width (e.g. 0.90)
forecast_taxes <- function(proj, model_coefs, model_resid, last_obs,
                           df_estimation, n_boot = 1000, ci = 0.90) {
  
  h <- nrow(proj)
  
  lcit_t <- last_obs$lcit
  lpit_t <- last_obs$lpit
  lexc_t <- last_obs$lexc
  lvat_t <- last_obs$lvat
  ltrd_t <- last_obs$ltrade_tax
  loth_t <- last_obs$lother
  
  dlcit_t <- (last_obs$lcit       - dplyr::lag(df_estimation$lcit,       1) |> tail(1))
  dlpit_t <- (last_obs$lpit       - dplyr::lag(df_estimation$lpit,       1) |> tail(1))
  dlexc_t <- (last_obs$lexc       - dplyr::lag(df_estimation$lexc,       1) |> tail(1))
  dlvat_t <- (last_obs$lvat       - dplyr::lag(df_estimation$lvat,       1) |> tail(1))
  dltrd_t <- (last_obs$ltrade_tax - dplyr::lag(df_estimation$ltrade_tax, 1) |> tail(1))
  dloth_t <- (last_obs$lother     - dplyr::lag(df_estimation$lother,     1) |> tail(1))
  
  lgos_prev     <- last_obs$lgos
  llabor_prev   <- last_obs$llabor
  lcons_prev    <- last_obs$lcons
  limports_prev <- last_obs$limports
  lgdp_prev     <- last_obs$lgdp
  
  fc <- data.frame(
    year = proj$year, lgdp = proj$lgdp,
    lcit = NA, lpit = NA, lexc = NA,
    lvat = NA, ltrd = NA, loth = NA
  )
  
  boot_cit <- boot_pit <- boot_exc <-
    boot_vat <- boot_trd <- boot_oth <- matrix(NA, nrow = h, ncol = n_boot)
  
  res_cit <- as.numeric(na.omit(model_resid$cit))
  res_pit <- as.numeric(na.omit(model_resid$pit))
  res_exc <- as.numeric(na.omit(model_resid$excise))
  res_vat <- as.numeric(na.omit(model_resid$vat))
  res_trd <- as.numeric(na.omit(model_resid$trade))
  res_oth <- as.numeric(na.omit(model_resid$other))
  
  for (b in 0:n_boot) {
    
    if (b == 0) {
      e_cit <- e_pit <- e_exc <- e_vat <- e_trd <- e_oth <- rep(0, h)
    } else {
      e_cit <- sample(res_cit, h, replace = TRUE)
      e_pit <- sample(res_pit, h, replace = TRUE)
      e_exc <- sample(res_exc, h, replace = TRUE)
      e_vat <- sample(res_vat, h, replace = TRUE)
      e_trd <- sample(res_trd, h, replace = TRUE)
      e_oth <- sample(res_oth, h, replace = TRUE)
    }
    
    lcit <- lcit_t; dlcit <- dlcit_t
    lpit <- lpit_t; dlpit <- dlpit_t
    lexc <- lexc_t; dlexc <- dlexc_t
    lvat <- lvat_t; dlvat <- dlvat_t
    ltrd <- ltrd_t; dltrd <- dltrd_t
    loth <- loth_t; dloth <- dloth_t
    
    lgos_p     <- lgos_prev
    llabor_p   <- llabor_prev
    lcons_p    <- lcons_prev
    limports_p <- limports_prev
    lgdp_p     <- lgdp_prev
    
    path_cit <- path_pit <- path_exc <-
      path_vat <- path_trd <- path_oth <- rep(NA, h)
    
    for (t in 1:h) {
      
      d_lgos     <- proj$lgos[t]     - lgos_p
      d_llabor   <- proj$llabor[t]   - llabor_p
      d_lcons    <- proj$lcons[t]    - lcons_p
      d_limports <- proj$limports[t] - limports_p
      d_lgdp     <- proj$lgdp[t]     - lgdp_p
      
      cc <- model_coefs$cit
      dlcit_new <- cc["(Intercept)"]   + cc["L(lcit, 1)"]     * lcit         +
        cc["L(lgos, 1)"]    * proj$lgos[t]          + cc["d(lgos)"]       * d_lgos +
        cc["dum09"]         * 0                      + cc["L(d(lcit), 1)"] * dlcit + e_cit[t]
      lcit <- lcit + dlcit_new; dlcit <- dlcit_new; path_cit[t] <- lcit
      
      cp <- model_coefs$pit
      dlpit_new <- cp["(Intercept)"]   + cp["L(lpit, 1)"]    * lpit           +
        cp["L(llabor, 1)"]  * proj$llabor[t]       + cp["d(llabor)"]     * d_llabor +
        cp["L(d(lpit), 1)"] * dlpit                 + e_pit[t]
      lpit <- lpit + dlpit_new; dlpit <- dlpit_new; path_pit[t] <- lpit
      
      ce <- model_coefs$excise
      dlexc_new <- ce["(Intercept)"]    + ce["L(lexc, 1)"]     * lexc             +
        ce["L(limports, 1)"] * proj$limports[t]      + ce["d(lcons)"]      * d_lcons +
        ce["d(limports)"]    * d_limports              + ce["L(d(lexc), 1)"] * dlexc + e_exc[t]
      lexc <- lexc + dlexc_new; dlexc <- dlexc_new; path_exc[t] <- lexc
      
      cv <- model_coefs$vat
      dlvat_new <- cv["(Intercept)"]    + cv["L(lvat, 1)"]    * lvat           +
        cv["L(lcons, 1)"]    * proj$lcons[t]         + cv["d(lcons)"]      * d_lcons +
        cv["d(limports)"]    * d_limports              + cv["L(d(lvat), 1)"] * dlvat + e_vat[t]
      lvat <- lvat + dlvat_new; dlvat <- dlvat_new; path_vat[t] <- lvat
      
      ct <- model_coefs$trade
      dltrd_new <- ct["(Intercept)"]         + ct["L(ltrade_tax, 1)"]    * ltrd             +
        ct["L(limports, 1)"]       * proj$limports[t]           + ct["d(limports)"]         * d_limports +
        ct["L(d(ltrade_tax), 1)"]  * dltrd                      + e_trd[t]
      ltrd <- ltrd + dltrd_new; dltrd <- dltrd_new; path_trd[t] <- ltrd
      
      co <- model_coefs$other
      dloth_new <- co["(Intercept)"]     + co["L(lother, 1)"]  * loth         +
        co["L(lgdp, 1)"]      * proj$lgdp[t]          + co["d(lgdp)"]        * d_lgdp +
        co["L(d(lother), 1)"] * dloth                  + e_oth[t]
      loth <- loth + dloth_new; dloth <- dloth_new; path_oth[t] <- loth
      
      lgos_p     <- proj$lgos[t]
      llabor_p   <- proj$llabor[t]
      lcons_p    <- proj$lcons[t]
      limports_p <- proj$limports[t]
      lgdp_p     <- proj$lgdp[t]
    }
    
    if (b == 0) {
      fc$lcit <- path_cit; fc$lpit <- path_pit; fc$lexc <- path_exc
      fc$lvat <- path_vat; fc$ltrd <- path_trd; fc$loth <- path_oth
    } else {
      boot_cit[, b] <- path_cit; boot_pit[, b] <- path_pit
      boot_exc[, b] <- path_exc; boot_vat[, b] <- path_vat
      boot_trd[, b] <- path_trd; boot_oth[, b] <- path_oth
    }
  }
  
  alpha <- (1 - ci) / 2
  
  # Total bootstrap bands — sum level paths across all six models
  # This is the correct way to aggregate uncertainty
  boot_tot <- exp(boot_cit) + exp(boot_pit) + exp(boot_exc) +
    exp(boot_vat) + exp(boot_trd) + exp(boot_oth)
  
  bands <- data.frame(
    year   = proj$year,
    cit_lo = apply(boot_cit, 1, quantile, probs = alpha,     na.rm = TRUE),
    cit_hi = apply(boot_cit, 1, quantile, probs = 1 - alpha, na.rm = TRUE),
    pit_lo = apply(boot_pit, 1, quantile, probs = alpha,     na.rm = TRUE),
    pit_hi = apply(boot_pit, 1, quantile, probs = 1 - alpha, na.rm = TRUE),
    exc_lo = apply(boot_exc, 1, quantile, probs = alpha,     na.rm = TRUE),
    exc_hi = apply(boot_exc, 1, quantile, probs = 1 - alpha, na.rm = TRUE),
    vat_lo = apply(boot_vat, 1, quantile, probs = alpha,     na.rm = TRUE),
    vat_hi = apply(boot_vat, 1, quantile, probs = 1 - alpha, na.rm = TRUE),
    trd_lo = apply(boot_trd, 1, quantile, probs = alpha,     na.rm = TRUE),
    trd_hi = apply(boot_trd, 1, quantile, probs = 1 - alpha, na.rm = TRUE),
    oth_lo = apply(boot_oth, 1, quantile, probs = alpha,     na.rm = TRUE),
    oth_hi = apply(boot_oth, 1, quantile, probs = 1 - alpha, na.rm = TRUE),
    # Total bands in levels — converted to log scale for consistency
    tot_lo = apply(boot_tot, 1, quantile, probs = alpha,     na.rm = TRUE),
    tot_hi = apply(boot_tot, 1, quantile, probs = 1 - alpha, na.rm = TRUE)
  )
  
  list(point = fc, bands = bands)
}


# Convert forecast output to % of GDP
# Uses proper total bootstrap bands from summed level paths
to_pct_gdp <- function(fc_result, scenario_label) {
  pt  <- fc_result$point
  bd  <- fc_result$bands
  gdp <- exp(pt$lgdp)
  data.frame(
    year     = pt$year, scenario = scenario_label,
    cit      = (exp(pt$lcit) / gdp) * 100,
    pit      = (exp(pt$lpit) / gdp) * 100,
    excise   = (exp(pt$lexc) / gdp) * 100,
    vat      = (exp(pt$lvat) / gdp) * 100,
    trade    = (exp(pt$ltrd) / gdp) * 100,
    other    = (exp(pt$loth) / gdp) * 100,
    total    = ((exp(pt$lcit) + exp(pt$lpit) + exp(pt$lexc) +
                   exp(pt$lvat) + exp(pt$ltrd) + exp(pt$loth)) / gdp) * 100,
    cit_lo   = (exp(bd$cit_lo) / gdp) * 100,
    cit_hi   = (exp(bd$cit_hi) / gdp) * 100,
    pit_lo   = (exp(bd$pit_lo) / gdp) * 100,
    pit_hi   = (exp(bd$pit_hi) / gdp) * 100,
    exc_lo   = (exp(bd$exc_lo) / gdp) * 100,
    exc_hi   = (exp(bd$exc_hi) / gdp) * 100,
    vat_lo   = (exp(bd$vat_lo) / gdp) * 100,
    vat_hi   = (exp(bd$vat_hi) / gdp) * 100,
    trd_lo   = (exp(bd$trd_lo) / gdp) * 100,
    trd_hi   = (exp(bd$trd_hi) / gdp) * 100,
    oth_lo   = (exp(bd$oth_lo) / gdp) * 100,
    oth_hi   = (exp(bd$oth_hi) / gdp) * 100,
    tot_lo   = (bd$tot_lo / gdp) * 100,
    tot_hi   = (bd$tot_hi / gdp) * 100
  )
}


# Convert forecast output to Trillion LCU
# Data is in Million LCU — divide by 1,000,000 to get Trillions
to_trillions <- function(fc_result, scenario_label) {
  pt  <- fc_result$point
  bd  <- fc_result$bands
  s   <- 1e6   # conversion factor: million to trillion
  data.frame(
    year     = pt$year, scenario = scenario_label,
    cit      = exp(pt$lcit) / s,
    pit      = exp(pt$lpit) / s,
    excise   = exp(pt$lexc) / s,
    vat      = exp(pt$lvat) / s,
    trade    = exp(pt$ltrd) / s,
    other    = exp(pt$loth) / s,
    total    = (exp(pt$lcit) + exp(pt$lpit) + exp(pt$lexc) +
                  exp(pt$lvat) + exp(pt$ltrd) + exp(pt$loth)) / s,
    cit_lo   = exp(bd$cit_lo) / s, cit_hi = exp(bd$cit_hi) / s,
    pit_lo   = exp(bd$pit_lo) / s, pit_hi = exp(bd$pit_hi) / s,
    exc_lo   = exp(bd$exc_lo) / s, exc_hi = exp(bd$exc_hi) / s,
    vat_lo   = exp(bd$vat_lo) / s, vat_hi = exp(bd$vat_hi) / s,
    trd_lo   = exp(bd$trd_lo) / s, trd_hi = exp(bd$trd_hi) / s,
    oth_lo   = exp(bd$oth_lo) / s, oth_hi = exp(bd$oth_hi) / s,
    tot_lo   = bd$tot_lo / s,      tot_hi = bd$tot_hi / s
  )
}


#========================================================
# 7. PLOTTING
#========================================================

# ggplot panel: historical actuals + forecast line + bootstrap ribbon
# y_label controls axis label (% of GDP or Million LCU)
plot_tax <- function(data, tax_var, lo_var, hi_var,
                     title_label, last_obs_year, forecast_ci,
                     y_label = "% of GDP") {
  
  hist_data <- data |> dplyr::filter(scenario == "Historical")
  base_data <- data |> dplyr::filter(scenario == "Baseline")
  
  ggplot() +
    geom_ribbon(
      data = base_data,
      aes(x = year, ymin = .data[[lo_var]], ymax = .data[[hi_var]]),
      fill = "#2166ac", alpha = 0.15
    ) +
    geom_line(
      data = hist_data,
      aes(x = year, y = .data[[tax_var]]),
      linewidth = 1, color = "black"
    ) +
    geom_line(
      data = base_data,
      aes(x = year, y = .data[[tax_var]]),
      linewidth = 0.9, color = "#2166ac"
    ) +
    geom_vline(
      xintercept = last_obs_year + 0.5,
      linetype = "dotted", color = "grey40"
    ) +
    labs(
      title    = title_label,
      subtitle = paste0(forecast_ci * 100, "% bootstrap confidence interval"),
      x        = NULL,
      y        = y_label
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title       = element_text(face = "bold")
    )
}


# Extract total revenue % of GDP from a forecast result
get_total_pct <- function(fc, scenario_label) {
  pt  <- fc$point
  gdp <- exp(pt$lgdp)
  data.frame(
    year     = pt$year,
    scenario = scenario_label,
    value    = ((exp(pt$lcit) + exp(pt$lpit) + exp(pt$lexc) +
                   exp(pt$lvat) + exp(pt$ltrd) + exp(pt$loth)) / gdp) * 100
  )
}


#========================================================
# 8. SCENARIO FUNCTIONS
#========================================================

# Lightweight point forecast — no bootstrap
# Used for scenario analysis only
# Returns a plain data frame (not a list)
forecast_point <- function(proj, model_coefs, last_obs, df_estimation) {
  
  h <- nrow(proj)
  
  lcit_t <- last_obs$lcit;      lpit_t <- last_obs$lpit
  lexc_t <- last_obs$lexc;      lvat_t <- last_obs$lvat
  ltrd_t <- last_obs$ltrade_tax; loth_t <- last_obs$lother
  
  dlcit_t <- (last_obs$lcit       - dplyr::lag(df_estimation$lcit,       1) |> tail(1))
  dlpit_t <- (last_obs$lpit       - dplyr::lag(df_estimation$lpit,       1) |> tail(1))
  dlexc_t <- (last_obs$lexc       - dplyr::lag(df_estimation$lexc,       1) |> tail(1))
  dlvat_t <- (last_obs$lvat       - dplyr::lag(df_estimation$lvat,       1) |> tail(1))
  dltrd_t <- (last_obs$ltrade_tax - dplyr::lag(df_estimation$ltrade_tax, 1) |> tail(1))
  dloth_t <- (last_obs$lother     - dplyr::lag(df_estimation$lother,     1) |> tail(1))
  
  lgos_p     <- last_obs$lgos
  llabor_p   <- last_obs$llabor
  lcons_p    <- last_obs$lcons
  limports_p <- last_obs$limports
  lgdp_p     <- last_obs$lgdp
  
  lcit <- lcit_t; dlcit <- dlcit_t
  lpit <- lpit_t; dlpit <- dlpit_t
  lexc <- lexc_t; dlexc <- dlexc_t
  lvat <- lvat_t; dlvat <- dlvat_t
  ltrd <- ltrd_t; dltrd <- dltrd_t
  loth <- loth_t; dloth <- dloth_t
  
  path_cit <- path_pit <- path_exc <-
    path_vat <- path_trd <- path_oth <- rep(NA, h)
  
  for (t in 1:h) {
    
    d_lgos     <- proj$lgos[t]     - lgos_p
    d_llabor   <- proj$llabor[t]   - llabor_p
    d_lcons    <- proj$lcons[t]    - lcons_p
    d_limports <- proj$limports[t] - limports_p
    d_lgdp     <- proj$lgdp[t]     - lgdp_p
    
    cc <- model_coefs$cit
    dlcit_new <- cc["(Intercept)"]   + cc["L(lcit, 1)"]    * lcit         +
      cc["L(lgos, 1)"]    * proj$lgos[t]         + cc["d(lgos)"]       * d_lgos +
      cc["dum09"]         * 0                     + cc["L(d(lcit), 1)"] * dlcit
    lcit <- lcit + dlcit_new; dlcit <- dlcit_new; path_cit[t] <- lcit
    
    cp <- model_coefs$pit
    dlpit_new <- cp["(Intercept)"]   + cp["L(lpit, 1)"]    * lpit           +
      cp["L(llabor, 1)"]  * proj$llabor[t]       + cp["d(llabor)"]     * d_llabor +
      cp["L(d(lpit), 1)"] * dlpit
    lpit <- lpit + dlpit_new; dlpit <- dlpit_new; path_pit[t] <- lpit
    
    ce <- model_coefs$excise
    dlexc_new <- ce["(Intercept)"]    + ce["L(lexc, 1)"]     * lexc             +
      ce["L(limports, 1)"] * proj$limports[t]      + ce["d(lcons)"]      * d_lcons +
      ce["d(limports)"]    * d_limports             + ce["L(d(lexc), 1)"] * dlexc
    lexc <- lexc + dlexc_new; dlexc <- dlexc_new; path_exc[t] <- lexc
    
    cv <- model_coefs$vat
    dlvat_new <- cv["(Intercept)"]    + cv["L(lvat, 1)"]    * lvat           +
      cv["L(lcons, 1)"]    * proj$lcons[t]         + cv["d(lcons)"]      * d_lcons +
      cv["d(limports)"]    * d_limports             + cv["L(d(lvat), 1)"] * dlvat
    lvat <- lvat + dlvat_new; dlvat <- dlvat_new; path_vat[t] <- lvat
    
    ct <- model_coefs$trade
    dltrd_new <- ct["(Intercept)"]          + ct["L(ltrade_tax, 1)"]   * ltrd             +
      ct["L(limports, 1)"]        * proj$limports[t]          + ct["d(limports)"]        * d_limports +
      ct["L(d(ltrade_tax), 1)"]   * dltrd
    ltrd <- ltrd + dltrd_new; dltrd <- dltrd_new; path_trd[t] <- ltrd
    
    co <- model_coefs$other
    dloth_new <- co["(Intercept)"]     + co["L(lother, 1)"]  * loth         +
      co["L(lgdp, 1)"]      * proj$lgdp[t]         + co["d(lgdp)"]        * d_lgdp +
      co["L(d(lother), 1)"] * dloth
    loth <- loth + dloth_new; dloth <- dloth_new; path_oth[t] <- loth
    
    lgos_p     <- proj$lgos[t]
    llabor_p   <- proj$llabor[t]
    lcons_p    <- proj$lcons[t]
    limports_p <- proj$limports[t]
    lgdp_p     <- proj$lgdp[t]
  }
  
  data.frame(
    year = proj$year, lgdp = proj$lgdp,
    lcit = path_cit,  lpit = path_pit,
    lexc = path_exc,  lvat = path_vat,
    ltrade_tax = path_trd,  lother = path_oth
  )
}


# Add scenario lines to an existing plot_tax ggplot object
# fc_low and fc_high are data frames from forecast_point()
# tax_var is the log-level variable name (e.g. "lcit")
# y_label controls whether to convert to % of GDP or trillion LCU
add_scenarios <- function(p, fc_low = NULL, fc_high = NULL, tax_var,
                          y_label = "% of GDP", scale = 1e6,
                          last_obs, last_obs_year) {
  
  # Anchor value at last observed year
  if (y_label == "% of GDP") {
    anchor <- (as.numeric(exp(last_obs[[tax_var]])) /
                 as.numeric(exp(last_obs$lgdp))) * 100
  } else {
    anchor <- as.numeric(exp(last_obs[[tax_var]])) / scale
  }
  
  df_sc <- data.frame()
  
  if (!is.null(fc_low)) {
    if (y_label == "% of GDP") {
      lo_val <- (as.numeric(exp(fc_low[[tax_var]])) /
                   as.numeric(exp(fc_low$lgdp))) * 100
    } else {
      lo_val <- as.numeric(exp(fc_low[[tax_var]])) / scale
    }
    df_sc <- bind_rows(df_sc, data.frame(
      year     = c(last_obs_year, fc_low$year),
      value    = c(anchor, lo_val),
      scenario = "Low (−1 SD)"
    ))
  }
  
  if (!is.null(fc_high)) {
    if (y_label == "% of GDP") {
      hi_val <- (as.numeric(exp(fc_high[[tax_var]])) /
                   as.numeric(exp(fc_high$lgdp))) * 100
    } else {
      hi_val <- as.numeric(exp(fc_high[[tax_var]])) / scale
    }
    df_sc <- bind_rows(df_sc, data.frame(
      year     = c(last_obs_year, fc_high$year),
      value    = c(anchor, hi_val),
      scenario = "High (+1 SD)"
    ))
  }
  
  p +
    geom_line(
      data        = df_sc,
      aes(x = year, y = value, color = scenario),
      linewidth   = 1.1,
      linetype    = "solid",
      inherit.aes = FALSE
    ) +
    scale_color_manual(
      values = c(
        "Low (−1 SD)"  = "#d6604d",
        "High (+1 SD)" = "#4dac26"
      ),
      name = NULL
    ) +
    theme(legend.position = "bottom")
}


add_scenarios_total <- function(p, fc_low = NULL, fc_high = NULL,
                                y_label = "% of GDP", scale = 1e6,
                                last_obs, last_obs_year) {
  
  # Anchor — last_obs uses ltrade_tax and lother
  if (y_label == "% of GDP") {
    anchor <- ((as.numeric(exp(last_obs$lcit)) +
                  as.numeric(exp(last_obs$lpit)) +
                  as.numeric(exp(last_obs$lexc)) +
                  as.numeric(exp(last_obs$lvat)) +
                  as.numeric(exp(last_obs$ltrade_tax)) +
                  as.numeric(exp(last_obs$lother))) /
                 as.numeric(exp(last_obs$lgdp))) * 100
  } else {
    anchor <- (as.numeric(exp(last_obs$lcit)) +
                 as.numeric(exp(last_obs$lpit)) +
                 as.numeric(exp(last_obs$lexc)) +
                 as.numeric(exp(last_obs$lvat)) +
                 as.numeric(exp(last_obs$ltrade_tax)) +
                 as.numeric(exp(last_obs$lother))) / scale
  }
  
  df_sc <- data.frame()
  
  if (!is.null(fc_low)) {
    gdp_lo <- as.numeric(exp(fc_low$lgdp))
    if (y_label == "% of GDP") {
      lo_val <- ((as.numeric(exp(fc_low$lcit)) +
                    as.numeric(exp(fc_low$lpit)) +
                    as.numeric(exp(fc_low$lexc)) +
                    as.numeric(exp(fc_low$lvat)) +
                    as.numeric(exp(fc_low$ltrade_tax)) +
                    as.numeric(exp(fc_low$lother))) / gdp_lo) * 100
    } else {
      lo_val <- (as.numeric(exp(fc_low$lcit)) +
                   as.numeric(exp(fc_low$lpit)) +
                   as.numeric(exp(fc_low$lexc)) +
                   as.numeric(exp(fc_low$lvat)) +
                   as.numeric(exp(fc_low$ltrade_tax)) +
                   as.numeric(exp(fc_low$lother))) / scale
    }
    df_sc <- bind_rows(df_sc, data.frame(
      year     = c(last_obs_year, fc_low$year),
      value    = c(anchor, lo_val),
      scenario = "Low (−1 SD)"
    ))
  }
  
  if (!is.null(fc_high)) {
    gdp_hi <- as.numeric(exp(fc_high$lgdp))
    if (y_label == "% of GDP") {
      hi_val <- ((as.numeric(exp(fc_high$lcit)) +
                    as.numeric(exp(fc_high$lpit)) +
                    as.numeric(exp(fc_high$lexc)) +
                    as.numeric(exp(fc_high$lvat)) +
                    as.numeric(exp(fc_high$ltrade_tax)) +
                    as.numeric(exp(fc_high$lother))) / gdp_hi) * 100
    } else {
      hi_val <- (as.numeric(exp(fc_high$lcit)) +
                   as.numeric(exp(fc_high$lpit)) +
                   as.numeric(exp(fc_high$lexc)) +
                   as.numeric(exp(fc_high$lvat)) +
                   as.numeric(exp(fc_high$ltrade_tax)) +
                   as.numeric(exp(fc_high$lother))) / scale
    }
    df_sc <- bind_rows(df_sc, data.frame(
      year     = c(last_obs_year, fc_high$year),
      value    = c(anchor, hi_val),
      scenario = "High (+1 SD)"
    ))
  }
  
  p +
    geom_line(
      data        = df_sc,
      aes(x = year, y = value, color = scenario),
      linewidth   = 1.1,
      linetype    = "solid",
      inherit.aes = FALSE
    ) +
    scale_color_manual(
      values = c(
        "Low (−1 SD)"  = "#d6604d",
        "High (+1 SD)" = "#4dac26"
      ),
      name = NULL
    ) +
    theme(legend.position = "bottom")
}
