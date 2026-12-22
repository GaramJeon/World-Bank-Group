#==============================================================
# Tax Buoyancy Estimation (Vietnam)
# Short-run and Long-run
#==============================================================

library(dplyr)

# =========================
# 1. Data preparation
# =========================
df_reg <- df_final_clean %>%
  arrange(Year, Quarter) %>%
  mutate(
    # Log variables
    log_CIT = log(CIT_sa),
    log_PIT = log(PIT_sa),
    log_VAT = log(VAT_sa),
    log_GDP = log(GDP_SA),
    
    # First differences (short-run)
    dlog_CIT = log_CIT - lag(log_CIT),
    dlog_PIT = log_PIT - lag(log_PIT),
    dlog_VAT = log_VAT - lag(log_VAT),
    dlog_GDP = log_GDP - lag(log_GDP)
  ) %>%
  filter(
    !is.na(dlog_CIT),
    !is.na(dlog_PIT),
    !is.na(dlog_VAT),
    !is.na(dlog_GDP)
  )

# =========================
# 2. Short-run buoyancy
# =========================
sr_cit <- lm(dlog_CIT ~ dlog_GDP, data = df_reg)
sr_pit <- lm(dlog_PIT ~ dlog_GDP, data = df_reg)
sr_vat <- lm(dlog_VAT ~ dlog_GDP, data = df_reg)

# =========================
# 3. Long-run buoyancy
# =========================
lr_cit <- lm(log_CIT ~ log_GDP, data = df_reg)
lr_pit <- lm(log_PIT ~ log_GDP, data = df_reg)
lr_vat <- lm(log_VAT ~ log_GDP, data = df_reg)

# =========================
# 4. Results
# =========================
summary(sr_cit)
summary(sr_pit)
summary(sr_vat)

summary(lr_cit)
summary(lr_pit)
summary(lr_vat)







***********Revision.version
  
library(dplyr)

# =========================
# 1. Prepare ECM dataset
# =========================
df_reg <- df_final_clean %>%
  arrange(Year, Quarter) %>%
  mutate(
    Date = paste0(Year, " Q", Quarter),
    
    log_CIT = log(CIT_sa),
    log_PIT = log(PIT_sa),
    log_VAT = log(VAT_sa),
    log_GDP = log(GDP_SA),
    
    dlog_CIT = log_CIT - lag(log_CIT),
    dlog_PIT = log_PIT - lag(log_PIT),
    dlog_VAT = log_VAT - lag(log_VAT),
    dlog_GDP = log_GDP - lag(log_GDP),
    
    llog_CIT = lag(log_CIT, 1),
    llog_PIT = lag(log_PIT, 1),
    llog_VAT = lag(log_VAT, 1),
    llog_GDP = lag(log_GDP, 1)
  ) %>%
  filter(
    !is.na(dlog_CIT),
    !is.na(dlog_PIT),
    !is.na(dlog_VAT),
    !is.na(dlog_GDP),
    !is.na(llog_CIT),
    !is.na(llog_PIT),
    !is.na(llog_VAT),
    !is.na(llog_GDP)
  )

# =========================
# 2. One-step ECM regressions
# =========================
ecm1_cit <- lm(dlog_CIT ~ dlog_GDP + llog_CIT + llog_GDP, data = df_reg)
ecm1_pit <- lm(dlog_PIT ~ dlog_GDP + llog_PIT + llog_GDP, data = df_reg)
ecm1_vat <- lm(dlog_VAT ~ dlog_GDP + llog_VAT + llog_GDP, data = df_reg)

summary(ecm1_cit)
summary(ecm1_pit)
summary(ecm1_vat)

# =========================
# 3. Extract ECM results
# =========================
extract_results <- function(model, tax_name, lag_tax_name) {
  b_short <- coef(model)["dlog_GDP"]
  lambda  <- coef(model)[lag_tax_name]
  delta   <- coef(model)["llog_GDP"]
  
  long_run <- -delta / lambda
  
  data.frame(
    tax_type = tax_name,
    short_run_buoyancy = b_short,
    long_run_buoyancy = long_run,
    speed_of_adjustment = lambda
  )
}
results <- rbind(
  extract_results(ecm1_cit, "CIT", "llog_CIT"),
  extract_results(ecm1_pit, "PIT", "llog_PIT"),
  extract_results(ecm1_vat, "VAT", "llog_VAT")
)

rownames(results) <- NULL

print(results)





************final version

#==============================================================
# Vietnam Tax Buoyancy Analysis (ECM - All Tax Components)
# Final corrected version:
# - Use Ulli-shared GDP_SA, CIT_sa, PIT_sa, VAT_sa from Data sheet
# - Recompute SA only for other tax components
# - Re-estimate ECM for all components
#==============================================================

library(readxl)
library(dplyr)
library(seasonal)
library(writexl)

# =========================
# 1. File paths
# =========================
raw_file <- "C:/Users/wb645268/OneDrive - WBG/Desktop/VNM_Revenue_YTD (1).xlsx"
output_file <- "C:/Users/wb645268/OneDrive - WBG/Desktop/Vietnam_Tax_Buoyancy_ECM_All_Components_FINAL.xlsx"

# =========================
# 2. Read raw Haver export from Sheet1
# =========================
raw <- read_excel(raw_file, sheet = "Sheet1", col_names = FALSE, skip = 14)

names(raw)[1]  <- "period"
names(raw)[2]  <- "excel_last"
names(raw)[3]  <- "TOTAL_TAX_ytd"
names(raw)[4]  <- "CIT_ytd"
names(raw)[5]  <- "PIT_ytd"
names(raw)[6]  <- "LAND_ytd"
names(raw)[7]  <- "REG_ytd"
names(raw)[8]  <- "VAT_ytd"
names(raw)[9]  <- "EXCISE_ytd"
names(raw)[10] <- "NATRES_ytd"
names(raw)[11] <- "TRADE_ytd"
names(raw)[12] <- "ENV_ytd"
names(raw)[13] <- "LOTTERY_ytd"
names(raw)[14] <- "GDP_SA_raw"
names(raw)[15] <- "GDP_DISC"

to_num <- function(x) suppressWarnings(as.numeric(x))

# =========================
# 3. Clean raw data
# =========================
df <- raw %>%
  transmute(
    period        = to_num(period),
    TOTAL_TAX_ytd = to_num(TOTAL_TAX_ytd),
    CIT_ytd       = to_num(CIT_ytd),
    PIT_ytd       = to_num(PIT_ytd),
    LAND_ytd      = to_num(LAND_ytd),
    REG_ytd       = to_num(REG_ytd),
    VAT_ytd       = to_num(VAT_ytd),
    EXCISE_ytd    = to_num(EXCISE_ytd),
    NATRES_ytd    = to_num(NATRES_ytd),
    TRADE_ytd     = to_num(TRADE_ytd),
    ENV_ytd       = to_num(ENV_ytd),
    LOTTERY_ytd   = to_num(LOTTERY_ytd),
    GDP_SA_raw    = to_num(GDP_SA_raw)
  ) %>%
  filter(!is.na(period)) %>%
  mutate(
    Year    = floor(period / 10),
    Quarter = period %% 10
  ) %>%
  filter(Quarter %in% 1:4) %>%
  arrange(Year, Quarter)

# =========================
# 4. Fill 2014 gaps using overall tax growth
# =========================
fill_with_total_tax_yoy <- function(x, total_tax, year, quarter, target_year = 2014) {
  out <- x
  for (i in seq_along(out)) {
    if (year[i] == target_year && is.na(out[i])) {
      prev_idx <- which(year == year[i] - 1 & quarter == quarter[i])
      if (length(prev_idx) == 1 &&
          !is.na(out[prev_idx]) &&
          !is.na(total_tax[i]) &&
          !is.na(total_tax[prev_idx]) &&
          total_tax[prev_idx] != 0) {
        out[i] <- out[prev_idx] * (total_tax[i] / total_tax[prev_idx])
      }
    }
  }
  out
}

ytd_vars <- c(
  "CIT_ytd", "PIT_ytd", "LAND_ytd", "REG_ytd", "VAT_ytd",
  "EXCISE_ytd", "NATRES_ytd", "TRADE_ytd", "ENV_ytd", "LOTTERY_ytd"
)

for (v in ytd_vars) {
  df[[v]] <- fill_with_total_tax_yoy(
    x = df[[v]],
    total_tax = df$TOTAL_TAX_ytd,
    year = df$Year,
    quarter = df$Quarter,
    target_year = 2014
  )
}

# =========================
# 5. Convert YTD -> quarterly
# =========================
ytd_to_quarterly <- function(ytd, quarter) {
  out <- rep(NA_real_, length(ytd))
  for (i in seq_along(ytd)) {
    if (is.na(ytd[i])) {
      out[i] <- NA_real_
    } else if (quarter[i] == 1) {
      out[i] <- ytd[i]
    } else {
      prev_i <- i - 1
      if (prev_i >= 1 && !is.na(ytd[prev_i]) && quarter[prev_i] == quarter[i] - 1) {
        out[i] <- ytd[i] - ytd[prev_i]
      } else {
        out[i] <- ytd[i]
      }
    }
  }
  out
}

q_vars_map <- c(
  CIT = "CIT_ytd",
  PIT = "PIT_ytd",
  LAND = "LAND_ytd",
  REG = "REG_ytd",
  VAT = "VAT_ytd",
  EXCISE = "EXCISE_ytd",
  NATRES = "NATRES_ytd",
  TRADE = "TRADE_ytd",
  ENV = "ENV_ytd",
  LOTTERY = "LOTTERY_ytd"
)

df <- df %>% group_by(Year)
for (nm in names(q_vars_map)) {
  ytd_var <- q_vars_map[[nm]]
  q_var   <- paste0(nm, "_q")
  df[[q_var]] <- ytd_to_quarterly(df[[ytd_var]], df$Quarter)
}
df <- df %>% ungroup()

# =========================
# 6. Import Ulli-shared values from Data sheet
# =========================
# Data sheet already contains the validated GDP_SA, CIT_sa, PIT_sa, VAT_sa
base_sa <- read_excel(raw_file, sheet = "Data") %>%
  select(Year, Quarter, GDP_SA, CIT_sa, PIT_sa, VAT_sa) %>%
  mutate(
    Year = as.numeric(Year),
    Quarter = as.numeric(Quarter),
    GDP_SA = as.numeric(GDP_SA),
    CIT_sa = as.numeric(CIT_sa),
    PIT_sa = as.numeric(PIT_sa),
    VAT_sa = as.numeric(VAT_sa)
  )

df <- df %>%
  left_join(base_sa, by = c("Year", "Quarter"))

# =========================
# 7. Seasonal adjustment only for OTHER tax components
# =========================
other_components <- c("LAND", "REG", "EXCISE", "NATRES", "TRADE", "ENV", "LOTTERY")

seasonally_adjust_component <- function(data, component) {
  q_var <- paste0(component, "_q")
  
  sub <- data %>%
    select(Year, Quarter, all_of(q_var)) %>%
    filter(!is.na(.data[[q_var]])) %>%
    arrange(Year, Quarter)
  
  if (nrow(sub) < 12 || any(sub[[q_var]] <= 0)) {
    return(data.frame(
      Year = sub$Year,
      Quarter = sub$Quarter,
      sa_value = sub[[q_var]]
    ))
  }
  
  ts_obj <- ts(sub[[q_var]], start = c(sub$Year[1], sub$Quarter[1]), frequency = 4)
  
  fit <- tryCatch(
    seas(ts_obj, transform.function = "log"),
    error = function(e) tryCatch(seas(ts_obj), error = function(e2) NULL)
  )
  
  if (is.null(fit)) {
    sa_vals <- sub[[q_var]]
  } else {
    sa_vals <- as.numeric(final(fit))
  }
  
  data.frame(
    Year = sub$Year,
    Quarter = sub$Quarter,
    sa_value = sa_vals
  )
}

for (comp in other_components) {
  sa_tbl <- seasonally_adjust_component(df, comp)
  names(sa_tbl)[3] <- paste0(comp, "_sa")
  df <- df %>% left_join(sa_tbl, by = c("Year", "Quarter"))
}

# =========================
# 8. Build ECM dataset
# =========================
all_components <- c("CIT", "PIT", "LAND", "REG", "VAT", "EXCISE", "NATRES", "TRADE", "ENV", "LOTTERY")
sa_vars <- paste0(all_components, "_sa")

df_reg <- df %>%
  select(Year, Quarter, GDP_SA, all_of(sa_vars)) %>%
  arrange(Year, Quarter)

for (comp in all_components) {
  log_var  <- paste0("log_", comp)
  dlog_var <- paste0("dlog_", comp)
  llog_var <- paste0("llog_", comp)
  sa_var   <- paste0(comp, "_sa")
  
  df_reg[[log_var]]  <- ifelse(df_reg[[sa_var]] > 0, log(df_reg[[sa_var]]), NA_real_)
  df_reg[[dlog_var]] <- df_reg[[log_var]] - lag(df_reg[[log_var]])
  df_reg[[llog_var]] <- lag(df_reg[[log_var]], 1)
}

df_reg$log_GDP  <- ifelse(df_reg$GDP_SA > 0, log(df_reg$GDP_SA), NA_real_)
df_reg$dlog_GDP <- df_reg$log_GDP - lag(df_reg$log_GDP)
df_reg$llog_GDP <- lag(df_reg$log_GDP, 1)

# =========================
# 9. Run one-step ECM
# =========================
run_ecm <- function(component, data) {
  formula <- as.formula(
    paste0("dlog_", component, " ~ dlog_GDP + llog_", component, " + llog_GDP")
  )
  
  needed_vars <- c(
    paste0("dlog_", component),
    "dlog_GDP",
    paste0("llog_", component),
    "llog_GDP"
  )
  
  model_data <- data %>%
    select(all_of(needed_vars)) %>%
    filter(if_all(everything(), ~ !is.na(.)))
  
  if (nrow(model_data) < 10) return(NULL)
  
  lm(formula, data = model_data)
}

extract_results <- function(model, component) {
  if (is.null(model)) {
    return(data.frame(
      tax_type = component,
      short_run_buoyancy = NA_real_,
      long_run_buoyancy = NA_real_,
      speed_of_adjustment = NA_real_,
      short_run_pvalue = NA_real_,
      lambda_pvalue = NA_real_,
      r_squared = NA_real_,
      n_obs = NA_integer_
    ))
  }
  
  lambda_name <- paste0("llog_", component)
  
  b_short <- coef(model)["dlog_GDP"]
  lambda  <- coef(model)[lambda_name]
  delta   <- coef(model)["llog_GDP"]
  long_run <- -delta / lambda
  
  sm <- summary(model)
  
  data.frame(
    tax_type = component,
    short_run_buoyancy = unname(b_short),
    long_run_buoyancy = unname(long_run),
    speed_of_adjustment = unname(lambda),
    short_run_pvalue = unname(coef(sm)["dlog_GDP", "Pr(>|t|)"]),
    lambda_pvalue = unname(coef(sm)[lambda_name, "Pr(>|t|)"]),
    r_squared = unname(sm$r.squared),
    n_obs = nobs(model)
  )
}

ecm_models <- lapply(all_components, run_ecm, data = df_reg)
names(ecm_models) <- all_components

results <- bind_rows(
  lapply(all_components, function(comp) extract_results(ecm_models[[comp]], comp))
)

# =========================
# 10. Export
# =========================
write_xlsx(
  list(
    processed_data = df,
    ecm_dataset = df_reg,
    ecm_results = results
  ),
  output_file
)

# =========================
# 11. Checks
# =========================
print(results)

# These should now match Ulli's shared values exactly
df %>%
  filter(Year %in% 2013:2015) %>%
  select(Year, Quarter, GDP_SA, CIT_sa, PIT_sa, VAT_sa) %>%
  print(n = Inf)
  
  


*****2014 Q2 each tax categories


df %>%
  filter(Year == 2014, Quarter %in% c(1, 2)) %>%
  arrange(Quarter) %>%
  summarise(
    CIT_Q2    = CIT_ytd[Quarter == 2] - CIT_ytd[Quarter == 1],
    PIT_Q2    = PIT_ytd[Quarter == 2] - PIT_ytd[Quarter == 1],
    VAT_Q2    = VAT_ytd[Quarter == 2] - VAT_ytd[Quarter == 1],
    LAND_Q2   = LAND_ytd[Quarter == 2] - LAND_ytd[Quarter == 1],
    REG_Q2    = REG_ytd[Quarter == 2] - REG_ytd[Quarter == 1],
    EXCISE_Q2 = EXCISE_ytd[Quarter == 2] - EXCISE_ytd[Quarter == 1],
    NATRES_Q2 = NATRES_ytd[Quarter == 2] - NATRES_ytd[Quarter == 1],
    TRADE_Q2  = TRADE_ytd[Quarter == 2] - TRADE_ytd[Quarter == 1],
    ENV_Q2    = ENV_ytd[Quarter == 2] - ENV_ytd[Quarter == 1]
  )