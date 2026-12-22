
#==============================================================
# Vietnam Tax Data Processing for Tax Buoyancy Analysis
# Author: Ga Ram Jeon
# LAst updtaed: 2026-04-08
#==============================================================

library(readxl)
library(dplyr)
library(seasonal)
library(writexl)

# =========================
# 1. File path
# =========================
file_path <- "C:/Users/wb645268/OneDrive - WBG/Desktop/VNM_Revenue_YTD.xlsx"

# =========================
# 2. Read raw data (Haver export)
# =========================
raw <- read_excel(file_path, sheet = "Sheet1", col_names = FALSE, skip = 14)

# Assign column names
names(raw)[1]  <- "period"
names(raw)[3]  <- "CIT_ytd"
names(raw)[4]  <- "PIT_ytd"
names(raw)[7]  <- "VAT_ytd"
names(raw)[13] <- "GDP_SA"

# =========================
# 3. Clean and structure data
# =========================
df <- raw %>%
  transmute(
    period  = as.numeric(period),
    CIT_ytd = as.numeric(CIT_ytd),
    PIT_ytd = as.numeric(PIT_ytd),
    VAT_ytd = as.numeric(VAT_ytd),
    GDP_SA  = as.numeric(GDP_SA)
  ) %>%
  filter(!is.na(period)) %>%
  mutate(
    Year = floor(period / 10),
    Quarter = period %% 10
  ) %>%
  filter(Quarter %in% 1:4) %>%
  select(Year, Quarter, CIT_ytd, PIT_ytd, VAT_ytd, GDP_SA) %>%
  arrange(Year, Quarter)

# =========================
# 4. Convert YTD → quarterly
# =========================
ytd_to_quarterly <- function(ytd, quarter) {
  out <- rep(NA_real_, length(ytd))
  for (i in seq_along(ytd)) {
    if (is.na(ytd[i])) {
      out[i] <- NA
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

df <- df %>%
  group_by(Year) %>%
  mutate(
    CIT_q = ytd_to_quarterly(CIT_ytd, Quarter),
    PIT_q = ytd_to_quarterly(PIT_ytd, Quarter),
    VAT_q = ytd_to_quarterly(VAT_ytd, Quarter)
  ) %>%
  ungroup()

# =========================
# 5. Fix 2014 gap using GDP growth
# =========================
fill_with_gdp_yoy <- function(x, gdp, year, quarter) {
  out <- x
  for (i in seq_along(out)) {
    if (is.na(out[i])) {
      prev_idx <- which(year == year[i] - 1 & quarter == quarter[i])
      if (length(prev_idx) == 1 &&
          !is.na(out[prev_idx]) &&
          !is.na(gdp[i]) &&
          !is.na(gdp[prev_idx])) {
        out[i] <- out[prev_idx] * (gdp[i] / gdp[prev_idx])
      }
    }
  }
  out
}

df <- df %>%
  mutate(
    CIT_q = fill_with_gdp_yoy(CIT_q, GDP_SA, Year, Quarter),
    PIT_q = fill_with_gdp_yoy(PIT_q, GDP_SA, Year, Quarter),
    VAT_q = fill_with_gdp_yoy(VAT_q, GDP_SA, Year, Quarter)
  )

# =========================
# 6. Seasonal adjustment
# =========================
df_sa <- df %>%
  filter(!is.na(CIT_q), !is.na(PIT_q), !is.na(VAT_q), !is.na(GDP_SA)) %>%
  arrange(Year, Quarter)

# Time series objects
cit_ts <- ts(df_sa$CIT_q, start = c(df_sa$Year[1], df_sa$Quarter[1]), frequency = 4)
pit_ts <- ts(df_sa$PIT_q, start = c(df_sa$Year[1], df_sa$Quarter[1]), frequency = 4)
vat_ts <- ts(df_sa$VAT_q, start = c(df_sa$Year[1], df_sa$Quarter[1]), frequency = 4)

# Run X-13
cit_m <- seas(cit_ts)
pit_m <- seas(pit_ts)
vat_m <- seas(vat_ts, transform.function = "log")

# Extract adjusted series
df_sa <- df_sa %>%
  mutate(
    CIT_sa = as.numeric(final(cit_m)),
    PIT_sa = as.numeric(final(pit_m)),
    VAT_sa = as.numeric(final(vat_m))
  )

# =========================
# 7. Final dataset
# =========================
df_final <- df %>%
  left_join(
    df_sa %>% select(Year, Quarter, CIT_sa, PIT_sa, VAT_sa),
    by = c("Year", "Quarter")
  ) %>%
  select(
    Year, Quarter,
    CIT_ytd, PIT_ytd, VAT_ytd,
    CIT_q, PIT_q, VAT_q,
    GDP_SA,
    CIT_sa, PIT_sa, VAT_sa
  )

# Clean version (for regression)
df_final_clean <- df_final %>%
  filter(!is.na(CIT_q), !is.na(PIT_q), !is.na(VAT_q), !is.na(GDP_SA)) %>%
  select(Year, Quarter, CIT_q, PIT_q, VAT_q, GDP_SA, CIT_sa, PIT_sa, VAT_sa)

# =========================
# 8. Export to Excel
# =========================
output_path <- "C:/Users/wb645268/OneDrive - WBG/Desktop/Ulrich/VNM_Revenue_processed_from_raw.xlsx"

write_xlsx(
  list(
    RAW_PARSED = df_final,
    CLEAN_DATA = df_final_clean
  ),
  output_path
)

# =========================
# 9. Diagnostics
# =========================
summary(cit_m)
summary(pit_m)
summary(vat_m)

plot(cit_m)
plot(pit_m)
plot(vat_m)







************************************************************

#==============================================================
# Vietnam Tax Data Processing for Tax Buoyancy Analysis
# Revised: fill 2014 gap using overall tax growth, not GDP growth
#==============================================================

library(readxl)

file_path <- "C:/Users/wb645268/OneDrive - WBG/Desktop/VNM_Revenue_YTD (1).xlsx"

file.exists(file_path)
normalizePath(file_path, winslash = "/")
excel_sheets(file_path)
raw <- read_excel(file_path, sheet = "Sheet1", col_names = FALSE, skip = 14)

# Assign column names
names(raw)[1]  <- "period"
names(raw)[2]  <- "date"
names(raw)[3]  <- "TOTAL_TAX_ytd"   # overall tax YTD
names(raw)[4]  <- "CIT_ytd"
names(raw)[5]  <- "PIT_ytd"
names(raw)[8]  <- "VAT_ytd"
names(raw)[14] <- "GDP_SA"

# =========================
# 3. Clean and structure data
# =========================
to_num <- function(x) suppressWarnings(as.numeric(x))

df <- raw %>%
  transmute(
    period        = to_num(period),
    TOTAL_TAX_ytd = to_num(TOTAL_TAX_ytd),
    CIT_ytd       = to_num(CIT_ytd),
    PIT_ytd       = to_num(PIT_ytd),
    VAT_ytd       = to_num(VAT_ytd),
    GDP_SA        = to_num(GDP_SA)
  ) %>%
  filter(!is.na(period)) %>%
  mutate(
    Year    = floor(period / 10),
    Quarter = period %% 10
  ) %>%
  filter(Quarter %in% 1:4) %>%
  select(Year, Quarter, TOTAL_TAX_ytd, CIT_ytd, PIT_ytd, VAT_ytd, GDP_SA) %>%
  arrange(Year, Quarter)

# =========================
# 4. Fill 2014 gap using OVERALL TAX growth
#    Formula: component_t = component_t-4 * (total_tax_t / total_tax_t-4)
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

df <- df %>%
  mutate(
    CIT_ytd = fill_with_total_tax_yoy(CIT_ytd, TOTAL_TAX_ytd, Year, Quarter, target_year = 2014),
    PIT_ytd = fill_with_total_tax_yoy(PIT_ytd, TOTAL_TAX_ytd, Year, Quarter, target_year = 2014),
    VAT_ytd = fill_with_total_tax_yoy(VAT_ytd, TOTAL_TAX_ytd, Year, Quarter, target_year = 2014)
  )

# =========================
# 5. Convert YTD → quarterly
# =========================
ytd_to_quarterly <- function(ytd, quarter) {
  out <- rep(NA_real_, length(ytd))
  
  for (i in seq_along(ytd)) {
    if (is.na(ytd[i])) {
      out[i] <- NA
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

df <- df %>%
  group_by(Year) %>%
  mutate(
    CIT_q = ytd_to_quarterly(CIT_ytd, Quarter),
    PIT_q = ytd_to_quarterly(PIT_ytd, Quarter),
    VAT_q = ytd_to_quarterly(VAT_ytd, Quarter)
  ) %>%
  ungroup()

# =========================
# 6. Seasonal adjustment
# =========================
df_sa <- df %>%
  filter(!is.na(CIT_q), !is.na(PIT_q), !is.na(VAT_q), !is.na(GDP_SA)) %>%
  arrange(Year, Quarter)

cit_ts <- ts(df_sa$CIT_q, start = c(df_sa$Year[1], df_sa$Quarter[1]), frequency = 4)
pit_ts <- ts(df_sa$PIT_q, start = c(df_sa$Year[1], df_sa$Quarter[1]), frequency = 4)
vat_ts <- ts(df_sa$VAT_q, start = c(df_sa$Year[1], df_sa$Quarter[1]), frequency = 4)

cit_m <- seas(cit_ts)
pit_m <- seas(pit_ts)
vat_m <- seas(vat_ts, transform.function = "log")

df_sa <- df_sa %>%
  mutate(
    CIT_sa = as.numeric(final(cit_m)),
    PIT_sa = as.numeric(final(pit_m)),
    VAT_sa = as.numeric(final(vat_m))
  )

# =========================
# 7. Final dataset
# =========================
df_final <- df %>%
  left_join(
    df_sa %>% select(Year, Quarter, CIT_sa, PIT_sa, VAT_sa),
    by = c("Year", "Quarter")
  ) %>%
  select(
    Year, Quarter,
    TOTAL_TAX_ytd,
    CIT_ytd, PIT_ytd, VAT_ytd,
    CIT_q, PIT_q, VAT_q,
    GDP_SA,
    CIT_sa, PIT_sa, VAT_sa
  )

df_final_clean <- df_final %>%
  filter(!is.na(CIT_q), !is.na(PIT_q), !is.na(VAT_q), !is.na(GDP_SA)) %>%
  select(Year, Quarter, CIT_q, PIT_q, VAT_q, GDP_SA, CIT_sa, PIT_sa, VAT_sa)

# =========================
# 8. Export to Excel
# =========================
output_path <- "C:/Users/wb645268/OneDrive - WBG/Desktop/Ulrich/VNM_Revenue_processed_from_raw_taxgrowth.xlsx"

write_xlsx(
  list(
    RAW_PARSED = df_final,
    CLEAN_DATA = df_final_clean
  ),
  output_path
)

# =========================
# 9. Quick check: 2014 rows
# =========================
df_final %>%
  filter(Year %in% c(2013, 2014)) %>%
  select(Year, Quarter, TOTAL_TAX_ytd, CIT_ytd, PIT_ytd, VAT_ytd, CIT_q, PIT_q, VAT_q)





***********Tax Buoyancy (Sr/LR) regression


#==========================
# data setting
#==========================

library(dplyr)

df_reg <- df_final_clean %>%
  arrange(Year, Quarter) %>%
  mutate(
    log_CIT = log(CIT_sa),
    log_PIT = log(PIT_sa),
    log_VAT = log(VAT_sa),
    log_GDP = log(GDP_SA),
    
    dlog_CIT = log_CIT - lag(log_CIT),
    dlog_PIT = log_PIT - lag(log_PIT),
    dlog_VAT = log_VAT - lag(log_VAT),
    dlog_GDP = log_GDP - lag(log_GDP)
  ) %>%
  filter(!is.na(dlog_CIT), !is.na(dlog_GDP))

#===========================
# Short-run buoyancy
#===========================

# CIT
sr_cit <- lm(dlog_CIT ~ dlog_GDP, data = df_reg)

# PIT
sr_pit <- lm(dlog_PIT ~ dlog_GDP, data = df_reg)

# VAT
sr_vat <- lm(dlog_VAT ~ dlog_GDP, data = df_reg)

summary(sr_cit)
summary(sr_pit)
summary(sr_vat)

#===========================
# Long-run buoyancy
#===========================

# CIT
lr_cit <- lm(log_CIT ~ log_GDP, data = df_reg)

# PIT
lr_pit <- lm(log_PIT ~ log_GDP, data = df_reg)

# VAT
lr_vat <- lm(log_VAT ~ log_GDP, data = df_reg)

summary(lr_cit)
summary(lr_pit)
summary(lr_vat)

sr_cit2 <- lm(dlog_CIT ~ dlog_GDP + lag(dlog_GDP), data = df_reg)



****Non-tax(Fees, Charges & Nontax)

library(readxl)

file_path <- "C:/Users/wb645268/OneDrive - WBG/Desktop/Ulrich/VNM_Revenue_YTD (1).xlsx"

meta <- read_excel(file_path, sheet = "Sheet1", col_names = FALSE, n_max = 14)

meta_labels <- sapply(seq_len(ncol(meta)), function(j) {
  paste(na.omit(as.character(unlist(meta[, j]))), collapse = " | ")
})

meta_df <- data.frame(
  col_index = seq_along(meta_labels),
  label = meta_labels,
  stringsAsFactors = FALSE
)

print(meta_df)

raw <- read_excel(file_path, sheet = "Sheet1", col_names = FALSE, skip = 14)

names(raw)[1]  <- "period"
names(raw)[14] <- "NonTax_ytd"
names(raw)[15] <- "GDP_SA"

df_nt <- raw %>%
  transmute(
    period = as.numeric(period),
    NonTax_ytd = as.numeric(NonTax_ytd),
    GDP_SA = as.numeric(GDP_SA)
  ) %>%
  filter(!is.na(period)) %>%
  mutate(
    Year = floor(period / 10),
    Quarter = period %% 10
  ) %>%
  filter(Quarter %in% 1:4)

df_nt <- df_nt %>%
  group_by(Year) %>%
  mutate(
    NonTax_q = ytd_to_quarterly(NonTax_ytd, Quarter)
  ) %>%
  ungroup()

nt_ts <- ts(df_nt$NonTax_q, start = c(df_nt$Year[1], df_nt$Quarter[1]), frequency = 4)

nt_m <- seas(nt_ts)

df_nt$NonTax_sa <- as.numeric(final(nt_m))

df_nt_sa <- df_nt %>%
  filter(!is.na(NonTax_q), !is.na(GDP_SA)) %>%
  arrange(Year, Quarter)
nt_ts <- ts(
  df_nt_sa$NonTax_q,
  start = c(df_nt_sa$Year[1], df_nt_sa$Quarter[1]),
  frequency = 4
)

nt_m <- seas(nt_ts)

df_nt_sa$NonTax_sa <- as.numeric(final(nt_m))
df_nt <- df_nt %>%
  left_join(
    df_nt_sa %>% select(Year, Quarter, NonTax_sa),
    by = c("Year", "Quarter")
  )
df_main <- read_excel(file_path, sheet = "Data")

df_final <- df_main %>%
  left_join(
    df_nt %>% select(Year, Quarter, NonTax_q, NonTax_sa),
    by = c("Year", "Quarter")
  )


library(readxl)
library(dplyr)
library(seasonal)

file_path <- "C:/Users/wb645268/OneDrive - WBG/Desktop/Ulrich/VNM_Revenue_YTD (1).xlsx"

# Data 시트
df_main <- read_excel(file_path, sheet = "Data")

# Sheet1 raw
raw <- read_excel(file_path, sheet = "Sheet1", col_names = FALSE, skip = 14)

# 필요한 컬럼 이름
names(raw)[1]  <- "period"
names(raw)[14] <- "NonTax_ytd"
names(raw)[15] <- "GDP_SA"

# raw에서 non-tax만 추출
df_nt <- raw %>%
  transmute(
    period = as.numeric(period),
    NonTax_ytd = as.numeric(NonTax_ytd),
    GDP_SA = as.numeric(GDP_SA)
  ) %>%
  filter(!is.na(period)) %>%
  mutate(
    Year = floor(period / 10),
    Quarter = period %% 10
  ) %>%
  filter(Quarter %in% 1:4) %>%
  arrange(Year, Quarter)

# YTD -> quarterly 변환 함수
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

df_nt <- df_nt %>%
  group_by(Year) %>%
  mutate(
    NonTax_q = ytd_to_quarterly(NonTax_ytd, Quarter)
  ) %>%
  ungroup()

# SA용 subset
df_nt_sa <- df_nt %>%
  filter(!is.na(NonTax_q), !is.na(GDP_SA)) %>%
  arrange(Year, Quarter)

# seasonal adjustment
nt_ts <- ts(
  df_nt_sa$NonTax_q,
  start = c(df_nt_sa$Year[1], df_nt_sa$Quarter[1]),
  frequency = 4
)

nt_m <- seas(nt_ts)

df_nt_sa$NonTax_sa <- as.numeric(final(nt_m))

# 원본 non-tax 데이터에 SA merge
df_nt <- df_nt %>%
  left_join(
    df_nt_sa %>% select(Year, Quarter, NonTax_sa),
    by = c("Year", "Quarter")
  )

# Data 시트에 non-tax 추가
df_final <- df_main %>%
  left_join(
    df_nt %>% select(Year, Quarter, NonTax_q, NonTax_sa),
    by = c("Year", "Quarter")
  )

# 확인
names(df_final)
tail(df_final)




# 로그 및 차분 생성
df_nt_ecm <- df_final %>%
  select(Year, Quarter, GDP_SA, NonTax_sa) %>%
  filter(!is.na(GDP_SA), !is.na(NonTax_sa)) %>%
  arrange(Year, Quarter) %>%
  mutate(
    ln_NT = log(NonTax_sa),
    ln_GDP = log(GDP_SA)
  )

# Long-run regression
lr_nt <- lm(ln_NT ~ ln_GDP, data = df_nt_ecm)

# Error correction term
df_nt_ecm <- df_nt_ecm %>%
  mutate(
    d_ln_NT = ln_NT - lag(ln_NT),
    d_ln_GDP = ln_GDP - lag(ln_GDP),
    ecm_nt = lag(residuals(lr_nt))
  )

# ECM regression
ecm_nt <- lm(d_ln_NT ~ d_ln_GDP + ecm_nt, data = df_nt_ecm)

summary(lr_nt)
summary(ecm_nt)




# Long-run estimate
lr_coef <- summary(lr_nt)$coefficients["ln_GDP", "Estimate"]
lr_se   <- summary(lr_nt)$coefficients["ln_GDP", "Std. Error"]

# Short-run estimate
sr_coef <- summary(ecm_nt)$coefficients["d_ln_GDP", "Estimate"]
sr_pval <- summary(ecm_nt)$coefficients["d_ln_GDP", "Pr(>|t|)"]

# Speed of adjustment
adj_coef <- summary(ecm_nt)$coefficients["ecm_nt", "Estimate"]
adj_pval <- summary(ecm_nt)$coefficients["ecm_nt", "Pr(>|t|)"]

# R-squared and N
r2_val <- summary(ecm_nt)$r.squared
n_val  <- nobs(ecm_nt)

# 90% confidence interval for long-run
lr_lower <- lr_coef - 1.645 * lr_se
lr_upper <- lr_coef + 1.645 * lr_se

# 결과 확인
cat("Non-tax results\n")
cat("Short-run buoyancy:", round(sr_coef, 3), "\n")
cat("Long-run buoyancy :", round(lr_coef, 3), "\n")
cat("Speed of Adj.     :", round(adj_coef, 3), "\n")
cat("P>|t| (SR)        :", round(sr_pval, 3), "\n")
cat("P>|t| (lambda)    :", round(adj_pval, 3), "\n")
cat("R-squared         :", round(r2_val, 3), "\n")
cat("N                 :", n_val, "\n")
cat("90% CI (LR)       :", round(lr_lower, 3), "to", round(lr_upper, 3), "\n")



nt_lr_table <- data.frame(
  Component = "NON-TAX",
  LR = lr_coef,
  SE = lr_se,
  Lower90 = lr_lower,
  Upper90 = lr_upper
)

print(nt_lr_table)





library(writexl)

# 기존 파일 경로
output_path <- "C:/Users/wb645268/OneDrive - WBG/Desktop/Ulrich/VNM_Revenue_YTD (1).xlsx"

# =========================
# 1. NON-TAX 결과 테이블
# =========================
non_tax_result <- data.frame(
  Component = "NON-TAX",
  Short_Run = round(sr_coef, 3),
  Long_Run = round(lr_coef, 3),
  Speed_of_Adjustment = round(adj_coef, 3),
  P_value_SR = round(sr_pval, 3),
  P_value_lambda = round(adj_pval, 3),
  R_squared = round(r2_val, 3),
  N = n_val
)

# =========================
# 2. Long-run CI 테이블 (Figure용)
# =========================
nt_lr_table <- data.frame(
  Component = "NON-TAX",
  LR = round(lr_coef, 3),
  SE = round(lr_se, 3),
  Lower90 = round(lr_lower, 3),
  Upper90 = round(lr_upper, 3)
)

# =========================
# 3. Excel로 저장 (새 파일로 권장)
# =========================
new_file_path <- "C:/Users/wb645268/OneDrive - WBG/Desktop/Ulrich/VNM_Revenue_with_NonTax.xlsx"

write_xlsx(
  list(
    NON_TAX_RESULTS = non_tax_result,
    LR_CI_TABLE = nt_lr_table,
    FULL_DATA = df_final   # 전체 데이터도 같이 넣어줌 (추천)
  ),
  new_file_path
)

cat("Saved to:\n", new_file_path)

library(readxl)
library(dplyr)
library(writexl)

# 파일 경로
file_path <- "C:/Users/wb645268/OneDrive - WBG/Desktop/Ulrich/VNM_Revenue_YTD (1).xlsx"

# Data 시트 읽기
df <- read_excel(file_path, sheet = "Data")

# NON-TAX가 이미 df_final에 merge된 경우를 대비
# 없으면 아래 줄은 실행 안 해도 됨
# df <- df_final

# 사용할 SA 변수 목록
components <- c(
  "CIT_sa", "PIT_sa", "LAND_sa", "REG_sa", "VAT_sa",
  "EXCISE_sa", "NATRES_sa", "TRADE_sa", "ENV_sa",
  "LOTTERY_sa", "NonTax_sa"
)

# 표시용 이름
component_labels <- c(
  "CIT", "PIT", "LAND", "REG", "VAT",
  "EXCISE", "NATRES", "TRADE", "ENV",
  "LOTTERY", "NON-TAX"
)

# 결과 저장용 리스트
lr_results <- vector("list", length(components))

for (i in seq_along(components)) {
  
  varname <- components[i]
  label <- component_labels[i]
  
  # 필요한 변수만 추출
  temp <- df %>%
    select(GDP_SA, all_of(varname)) %>%
    filter(!is.na(GDP_SA), !is.na(.data[[varname]])) %>%
    mutate(
      ln_rev = log(.data[[varname]]),
      ln_gdp = log(GDP_SA)
    )
  
  # long-run regression
  model <- lm(ln_rev ~ ln_gdp, data = temp)
  summ <- summary(model)
  
  lr <- summ$coefficients["ln_gdp", "Estimate"]
  se <- summ$coefficients["ln_gdp", "Std. Error"]
  lower90 <- lr - 1.645 * se
  upper90 <- lr + 1.645 * se
  
  lr_results[[i]] <- data.frame(
    Component = label,
    LR = lr,
    SE = se,
    Lower90 = lower90,
    Upper90 = upper90,
    N = nobs(model)
  )
}

# 하나로 합치기
lr_table <- bind_rows(lr_results) %>%
  mutate(
    LR = round(LR, 3),
    SE = round(SE, 3),
    Lower90 = round(Lower90, 3),
    Upper90 = round(Upper90, 3)
  )

# 콘솔 확인
print(lr_table)

# 엑셀 저장
output_path <- "C:/Users/wb645268/OneDrive - WBG/Desktop/Ulrich/VNM_LR_CI_Table.xlsx"
write_xlsx(lr_table, output_path)

cat("Saved to:\n", output_path, "\n")


# =========================
# Error bar용 컬럼 추가
# =========================

lr_table <- lr_table %>%
  mutate(
    Minus = round(LR - Lower90, 3),
    Plus  = round(Upper90 - LR, 3)
  )

# 확인
print(lr_table)

# =========================
# 엑셀 저장 (그래프용)
# =========================

output_path <- "C:/Users/wb645268/OneDrive - WBG/Desktop/Ulrich/VNM_LR_CI_Table_with_ErrorBar.xlsx"

write_xlsx(lr_table, output_path)

cat("Saved to:\n", output_path)