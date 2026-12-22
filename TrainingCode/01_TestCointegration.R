#========================================================
# 01_TestCointegration.R
# Tests cointegration between tax variables and their
# macroeconomic bases using Engle-Granger and Johansen.
# NOTE: Run via master.R — packages, paths, and functions
#       are defined there and inherited by this script.
#========================================================

# Load prepared data
df    <- readRDS(file.path(data_path, "vnm_revenue_processed.rds"))
df_ts <- readRDS(file.path(data_path, "vnm_revenue_ts.rds"))


#========================================================
# 1. COINTEGRATION TESTS
#========================================================
# Two complementary approaches:
#   (1) Engle-Granger: OLS long-run regression + ADF on residuals
#   (2) Johansen trace test: more powerful with small samples
#
# Base variable assignments:
#   lcit       → lgos     (gross operating surplus)
#   lpit       → llabor   (labor income)
#   lexc       → limports (imports)
#   lvat       → lcons    (private consumption)
#   ltrade_tax → limports (trade taxes levied on imports)
#   lother     → lgdp     (no clear specific base)
#   lnontax    → lgdp     (no clear specific base)
#========================================================

#------------------------------------------------------------
# 1.1 CORPORATE INCOME TAX — lcit ~ lgos
#------------------------------------------------------------

eg_cit <- run_eg_test("lcit", "lgos", df)
jo_cit <- run_johansen(c("lcit", "lgos"), df, ecdet = "const")

# What is happening in the function?
#eg_model <- lm(lcit ~ lgos, data = df)
#summary(eg_model)
#eg_resid <- residuals(eg_model)
#adf.test(eg_resid)

cat("=== CIT: lcit ~ lgos ===\n")
summary(eg_cit$model)
summary(jo_cit$jo)

#------------------------------------------------------------
# 1.2 PERSONAL INCOME TAX — lpit ~ llabor
#------------------------------------------------------------

eg_pit <- run_eg_test("lpit", "llabor", df)
jo_pit <- run_johansen(c("lpit", "llabor"), df, ecdet = "const")

cat("=== PIT: lpit ~ llabor ===\n")
summary(eg_pit$model)
summary(jo_pit$jo)

#------------------------------------------------------------
# 1.3 EXCISE TAX — lexc ~ limports
#------------------------------------------------------------

eg_exc <- run_eg_test("lexc", "limports", df)
jo_exc <- run_johansen(c("lexc", "limports"), df, ecdet = "const")

cat("=== Excise: lexc ~ limports ===\n")
summary(eg_exc$model)
summary(jo_exc$jo)

#------------------------------------------------------------
# 1.4 VAT — lvat ~ lcons
#------------------------------------------------------------

eg_vat <- run_eg_test("lvat", "lcons", df)
jo_vat <- run_johansen(c("lvat", "lcons"), df, ecdet = "const")

cat("=== VAT: lvat ~ lcons ===\n")
summary(eg_vat$model)
summary(jo_vat$jo)

#------------------------------------------------------------
# 1.5 TRADE TAXES — ltrade_tax ~ limports
#------------------------------------------------------------

eg_trade <- run_eg_test("ltrade_tax", "limports", df)
jo_trade <- run_johansen(c("ltrade_tax", "limports"), df, ecdet = "const")

cat("=== Trade taxes: ltrade_tax ~ limports ===\n")
summary(eg_trade$model)
summary(jo_trade$jo)

#------------------------------------------------------------
# 1.6 OTHER TAXES — lother ~ lgdp
#------------------------------------------------------------

eg_other <- run_eg_test("lother", "lgdp", df)
jo_other <- run_johansen(c("lother", "lgdp"), df, ecdet = "const")

cat("=== Other taxes: lother ~ lgdp ===\n")
summary(eg_other$model)
summary(jo_other$jo)

#------------------------------------------------------------
# 1.7 NON-TAX REVENUE — lnontax ~ lgdp
#------------------------------------------------------------

eg_nontax <- run_eg_test("lnontax", "lgdp", df)
jo_nontax <- run_johansen(c("lnontax", "lgdp"), df, ecdet = "const")

cat("=== Non-tax revenue: lnontax ~ lgdp ===\n")
summary(eg_nontax$model)
summary(jo_nontax$jo)


#========================================================
# 2. SUMMARY TABLE
#========================================================

tax_labels <- c(
  "Corporate income tax",
  "Personal income tax",
  "Excise tax",
  "VAT",
  "Trade taxes",
  "Other taxes",
  "Non-tax revenue"
)

base_vars_tbl <- c(
  "lgos", "llabor", "limports", "lcons",
  "limports", "lgdp", "lgdp"
)

eg_pvals <- c(
  eg_cit$pval,
  eg_pit$pval,
  eg_exc$pval,
  eg_vat$pval,
  eg_trade$pval,
  eg_other$pval,
  eg_nontax$pval
)

jo_stat <- c(
  jo_cit$stat_r0,
  jo_pit$stat_r0,
  jo_exc$stat_r0,
  jo_vat$stat_r0,
  jo_trade$stat_r0,
  jo_other$stat_r0,
  jo_nontax$stat_r0
)

jo_cv <- c(
  jo_cit$cv_r0,
  jo_pit$cv_r0,
  jo_exc$cv_r0,
  jo_vat$cv_r0,
  jo_trade$cv_r0,
  jo_other$cv_r0,
  jo_nontax$cv_r0
)

summary_table <- data.frame(
  Tax             = tax_labels,
  Base_var        = base_vars_tbl,
  EG_pval         = round(eg_pvals, 3),
  EG_cointegrated = ifelse(eg_pvals < 0.10, "Yes", "No"),
  Jo_stat_r0      = round(jo_stat, 2),
  Jo_cv_r0        = round(jo_cv,   2),
  Jo_cointegrated = ifelse(jo_stat > jo_cv, "Yes", "No"),
  stringsAsFactors = FALSE
)

summary_table$Conclusion <- ifelse(
  summary_table$EG_cointegrated == "Yes" & summary_table$Jo_cointegrated == "Yes",
  "Cointegrated",
  ifelse(
    summary_table$EG_cointegrated == "Yes" | summary_table$Jo_cointegrated == "Yes",
    "Mixed evidence",
    "No cointegration"
  )
)

print(summary_table)

message("01_TestCointegration.R complete.")
