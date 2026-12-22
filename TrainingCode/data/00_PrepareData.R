#========================================================
# 00_PrepareData.R
# NOTE: Run via master.R — packages and root path are
#       defined there and inherited by this script.
#========================================================


#========================================================
# 1. LOAD DATA
#========================================================

# Read file with first row as data
df <- read_excel(file.path(data_path, "VNMRevenueData.xlsx"), col_names = FALSE)

# Use first row as variable names
names(df) <- as.character(df[1, ])

# Remove first row from data
df <- df[-1, ]

# Clean names into valid R variable names
df <- clean_names(df)

df <- df %>%
  mutate(across(
    everything(),
    ~ as.numeric(as.character(.))
  ))


#========================================================
# 2. CREATE MACRO BASES
#========================================================

df <- df %>%
  mutate(
    
    #----------------------------
    # Corporate tax base
    # Proxy for gross operating surplus
    #----------------------------
    gross_operating_surplus =
      gross_domestic_product_at_market_price_value_million_lcu *
      (1 - labor_share_of_income_lcu_percent_of_gdp),
    
    #----------------------------
    # Labor income base for PIT
    #----------------------------
    labor_income =
      gross_domestic_product_at_market_price_value_million_lcu *
      labor_share_of_income_lcu_percent_of_gdp,
    
    #----------------------------
    # Trade aggregate
    #----------------------------
    trade_total =
      gnfs_exports_value_million_lcu +
      gnfs_imports_value_million_lcu
  )


#========================================================
# 3. CREATE LOG VARIABLES
#========================================================

df <- df %>%
  mutate(
    
    #----------------------------
    # Tax revenues
    #----------------------------
    lcit    = log(corporate_income_tax),
    lpit    = log(personal_income_tax),
    lexc    = log(excise_tax),
    lvat    = log(value_added_tax),
    ltrade_tax  = log(taxes_on_international_trade),
    lother  = log(other_taxes),
    lnontax = log(nontax_revenue),
    
    #----------------------------
    # Macro bases
    #----------------------------
    lgos     = log(gross_operating_surplus),
    llabor   = log(labor_income),
    lcons    = log(private_consumption_value_million_lcu),
    limports = log(gnfs_imports_value_million_lcu),
    lexports = log(gnfs_exports_value_million_lcu),
    ltrade   = log(trade_total),
    lgdp     = log(gross_domestic_product_at_market_price_value_million_lcu)
  )


#========================================================
# 4. CONVERT TO TIME SERIES
#========================================================

# Create annual time-series object
df_ts <- ts(
  dplyr::select(df, -year),
  start    = min(df$year, na.rm = TRUE),
  frequency = 1
)


#========================================================
# 5. SAVE CLEANED DATA
#========================================================

saveRDS(df,    file.path(data_path, "vnm_revenue_processed.rds"))
saveRDS(df_ts, file.path(data_path, "vnm_revenue_ts.rds"))

message("00_PrepareData.R complete — df and df_ts saved to data folder.")
