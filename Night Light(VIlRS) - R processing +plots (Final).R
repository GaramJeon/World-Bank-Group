# ============================================================
# Cyprus Night Lights (VIIRS) — R processing + plots (FINAL)
# Uses objects already in your environment:
# df, df_trnc, south_q, trnc_q, cmp_q, panel2, gdp_q, panel
# ============================================================

library(dplyr)
library(lubridate)
library(readr)

# -----------------------------
# 0) Ensure dates are Date class
# -----------------------------
df <- df %>% mutate(date = as.Date(date)) %>% arrange(date)
df_trnc <- df_trnc %>% mutate(date = as.Date(date)) %>% arrange(date)

# -----------------------------
# 1) Export underlying monthly data (optional but useful)
# -----------------------------
write_csv(df,      "cyprus_south_nightlights_monthly_2012_present.csv")
write_csv(df_trnc, "cyprus_trnc_nightlights_monthly_2012_present.csv")

# ============================================================
# FIGURE 1 — Republic of Cyprus (South) Monthly Night Lights
# ============================================================
png("fig1_cyprus_south_monthly_nightlights.png", width = 1400, height = 700)

plot(df$date, df$mean_avg_rad,
     type = "l",
     col  = "steelblue",
     lwd  = 2.8,
     xlab = "Date",
     ylab = "Mean VIIRS avg_rad",
     main = "Republic of Cyprus – Monthly Night Lights (VIIRS)",
     cex.main = 1.6, font.main = 2,
     cex.lab  = 1.3, font.lab  = 2,
     cex.axis = 1.2)

dev.off()

# Show on screen too
plot(df$date, df$mean_avg_rad,
     type = "l",
     col  = "steelblue",
     lwd  = 2.8,
     xlab = "Date",
     ylab = "Mean VIIRS avg_rad",
     main = "Republic of Cyprus – Monthly Night Lights (VIIRS)",
     cex.main = 1.6, font.main = 2,
     cex.lab  = 1.3, font.lab  = 2,
     cex.axis = 1.2)

# ============================================================
# FIGURE 2 — South vs TRNC Monthly Night Lights
# ============================================================
png("fig2_cyprus_south_vs_trnc_monthly_nightlights.png", width = 1400, height = 700)

plot(df$date, df$mean_avg_rad,
     type = "l",
     col  = "steelblue",
     lwd  = 2.8,
     xlab = "Date",
     ylab = "Mean VIIRS avg_rad",
     main = "Cyprus: South vs TRNC – Monthly Night Lights",
     cex.main = 1.6, font.main = 2,
     cex.lab  = 1.3, font.lab  = 2,
     cex.axis = 1.2)

lines(df_trnc$date, df_trnc$mean_avg_rad,
      col = "red",
      lwd = 2.8)

legend("topleft",
       legend = c("South Cyprus", "TRNC"),
       col = c("steelblue", "red"),
       lwd = 2.8,
       bty = "n",
       cex = 1.2,
       text.font = 2)

dev.off()

# Show on screen too
plot(df$date, df$mean_avg_rad,
     type = "l",
     col  = "steelblue",
     lwd  = 2.8,
     xlab = "Date",
     ylab = "Mean VIIRS avg_rad",
     main = "Cyprus: South vs TRNC – Monthly Night Lights",
     cex.main = 1.6, font.main = 2,
     cex.lab  = 1.3, font.lab  = 2,
     cex.axis = 1.2)

lines(df_trnc$date, df_trnc$mean_avg_rad,
      col = "red",
      lwd = 2.8)

legend("topleft",
       legend = c("South Cyprus", "TRNC"),
       col = c("steelblue", "red"),
       lwd = 2.8,
       bty = "n",
       cex = 1.2,
       text.font = 2)

# ============================================================
# FIGURE 3 — South vs TRNC Night Lights (standardized, quarterly)
# Uses your existing cmp_q
# ============================================================
cmp_q_plot <- cmp_q %>%
  arrange(q) %>%
  mutate(
    south_z = as.numeric(scale(nl_south)),
    trnc_z  = as.numeric(scale(nl_trnc))
  )

write_csv(cmp_q_plot, "cyprus_nightlights_quarterly_south_trnc.csv")

png("fig3_cyprus_south_vs_trnc_quarterly_standardized.png", width = 1400, height = 700)

plot(cmp_q_plot$south_z,
     type = "l",
     col  = "steelblue",
     lwd  = 2.8,
     lty  = 2,  # South dashed
     xlab = "Quarter (index)",
     ylab = "Z-score",
     main = "Cyprus: South vs TRNC – Night Lights (standardized)",
     cex.main = 1.6, font.main = 2,
     cex.lab  = 1.3, font.lab  = 2,
     cex.axis = 1.2)

lines(cmp_q_plot$trnc_z,
      col = "red",
      lwd = 2.8,
      lty = 1)

legend("topleft",
       legend = c("South Cyprus", "TRNC"),
       col = c("steelblue", "red"),
       lwd = 2.8,
       lty = c(2, 1),
       bty = "n",
       cex = 1.2,
       text.font = 2)

dev.off()

# Show on screen too
plot(cmp_q_plot$south_z,
     type = "l",
     col  = "steelblue",
     lwd  = 2.8,
     lty  = 2,
     xlab = "Quarter (index)",
     ylab = "Z-score",
     main = "Cyprus: South vs TRNC – Night Lights (standardized)",
     cex.main = 1.6, font.main = 2,
     cex.lab  = 1.3, font.lab  = 2,
     cex.axis = 1.2)

lines(cmp_q_plot$trnc_z,
      col = "red",
      lwd = 2.8,
      lty = 1)

legend("topleft",
       legend = c("South Cyprus", "TRNC"),
       col = c("steelblue", "red"),
       lwd = 2.8,
       lty = c(2, 1),
       bty = "n",
       cex = 1.2,
       text.font = 2)

# ============================================================
# FIGURE 4 — Republic of Cyprus: GDP vs Night Lights (standardized)
# Uses your existing panel2 (already built)
# ============================================================
# Export underlying comparison data too
write_csv(panel2, "cyprus_panel_quarterly_nl_gdp_standardized.csv")

png("fig4_cyprus_gdp_vs_nightlights_standardized.png", width = 1400, height = 700)

plot(panel2$gdp_z,
     type = "l",
     col  = "steelblue",
     lwd  = 2.8,
     lty  = 2,  # GDP dashed
     xlab = "Quarter (index)",
     ylab = "Z-score",
     main = "Republic of Cyprus: GDP vs Night Lights (standardized)",
     cex.main = 1.6, font.main = 2,
     cex.lab  = 1.3, font.lab  = 2,
     cex.axis = 1.2)

lines(panel2$nl_z,
      col = "red",
      lwd = 2.8,
      lty = 1)

legend("topleft",
       legend = c("GDP (z)", "Night lights (z)"),
       col = c("steelblue", "red"),
       lwd = 2.8,
       lty = c(2, 1),
       bty = "n",
       cex = 1.2,
       text.font = 2)

dev.off()

# Show on screen too
plot(panel2$gdp_z,
     type = "l",
     col  = "steelblue",
     lwd  = 2.8,
     lty  = 2,
     xlab = "Quarter (index)",
     ylab = "Z-score",
     main = "Republic of Cyprus: GDP vs Night Lights (standardized)",
     cex.main = 1.6, font.main = 2,
     cex.lab  = 1.3, font.lab  = 2,
     cex.axis = 1.2)

lines(panel2$nl_z,
      col = "red",
      lwd = 2.8,
      lty = 1)

legend("topleft",
       legend = c("GDP (z)", "Night lights (z)"),
       col = c("steelblue", "red"),
       lwd = 2.8,
       lty = c(2, 1),
       bty = "n",
       cex = 1.2,
       text.font = 2)

# ============================================================
# Optional: print correlations you computed earlier
# ============================================================
if (exists("panel")) {
  cat("\nCorrelation (levels): ",
      cor(panel$nl_mean, panel$gdp, use = "complete.obs"), "\n")
}
if (exists("panel_growth")) {
  cat("Correlation (YoY):    ",
      cor(panel_growth$nl_yoy, panel_growth$gdp_yoy, use = "complete.obs"), "\n\n")
}

message("DONE: Saved 4 png files + exported CSVs in working directory.")

library(dplyr)
library(lubridate)

check_month_missing <- function(dat, value_col = "mean_avg_rad") {
  dat %>%
    mutate(
      date = as.Date(date),
      yr   = year(date),
      mo   = month(date)
    ) %>%
    group_by(mo) %>%
    summarise(
      n = n(),
      n_missing = sum(is.na(.data[[value_col]])),
      share_missing = n_missing / n,
      .groups = "drop"
    ) %>%
    arrange(mo)
}

miss_south <- check_month_missing(df)
miss_trnc  <- check_month_missing(df_trnc)

miss_south
miss_trnc


str(df$date)
str(df_trnc$date)

names(df)
head(df)