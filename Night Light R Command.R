# Python 고정
Sys.setenv(
  RETICULATE_PYTHON = "C:/WBG/Python313/python.exe",
  HOME = "C:/Users/wb645268"
)

library(reticulate)
use_python("C:/WBG/Python313/python.exe", required = TRUE)

library(rgee)
ee_Initialize(
  user = "wb645268",
  project = "ee-kfarkwjs1234-gee",
  drive = FALSE,
  gcs = FALSE,
  credentials = "persistent"
)
viirs <- ee$ImageCollection("NOAA/VIIRS/DNB/MONTHLY_V1/VCMCFG")
viirs$size()$getInfo()


Sys.setenv(
  RETICULATE_PYTHON = "C:/WBG/Python313/python.exe",
  HOME = "C:/Users/wb645268"
)

library(reticulate)
use_python("C:/WBG/Python313/python.exe", required = TRUE)

library(rgee)
ee_Initialize(
  user = "wb645268",
  project = "ee-kfarkwjs1234-gee",
  drive = FALSE,
  gcs = FALSE,
  credentials = "persistent"
)

install.packages(c("geodata", "sf", "dplyr", "lubridate", "readr"))
library(geodata); library(sf); library(dplyr); library(lubridate); library(readr)

# GADM country boundary (Cyprus)
cyp <- geodata::gadm(country = "CYP", level = 0, path = tempdir())
cyp_sf <- st_as_sf(cyp) |> st_make_valid() |> st_transform(4326)

viirs <- ee$ImageCollection("NOAA/VIIRS/DNB/MONTHLY_V1/VCMCFG")$select("avg_rad")$
  filterDate("2012-01-01", Sys.Date() %>% as.character())

roi_ee <- sf_as_ee(cyp_sf)

extract_monthly_mean <- function(img) {
  date <- ee$Date(img$get("system:time_start"))$format("YYYY-MM-dd")
  stat <- img$reduceRegion(
    reducer = ee$Reducer$mean(),
    geometry = roi_ee$geometry(),
    scale = 500,
    maxPixels = 1e13
  )
  ee$Feature(NULL, ee$Dictionary(list(
    date = date,
    mean_avg_rad = stat$get("avg_rad")
  )))
}

fc <- ee$FeatureCollection(viirs$map(extract_monthly_mean))
df <- ee_as_sf(fc) |>
  st_drop_geometry() |>
  mutate(date = as.Date(date)) |>
  arrange(date)

readr::write_csv(df, "cyprus_nightlights_monthly_2012_present.csv")


library(geodata)
library(sf)
library(dplyr)

# Cyprus 국가 경계 다운로드 (GADM level 0)
cyp <- geodata::gadm(country = "CYP", level = 0, path = tempdir())

# sf 객체로 변환
cyp_sf <- st_as_sf(cyp) |>
  st_make_valid() |>
  st_transform(4326)

# 확인
print(cyp_sf)

install.packages("geojsonio")

library(geojsonio)

roi_ee <- sf_as_ee(cyp_sf)

library(lubridate)
library(dplyr)

viirs <- ee$ImageCollection("NOAA/VIIRS/DNB/MONTHLY_V1/VCMCFG")$
  select("avg_rad")$
  filterDate("2012-01-01", Sys.Date() %>% as.character())

extract_monthly_mean <- function(img) {
  date <- ee$Date(img$get("system:time_start"))$format("YYYY-MM-dd")
  
  stat <- img$reduceRegion(
    reducer = ee$Reducer$mean(),
    geometry = roi_ee$geometry(),
    scale = 500,        # VIIRS 권장 해상도
    maxPixels = 1e13
  )
  
  ee$Feature(
    NULL,
    ee$Dictionary(list(
      date = date,
      mean_avg_rad = stat$get("avg_rad")
    ))
  )
}

dir.create("C:/Users/wb645268/.config/earthengine", recursive = TRUE, showWarnings = FALSE)

file.create("C:/Users/wb645268/.config/earthengine/rgee_sessioninfo.txt")


df <- ee_as_sf(fc) |>
  sf::st_drop_geometry() |>
  dplyr::mutate(date = as.Date(date)) |>
  dplyr::arrange(date)


library(dplyr)
library(purrr)
library(tibble)
library(lubridate)

# FeatureCollection을 리스트로 가져오기 (163개면 OK)
info <- fc$getInfo()

df <- purrr::map_dfr(info$features, function(f) {
  props <- f$properties
  tibble(
    date = as.Date(props$date),
    mean_avg_rad = as.numeric(props$mean_avg_rad)
  )
}) %>%
  arrange(date)

head(df)
tail(df)


readr::write_csv(df, "cyprus_south_nightlights_monthly_2012_present.csv")

plot(df$date, df$mean_avg_rad, type = "l",
     xlab = "Date", ylab = "Mean VIIRS avg_rad",
     main = "Republic of Cyprus – Monthly Night Lights (VIIRS)")

nrow(df)


png("cyprus_south_nightlights_monthly.png", width = 1200, height = 600)
plot(df$date, df$mean_avg_rad, type = "l",
     xlab = "Date", ylab = "Mean VIIRS avg_rad",
     main = "Republic of Cyprus – Monthly Night Lights (VIIRS VCMCFG)")
dev.off()


png("cyprus_south_nightlights_monthly.png", width = 1400, height = 700)

plot(
  df$date,
  df$mean_avg_rad,
  type = "l",
  col = "#1F78B4",        # 파란색 (공식 보고서용 무난)
  lwd = 2.8,              # 선 굵기
  xlab = "Date",
  ylab = "Mean VIIRS avg_rad",
  main = "Republic of Cyprus – Monthly Night Lights (VIIRS)",
  cex.lab = 1.3,          # 축 라벨 글자 크기
  cex.main = 1.5,         # 제목 글자 크기
  font.lab = 2,           # 축 라벨 bold
  font.main = 2,          # 제목 bold
  cex.axis = 1.2          # 축 눈금 글자 크기
)

dev.off()



plot(
  df$date,
  df$mean_avg_rad,
  type = "l",
  col = "#1F78B4",
  lwd = 2.8,
  xlab = "Date",
  ylab = "Mean VIIRS avg_rad",
  main = "Republic of Cyprus – Monthly Night Lights (VIIRS)",
  cex.lab = 1.3,
  cex.main = 1.5,
  font.lab = 2,
  font.main = 2,
  cex.axis = 1.2
)




library(dplyr)
library(lubridate)

nl_q <- df %>%
  mutate(q = paste0(year(date), " Q", quarter(date))) %>%
  group_by(q) %>%
  summarise(nl_mean = mean(mean_avg_rad, na.rm = TRUE), .groups = "drop")



install.packages("eurostat")
library(eurostat)

# 분기 GDP 데이터셋 (Quarterly national accounts)
gdp_raw <- get_eurostat("namq_10_gdp", time_format = "raw")

sort(unique(gdp_cy$na_item))[1:20]
sort(unique(gdp_cy$s_adj))
sort(unique(gdp_cy$unit))[1:30]


library(eurostat)
library(dplyr)

gdp_raw <- get_eurostat("namq_10_gdp", time_format = "raw")

gdp_cy <- gdp_raw %>%
  filter(geo == "CY")

head(gdp_cy)

sort(unique(gdp_cy$na_item))
sort(unique(gdp_cy$s_adj))
sort(unique(gdp_cy$unit))


library(dplyr)

gdp_q <- gdp_cy %>%
  filter(
    freq == "Q",
    na_item == "B1GQ",
    s_adj == "SCA",
    unit %in% c("CLV10_MEUR", "CLV05_MEUR", "CLV20_MEUR")
  ) %>%
  arrange(TIME_PERIOD) %>%
  group_by(TIME_PERIOD) %>%
  # 혹시 여러 unit이 잡히면 우선순위로 하나만 선택
  slice_head(n = 1) %>%
  ungroup() %>%
  transmute(
    q = TIME_PERIOD,
    gdp = values
  )


head(gdp_q)
tail(gdp_q)


library(lubridate)

nl_q <- df %>%
  mutate(
    q = paste0(year(date), "-Q", quarter(date))
  ) %>%
  group_by(q) %>%
  summarise(nl_mean = mean(mean_avg_rad, na.rm = TRUE), .groups = "drop")

panel <- nl_q %>%
  inner_join(gdp_q, by = "q") %>%
  arrange(q)

head(panel)


panel2 <- panel %>%
  mutate(
    nl_z = as.numeric(scale(nl_mean)),
    gdp_z = as.numeric(scale(gdp))
  )

plot(panel2$gdp_z, type="l",
     xlab="Quarter (index)", ylab="Z-score",
     main="Republic of Cyprus: GDP vs Night Lights (standardized)")
lines(panel2$nl_z, type="l")
legend("topleft", legend=c("GDP (z)", "Night lights (z)"), lty=1, bty="n")

cor(panel$nl_mean, panel$gdp, use="complete.obs")

panel_growth <- panel %>%
  arrange(q) %>%
  mutate(
    nl_yoy  = (nl_mean / dplyr::lag(nl_mean, 4) - 1) * 100,
    gdp_yoy = (gdp / dplyr::lag(gdp, 4) - 1) * 100
  )

cor(panel_growth$nl_yoy, panel_growth$gdp_yoy, use="complete.obs")




png("cyprus_gdp_vs_nightlights_standardized.png", width = 1400, height = 700)

plot(
  panel2$gdp_z,
  type = "l",
  lty = 2,                 # GDP: 점선
  lwd = 2.8,
  col = "#1F78B4",         # GDP: 파란색
  xlab = "Quarter (index)",
  ylab = "Z-score",
  main = "Republic of Cyprus: GDP vs Night Lights (standardized)",
  cex.lab = 1.3,
  cex.main = 1.5,
  font.lab = 2,
  font.main = 2,
  cex.axis = 1.2
)

lines(
  panel2$nl_z,
  type = "l",
  lwd = 2.8,
  col = "#E31A1C"          # Night lights: 빨간색
)

legend(
  "topleft",
  legend = c("GDP (z)", "Night lights (z)"),
  col = c("#1F78B4", "#E31A1C"),
  lty = c(2, 1),           # GDP 점선, NL 실선
  lwd = 2.8,
  bty = "n",
  cex = 1.2,
  text.font = 2
)

dev.off()


plot(
  panel2$gdp_z,
  type = "l",
  lty = 2,                 # GDP: 점선
  lwd = 2.8,
  col = "#1F78B4",         # GDP: 파란색
  xlab = "Quarter (index)",
  ylab = "Z-score",
  main = "Republic of Cyprus: GDP vs Night Lights (standardized)",
  cex.lab = 1.3,
  cex.main = 1.5,
  font.lab = 2,
  font.main = 2,
  cex.axis = 1.2
)

lines(
  panel2$nl_z,
  type = "l",
  lwd = 2.8,
  col = "#E31A1C"          # Night lights: 빨간색
)

legend(
  "topleft",
  legend = c("GDP (z)", "Night lights (z)"),
  col = c("#1F78B4", "#E31A1C"),
  lty = c(2, 1),           # GDP 점선, NL 실선
  lwd = 2.8,
  bty = "n",
  cex = 1.2,
  text.font = 2
)




library(geodata)
library(sf)
library(dplyr)

# Cyprus 행정구역 (level 1)
cyp1 <- geodata::gadm(country = "CYP", level = 1, path = tempdir())
cyp1_sf <- st_as_sf(cyp1) |>
  st_make_valid() |>
  st_transform(4326)

# 북부(TRNC)로 근사할 행정구역 선택
trnc_names <- c(
  "Kyrenia",
  "Famagusta",
  "Nicosia",
  "Morphou",
  "Trikomo"
)

trnc_sf <- cyp1_sf |>
  filter(NAME_1 %in% trnc_names) |>
  summarise(geometry = st_union(geometry)) |>
  st_make_valid()

plot(st_geometry(trnc_sf), col = "grey", main = "TRNC (approx.)")

library(dplyr)
library(sf)

trnc_sf2 <- trnc_sf %>%
  dplyr::select(geometry) %>%      # ✅ geometry만 남김
  st_make_valid() %>%
  st_transform(4326)


roi_trnc_ee <- sf_as_ee(trnc_sf)

extract_monthly_mean_trnc <- function(img) {
  date <- ee$Date(img$get("system:time_start"))$format("YYYY-MM-dd")
  
  stat <- img$reduceRegion(
    reducer = ee$Reducer$mean(),
    geometry = roi_trnc_ee$geometry(),
    scale = 500,
    maxPixels = 1e13
  )
  
  ee$Feature(
    NULL,
    ee$Dictionary(list(
      date = date,
      mean_avg_rad = stat$get("avg_rad")
    ))
  )
}

fc_trnc <- ee$FeatureCollection(viirs$map(extract_monthly_mean_trnc))


info_trnc <- fc_trnc$getInfo()

df_trnc <- purrr::map_dfr(info_trnc$features, function(f) {
  props <- f$properties
  tibble(
    date = as.Date(props$date),
    mean_avg_rad = as.numeric(props$mean_avg_rad)
  )
}) |>
  arrange(date)

nrow(df_trnc)   # 163이면 남키프로스와 동일 기간
head(df_trnc)


plot(df$date, df$mean_avg_rad, type="l",
     xlab="Date", ylab="Mean VIIRS avg_rad",
     main="Cyprus: South vs TRNC – Monthly Night Lights")
lines(df_trnc$date, df_trnc$mean_avg_rad, type="l")
legend("topleft", legend=c("South Cyprus", "TRNC"),
       lty=1, bty="n")

plot(
  df$date,
  df$mean_avg_rad,
  type = "l",
  col = "#1F78B4",          # South Cyprus: 파란색
  lwd = 2.5,                # 선 굵기
  xlab = "Date",
  ylab = "Mean VIIRS avg_rad",
  main = "Cyprus: South vs TRNC – Monthly Night Lights",
  cex.lab = 1.2,            # 축 라벨 글자 크기
  cex.main = 1.3,           # 제목 글자 크기
  font.lab = 2,             # 축 라벨 bold
  font.main = 2             # 제목 bold
)

lines(
  df_trnc$date,
  df_trnc$mean_avg_rad,
  col = "#E31A1C",           # TRNC: 빨간색
  lwd = 2.5
)

legend(
  "topleft",
  legend = c("South Cyprus", "TRNC"),
  col = c("#1F78B4", "#E31A1C"),
  lty = 1,
  lwd = 2.5,
  bty = "n",
  cex = 1.1,
  text.font = 2             # legend 글자 bold
)

png("cyprus_south_trnc_nightlights_monthly.png", width = 1400, height = 700)
# ⬇️ 위 plot 코드 그대로 복붙
dev.off()





library(dplyr)
library(lubridate)

south_q <- df %>%
  mutate(
    q = paste0(year(date), "-Q", quarter(date))
  ) %>%
  group_by(q) %>%
  summarise(
    nl_south = mean(mean_avg_rad, na.rm = TRUE),
    .groups = "drop"
  )
head(south_q)

trnc_q <- df_trnc %>%
  mutate(
    q = paste0(year(date), "-Q", quarter(date))
  ) %>%
  group_by(q) %>%
  summarise(
    nl_trnc = mean(mean_avg_rad, na.rm = TRUE),
    .groups = "drop"
  )

head(trnc_q)

cmp_q <- dplyr::inner_join(south_q, trnc_q, by = "q")

cmp_z <- cmp_q %>%
  arrange(q) %>%
  mutate(
    south_z = as.numeric(scale(nl_south)),
    trnc_z  = as.numeric(scale(nl_trnc))
  )

head(cmp_z)
nrow(cmp_z)


plot(
  cmp_z$south_z,
  type = "l",
  lty  = 2,                # South: 점선
  lwd  = 2.8,
  col  = "#1F78B4",
  xlab = "Quarter (index)",
  ylab = "Z-score",
  main = "Cyprus: South vs TRNC – Night Lights (standardized)",
  cex.lab  = 1.3,
  cex.main = 1.5,
  font.lab = 2,
  font.main = 2,
  cex.axis = 1.2
)

lines(
  cmp_z$trnc_z,
  lwd = 2.8,
  col = "#E31A1C"
)

legend(
  "topleft",
  legend = c("South Cyprus", "TRNC"),
  col = c("#1F78B4", "#E31A1C"),
  lty = c(2, 1),
  lwd = 2.8,
  bty = "n",
  cex = 1.2,
  text.font = 2
)




# 1. 분기 기준으로 정렬된 데이터가 있다고 가정
# south_q: q, nl_south
# trnc_q : q, nl_trnc

cmp_q <- dplyr::inner_join(south_q, trnc_q, by = "q")

cmp_z <- cmp_q %>%
  dplyr::mutate(
    south_z = as.numeric(scale(nl_south)),
    trnc_z  = as.numeric(scale(nl_trnc))
  )

# 2. Plot (바로 화면 출력)
plot(
  cmp_z$south_z,
  type = "l",
  lty  = 2,                # South: 점선
  lwd  = 2.8,
  col  = "#1F78B4",        # South: 파란색
  xlab = "Quarter (index)",
  ylab = "Z-score",
  main = "Cyprus: South vs TRNC – Night Lights (standardized)",
  cex.lab  = 1.3,
  cex.main = 1.5,
  font.lab = 2,
  font.main = 2,
  cex.axis = 1.2
)

lines(
  cmp_z$trnc_z,
  lwd = 2.8,
  col = "#E31A1C"          # TRNC: 빨간색
)

legend(
  "topleft",
  legend = c("South Cyprus", "TRNC"),
  col = c("#1F78B4", "#E31A1C"),
  lty = c(2, 1),           # South 점선, TRNC 실선
  lwd = 2.8,
  bty = "n",
  cex = 1.2,
  text.font = 2
)


names(df)
head(df)

ls()
