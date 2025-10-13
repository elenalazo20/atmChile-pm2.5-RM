# ------------------------------------------------------------------------------
# R/07_map_stations.R
# Propósito: mapa de estaciones RM (sf) coloreadas por media anual 2024
# Salida: figs/map_estaciones_rm_2024.png
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(here); here::i_am("R/07_map_stations.R")
  library(tidyverse)
  library(lubridate)
  library(cli)
})

# sf puede no estar instalado en algunos equipos
if (!requireNamespace("sf", quietly = TRUE)) install.packages("sf")
library(sf)

# --- 1) Cargar datos diarios (QC si existe) -----------------------------------
path_qc  <- here::here("data_processed","pm25_rm_daily_qc.csv")
path_all <- here::here("data_processed","pm25_rm_daily.csv")
if (file.exists(path_qc)) {
  pm_daily <- readr::read_csv(path_qc, show_col_types = FALSE)
} else if (file.exists(path_all)) {
  pm_daily <- readr::read_csv(path_all, show_col_types = FALSE)
} else {
  stop("No encuentro data_processed/pm25_rm_daily_qc.csv ni pm25_rm_daily.csv. Corre R/03_clean_transform.R primero.")
}

pm_daily <- pm_daily %>%
  mutate(
    fecha = as.Date(fecha),
    pm25  = suppressWarnings(as.numeric(pm25))
  )

# --- 2) Cargar diccionario con coords y nombres -------------------------------
dicc_path <- here::here("output","diccionario_estaciones_RM.csv")
if (!file.exists(dicc_path)) {
  stop("No encuentro output/diccionario_estaciones_RM.csv. Corre R/00_inspect_atmchile.R primero.")
}

dicc <- readr::read_csv(dicc_path, show_col_types = FALSE)

# Normalizar nombres esperados
name_map <- c("site","estacion_nombre","longitude","latitude")
tiene_cols <- all(name_map %in% names(dicc))
if (!tiene_cols) {
  # intenta reconocer variantes Longitud/Latitud
  if (all(c("Longitud","Latitud","Ciudad","Estacion") %in% names(dicc))) {
    dicc <- dicc %>%
      transmute(
        site = Ciudad,
        estacion_nombre = Estacion,
        longitude = Longitud,
        latitude  = Latitud
      )
  } else {
    stop("El diccionario no tiene columnas esperadas (site, estacion_nombre, longitude, latitude). Revisa output/diccionario_estaciones_RM.csv")
  }
}

dicc <- dicc %>%
  distinct(site, estacion_nombre, longitude, latitude) %>%
  mutate(
    longitude = suppressWarnings(as.numeric(longitude)),
    latitude  = suppressWarnings(as.numeric(latitude))
  )

# --- 3) Media anual 2024 por estación ----------------------------------------
pm_2024 <- pm_daily %>%
  filter(lubridate::year(fecha) == 2024) %>%
  group_by(site) %>%
  summarise(pm25_2024 = mean(pm25, na.rm = TRUE), .groups = "drop")

if (nrow(pm_2024) == 0) {
  stop("No hay datos para 2024 en pm_daily. Cambia el año o revisa el rango temporal.")
}

# --- 4) Unir coords y pasar a sf ---------------------------------------------
map_dt <- pm_2024 %>%
  left_join(dicc, by = "site") %>%
  filter(!is.na(longitude), !is.na(latitude))

if (nrow(map_dt) == 0) {
  stop("Tras unir, todas las coords son NA. Revisa que 'longitude' ~ -70.x y 'latitude' ~ -33.x en el diccionario.")
}

st_sf <- sf::st_as_sf(map_dt, coords = c("longitude","latitude"), crs = 4326)

# --- 5) Plot ------------------------------------------------------------------
p_map <- ggplot() +
  geom_sf(data = st_sf, aes(color = pm25_2024), size = 3) +
  scale_color_viridis_c(option = "C") +
  labs(
    title = "PM2.5 anual 2024 – Estaciones RM",
    subtitle = "Media de PM2.5 por estación (promedio diario 2024)",
    color = "PM2.5 (µg/m³)"
  ) +
  theme_minimal()

dir.create(here::here("figs"), showWarnings = FALSE)
fout <- here::here("figs","map_estaciones_rm_2024.png")
ggsave(fout, p_map, width = 8, height = 6, dpi = 150)
cli::cli_alert_success("Guardado: {.path {fout}}")

cli::cli_h1("Listo (R07)")




