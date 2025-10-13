# ------------------------------------------------------------------------------
# R/04_analysis_plots.R
# Propósito: gráficos descriptivos a partir de pm25 diario (limpio).
# Salidas: figs/pm25_serie_rm.{png,pdf}, figs/pm25_facetas.{png,pdf},
#          figs/pm25_heatmap_facets.{png,pdf}
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(here); here::i_am("R/04_analysis_plots.R")
  library(tidyverse)
  library(lubridate)
  library(cli)
})

# Crear carpeta de figuras
dir.create(here::here("figs"), showWarnings = FALSE)

# Cargar datos diarios (usar QC si existe; si no, el completo)
path_qc  <- here::here("data_processed","pm25_rm_daily_qc.csv")
path_all <- here::here("data_processed","pm25_rm_daily.csv")
if (file.exists(path_qc)) {
  cli::cli_inform("Cargando {path_qc}")
  pm_daily <- readr::read_csv(path_qc, show_col_types = FALSE)
} else {
  cli::cli_warn("{path_qc} no existe; usando {path_all}")
  pm_daily <- readr::read_csv(path_all, show_col_types = FALSE)
}

# Asegurar tipos
pm_daily <- pm_daily %>%
  mutate(
    fecha = as.Date(fecha),
    pm25  = as.numeric(pm25)
  )

# Diccionario para nombres bonitos y orden por longitud (oeste→este)
dicc_path <- here::here("output","diccionario_estaciones_RM.csv")
if (file.exists(dicc_path)) {
  dicc <- readr::read_csv(dicc_path, show_col_types = FALSE) %>%
    distinct(site, estacion_nombre, longitude)
  pm_daily <- pm_daily %>% left_join(select(dicc, site, estacion_nombre), by = "site")
  
  # ordenar facetas por longitud (más negativa = más al oeste)
  ord_lvls <- dicc %>%
    distinct(estacion_nombre, longitude) %>%
    arrange(longitude) %>%
    pull(estacion_nombre) %>% unique()
  pm_daily <- pm_daily %>%
    mutate(estacion_nombre = factor(estacion_nombre, levels = ord_lvls))
} else {
  pm_daily <- pm_daily %>% mutate(estacion_nombre = factor(site))
}

# ── 1) Serie diaria promedio RM ───────────────────────────────────────────────
rm_daily <- pm_daily %>%
  group_by(fecha) %>%
  summarise(pm25_rm = mean(pm25, na.rm = TRUE), .groups = "drop")

p_rm <- ggplot(rm_daily, aes(fecha, pm25_rm)) +
  geom_line() +
  geom_hline(yintercept = 25, linetype = 2) +
  labs(
    title = "PM2.5 diario – Promedio Región Metropolitana",
    subtitle = "Línea punteada: 25 µg/m³ (umbral de referencia)",
    x = NULL, y = "PM2.5 (µg/m³)"
  ) +
  theme_minimal()

f1_png <- here::here("figs","pm25_serie_rm.png")
f1_pdf <- here::here("figs","pm25_serie_rm.pdf")
ggsave(f1_png, p_rm, width = 10, height = 5, dpi = 150)
ggsave(f1_pdf, p_rm, width = 10, height = 5)
cli::cli_alert_success("Guardado: {.path {f1_png}} y {.path {f1_pdf}}")

# ── 2) Series por estación (facetas) ─────────────────────────────────────────
p_fac <- ggplot(pm_daily, aes(fecha, pm25)) +
  geom_line() +
  geom_hline(yintercept = 25, linetype = 2) +
  facet_wrap(~ estacion_nombre, ncol = 4, scales = "free_y") +
  labs(
    title = "PM2.5 diario por estación (RM)",
    subtitle = "Facetas por estación; línea punteada 25 µg/m³",
    x = NULL, y = "PM2.5 (µg/m³)"
  ) +
  theme_minimal() +
  theme(strip.text = element_text(size = 9))

f2_png <- here::here("figs","pm25_facetas.png")
f2_pdf <- here::here("figs","pm25_facetas.pdf")
ggsave(f2_png, p_fac, width = 12, height = 8, dpi = 150)
ggsave(f2_pdf, p_fac, width = 12, height = 8)
cli::cli_alert_success("Guardado: {.path {f2_png}} y {.path {f2_pdf}}")

# ── 3) Heatmap estacional (día-del-año × año) por estación ───────────────────
pm_heat <- pm_daily %>%
  mutate(
    anio = year(fecha),
    doy  = yday(fecha)
  ) %>%
  filter(!is.na(pm25))   # evita "manchas" por NA

p_heat <- ggplot(pm_heat, aes(doy, factor(anio), fill = pmin(pm25, 100))) +
  geom_tile() +
  facet_wrap(~ estacion_nombre, ncol = 4) +
  scale_x_continuous(breaks = c(1, 91, 182, 274, 365),
                     labels = c("Ene", "Abr", "Jul", "Oct", "Dic")) +
  labs(
    title = "Heatmap PM2.5 diario (doy × año) – RM",
    x = "Día del año", y = "Año", fill = "PM2.5 (cap 100)"
  ) +
  theme_minimal() +
  theme(strip.text = element_text(size = 9))

f3_png <- here::here("figs","pm25_heatmap_facets.png")
f3_pdf <- here::here("figs","pm25_heatmap_facets.pdf")
ggsave(f3_png, p_heat, width = 12, height = 8, dpi = 150)
ggsave(f3_pdf, p_heat, width = 12, height = 8)
cli::cli_alert_success("Guardado: {.path {f3_png}} y {.path {f3_pdf}}")

cli::cli_h1("Listo")
