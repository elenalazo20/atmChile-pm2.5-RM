# ------------------------------------------------------------------------------
# R/06_exceedances.R
# Propósito: contar excedencias diarias de PM2.5 (> 25 µg/m³) por estación y año.
# Entradas: data_processed/pm25_rm_daily_qc.csv (o pm25_rm_daily.csv)
#           output/diccionario_estaciones_RM.csv (opcional para nombres)
# Salidas : output/exceedances.csv
#          figs/pm25_excedencias.png
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(here); here::i_am("R/06_exceedances.R")
  library(tidyverse); library(lubridate); library(cli)
})

# Umbral diario (base del proyecto). Si luego quieres hacerlo variable por año, se cambia aquí.
UMBRAL <- 25

# Cargar datos diarios (usar QC si existe)
path_qc  <- here::here("data_processed","pm25_rm_daily_qc.csv")
path_all <- here::here("data_processed","pm25_rm_daily.csv")

if (file.exists(path_qc)) {
  cli::cli_inform("Cargando datos diarios QC: {path_qc}")
  pm_daily <- readr::read_csv(path_qc, show_col_types = FALSE)
} else {
  cli::cli_warn("{path_qc} no existe; usando {path_all}")
  pm_daily <- readr::read_csv(path_all, show_col_types = FALSE)
}

pm_daily <- pm_daily %>%
  mutate(
    fecha = as.Date(fecha),
    pm25  = as.numeric(pm25),
    year  = year(fecha),
    excede = pm25 > UMBRAL
  )

# Diccionario (para nombres bonitos de estaciones)
dicc_path <- here::here("output","diccionario_estaciones_RM.csv")
if (file.exists(dicc_path)) {
  dicc <- readr::read_csv(dicc_path, show_col_types = FALSE) %>%
    distinct(site, estacion_nombre)
  pm_daily <- pm_daily %>% left_join(dicc, by = "site")
} else {
  pm_daily <- pm_daily %>% mutate(estacion_nombre = site)
}

# Excedencias por estación y año
exceed_tbl <- pm_daily %>%
  group_by(site, estacion_nombre, year) %>%
  summarise(
    n_dias     = n(),
    n_excede   = sum(excede, na.rm = TRUE),
    prop_excede = n_excede / n_dias,
    .groups = "drop"
  ) %>%
  arrange(estacion_nombre, year)

# Guardar CSV
dir.create(here::here("output"), showWarnings = FALSE)
out_csv <- here::here("output","exceedances.csv")
readr::write_csv(exceed_tbl, out_csv)
cli::cli_alert_success("Guardado: {.path {out_csv}}")

# Gráfico de barras: excedencias por estación (suma en todo el período)
sum_by_station <- exceed_tbl %>%
  group_by(estacion_nombre) %>%
  summarise(n_excede_total = sum(n_excede, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(n_excede_total))

p_bar <- ggplot(sum_by_station,
                aes(x = reorder(estacion_nombre, n_excede_total), y = n_excede_total)) +
  geom_col() +
  coord_flip() +
  labs(
    title = glue::glue("Excedencias diarias PM2.5 > {UMBRAL} µg/m³ (total por estación)"),
    x = NULL, y = "Nº de días"
  ) +
  theme_minimal()

dir.create(here::here("figs"), showWarnings = FALSE)
f_png <- here::here("figs","pm25_excedencias.png")
ggsave(f_png, p_bar, width = 8, height = 6, dpi = 150)
cli::cli_alert_success("Guardado: {.path {f_png}}")

cli::cli_h1("Listo (R06)")
cli::cli_inform("Tabla: output/exceedances.csv | Figura: figs/pm25_excedencias.png")

