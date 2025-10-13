# ------------------------------------------------------------------------------
# R/05_trends.R
# Propósito: estimar tendencias anuales de PM2.5 por estación (RM)
# Métodos:   (1) Regresión lineal (LM)
#            (2) Mann–Kendall + Sen’s slope
# Entradas:  data_processed/pm25_rm_daily_qc.csv (o pm25_rm_daily.csv)
#            output/diccionario_estaciones_RM.csv (opcional para nombres/orden)
# Salidas:   output/trends_lm.csv, output/trends_mksen.csv
#            figs/pm25_trend_barras.{png,pdf}
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(here); here::i_am("R/05_trends.R")
  library(tidyverse)
  library(lubridate)
  library(cli)
})

# Paquetes para MK + Sen (instalar si faltan)
need <- c("Kendall", "trend")
for (p in need) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
library(Kendall)
library(trend)

# --------------------------- Carga de datos -----------------------------------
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
    pm25  = as.numeric(pm25)
  )

# Diccionario (nombres bonitos + longitud para ordenar)
dicc_path <- here::here("output","diccionario_estaciones_RM.csv")
tiene_dicc <- file.exists(dicc_path)
if (tiene_dicc) {
  dicc <- readr::read_csv(dicc_path, show_col_types = FALSE) %>%
    distinct(site, estacion_nombre, longitude)
} else {
  dicc <- tibble(site = unique(pm_daily$site),
                 estacion_nombre = unique(pm_daily$site),
                 longitude = NA_real_)
  cli::cli_inform("No se encontró diccionario; usaré 'site' como nombre.")
}

# ---------------------- Serie anual por estación ------------------------------
annual <- pm_daily %>%
  mutate(year = year(fecha)) %>%
  group_by(site, year) %>%
  summarise(pm25 = mean(pm25, na.rm = TRUE),
            n_days = n(), .groups = "drop") %>%
  left_join(select(dicc, site, estacion_nombre, longitude), by = "site") %>%
  mutate(estacion_nombre = dplyr::coalesce(estacion_nombre, site)) %>%
  arrange(site, year)

# Filtro de series con suficiente longitud (≥ 5 años con datos)
site_n_years <- annual %>% count(site, name = "n_years")
sites_keep   <- site_n_years %>% filter(n_years >= 5) %>% pull(site)
annual_f     <- annual %>% filter(site %in% sites_keep)

cli::cli_h1("Tendencias por estación (series anuales)")
cli::cli_text("Estaciones con ≥5 años: {length(sites_keep)} de {n_distinct(annual$site)}")

# ------------------- Funciones de estimación por estación ---------------------
fit_lm_one <- function(df) {
  mod <- lm(pm25 ~ year, data = df)
  co   <- summary(mod)$coefficients
  b1   <- unname(co["year", "Estimate"])
  pval <- unname(co["year", "Pr(>|t|)"])
  r2   <- summary(mod)$r.squared
  ci   <- confint(mod)["year", ]
  
  tibble(
    site = df$site[1],
    estacion_nombre = df$estacion_nombre[1],
    longitude = df$longitude[1],
    year_min = min(df$year, na.rm = TRUE),
    year_max = max(df$year, na.rm = TRUE),
    n_years  = n_distinct(df$year),
    slope_lm = b1,                  # µg/m³ por año
    slope_lm_lo = ci[1],
    slope_lm_hi = ci[2],
    p_lm = pval,
    r2   = r2
  )
}

fit_mk_sen_one <- function(df) {
  mk  <- Kendall::MannKendall(df$pm25)
  ss  <- trend::sens.slope(pm25 ~ year, data = df)
  ci  <- unname(ss$conf.int)
  
  tibble(
    site = df$site[1],
    estacion_nombre = df$estacion_nombre[1],
    longitude = df$longitude[1],
    year_min = min(df$year, na.rm = TRUE),
    year_max = max(df$year, na.rm = TRUE),
    n_years  = n_distinct(df$year),
    tau_mk   = unname(mk$tau),
    p_mk     = unname(mk$sl),
    slope_sen    = unname(ss$estimates),   # µg/m³ por año
    slope_sen_lo = ci[1],
    slope_sen_hi = ci[2]
  )
}

# -------------------- Ejecutar por estación (seguro/robusto) ------------------
by_site         <- annual_f %>% group_by(site) %>% group_split()
safe_lm         <- purrr::safely(~ fit_lm_one(.x))
safe_mksen      <- purrr::safely(~ fit_mk_sen_one(.x))
res_lm_list     <- purrr::map(by_site, ~ safe_lm(.x))    |> purrr::map("result") |> purrr::compact()
res_mksen_list  <- purrr::map(by_site, ~ safe_mksen(.x)) |> purrr::map("result") |> purrr::compact()

res_lm    <- if (length(res_lm_list))    dplyr::bind_rows(res_lm_list)    else tibble()
res_mksen <- if (length(res_mksen_list)) dplyr::bind_rows(res_mksen_list) else tibble()

# Blindajes: asegurar columnas clave si faltan
if (nrow(res_lm) > 0) {
  if (!"site" %in% names(res_lm))            res_lm <- res_lm %>% mutate(site = NA_character_)
  if (!"estacion_nombre" %in% names(res_lm)) res_lm <- res_lm %>% mutate(estacion_nombre = dplyr::coalesce(site, ""))
  if (!"longitude" %in% names(res_lm))       res_lm <- res_lm %>% mutate(longitude = NA_real_)
}
if (nrow(res_mksen) > 0) {
  if (!"site" %in% names(res_mksen))            res_mksen <- res_mksen %>% mutate(site = NA_character_)
  if (!"estacion_nombre" %in% names(res_mksen)) res_mksen <- res_mksen %>% mutate(estacion_nombre = dplyr::coalesce(site, ""))
  if (!"longitude" %in% names(res_mksen))       res_mksen <- res_mksen %>% mutate(longitude = NA_real_)
}

# Orden por longitud (oeste→este) sólo si aplica
if (nrow(res_lm) > 0 && any(!is.na(res_lm$longitude))) {
  # Asegurar que exista estacion_nombre antes de ordenar
  if (!"estacion_nombre" %in% names(res_lm)) res_lm <- res_lm %>% mutate(estacion_nombre = dplyr::coalesce(site, ""))
  
  ord <- res_lm %>%
    mutate(estacion_nombre = dplyr::coalesce(estacion_nombre, site)) %>%
    arrange(longitude) %>%
    pull(estacion_nombre) %>%
    as.character() %>%
    unique()
  
  if (length(ord) > 0) {
    res_lm <- res_lm %>%
      mutate(estacion_nombre = factor(dplyr::coalesce(estacion_nombre, site), levels = ord))
    
    if (nrow(res_mksen) > 0) {
      if (!"estacion_nombre" %in% names(res_mksen)) res_mksen <- res_mksen %>% mutate(estacion_nombre = dplyr::coalesce(site, ""))
      res_mksen <- res_mksen %>%
        mutate(estacion_nombre = factor(dplyr::coalesce(estacion_nombre, site), levels = ord))
    }
  }
}

# ------------------------------ Guardar CSV -----------------------------------
dir.create(here::here("output"), showWarnings = FALSE)
out_lm    <- here::here("output","trends_lm.csv")
out_mksen <- here::here("output","trends_mksen.csv")

if (nrow(res_lm) > 0)    readr::write_csv(res_lm %>% arrange(as.character(estacion_nombre)), out_lm)
if (nrow(res_mksen) > 0) readr::write_csv(res_mksen %>% arrange(as.character(estacion_nombre)), out_mksen)

cli::cli_alert_success("Guardados (si hubo resultados): {.path {out_lm}} y {.path {out_mksen}}")

# ----------------------- Gráfico barras pendientes (LM) -----------------------
if (nrow(res_lm) > 0 && "slope_lm" %in% names(res_lm)) {
  g_bars <- res_lm %>%
    mutate(estacion_nombre = as.character(estacion_nombre)) %>%
    arrange(estacion_nombre) %>%
    mutate(sig = if_else(p_lm < 0.05, "p<0.05", "ns"))
  
  p_bars <- ggplot(g_bars, aes(x = estacion_nombre, y = slope_lm, fill = sig)) +
    geom_col() +
    geom_hline(yintercept = 0, linetype = 2) +
    coord_flip() +
    labs(
      title = "Pendiente anual (LM) de PM2.5 por estación",
      subtitle = "Unidades: µg/m³ por año (barra coloreada si p<0.05)",
      x = NULL, y = "Pendiente (µg/m³/año)", fill = NULL
    ) +
    theme_minimal() +
    theme(legend.position = "bottom")
  
  dir.create(here::here("figs"), showWarnings = FALSE)
  f_png <- here::here("figs","pm25_trend_barras.png")
  f_pdf <- here::here("figs","pm25_trend_barras.pdf")
  ggsave(f_png, p_bars, width = 8, height = 6, dpi = 150)
  ggsave(f_pdf, p_bars, width = 8, height = 6)
  cli::cli_alert_success("Guardado: {.path {f_png}} y {.path {f_pdf}}")
} else {
  cli::cli_warn("No se generó gráfico de barras: no hay resultados LM.")
}

cli::cli_h1("Listo (R05)")
cli::cli_inform("Revisa output/trends_*.csv y figs/pm25_trend_barras.* (si se generaron)")

