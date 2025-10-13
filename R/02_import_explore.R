# ------------------------------------------------------------------------------
# R/02_import_explore.R
# Propósito: descargar PM2.5 horario para estaciones de la RM y guardarlo crudo.
# Entrada: output/diccionario_estaciones_RM.csv (creado por 00_inspect_atmchile.R)
# Salida:  data_raw/pm25_rm_raw.csv y data_raw/pm25_rm_raw.rds
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(here);   here::i_am("R/02_import_explore.R")
  library(tidyverse)
  library(lubridate)
  library(cli)
  library(AtmChile)
})

# Leer diccionario de estaciones RM
dicc <- readr::read_csv(here::here("output","diccionario_estaciones_RM.csv"))
stations <- dicc |> dplyr::pull(site) |> unique()
cli::cli_text("Estaciones RM a descargar: {length(stations)} -> {paste(stations, collapse=', ')}")

# Rango temporal (ajústalo cuando quieras)
ini <- "01/01/2018"
fin <- "31/12/2024"

# --- DESCARGA ROBUSTA + NORMALIZACIÓN DE TIPOS --------------------------------
safe_fetch <- purrr::possibly(AtmChile::ChileAirQuality, otherwise = NULL)

normalize_pm25 <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(NULL)
  
  # 1) Coordenadas: Longitud/Latitud -> longitude/latitude si vienen así
  if (all(c("Longitud","Latitud") %in% names(df))) {
    df <- dplyr::rename(df, longitude = Longitud, latitude = Latitud)
  }
  
  # 2) Asegurar columnas mínimas
  needed <- c("date","site","longitude","latitude","s.PM25","PM25")
  missing_cols <- setdiff(needed, names(df))
  for (m in missing_cols) df[[m]] <- NA
  
  # 3) Tipos consistentes
  df %>%
    dplyr::mutate(
      date      = stringr::str_trim(as.character(.data$date)),
      site      = as.character(.data$site),
      longitude = suppressWarnings(as.numeric(.data$longitude)),
      latitude  = suppressWarnings(as.numeric(.data$latitude)),
      `s.PM25`  = as.character(.data$`s.PM25`),
      PM25      = suppressWarnings(as.numeric(.data$PM25))
    ) %>%
    dplyr::select(
      dplyr::any_of(c("date","site","longitude","latitude","s.PM25","PM25")),
      dplyr::everything()
    ) %>%
    dplyr::distinct()
}

# --- LOOP DE DESCARGA POR ESTACIÓN -------------------------------------------
fetch_one <- function(st_code) {
  cli::cli_text("Bajando PM2.5 para {st_code} (modo site=TRUE) ...")
  df <- safe_fetch(
    Comunas        = st_code,        # código de sitio (CEI, CN, ...)
    Parametros     = "PM25",
    fechadeInicio  = ini,
    fechadeTermino = fin,
    Site           = TRUE,           # 'Comunas' es un site-code
    Curar          = TRUE,           # limpieza básica del paquete
    st             = TRUE            # incluye flag s.PM25
  )
  df_norm <- normalize_pm25(df)
  if (!is.null(df_norm) && ("site" %in% names(df_norm))) {
    df_norm <- df_norm |> dplyr::mutate(site = dplyr::coalesce(.data$site, st_code))
  }
  Sys.sleep(0.3)                      # cortesía al servidor
  df_norm
}

# Barra de progreso para el loop
pb <- txtProgressBar(min = 0, max = length(stations), style = 3)
raw_list <- purrr::imap(stations, ~ { res <- fetch_one(.x); setTxtProgressBar(pb, .y); res })
close(pb)

raw_list <- purrr::compact(raw_list)         # quita NULLs
pm25_raw  <- dplyr::bind_rows(raw_list)      # une todo

# --- GUARDADO CRUDO -----------------------------------------------------------
out_csv <- here::here("data_raw", "pm25_rm_raw.csv")
out_rds <- here::here("data_raw", "pm25_rm_raw.rds")
readr::write_csv(pm25_raw, out_csv)
saveRDS(pm25_raw, out_rds)
cli::cli_alert_success("Guardado crudo: {.path {out_csv}} y {.path {out_rds}}")

# --- EXPLORACIÓN BÁSICA -------------------------------------------------------
cli::cli_rule("Glimpse del crudo")
if (nrow(pm25_raw) == 0) {
  cli::cli_warn("El dataset crudo llegó vacío. Revisa fechas, sites o disponibilidad.")
} else {
  dplyr::glimpse(pm25_raw)
  
  cli::cli_rule("Conteo de filas por site")
  op <- options(na.print = "NA"); on.exit(options(op), add = TRUE)
  pm25_raw %>%
    dplyr::count(site, sort = TRUE) %>%
    tibble::as_tibble() %>%
    print(n = Inf, width = Inf)
  
  cli::cli_rule("Distribución del flag s.PM25 (si existe)")
  if ("s.PM25" %in% names(pm25_raw)) {
    # Normalizar: "" -> NA, y luego etiquetar NA como "NA"
    dist_flags <- pm25_raw %>%
      dplyr::mutate(
        `s.PM25` = dplyr::na_if(`s.PM25`, ""),   # "" -> NA
        `s.PM25` = dplyr::coalesce(`s.PM25`, "NA")
      ) %>%
      dplyr::count(`s.PM25`, sort = TRUE)
    
    # Impresión robusta (evita conflicto de na.print)
    op2 <- options(na.print = "NA"); on.exit(options(op2), add = TRUE)
    dist_flags %>% tibble::as_tibble() %>% print(n = Inf, width = Inf)
    
    # (Opcional) leyenda rápida
    cli::cli_inform(c(
      "V = válido", "PV = probablemente válido", "NV = no válido", "NA = sin flag reportado"
    ))
  } else {
    cli::cli_inform("No vino columna s.PM25 en el crudo unificado.")
  }
}  # <- ESTA llave cierra el else grande



