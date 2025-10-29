# ------------------------------------------------------------------------------
# R/00_inspect_atmchile.R
# Objetivo:
#   - Verificar instalación y versión del paquete AtmChile.
#   - Listar funciones públicas y argumentos clave (ChileAirQuality / ChileClimateData).
#   - Obtener y explorar el catálogo de estaciones (columnas, primeras filas).
#   - Construir un diccionario de estaciones para la RM (site → nombre + coords)
#     y guardarlo en output/diccionario_estaciones_RM.csv.
#   - Descargar una muestra pequeña de PM2.5 (Cerrillos, 2020-01-01 a 2020-01-05)
#     solo para inspección de estructura, y generar un diccionario de columnas
#     (output/diccionario_pm25_sample.csv). No transforma datos.
#
# Entradas:
#   - Ninguna entrada local requerida. El script consulta fuentes en línea vía AtmChile.
#
# Salidas:
#   - output/diccionario_estaciones_RM.csv
#   - output/diccionario_pm25_sample.csv
#
# Notas:
#   - Este script es de inspección/exploración. No guarda datos crudos ni
#     realiza limpieza/modelado; eso ocurre en scripts posteriores (02_…, 03_…).
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(here); here::i_am("R/00_inspect_atmchile.R")
  library(tidyverse)
  library(lubridate)
  library(fs)
  library(cli)
})

# Opciones útiles (silencio y formatos)
options(
  readr.show_col_types = FALSE,   # menos spam al leer CSV
  dplyr.summarise.inform = FALSE, # menos avisos de summarise()
  scipen = 999                    # no notación científica fea
)

# ¿Dónde está la carpeta raíz de mi proyecto?
cli::cli_inform("Raíz del proyecto: {here::here()}")

# Estructura de carpetas del proyecto -------------------------------------
dirs <- c("R", "data_raw", "data_processed", "output", "figs", "reports")
fs::dir_create(here::here(dirs))
cli::cli_alert_success("Carpetas listas: {paste(dirs, collapse=', ')}")

# Paquete AtmChile --------------------------------------------------------
if (!requireNamespace("AtmChile", quietly = TRUE)) install.packages("AtmChile")
suppressPackageStartupMessages(library(AtmChile))

cli::cli_h1("Paquete AtmChile")

desc <- packageDescription("AtmChile") |>
  {\(x) tibble(
    Package         = x$Package,
    Version         = x$Version,
    DatePublication = x$`Date/Publication`,
    Maintainer      = x$Maintainer)}()

print(desc)

cli::cli_rule("Funciones públicas del paquete")
tibble(funcion = getNamespaceExports("AtmChile")) |> print(n = Inf)

cli::cli_rule("Argumentos de ChileAirQuality")
print(args(AtmChile::ChileAirQuality))

cli::cli_rule("Argumentos de ChileClimateData")
print(args(AtmChile::ChileClimateData))

# 1) ChileAirQuality sin argumentos (exploración de la función) -----------
cli::cli_h1("Catálogo de estaciones (exploración)")

cat_est <- purrr::possibly(AtmChile::ChileAirQuality, otherwise = NULL)()
if (is.null(cat_est)) cli::cli_abort("No se pudo traer el catálogo.")

cli::cli_rule("Columnas detectadas")
tibble::tibble(columna = names(cat_est)) |> print(n = Inf)

cli::cli_rule("Estructura (glimpse)")
dplyr::glimpse(cat_est)

cli::cli_rule("Primeras 10 filas")
cat_est |> tibble::as_tibble() |> dplyr::slice_head(n = 10) |> print()

# Diccionario RM (site -> estación) ---------------------------------------
cli::cli_h2("Diccionario RM (site → estación)")

dicc_sites_rm <- cat_est %>%
  dplyr::filter(Region == "RM") %>%
  dplyr::transmute(
    site = Ciudad,
    estacion_nombre = Estacion,
    # OJO: el catálogo viene cruzado:
    longitude = Latitud,   # -70.x (longitud real)
    latitude  = Longitud   # -33.x (latitud real)
  ) %>%
  dplyr::distinct() %>%
  dplyr::arrange(estacion_nombre)

# Mostrar conteo y tabla
cli::cli_text("Estaciones RM disponibles hoy: {nrow(dicc_sites_rm)}")
cli::cli_rule("Tabla de estaciones RM (ordenada)")
op <- options(na.print = "NA"); on.exit(options(op), add = TRUE)
dicc_sites_rm %>%
  dplyr::select(site, estacion_nombre, longitude, latitude) %>%
  dplyr::arrange(estacion_nombre) %>%
  tibble::as_tibble() %>%
  print(n = Inf, width = Inf)

# Guardar CSV
readr::write_csv(dicc_sites_rm, here::here("output", "diccionario_estaciones_RM.csv"))
cli::cli_alert_success("Guardado: {.path output/diccionario_estaciones_RM.csv}")

# 2) ChileAirQuality con argumentos ---------------------------------------
cli::cli_h1("Muestra PM2.5 para inspección estructural")

pm25_sample <- AtmChile::ChileAirQuality(
  Comunas        = "Cerrillos",
  Parametros     = "PM25",
  fechadeInicio  = "01/01/2020",
  fechadeTermino = "05/01/2020",
  Site           = FALSE,
  Curar          = TRUE,
  st             = TRUE)

cli::cli_rule("Chequeo de coordenadas (diccionario vs muestra)")

# Rango razonable para RM (latitudes ~ -33, longitudes ~ -70)
cli::cli_text(
  "Rangos RM — latitude: {paste(range(dicc_sites_rm$latitude), collapse=' a ')}, ",
  "longitude: {paste(range(dicc_sites_rm$longitude), collapse=' a ')}"
)

# ¿Coincide la ubicación de Cerrillos (CEI) del diccionario con la muestra?
cat_row <- dplyr::filter(dicc_sites_rm, site == "CEI") %>%
  dplyr::select(site, estacion_nombre, longitude, latitude)

muestra_row <- pm25_sample %>%
  dplyr::slice(1) %>%
  dplyr::select(site, longitude, latitude)

print(cat_row)
print(muestra_row)

if (nrow(cat_row) == 1 &&
    isTRUE(all.equal(cat_row$longitude, muestra_row$longitude)) &&
    isTRUE(all.equal(cat_row$latitude,  muestra_row$latitude))) {
  cli::cli_alert_success("Coordenadas CEI coherentes entre catálogo y muestra.")
} else {
  cli::cli_alert_warning("Ojo: coordenadas CEI NO coinciden. Revisa el mapeo Latitud/Longitud.")
}

cli::cli_rule("Estructura de pm25_sample (glimpse)")
pm25_sample %>% glimpse()

# Diccionario tidy de columnas (nombre, clase, #NA)
dicc_cols <- tibble(
  nombre = names(pm25_sample),
  clase  = purrr::map_chr(pm25_sample, ~ paste(class(.x), collapse = "/")),
  n_na   = purrr::map_int(pm25_sample, ~ sum(is.na(.x)))
) %>% arrange(desc(n_na), nombre)

cli::cli_rule("Diccionario de columnas (pm25_sample)")
print(dicc_cols, n = Inf)

readr::write_csv(dicc_cols, here::here("output","diccionario_pm25_sample.csv"))
cli::cli_alert_success("Guardado: {.path output/diccionario_pm25_sample.csv}")

# Chequeo de parseo de fecha-hora (si existe columna 'date')
if ("date" %in% names(pm25_sample)) {
  fh <- pm25_sample %>%
    transmute(fecha_hora = parse_date_time(
      date, orders = "dmy HM", tz = "America/Santiago"
    )) %>%
    pull(fecha_hora)
  
  cli::cli_rule("Chequeo parseo fecha-hora (primeras 5)")
  tibble(fecha_hora = fh) %>% slice_head(n = 5) %>% print()
} else {
  cli::cli_warn("No se encontró columna {.code date} en pm25_sample.")
}

cli::cli_h1("Listo")
cli::cli_inform("Este script inspecciona y documenta. No transforma datos.")
































