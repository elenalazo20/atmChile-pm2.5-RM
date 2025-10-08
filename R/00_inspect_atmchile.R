# R/00_inspect_atmchile.R
# Objetivo: inspeccionar el paquete AtmChile, ver funciones, estaciones disponibles
# y generar un "diccionario de columnas" de los datos descargados.

# ── Paquetes ──────────────────────────────────────────────────────────────────
if (!requireNamespace("AtmChile", quietly = TRUE)) install.packages("AtmChile")
pkgs <- c("AtmChile", "tidyverse", "lubridate")
invisible(lapply(pkgs, library, character.only = TRUE))

# ── Info del paquete ──────────────────────────────────────────────────────────
cat("\n=== Paquete AtmChile ===\n")
print(packageDescription("AtmChile")[c("Package","Version","Date/Publication","Maintainer")])
cat("\nAyuda del paquete: help(package='AtmChile')\n")
cat("Funciones exportadas:\n")
print(getNamespaceExports("AtmChile"))

# ── Estaciones / catálogo (si la función lo permite) ──────────────────────────
cat("\n=== Catálogo de estaciones (si disponible) ===\n")
cat_est <- tryCatch(ChileAirQuality(), error = function(e) NULL)
if (is.null(cat_est)) {
  cat("No se pudo obtener catálogo con ChileAirQuality() sin argumentos.\n")
} else {
  cat("Columnas del catálogo:\n"); print(names(cat_est))
  cat("Primeras filas:\n"); print(utils::head(cat_est, 5))
}

# ── Descarga de muestra pequeña para inspección ───────────────────────────────
# El objetivo es SOLO ver estructura/columnas (no análisis todavía).
# Puedes ajustar la estación y fechas a algo chico.
rm_stations <- c("Cerrillos")  # una estación para muestra

cat("\n=== Descarga de muestra PM2.5 (estructura) ===\n")
pm25_sample <- ChileAirQuality(
  Comunas        = rm_stations,
  Parametros     = "PM25",
  fechadeInicio  = "01/01/2020",
  fechadeTermino = "05/01/2020",
  Site           = FALSE,
  Curar          = TRUE,
  st             = TRUE
)

cat("Nombres de columnas:\n"); print(names(pm25_sample))
cat("\nGlimpse:\n"); print(dplyr::glimpse(pm25_sample))

# ── Diccionario de columnas (nombre, clase, NAs) ──────────────────────────────
dicc <- tibble::tibble(
  nombre = names(pm25_sample),
  clase  = sapply(pm25_sample, function(x) paste(class(x), collapse="/")),
  n_na   = sapply(pm25_sample, function(x) sum(is.na(x)))
)
print(dicc, n = nrow(dicc))

# Guardar diccionario (para el informe / trazabilidad)
dir.create("output", showWarnings = FALSE)
readr::write_csv(dicc, "output/diccionario_pm25_sample.csv")

# ── Tip: probar parseo de fecha-hora de la columna temporal ───────────────────
# Identifica la columna de tiempo (en tu caso suele llamarse 'date')
if ("date" %in% names(pm25_sample)) {
  fh <- lubridate::parse_date_time(
    pm25_sample$date,
    orders = "dmy HM",                   # dd/mm/aaaa HH:MM
    tz = "America/Santiago"
  )
  cat("\nChequeo parseo fecha-hora (primeras 5):\n"); print(utils::head(fh, 5))
} else {
  cat("\nNo encontré columna 'date'. Revisa names(pm25_sample) y ajusta arriba.\n")
}

cat("\nListo. Este script no transforma datos, solo inspecciona y documenta.\n")

# Ver cantidad de NA ------------------------------------------------------
dicc |> dplyr::arrange(dplyr::desc(n_na)) |> print(n = nrow(dicc))

# Diccionario de Estaciones en la RM --------------------------------------
if (!is.null(cat_est)) {
  dicc_sites <- cat_est |>
    dplyr::filter(Region == "RM") |>
    dplyr::select(site = Ciudad, estacion_nombre = Estacion) |>
    dplyr::distinct()
  
  # Vista rápida
  cat("\nDiccionario site → estación (RM):\n")
  print(head(dicc_sites, 10))
}

# Guardar diccionario de estaciones de la RM en CSV -----------------------
if (!is.null(cat_est)) {
  dicc_sites <- cat_est |>
    dplyr::filter(Region == "RM") |>
    dplyr::select(site = Ciudad, estacion_nombre = Estacion) |>
    dplyr::distinct()
  
  dir.create("output", showWarnings = FALSE)
  readr::write_csv(dicc_sites, "output/diccionario_estaciones_RM.csv")
  
  cat("\nDiccionario site → estación (RM) guardado en output/diccionario_estaciones_RM.csv\n")
  print(head(dicc_sites, 10))
}


# Cuenta de cuantas estaciones PM2.5 aparecen en la muestra ----------------
if (exists("pm25_sample")) {
  n_est_muestra <- dplyr::n_distinct(pm25_sample$site)
  cat("\nEstaciones distintas en la muestra descargada:", n_est_muestra, "\n")
}

# Asegura que la columna Región exista ------------------------------------
if (!is.null(cat_est)) {
  nm <- names(cat_est)
  if (!"Region" %in% nm || !"Ciudad" %in% nm || !"Estacion" %in% nm) {
    cat("\nAviso: el catálogo no tiene las columnas esperadas (Region/Ciudad/Estacion).\n")
  }
}




