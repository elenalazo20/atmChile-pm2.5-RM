# R/02_import_explore.R
# Descarga PM2.5 desde SINCA usando el paquete AtmChile
# y guarda una copia CRUDA (data_raw) y otra PROCESADA (data_processed)

# --- Paquetes ---
if (!requireNamespace("AtmChile", quietly = TRUE)) install.packages("AtmChile")
pkgs <- c("AtmChile","tidyverse","lubridate")
invisible(lapply(pkgs, library, character.only = TRUE))

# --- (Opcional) ver estaciones disponibles ---
# try({ ChileAirQuality() }, silent = TRUE)

# Estaciones de la RM (ajusta si un nombre difiere)
rm_stations <- c(
  "Cerrillos","Cerro Navia","El Bosque","La Florida",
  "Las Condes","Pudahuel","Puente Alto","Quilicura"
)

# --- Descarga CRUDA ---
pm25_crudo <- ChileAirQuality(
  Comunas        = rm_stations,
  Parametros     = "PM25",
  fechadeInicio  = "01/01/2018",   # dd/mm/aaaa
  fechadeTermino = "30/09/2025",
  Site           = FALSE,          # usamos nombres, no códigos
  Curar          = TRUE,           # curado recomendado por el paquete
  st             = TRUE            # estado de validación: NV/PV/V
)

# --- Guardar CRUDO tal cual llega ---
dir.create("data_raw", showWarnings = FALSE)
readr::write_csv(pm25_crudo, "data_raw/pm25_rm_2018_2025_raw.csv")

# --- PROCESAR: filtrar validación y agregar a DIARIO ---
nm <- names(pm25_crudo)
col_est   <- nm[which.max(stringr::str_detect(nm, regex("comuna|estaci",  ignore_case=TRUE)))]
col_fecha <- nm[which.max(stringr::str_detect(nm, regex("fecha|hora|time",ignore_case=TRUE)))]
col_pm25  <- nm[which.max(stringr::str_detect(nm, regex("^pm ?25$",      ignore_case=TRUE)))]
col_st    <- nm[which.max(stringr::str_detect(nm, regex("^st$|valida",   ignore_case=TRUE)))]

pm25_diario <- pm25_crudo %>%
  rename(
    estacion   = all_of(col_est),
    fecha_hora = all_of(col_fecha),
    pm25       = all_of(col_pm25),
    st_flag    = all_of(col_st)
  ) %>%
  filter(is.na(st_flag) | st_flag %in% c("V","PV")) %>%             # usa V/PV
  mutate(
    fecha_hora = parse_date_time(fecha_hora,
                                 orders = c("dmy HMS","dmy HM","dmy"),
                                 tz = "America/Santiago"),
    fecha      = as_date(fecha_hora)
  ) %>%
  filter(!is.na(pm25), pm25 >= 0) %>%
  group_by(estacion, fecha) %>%
  summarise(pm25 = mean(pm25, na.rm = TRUE), .groups = "drop")

# --- Guardar PROCESADO ---
dir.create("data_processed", showWarnings = FALSE)
readr::write_csv(pm25_diario, "data_processed/pm25_diario_rm_2018_2025.csv")

# --- Gráfico rápido (promedio regional) para verificar ---
umbral <- 25
pm25_diario %>%
  group_by(fecha) %>%
  summarise(pm25 = mean(pm25), .groups = "drop") %>%
  ggplot(aes(fecha, pm25)) +
  geom_line() +
  geom_hline(yintercept = umbral, linetype = 2) +
  labs(title = "PM2.5 promedio diario (RM, estaciones seleccionadas)",
       y = expression("PM"[2.5]*" (µg/m"^3*")"), x = NULL)
