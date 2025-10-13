# ------------------------------------------------------------------------------
# R/03_clean_transform.R
# Limpieza: PM2.5 horario (AtmChile) → agregado diario por estación (RM)
# Entrada : data_raw/pm25_rm_raw.rds  (creado en 02_import_explore.R)
# Salidas : data_processed/pm25_rm_daily.csv
#           data_processed/pm25_rm_daily_qc.csv (mín. 18 horas/día)
#           data_processed/pm25_rm_hourly_clean.rds (horario, limpio)
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(here); here::i_am("R/03_clean_transform.R")
  library(tidyverse)
  library(lubridate)
  library(cli)
})

# Evitar líos de impresión con NA en esta sesión
options(na.print = "NA")

# --- CARGA --------------------------------------------------------------------
raw_path <- here::here("data_raw","pm25_rm_raw.rds")
pm_raw   <- readRDS(raw_path)

cli::cli_h1("Limpieza y transformación (PM2.5 horario → diario)")

# --- LIMPIEZA HORARIA ---------------------------------------------------------
pm_clean <- pm_raw %>%
  mutate(
    # Parseo fecha-hora del string "dd/mm/yyyy HH:MM"
    dt    = suppressWarnings(dmy_hm(date, tz = "America/Santiago")),
    fecha = as.Date(dt)
  ) %>%
  filter(!is.na(dt)) %>%                  # descarta timestamps mal parseados
  mutate(
    s.PM25     = na_if(s.PM25, ""),       # "" -> NA
    calidad_ok = s.PM25 %in% c("V","PV")  # usamos V y PV
  ) %>%
  filter(calidad_ok) %>%                  # solo V/PV
  distinct(site, dt, .keep_all = TRUE)    # dedup exacto por timestamp

# --- RESUMEN CALIDAD (diagnóstico) -------------------------------------------
cli::cli_rule("Resumen de calidad usado (V/PV)")
dist_flags <- pm_raw %>% 
  mutate(
    s.PM25 = na_if(s.PM25, ""),           # "" -> NA
    s.PM25 = coalesce(s.PM25, "NA")
  ) %>% 
  count(s.PM25, sort = TRUE)

tibble::as_tibble(dist_flags) %>% print(n = Inf, width = Inf)

# --- AGREGADO DIARIO ----------------------------------------------------------
pm_daily <- pm_clean %>%
  group_by(site, fecha) %>%
  summarise(
    pm25    = mean(PM25, na.rm = TRUE),   # promedio diario
    n_horas = n(),                         # horas válidas en el día
    .groups = "drop"
  ) %>%
  arrange(site, fecha)

# (Opcional) exigir mínimo de horas válidas por día (p.ej., 18/24)
pm_daily_qc <- pm_daily %>% filter(n_horas >= 18)

# --- GUARDADO -----------------------------------------------------------------
dir.create(here::here("data_processed"), showWarnings = FALSE)
write_csv(pm_daily,     here::here("data_processed","pm25_rm_daily.csv"))
write_csv(pm_daily_qc,  here::here("data_processed","pm25_rm_daily_qc.csv"))
saveRDS(pm_clean,       here::here("data_processed","pm25_rm_hourly_clean.rds"))

cli::cli_alert_success(
  "Guardados: {.path data_processed/pm25_rm_daily.csv}, {.path data_processed/pm25_rm_daily_qc.csv} y {.path data_processed/pm25_rm_hourly_clean.rds}"
)
