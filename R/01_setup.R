# ------------------------------------------------------------------------------
# R/01_setup.R
# Propósito: preparar el entorno del proyecto (paquetes, opciones, carpetas).
# Corre este script primero en cada sesión si quieres “arrancar limpio”.
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(here); here::i_am("R/01_setup.R")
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

# Estructura mínima de carpetas
dirs <- c("R", "data_raw", "data_processed", "output", "figs", "reports")
fs::dir_create(here::here(dirs))
cli::cli_alert_success("Carpetas listas: {paste(dirs, collapse=', ')}")

# Paquetes externos del proyecto
if (!requireNamespace("AtmChile", quietly = TRUE)) install.packages("AtmChile")
suppressPackageStartupMessages(library(AtmChile))

cli::cli_inform("Raíz del proyecto: {here::here()}")
cli::cli_alert_success("Setup ok.")

