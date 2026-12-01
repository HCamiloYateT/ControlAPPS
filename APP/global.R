# Configuraciones Iniciales ----
## Variables de control
# Flags de entorno para comportamiento en produccion vs desarrollo
verbose <- FALSE
debug   <- FALSE

## Configuracion regional y del sistema
# Zona horaria Colombia (UTC-5, sin DST): afecta POSIXct, lubridate y logs
Sys.setenv(TZ = "America/Bogota")

# LANG: mensajes de error de librerias C en Linux; ignorado en Windows
Sys.setenv(LANG = "es_CO.UTF-8")

# LC_TIME: nombres de meses/dias en espanol para strftime y lubridate
# LC_MONETARY: simbolo COP disponible en format(style = "currency")
# LC_MESSAGES: warnings del SO en espanol
locales_es <- c("es_CO.UTF-8", "es_ES.UTF-8", "Spanish_Spain.1252", "es_ES", "Spanish")
for (.cat in c("LC_TIME", "LC_MONETARY", "LC_MESSAGES")) {
  .actual <- tryCatch(Sys.getlocale(.cat), error = function(e) "C")
  if (identical(.actual, "C") || !nzchar(.actual)) {
    for (.loc in locales_es) {
      .res <- suppressWarnings(
        tryCatch(Sys.setlocale(.cat, .loc), error = function(e) "C")
      )
      if (!identical(.res, "C") && nzchar(.res)) break
    }
  }
}
rm(.cat, .actual)

# Verificacion de locales activos al arranque
if (verbose) {
  message("[INFO] Estado de locales al arranque:")
  for (.cat in c("LC_TIME", "LC_MONETARY", "LC_NUMERIC", "LC_MESSAGES")) {
    message(sprintf("  %s = %s", .cat, Sys.getlocale(.cat)))
  }
  rm(.cat)
}

## Opciones globales
options(
  # Repositorio estable CRAN
  repos                  = c(CRAN = "https://cloud.r-project.org"),
  # dplyr: silenciar mensajes de summarise y progreso en produccion
  dplyr.summarise.inform = FALSE,
  dplyr.show_progress    = FALSE,
  # Numeros: punto decimal anglosajón — formato visual solo en capa de presentacion
  OutDec                 = ".",
  scipen                 = 999,
  # lubridate: semana ISO lunes=1, sin mensajes
  lubridate.week.start   = 1,
  lubridate.verbose      = FALSE,
  lubridate.quiet        = TRUE,
  # pillar: control de prints de tibbles en consola y logs
  pillar.sigfig          = 4,
  pillar.print_max       = 30,
  pillar.print_min       = 10,
  # Consola
  encoding               = "UTF-8",
  width                  = 120,
  max.print              = 1000,
  # Shiny: full stack trace y error handler segun modo activo
  shiny.autoreload       = FALSE,
  shiny.fullstacktrace   = debug,
  shiny.error            = if (debug) NULL else function() invisible(NULL)
)

# Librerias ----
library("racafeCore")
library("racafeBD")
library("racafeGraph")
library("racafeShiny")
racafeCore::Loadpkg(c("shiny", "bs4Dash", "shinyBS", "shinyjs",
                      "shinyWidgets", "tidyverse", "gt",  "scales", "plotly",  "rlang",
                      "waiter", "glue", "lubridate", "stringr", "purrr"))

# Datos ----
if (file.exists("data/data.RData")) {
  tryCatch(
    {
      load("data/data.RData", envir = globalenv())
      if (verbose) message("[OK] Datos cargados desde data/data.RData")
    },
    error = function(e) message(sprintf("[ERROR] Fallo leyendo data/data.RData: %s", e$message))
  )
} else {
  if (verbose) message("[INFO] data/data.RData no encontrado. App inicia sin datos precargados.")
}

# Carga de scripts ----
for (.carpeta in c("config", "compartido", "modules", "ui")) {
  .carga <- racafeCore::load_modules(path = file.path("misc", .carpeta), verbose = verbose)
  if (length(.carga$fallidos)) {
    stop(paste("No se pudieron cargar:", paste(.carga$fallidos, collapse = ", ")), call. = FALSE)
  }
}
rm(.carpeta, .carga)

conexion_connect <- .conectar_posit()
