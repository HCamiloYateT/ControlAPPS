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

# Constantes ----
tit_app  <- "Control de Aplicaciones"
badge_estado <- "prototipo"      # prototipo | pruebas | staging | produccion | demo | mantenimiento | ninguno

GRUPO_ADMIN         <- "ANALÍTICA"
URL_CONNECT_INTERNA <- "http://172.16.19.39:3939"
URL_CONNECT_PUBLICA <- "https://analitica.racafe.com"

ID_MOD_REGISTRO <- "registro"
ID_MOD_CONTROL  <- "control"

# Conexion a Posit Connect ----
conexion_connect <- tryCatch(
  connectapi::connect(
    server  = Sys.getenv("CONNECT_SERVER"),
    api_key = Sys.getenv("CONNECT_HCYT_KEY")
  ),
  error = function(e) {
    message(sprintf("[WARN] No se pudo conectar a Posit Connect: %s", e$message))
    NULL
  }
)
# Funciones ----
# Valida que la ruta de un script exista y tenga extension .R o .py
validar_ruta_script <- function(ruta) {
  if (!nzchar(ruta))                      return("La ruta del script es obligatoria.")
  if (!grepl("\\.(R|r|py)$", ruta))      return("El script debe tener extensión .R o .py.")
  if (!file.exists(ruta))                 return(paste0("El archivo no existe: ", ruta))
  NULL
}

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

# Sources ----
load_modules <- function(path = "misc", verbose = FALSE, progress = TRUE) {
  if (!requireNamespace("stringr", quietly = TRUE)) stop("[load_modules] stringr no disponible.")
  if (!requireNamespace("purrr",   quietly = TRUE)) stop("[load_modules] purrr no disponible.")
  
  files <- list.files(path, pattern = "\\.R$", recursive = TRUE, full.names = TRUE)
  files <- unique(normalizePath(files, winslash = "/", mustWork = TRUE))
  files <- files[!grepl("/global\\.R$", files, ignore.case = TRUE)]
  
  if (length(files) == 0L) {
    message(sprintf("[WARN] No se encontraron archivos .R en '%s'", path))
    return(invisible(list(ok = 0L, fallidos = character(0), errores = list())))
  }
  
  depth <- stringr::str_count(files, "/")
  files <- files[order(depth, files)]
  n_total <- length(files)
  
  if (verbose) purrr::walk(files, ~ message(sprintf("  [depth=%d] %s", stringr::str_count(.x, "/"), .x)))
  
  use_pb <- progress && !verbose && n_total > 0L
  pb <- if (use_pb) txtProgressBar(min = 0L, max = n_total, style = 3, width = 60, char = "=") else NULL
  
  pendientes <- files; errores <- list(); cargados <- character(0); pasada <- 1L; n_procesado <- 0L
  
  while (length(pendientes) > 0L) {
    fallidos_pasada <- character(0)
    for (f in pendientes) {
      res <- tryCatch({ sys.source(f, envir = globalenv()); "ok" }, error = function(e) e$message)
      if (identical(res, "ok")) {
        cargados    <- c(cargados, f)
        n_procesado <- n_procesado + 1L
        if (use_pb) setTxtProgressBar(pb, n_procesado) else message(sprintf("  [OK] %s", f))
      } else {
        fallidos_pasada <- c(fallidos_pasada, f)
        errores[[f]]    <- res
      }
    }
    if (length(fallidos_pasada) == length(pendientes)) {
      if (use_pb) { close(pb); use_pb <- FALSE; cat("\n") }
      message(sprintf("\n[ERROR] Pasada %d sin progreso. Archivos irresolubles:", pasada))
      purrr::walk(fallidos_pasada, ~ message(sprintf("  [FAIL] %s\n         -> %s", .x, errores[[.x]])))
      break
    }
    if (verbose && length(fallidos_pasada) > 0L)
      message(sprintf("[RETRY] Pasada %d: reintentando %d archivo(s)", pasada, length(fallidos_pasada)))
    pendientes <- fallidos_pasada
    pasada     <- pasada + 1L
  }
  
  if (use_pb) { close(pb); cat("\n") }
  message(sprintf("[DONE] Modulos: %d cargados | %d fallidos de %d totales",
                  length(cargados), length(errores), n_total))
  invisible(list(ok = length(cargados), fallidos = names(errores), errores = errores))
}
load_modules(verbose = verbose)