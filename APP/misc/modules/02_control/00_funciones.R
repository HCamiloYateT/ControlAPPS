# Fecha de actualización ----
.fecha_actualizacion <- function(fecha) {
  zona <- "America/Bogota"
  if (!inherits(fecha, "POSIXt")) fecha <- lubridate::as_datetime(fecha, tz = "UTC")
  dias <- c("Domingo", "Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado")
  meses <- c("enero", "febrero", "marzo", "abril", "mayo", "junio",
             "julio", "agosto", "septiembre", "octubre", "noviembre", "diciembre")
  dia <- as.integer(format(fecha, "%w", tz = zona)) + 1L
  mes <- as.integer(format(fecha, "%m", tz = zona))
  hora <- as.integer(format(fecha, "%H", tz = zona))
  periodo <- ifelse(hora < 12L, "am", "pm")
  resultado <- sprintf("%s, %s de %s de %s · %02d:%s %s", dias[dia], format(fecha, "%d", tz = zona),
                       meses[mes], format(fecha, "%Y", tz = zona), (hora - 1L) %% 12L + 1L,
                       format(fecha, "%M", tz = zona), periodo)
  resultado[is.na(fecha)] <- NA_character_
  resultado
}

# Comparar el despliegue del mismo GUID antes y después del DataPrep.
.estado_despliegue <- function(anterior, actual) {
  if (is.null(actual) || !identical(anterior$guid, actual$guid) ||
      !"last_deployed_time" %in% names(actual)) return("sin_confirmacion")
  antes <- lubridate::as_datetime(anterior$last_deployed_time, tz = "UTC")
  despues <- lubridate::as_datetime(actual$last_deployed_time, tz = "UTC")
  if (length(despues) != 1L || is.na(despues)) return("sin_cambio")
  if (length(antes) == 1L && (is.na(antes) || despues > antes)) return("desplegado")
  "sin_cambio"
}

.asociacion_actualizacion <- function(registros, guid, ruta) {
  filas <- which(registros$guid == guid)
  if (length(filas) != 1L || !identical(as.character(registros$RutaScript[filas]), ruta)) return(FALSE)
  rutas <- .rutas_registradas(registros$RutaScript)
  !is.na(rutas[filas]) && sum(rutas == rutas[filas], na.rm = TRUE) == 1L
}

# Duración de la última actualización confirmada desde ControlAPPS ----
.formato_duracion <- function(segundos) {
  minutos <- segundos %/% 60
  resto <- segundos %% 60
  ifelse(is.na(segundos), NA_character_,
         sprintf("%d %s y %d %s", minutos, ifelse(minutos == 1, "minuto", "minutos"),
                 resto, ifelse(resto == 1, "segundo", "segundos")))
}

.guardar_duracion <- function(directorio, guid, segundos, reemplazar = TRUE) {
  if (!grepl("^[[:alnum:]-]+$", guid)) return(FALSE)
  tryCatch({
    if (!dir.exists(directorio)) dir.create(directorio, recursive = TRUE, mode = "0700", showWarnings = FALSE)
    temporal <- tempfile(tmpdir = directorio)
    on.exit(unlink(temporal), add = TRUE)
    saveRDS(segundos, temporal)
    destino <- file.path(directorio, paste0(guid, ".rds"))
    if (reemplazar) return(file.rename(temporal, destino))
    # Un enlace en el mismo directorio publica el RDS completo sin reemplazar un registro concurrente.
    suppressWarnings(file.link(temporal, destino)) || file.exists(destino)
  }, error = function(e) {
    message("[WARN] No se pudo guardar la duración de actualización: ", conditionMessage(e))
    FALSE
  })
}

.leer_duraciones <- function(archivos) {
  segundos <- vapply(archivos, function(archivo) {
    valor <- tryCatch(readRDS(archivo), error = function(e) NA_real_)
    if (is.numeric(valor) && length(valor) == 1L && is.finite(valor) && valor >= 0) valor else NA_real_
  }, numeric(1), USE.NAMES = FALSE)
  stats::setNames(segundos, tools::file_path_sans_ext(basename(archivos)))
}

.recuperar_duraciones <- function(directorio, anterior) {
  archivos <- list.files(anterior, pattern = "\\.rds$", full.names = TRUE)
  pendientes <- archivos[!file.exists(file.path(directorio, basename(archivos)))]
  if (!length(pendientes)) return(invisible(NULL))
  duraciones <- .leer_duraciones(pendientes)
  for (guid in names(duraciones)[!is.na(duraciones)]) {
    if (!.guardar_duracion(directorio, guid, duraciones[[guid]], reemplazar = FALSE)) {
      message("[WARN] No se pudo recuperar una duración en el directorio persistente.")
    }
  }
  invisible(NULL)
}

.detalle_dataprep <- function(stderr, status) {
  lineas <- trimws(strsplit(stderr, "\n", fixed = TRUE)[[1L]])
  lineas <- lineas[nzchar(lineas) &
                    !grepl("^(Execution halted|Ejecución interrumpida)[.!]?$", lineas, ignore.case = TRUE)]
  relevantes <- grep("^(Error|Traceback)", lineas, ignore.case = TRUE)
  if (!length(relevantes)) relevantes <- grep("permission denied|permiso denegado", lineas, ignore.case = TRUE)
  if (length(relevantes)) {
    inicio <- tail(relevantes, 1L)
    return(paste(head(lineas[seq.int(inicio, length(lineas))], 3L), collapse = " "))
  }
  if (length(lineas)) return(tail(lineas, 1L))
  if (length(status) != 1L || is.na(status)) return("El proceso terminó sin devolver un código de salida.")
  sprintf("El proceso terminó con código %s. El DataPrep no dejó un diagnóstico en stderr.", status)
}

# Mostrar rutas candidatas y presencia de variables, sin leer el contenido de los archivos.
.diagnostico_entorno_r <- function(ruta) {
  directorio <- dirname(normalizePath(ruta, mustWork = FALSE))
  completar_ruta <- function(archivo) {
    archivo <- path.expand(archivo)
    if (startsWith(archivo, "/")) archivo else file.path(directorio, archivo)
  }
  archivo_sitio <- Sys.getenv("R_ENVIRON")
  archivo_usuario <- Sys.getenv("R_ENVIRON_USER")
  proyecto <- file.path(directorio, ".Renviron")
  usuario <- path.expand("~/.Renviron")
  sitio <- if (nzchar(archivo_sitio)) completar_ruta(archivo_sitio) else file.path(R.home("etc"), "Renviron.site")
  candidato <- if (nzchar(archivo_usuario)) {
    completar_ruta(archivo_usuario)
  } else if (file.exists(proyecto)) {
    proyecto
  } else {
    usuario
  }
  mostrar_archivo <- function(archivo) {
    estado <- if (file.exists(archivo) && file.access(archivo, 4L) == 0L) "legible" else "no disponible"
    tags$dd(tags$code(archivo), paste("·", estado))
  }
  variables <- c("MS_TENANT_ID", "MS_CLIENT_ID", "MS_CLIENT_SECRET")

  tags$details(
    tags$summary("Diagnóstico de variables de entorno"),
    tags$p("El proceso hereda las variables de ControlAPPS. R puede leer estos archivos al arrancar."),
    tags$dl(
      tags$dt("Directorio inicial del DataPrep"), tags$dd(tags$code(directorio)),
      tags$dt("Archivo de sitio previsto"), mostrar_archivo(sitio),
      tags$dt("Archivo de usuario previsto"), mostrar_archivo(candidato)
    ),
    tags$p("Presencia en ControlAPPS antes de iniciar el DataPrep"),
    tags$ul(lapply(variables, function(variable) {
      estado <- if (nzchar(Sys.getenv(variable))) "presente" else "ausente"
      tags$li(tags$code(variable), paste("·", estado))
    })),
    tags$p("La presencia de una variable heredada no identifica el archivo ni confirma su valor en el proceso hijo.")
  )
}
