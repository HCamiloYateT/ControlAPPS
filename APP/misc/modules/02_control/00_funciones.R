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
