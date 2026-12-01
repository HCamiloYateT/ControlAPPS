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
