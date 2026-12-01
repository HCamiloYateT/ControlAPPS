# Celdas compartidas de Tabla Vancouver ----
.enlace_app <- function(url, etiqueta, sin_enlace = "—") {
  if (is.na(url) || !grepl("^https?://", url, ignore.case = TRUE)) return(sin_enlace)
  shiny::tags$a(href = url, target = "_blank", rel = "noopener noreferrer", etiqueta)
}

.boton_fila <- function(id, valor, etiqueta, icono, variante = "secondary", solo_icono = FALSE) {
  evento <- paste0("Shiny.setInputValue(", jsonlite::toJSON(id, auto_unbox = TRUE), ",",
                   jsonlite::toJSON(valor, auto_unbox = TRUE), ",{priority:'event'});")
  boton <- racafeForms::racafeButton(id, if (!solo_icono) etiqueta, icon = icono, variant = variante,
                                     size = "xs", title = etiqueta)
  boton <- htmltools::tagAppendAttributes(boton, `aria-label` = etiqueta)
  # El evento transmite la clave de la fila y evita IDs duplicados en la tabla.
  htmltools::tagQuery(boton)$removeAttrs("id")$removeClass("action-button")$addAttrs(onclick = evento)$allTags()
}

.fecha_actualizacion <- function(fecha) {
  zona <- "America/Bogota"
  fecha <- lubridate::as_datetime(fecha, tz = "UTC")
  dias <- c("domingo", "lunes", "martes", "miércoles", "jueves", "viernes", "sábado")
  meses <- c("enero", "febrero", "marzo", "abril", "mayo", "junio",
             "julio", "agosto", "septiembre", "octubre", "noviembre", "diciembre")
  dia <- as.integer(format(fecha, "%w", tz = zona)) + 1L
  mes <- as.integer(format(fecha, "%m", tz = zona))
  resultado <- sprintf("%s, %s de %s de %s · %s", dias[dia], format(fecha, "%d", tz = zona),
                       meses[mes], format(fecha, "%Y", tz = zona), format(fecha, "%H:%M", tz = zona))
  resultado[is.na(fecha)] <- NA_character_
  resultado
}
