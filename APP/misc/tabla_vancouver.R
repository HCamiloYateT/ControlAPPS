# Celdas compartidas de Tabla Vancouver ----
.enlace_app <- function(url, etiqueta) {
  if (is.na(url) || !grepl("^https?://", url, ignore.case = TRUE)) return("—")
  shiny::tags$a(href = url, target = "_blank", rel = "noopener noreferrer", etiqueta)
}

.boton_fila <- function(id, valor, etiqueta, icono, variante = "secondary") {
  evento <- paste0("Shiny.setInputValue(", jsonlite::toJSON(id, auto_unbox = TRUE), ",",
                   jsonlite::toJSON(valor, auto_unbox = TRUE), ",{priority:'event'});")
  boton <- racafeForms::racafeButton(id, etiqueta, icon = icono, variant = variante, size = "xs")
  # El evento transmite la clave de la fila y evita IDs duplicados en la tabla.
  htmltools::tagQuery(boton)$removeAttrs("id")$removeClass("action-button")$addAttrs(onclick = evento)$allTags()
}
