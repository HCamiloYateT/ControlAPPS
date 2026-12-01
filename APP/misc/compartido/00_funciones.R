# Escritura de registros ----
EliminarDatos <- function(tabla, llaves, bd = Sys.getenv("DB_NAME")) {
  if (!is.list(llaves) || length(llaves) == 0) {
    .error_bd("EliminarDatos - `llaves` no contiene criterios de eliminacion",
              "enviar una lista nombrada con al menos una llave")
  }
  if (!is.character(tabla) || length(tabla) != 1 || nchar(tabla) == 0) {
    .error_bd("EliminarDatos - `tabla` no es un nombre valido", "usar un nombre de tabla no vacio")
  }
  
  con <- ConectarBD(bd = bd)
  on.exit(DBI::dbDisconnect(con))
  
  # Escapa comillas simples en los valores para evitar romper el SQL
  condiciones <- mapply(
    function(col, val) sprintf("%s = '%s'", col, gsub("'", "''", val)),
    names(llaves), llaves
  )
  where_sql  <- paste(condiciones, collapse = " AND ")
  delete_sql <- sprintf("DELETE FROM %s WHERE %s", tabla, where_sql)
  
  tryCatch(
    DBI::dbExecute(con, delete_sql),
    error = function(e) {
      .error_bd(
        sprintf("EliminarDatos - fallo el DELETE en tabla '%s' (%s)", tabla, conditionMessage(e)),
        "validar llaves, permisos y existencia de los registros"
      )
    }
  )
  invisible(TRUE)
}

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

# Validación de scripts ----
# Valida que la ruta de un script exista y tenga extension .R o .py
validar_ruta_script <- function(ruta) {
  if (length(ruta) != 1L || is.na(ruta) || !nzchar(ruta)) return("La ruta del script es obligatoria.")
  if (!grepl("\\.(r|py)$", ruta, ignore.case = TRUE)) return("El script debe tener extensión .R o .py.")
  if (!file.exists(ruta) || dir.exists(ruta)) return(paste0("El archivo no existe: ", ruta))
  if (file.access(ruta, 4L) != 0L) return(paste0("No se puede leer el script: ", ruta))
  NULL
}

.rutas_registradas <- function(rutas) {
  vapply(rutas, function(ruta) {
    if (is.na(ruta) || !nzchar(ruta)) return(NA_character_)
    normalizePath(ruta, mustWork = FALSE)
  }, character(1), USE.NAMES = FALSE)
}
