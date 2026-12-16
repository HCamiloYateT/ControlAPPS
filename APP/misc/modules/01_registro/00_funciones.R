# Validación de asociaciones del catálogo ----
.ruta_ya_registrada <- function(ruta, registrados, ruta_anterior = NULL) {
  rutas <- registrados$RutaScript
  if (!is.null(ruta_anterior)) rutas <- rutas[which(rutas != ruta_anterior)]
  ruta %in% .rutas_registradas(rutas)
}

.separar_areas <- function(valor) {
  if (is.na(valor)) return(character())
  areas <- trimws(strsplit(valor, ",", fixed = TRUE)[[1L]])
  unique(areas[nzchar(areas)])
}
