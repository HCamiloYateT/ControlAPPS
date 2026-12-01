# Validación de asociaciones del catálogo ----
.ruta_ya_registrada <- function(ruta, registrados, ruta_anterior = NULL) {
  rutas <- registrados$RutaScript
  if (!is.null(ruta_anterior)) rutas <- rutas[which(rutas != ruta_anterior)]
  ruta %in% .rutas_registradas(rutas)
}
