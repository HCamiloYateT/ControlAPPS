# API de Posit Connect ----
.conectar_posit <- function() {
  servidor <- Sys.getenv("CONNECT_SERVER")
  clave <- Sys.getenv("CONNECT_HCYT_KEY")
  if (!nzchar(trimws(servidor)) || !nzchar(trimws(clave))) {
    message("[WARN] Falta configurar CONNECT_SERVER o CONNECT_HCYT_KEY.")
    return(NULL)
  }
  tryCatch(
    connectapi::connect(server = servidor, api_key = clave),
    error = function(e) {
      message("[WARN] Falló la conexión con la API de Posit Connect.")
      NULL
    }
  )
}

.consultar_posit <- function(conexion, consultar, recurso) {
  if (is.null(conexion)) return(NULL)
  tryCatch(
    consultar(conexion),
    error = function(e) {
      message(sprintf("[WARN] No se pudo consultar %s en Posit Connect.", recurso))
      NULL
    }
  )
}
