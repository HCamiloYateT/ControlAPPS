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

# Metadatos y enlaces de contenido ----
.contenido_posit <- function(guid) {
  datos <- .consultar_posit(conexion_connect, function(cliente) connectapi::get_content(cliente, guid = guid),
                           "la aplicación registrada")
  if (is.null(datos)) return(NULL)
  fila <- datos[!is.na(datos$guid) & datos$guid == guid, , drop = FALSE]
  if (nrow(fila) == 1L) fila else NULL
}

.enlace_posit <- function(vanity_url, content_url) {
  for (url in trimws(c(vanity_url, content_url))) {
    if (is.na(url) || !nzchar(url) || grepl("[[:space:]]", url, perl = TRUE)) next
    if (startsWith(url, "/") && !startsWith(url, "//")) return(paste0(URL_CONNECT_PUBLICA, url))
    if (!grepl("^https?://[^/[:space:]]+(/|$)", url, ignore.case = TRUE)) next
    if (identical(url, URL_CONNECT_INTERNA) || startsWith(url, paste0(URL_CONNECT_INTERNA, "/"))) {
      return(paste0(URL_CONNECT_PUBLICA, substring(url, nchar(URL_CONNECT_INTERNA) + 1L)))
    }
    return(url)
  }
  ""
}

.enlaces_registrados <- function(registros, contenido) {
  if (is.null(contenido)) return(registros$Link)
  indices <- match(registros$guid, contenido$guid)
  vapply(seq_along(indices), function(i) {
    indice <- indices[[i]]
    if (is.na(indice)) return(as.character(registros$Link[[i]]))
    enlace <- .enlace_posit(contenido[["vanity_url"]][indice], contenido$content_url[indice])
    if (nzchar(enlace)) enlace else as.character(registros$Link[[i]])
  }, character(1))
}
