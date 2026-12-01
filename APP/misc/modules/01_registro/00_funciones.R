# Validación de scripts ----
# Valida que la ruta de un script exista y tenga extension .R o .py
validar_ruta_script <- function(ruta) {
  if (!nzchar(ruta))                      return("La ruta del script es obligatoria.")
  if (!grepl("\\.(R|r|py)$", ruta))      return("El script debe tener extensión .R o .py.")
  if (!file.exists(ruta))                 return(paste0("El archivo no existe: ", ruta))
  NULL
}
