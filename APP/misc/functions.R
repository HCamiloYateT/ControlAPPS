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
