ControlUI <- function(id) {
  ns <- NS(id)
  bs4TabItem(
    tabName = "Ejecucion",
    racafeForms::racafeCard(
      title = "Actualización de Aplicaciones",
      tags$div(class = "controlapps-vancouver", racafeModulos::TablaVancouverUI(ns("tbl_ejecucion")))
    )
  )
}
Control <- function(id, grp, content_r, trigger_apps, trigger_content) {
  moduleServer(id, function(input, output, session) {
    ns    <- session$ns
    grupo <- grp
    
    # Estado del proceso activo ----
    .proc             <- reactiveVal(NULL)
    .contenido_previo <- reactiveVal(NULL)
    .titulo_activo    <- reactiveVal(NULL)
    .inicio_proceso   <- reactiveVal(NULL)
    .log_lines        <- reactiveVal(character())
    .accion_pendiente <- reactiveVal(NULL)
    
    # Tabla ----
    df_ejecucion <- reactive({
      trigger_apps()
      df <- CargarDatos("CONTROLAPPS")
      
      # Filtrar por las áreas de la sesión.
      grupos <- stringr::str_to_upper(stringr::str_trim(grupo() %||% ""))
      if (!stringr::str_to_upper(GRUPO_ADMIN) %in% grupos) {
        tiene_acceso <- vapply(df$Area, function(a) {
          areas <- stringr::str_trim(stringr::str_split(stringr::str_to_upper(a %||% ""), ",")[[1]])
          any(grupos %in% areas, na.rm = TRUE)
        }, logical(1))
        df <- df[tiene_acceso, , drop = FALSE]
      }

      content <- content_r()
      df$Link <- .enlaces_registrados(df, content)
      if (!is.null(content)) {
        idx <- dplyr::distinct(dplyr::select(content, guid, last_deployed_time), guid, .keep_all = TRUE)
        df  <- dplyr::left_join(df, idx, by = "guid")
        df$UltimaActualizacion <- .fecha_actualizacion(df$last_deployed_time)
        df$last_deployed_time  <- NULL
      } else {
        df$UltimaActualizacion <- rep(NA_character_, nrow(df))
      }
      
      df$Acciones <- rep("", nrow(df))
      df
    })
    
    # Actualizar app ----
    .actualizar_app <- function(fila) {
      if (!is.null(.proc())) {
        showNotification("Ya hay una actualización en curso.", type = "warning")
        return(invisible(NULL))
      }

      guid <- fila$guid[[1]]
      ruta <- fila$RutaScript[[1]]
      registrados <- CargarDatos("CONTROLAPPS")
      if (!.asociacion_actualizacion(registrados, guid, ruta)) {
        showNotification("La asociación entre aplicación y DataPrep cambió o está duplicada.", type = "error")
        return(invisible(NULL))
      }
      error_ruta <- validar_ruta_script(ruta)
      if (!is.null(error_ruta)) {
        showNotification(error_ruta, type = "error")
        return(invisible(NULL))
      }

      contenido <- .contenido_posit(guid)
      if (is.null(contenido) || !"last_deployed_time" %in% names(contenido)) {
        showNotification("No se pudo validar el GUID registrado en Posit Connect.", type = "error")
        return(invisible(NULL))
      }
      # El servicio puede indicar la ruta al ejecutable del entorno compartido.
      cmd <- if (tolower(tools::file_ext(ruta)) == "py") {
        Sys.getenv("CONTROLAPPS_PYTHON", unset = "python3")
      } else {
        "Rscript"
      }
      p <- tryCatch({
        ruta <- normalizePath(ruta, mustWork = TRUE)
        processx::process$new(cmd, args = ruta, wd = dirname(ruta),
                              env = c("current", CONTROLAPPS_TARGET_GUID = guid),
                              stdout = "|", stderr = "|", cleanup = TRUE)
      },
        error = function(e) {
          showNotification(paste0("No se pudo iniciar la actualización: ", e$message), type = "error")
          NULL
        }
      )
      if (is.null(p)) return(invisible(NULL))
      .proc(p); .contenido_previo(contenido); .titulo_activo(fila$Titulo[[1]])
      .inicio_proceso(Sys.time()); .log_lines(character())
      waiter_show(html = preloader_actualizar$html, color = preloader_actualizar$color)
    }
    
    # Verificar app: toggle valid del dia ----
    .verificar_app <- function(fila) {
      guid_sel  <- fila$guid[1]
      titulo    <- fila$Titulo[1]
      fecha     <- Sys.Date()
      fechahora <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      usr_actual <- if (is.null(session$user)) "desconocido" else session$user
      
      valid_hoy <- CargarDatos("ANCTRLAPPS") |>
        dplyr::mutate(Fecha = lubridate::as_datetime(Fecha)) |>
        dplyr::filter(as.Date(Fecha) == fecha, guid == guid_sel) |>
        dplyr::pull(valid)
      
      nuevo_valid <- if (length(valid_hoy) < 1L) TRUE else !valid_hoy[1]
      registro <- tibble::tibble(
        Fecha     = as.character(fecha),
        FechaHora = fechahora,
        guid      = guid_sel,
        usr       = usr_actual,
        valid     = as.numeric(nuevo_valid)
      )
      ReemplazarDatos(registro, "ANCTRLAPPS",
                      llaves = list(Fecha = as.character(fecha), guid = guid_sel))
      showNotification(
        if (nuevo_valid) paste0("App \"", titulo, "\" marcada como verificada.")
        else             paste0("Verificación de la app \"", titulo, "\" retirada."),
        type = "message"
      )
    }
    
    # Click Actualizar ----
    observeEvent(input$actualizar_fila, {
      if (!is.null(.proc())) {
        showNotification("Ya hay una actualización en curso.", type = "warning"); return()
      }
      guid_sel <- input$actualizar_fila
      req(is.character(guid_sel), length(guid_sel) == 1L)
      fila <- dplyr::filter(df_ejecucion(), guid == guid_sel)
      if (nrow(fila) != 1L) {
        showNotification("El registro cambió o está duplicado. Recargue la tabla.", type = "error")
        return()
      }
      .accion_pendiente(list(tipo = "actualizar", guid = guid_sel, fila = fila))
      showModal(racafeForms::racafeModal(
        tags$p(fila$Titulo[1]),
        title = "¿Actualizar esta app?",
        size = "aviso",
        footer = racafeForms::racafeModalFooter(
          modalButton("Cancelar"),
          racafeForms::racafeButton("confirmar_accion", "Sí, actualizar", icon = "arrows-rotate",
                                    variant = "primary", ns = ns)
        )
      ))
    })
    
    # Click Verificar ----
    observeEvent(input$verificar_fila, {
      guid_sel <- input$verificar_fila
      fila     <- dplyr::filter(df_ejecucion(), guid == guid_sel)
      req(nrow(fila) > 0)
      .accion_pendiente(list(tipo = "verificar", guid = guid_sel, fila = fila))
      showModal(racafeForms::racafeModal(
        tags$p(fila$Titulo[1]),
        title = "¿Verificar esta app?",
        size = "aviso",
        footer = racafeForms::racafeModalFooter(
          modalButton("Cancelar"),
          racafeForms::racafeButton("confirmar_accion", "Sí, verificar", icon = "check",
                                    variant = "secondary", ns = ns)
        )
      ))
    })
    
    # Confirmar accion ----
    observeEvent(input$confirmar_accion, {
      accion <- .accion_pendiente(); req(accion)
      removeModal()
      if (accion$tipo == "actualizar") {
        trigger_apps(trigger_apps() + 1L)
        guid_sel <- accion$fila$guid[[1]]
        ruta_sel <- accion$fila$RutaScript[[1]]
        fila <- dplyr::filter(df_ejecucion(), guid == guid_sel, RutaScript == ruta_sel)
        if (nrow(fila) == 1L) {
          .actualizar_app(fila)
        } else {
          showNotification("El registro cambió o ya no está disponible para su área.", type = "error")
        }
      } else if (accion$tipo == "verificar") {
        .verificar_app(accion$fila)
      }
      .accion_pendiente(NULL)
    })
    
    # Polling stdout/stderr cada 500ms ----
    observe({
      p <- .proc(); req(!is.null(p))
      invalidateLater(500, session)
      nuevas <- tryCatch({
        out    <- p$read_output()
        err    <- p$read_error()
        lineas <- c(
          if (nzchar(out)) strsplit(out, "\n")[[1]] else character(),
          if (nzchar(err)) paste0("[ERR] ", strsplit(err, "\n")[[1]]) else character()
        )
        lineas[nzchar(lineas)]
      }, error = function(e) character())
      if (length(nuevas) > 0L) .log_lines(c(.log_lines(), nuevas))
      
      if (!p$is_alive()) {
        status   <- tryCatch(p$get_exit_status(), error = function(e) -1L)
        titulo   <- .titulo_activo() %||% "la aplicación"
        duracion <- round(as.numeric(difftime(Sys.time(), .inicio_proceso(), units = "secs")))
        waiter_hide()
        if (isTRUE(status == 0L)) {
          previo <- .contenido_previo()
          estado <- .estado_despliegue(previo, .contenido_posit(previo$guid[[1]]))
          mensaje <- switch(
            estado,
            desplegado = paste0("Posit Connect registra un nuevo despliegue de \"", titulo, "\"."),
            sin_cambio = paste0("El DataPrep de \"", titulo, "\" terminó sin un nuevo despliegue del GUID esperado."),
            sin_confirmacion = paste0("El DataPrep de \"", titulo, "\" terminó. No se pudo verificar Posit Connect.")
          )
          showNotification(mensaje, type = if (estado == "desplegado") "message" else "warning")
        } else {
          ult_err <- tail(grep("^\\[ERR\\]", .log_lines(), value = TRUE), 1L)
          detalle <- if (length(ult_err) > 0L) sub("^\\[ERR\\] ", "", ult_err)
          else                       paste0("código de salida ", status)
          showNotification(
            paste0("Error al actualizar la app \"", titulo, "\": ", detalle,
                   " (", duracion, " segundos)"),
            type = "error", duration = NULL
          )
        }
        # Refresca contenido de Connect y tabla tras el deploy
        trigger_content(trigger_content() + 1L)
        trigger_apps(trigger_apps() + 1L)
        .proc(NULL); .contenido_previo(NULL); .titulo_activo(NULL); .inicio_proceso(NULL)
      }
    })
    
    # Tabla Vancouver ----
    racafeModulos::TablaVancouverServer(
      id = "tbl_ejecucion",
      data = df_ejecucion,
      columnas = c("Titulo", "Descripcion", "Link", "UltimaActualizacion", "Acciones"),
      col_labels = list(Titulo = "Título", Descripcion = "Descripción", Link = "Enlace",
                        UltimaActualizacion = "Última actualización"),
      col_specs = list(
        Link = list(cell = function(url, i) .enlace_app(url, df_ejecucion()$Titulo[[i]])),
        Acciones = list(align = "right", cell = function(valor, i) {
          guid <- df_ejecucion()$guid[[i]]
          racafeForms::racafeActionBar(right = tagList(
            .boton_fila(ns("verificar_fila"), guid, "Verificar", "check"),
            .boton_fila(ns("actualizar_fila"), guid, "Actualizar", "arrows-rotate", "primary")
          ))
        })
      ),
      sortable = FALSE,
      nombre_archivo = "control_aplicaciones"
    )
  })
}
