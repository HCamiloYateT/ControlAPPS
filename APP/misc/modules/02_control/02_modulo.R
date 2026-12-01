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
    .stderr           <- reactiveVal("")
    .segundos_mostrados <- reactiveVal(NULL)
    .accion_pendiente <- reactiveVal(NULL)
    
    directorio <- Sys.getenv("CONTROLAPPS_DURACIONES_DIR", unset = RUTA_DURACIONES_CONTROL)
    if (!nzchar(directorio)) directorio <- RUTA_DURACIONES_CONTROL
    .recuperar_duraciones(directorio, tools::R_user_dir("ControlAPPS", "data"))
    archivos_duracion <- function() list.files(directorio, pattern = "\\.rds$", full.names = TRUE)
    duraciones <- reactivePoll(5000, session,
                               checkFunc = function() file.info(archivos_duracion())[, "mtime", drop = FALSE],
                               valueFunc = function() .leer_duraciones(archivos_duracion()))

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
      
      df$DuracionActualizacion <- .formato_duracion(duraciones()[as.character(df$guid)])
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
      inicio <- proc.time()[["elapsed"]]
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
      titulo <- fila$Titulo[[1]]
      .proc(p); .contenido_previo(contenido); .titulo_activo(titulo)
      .inicio_proceso(inicio)
      .stderr("")
      .segundos_mostrados(0)
      waiter::waiter_show(html = preloader_actualizar$html(titulo, 0), color = preloader_actualizar$color)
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
        if (stringr::str_to_upper(GRUPO_ADMIN) %in% stringr::str_to_upper(session$groups) &&
            isTRUE(tolower(tools::file_ext(fila$RutaScript[[1]])) == "r")) {
          .diagnostico_entorno_r(fila$RutaScript[[1]])
        },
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
      tryCatch(p$read_output(), error = function(e) NULL)
      stderr <- tryCatch(p$read_error(), error = function(e) "")
      if (nzchar(stderr)) {
        registro <- paste0(isolate(.stderr()), stderr)
        .stderr(substr(registro, max(1L, nchar(registro) - 16000L), nchar(registro)))
      }

      duracion <- floor(proc.time()[["elapsed"]] - .inicio_proceso())
      if (p$is_alive()) {
        if (!identical(duracion, isolate(.segundos_mostrados()))) {
          waiter::waiter_update(html = preloader_actualizar$html(.titulo_activo(), duracion))
          .segundos_mostrados(duracion)
        }
      } else {
        status <- tryCatch(p$get_exit_status(), error = function(e) NA_integer_)
        titulo <- .titulo_activo() %||% "la aplicación"
        waiter::waiter_hide()
        if (isTRUE(status == 0L)) {
          previo <- .contenido_previo()
          guid <- previo$guid[[1]]
          estado <- .estado_despliegue(previo, .contenido_posit(guid))
          if (estado == "desplegado") {
            guardado <- .guardar_duracion(directorio, guid, duracion)
            detalle <- if (!guardado) "La duración no se pudo guardar para mostrarla en la tabla."
            racafeForms::racafeAlert(session, "Aplicación actualizada",
                                     sprintf("%s se actualizó en %s.", titulo, .formato_duracion(duracion)),
                                     type = "success", details = detalle)
          } else {
            mensaje <- switch(
              estado,
              sin_cambio = "El DataPrep terminó sin un nuevo despliegue del GUID esperado.",
              sin_confirmacion = "El DataPrep terminó. No se pudo verificar el despliegue en Posit Connect."
            )
            showNotification(paste(titulo, mensaje), type = "warning")
          }
        } else {
          detalle <- .detalle_dataprep(isolate(.stderr()), status)
          showNotification(
            sprintf("Error al actualizar «%s» en %s: %s", titulo, .formato_duracion(duracion), detalle),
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
      columnas = c("Titulo", "Descripcion", "Link", "UltimaActualizacion", "DuracionActualizacion", "Acciones"),
      col_labels = list(Titulo = "Título", Descripcion = "Descripción", Link = "Enlace",
                        UltimaActualizacion = "Última actualización", DuracionActualizacion = "Duración última actualización"),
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
