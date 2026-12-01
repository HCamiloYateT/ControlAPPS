ControlUI <- function(id) {
  ns <- NS(id)
  bs4TabItem(
    tabName = "Ejecucion",
    fluidRow(
      bs4Card(title = "Actualización de Aplicaciones", status = "white", solidHeader = TRUE,
              width = 12,
              racafeModulos::TablaReactable2UI(ns("tbl_ejecucion"))
      )
    )
  )
}
Control <- function(id, grp, content_r, trigger_apps, trigger_content) {
  moduleServer(id, function(input, output, session) {
    ns    <- session$ns
    grupo <- grp
    
    # Estado del proceso activo ----
    .proc             <- reactiveVal(NULL)
    .guid_activo      <- reactiveVal(NULL)
    .titulo_activo    <- reactiveVal(NULL)
    .inicio_proceso   <- reactiveVal(NULL)
    .log_lines        <- reactiveVal(character())
    .accion_pendiente <- reactiveVal(NULL)
    
    # Tabla ----
    df_ejecucion <- reactive({
      trigger_apps()
      df <- CargarDatos("CONTROLAPPS")
      
      # Filtro por area; GRUPO_ADMIN ve todo
      g <- stringr::str_to_upper(stringr::str_trim(grupo() %||% ""))
      if (g != stringr::str_to_upper(GRUPO_ADMIN)) {
        tiene_acceso <- vapply(df$Area, function(a) {
          areas <- stringr::str_trim(stringr::str_split(stringr::str_to_upper(a %||% ""), ",")[[1]])
          g %in% areas
        }, logical(1))
        df <- df[tiene_acceso, , drop = FALSE]
      }
      
      content <- content_r()
      if (!is.null(content)) {
        idx <- dplyr::select(content, guid, last_deployed_time)
        df  <- dplyr::left_join(df, idx, by = "guid")
        df$UltimaActualizacion <- str_to_sentence(format(df$last_deployed_time, "%A, %d de %B del %Y - %I:%M %p"))
        df$last_deployed_time  <- NULL
      } else {
        df$UltimaActualizacion <- rep(NA_character_, nrow(df))
      }
      
      df$Link <- ifelse(
        is.na(df$Link) | !nzchar(df$Link), "\u2014",
        paste0('<a href="', df$Link, '" target="_blank" rel="noopener">',
               htmltools::htmlEscape(df$Titulo), '</a>')
      )
      df$Actualizar <- paste0(
        '<button onclick="Shiny.setInputValue(\'', ns("actualizar_fila"), '\',\'',
        df$guid, '\',{priority:\'event\'});" class="btn btn-sm" ',
        'style="background:#C0392B;color:white;border:none;white-space:nowrap;">',
        '<i class="fas fa-arrows-rotate"></i> Actualizar</button>'
      )
      df$Verificar <- paste0(
        '<button onclick="Shiny.setInputValue(\'', ns("verificar_fila"), '\',\'',
        df$guid, '\',{priority:\'event\'});" class="btn btn-sm" ',
        'style="background:#6C757D;color:white;border:none;white-space:nowrap;">',
        '<i class="fas fa-check"></i> Verificar</button>'
      )
      df
    })
    
    # Actualizar app ----
    .actualizar_app <- function(fila) {
      ruta <- fila$RutaScript[1]
      # El servicio puede indicar la ruta al ejecutable del entorno compartido.
      cmd <- if (tolower(tools::file_ext(ruta)) == "py") {
        Sys.getenv("CONTROLAPPS_PYTHON", unset = "python3")
      } else {
        "Rscript"
      }
      p <- tryCatch(
        processx::process$new(cmd, args = ruta, stdout = "|", stderr = "|", cleanup = TRUE),
        error = function(e) {
          showNotification(paste0("No se pudo iniciar la actualización: ", e$message), type = "error")
          NULL
        }
      )
      if (is.null(p)) return(invisible(NULL))
      .proc(p); .guid_activo(fila$guid[1]); .titulo_activo(fila$Titulo[1])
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
      if (!is.null(.proc()) && .proc()$is_alive()) {
        showNotification("Ya hay una actualización en curso.", type = "warning"); return()
      }
      guid_sel <- input$actualizar_fila
      fila     <- dplyr::filter(df_ejecucion(), guid == guid_sel)
      req(nrow(fila) > 0)
      .accion_pendiente(list(tipo = "actualizar", guid = guid_sel, fila = fila))
      showModal(htmltools::tagAppendAttributes(
        modalDialog(
          title = "¿Actualizar esta app?",
          tags$p(fila$Titulo[1]),
          footer = tagList(
            modalButton("Cancelar"),
            racafeShiny::Boton(ns("confirmar_accion"), "Sí, actualizar",
                               icono = "arrows-rotate", color_fondo = "#C0392B")
          )
        ),
        class = "aviso"
      ))
    })
    
    # Click Verificar ----
    observeEvent(input$verificar_fila, {
      guid_sel <- input$verificar_fila
      fila     <- dplyr::filter(df_ejecucion(), guid == guid_sel)
      req(nrow(fila) > 0)
      .accion_pendiente(list(tipo = "verificar", guid = guid_sel, fila = fila))
      showModal(htmltools::tagAppendAttributes(
        modalDialog(
          title = "¿Verificar esta app?",
          tags$p(fila$Titulo[1]),
          footer = tagList(
            modalButton("Cancelar"),
            racafeShiny::Boton(ns("confirmar_accion"), "Sí, verificar",
                               icono = "check", color_fondo = "#6C757D")
          )
        ),
        class = "aviso"
      ))
    })
    
    # Confirmar accion ----
    observeEvent(input$confirmar_accion, {
      accion <- .accion_pendiente(); req(accion)
      removeModal()
      if (accion$tipo == "actualizar") .actualizar_app(accion$fila)
      else if (accion$tipo == "verificar") .verificar_app(accion$fila)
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
        if (status == 0L) {
          showNotification(
            paste0("La app \"", titulo, "\" se actualizó correctamente en ", duracion, " segundos."),
            type = "message"
          )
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
        .proc(NULL); .guid_activo(NULL); .titulo_activo(NULL); .inicio_proceso(NULL)
      }
    })
    
    # Tabla reactable ----
    racafeModulos::TablaReactable2(
      id             = "tbl_ejecucion",
      data           = df_ejecucion,
      titulo         = "Aplicaciones Registradas",
      id_col         = "guid",
      modo_seleccion = "ninguno",
      searchable     = TRUE,
      sortable       = FALSE,
      page_size      = 15L,
      columnas       = c("Titulo", "Descripcion", "Link", "UltimaActualizacion", "Verificar", "Actualizar"),
      col_specs      = list(
        Titulo              = reactable::colDef(name = "Título"),
        Descripcion         = reactable::colDef(name = "Descripción"),
        Link                = reactable::colDef(name = "Link", html = TRUE, width = 200),
        UltimaActualizacion = reactable::colDef(name = "Última Actualización", width = 160),
        Verificar           = reactable::colDef(name = "", html = TRUE, width = 130),
        Actualizar          = reactable::colDef(name = "", html = TRUE, width = 130)
      )
    )
  })
}