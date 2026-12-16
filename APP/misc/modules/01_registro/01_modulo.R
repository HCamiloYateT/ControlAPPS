RegistroUI <- function(id) {
  ns <- NS(id)
  bs4TabItem(
    tabName = "TablaGeneral",
    racafeForms::racafeCard(
      title = "Registro de Aplicación",
      racafeForms::racafeInputSelect("guid", "Aplicación", choices = character(), empty = FALSE,
                                     placeholder = "Seleccione por GUID o título…", uppercase = FALSE, ns = ns),
      fluidRow(
        column(4, racafeForms::racafeInputText("APPtitle", "Nombre", readonly = TRUE, ns = ns)),
        column(4, racafeForms::racafeInputText("Titulo", "Título", readonly = TRUE, ns = ns)),
        column(4, racafeForms::racafeInputText("Link", "Enlace", readonly = TRUE, ns = ns))
      ),
      fluidRow(
        column(4, racafeForms::racafeInputText("RutaScript", "Ruta", placeholder = "Ruta del script",
                                              required = TRUE, ns = ns)),
        column(4, racafeForms::racafeInputText("Descripcion", "Descripción", required = TRUE, ns = ns)),
        column(4, racafeForms::racafeInputSelect("Area", "Área", choices = character(), multiple = TRUE,
                                                empty_label = "Seleccione un área…", ns = ns))
      ),
      racafeForms::racafeActionBar(right = tagList(
        racafeForms::racafeButton("limpiar_formulario", "Limpiar", icon = "eraser", variant = "secondary", ns = ns),
        racafeForms::racafeButton("agregar_registro", "Añadir", icon = "plus", ns = ns)
      ))
    ),
    htmltools::tagAppendAttributes(
      racafeForms::racafeCard(
        title = NULL,
        racafeShiny::racafeCollapsible(
          ns("tabla_registro"), "Aplicaciones con Control", open = FALSE,
          tags$div(class = "controlapps-vancouver controlapps-registro",
                   racafeModulos::TablaVancouverUI(ns("tbl_registros")))
        )
      ),
      class = "controlapps-registro-tabla"
    )
  )
}
Registro <- function(id, content_r, groups_r, trigger_apps) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    .fila_accion <- reactiveVal(NULL)
    .campos      <- c("APPtitle", "Titulo", "Link", "RutaScript", "Descripcion")
    .content_idx <- reactive({
      ct <- content_r()
      if (is.null(ct)) return(list())
      split(ct, ct$guid) |> lapply(\(x) x[1L, ])
    })
    
    # Formulario ----
    session$onFlushed(function() {
      apps <- isolate(.content_idx())
      gr <- isolate(groups_r())
      guids <- as.character(names(apps))
      titulos <- vapply(apps, function(fila) fila$title[[1]], character(1))
      opciones <- ifelse(is.na(titulos) | !nzchar(titulos), guids, paste(titulos, guids, sep = " · "))
      racafeForms::racafeUpdateSelect(session, "guid", choices = stats::setNames(guids, opciones),
                                     selected = character())
      racafeForms::racafeUpdateSelect(session, "Area", choices = if (!is.null(gr)) gr$name else character(),
                                     selected = character())
    }, once = TRUE)
    
    observeEvent(input$guid, {
      req(nzchar(input$guid %||% ""))
      fila <- .content_idx()[[input$guid]]
      if (is.null(fila)) return()
      updateTextInput(session, "APPtitle", value = fila$name  %||% "")
      updateTextInput(session, "Titulo",   value = fila$title %||% "")
      updateTextInput(session, "Link", value = .enlace_posit(fila[["vanity_url"]], fila$content_url))
    })
    
    # Datos de APPS ----
    df_apps <- reactive({
      trigger_apps()
      df <- CargarDatos("CONTROLAPPS")
      df$Link <- .enlaces_registrados(df, content_r())
      df$Acciones <- rep("", nrow(df))
      df
    })
    
    # Agregar Registro ----
    observeEvent(input$agregar_registro, {
      guid <- trimws(input$guid %||% "")
      contenido <- .content_idx()[[guid]]
      if (is.null(contenido)) {
        showNotification("Seleccione una aplicación disponible en Posit Connect.", type = "error")
        return()
      }
      nuevo <- tibble::tibble(
        guid        = guid,
        APPtitle    = contenido$name[[1]],
        Titulo      = contenido$title[[1]],
        Link        = .enlace_posit(contenido[["vanity_url"]], contenido$content_url),
        RutaScript  = trimws(input$RutaScript %||% ""),
        Descripcion = stringr::str_squish(input$Descripcion %||% ""),
        Area        = stringr::str_squish(paste(input$Area  %||% "", collapse = ", "))
      )
      if (anyNA(nuevo) || any(!nzchar(unlist(nuevo)))) {
        showNotification("Todos los campos son obligatorios.", type = "error"); return()
      }
      error_ruta <- validar_ruta_script(nuevo$RutaScript)
      if (!is.null(error_ruta)) {
        showNotification(error_ruta, type = "error"); return()
      }
      nuevo$RutaScript <- normalizePath(nuevo$RutaScript, mustWork = TRUE)
      registrados <- CargarDatos("CONTROLAPPS")
      if (nuevo$guid %in% registrados$guid) {
        showNotification("Esta aplicación ya está registrada.", type = "warning")
        return()
      }
      if (.ruta_ya_registrada(nuevo$RutaScript, registrados)) {
        showNotification("Esta ruta de script ya está registrada.", type = "warning"); return()
      }
      AgregarDatos(nuevo, "CONTROLAPPS")
      trigger_apps(trigger_apps() + 1L)
      showNotification("Registro agregado a la tabla.", type = "message")
      .limpiar()
    })
    
    # Limpiar formulario ----
    .limpiar <- function() {
      purrr::walk(.campos, ~ updateTextInput(session, .x, value = ""))
      racafeForms::racafeUpdateSelect(session, "guid", selected = character())
      racafeForms::racafeUpdateSelect(session, "Area", selected = character())
    }
    observeEvent(input$limpiar_formulario, .limpiar())
    
    # Tabla Vancouver ----
    racafeModulos::TablaVancouverServer(
      id = "tbl_registros",
      data = df_apps,
      columnas = c("guid", "APPtitle", "Titulo", "RutaScript", "Descripcion", "Area", "Acciones"),
      col_labels = list(guid = "GUID", APPtitle = "Nombre", Titulo = "Título", Descripcion = "Descripción",
                        Area = "Área", RutaScript = "Ruta del script"),
      col_specs = list(
        Titulo = list(cell = function(titulo, i) .enlace_app(df_apps()$Link[[i]], titulo, sin_enlace = titulo)),
        Area = list(cell = function(valor) {
          if (is.na(valor)) return("—")
          tagList(lapply(.separar_areas(valor), function(area) {
            tags$span(class = "badge badge-light border controlapps-area", area)
          }))
        }),
        Acciones = list(align = "right", cell = function(valor, i) {
          ruta <- df_apps()$RutaScript[[i]]
          racafeForms::racafeActionBar(wrap = FALSE, right = tagList(
            .boton_fila(ns("editar_fila"), ruta, "Editar", "pen", solo_icono = TRUE),
            .boton_fila(ns("eliminar_fila"), ruta, "Eliminar", "trash", "danger", solo_icono = TRUE)
          ))
        })
      ),
      sortable = FALSE,
      nombre_archivo = "registro_aplicaciones"
    )

    # Acciones de tabla ----
    .seleccionar_fila <- function(ruta) {
      req(is.character(ruta), length(ruta) == 1L)
      fila <- dplyr::filter(CargarDatos("CONTROLAPPS"), RutaScript == ruta)
      req(nrow(fila) == 1L)
      .fila_accion(fila)
      fila
    }

    observeEvent(input$editar_fila, {
      fila <- .seleccionar_fila(input$editar_fila)
      areas_actuales <- .separar_areas(fila$Area[[1]])
      opciones <- unique(c(groups_r()$name, areas_actuales))
      showModal(racafeForms::racafeModal(
        racafeForms::racafeInputText("edit_titulo", "Título", value = fila$Titulo[[1]], ns = ns),
        racafeForms::racafeInputText("edit_desc", "Descripción", value = fila$Descripcion[[1]],
                                     required = TRUE, ns = ns),
        racafeForms::racafeInputText("edit_ruta", "Ruta", value = fila$RutaScript[[1]], required = TRUE, ns = ns),
        racafeForms::racafeInputSelect("edit_area", "Área", choices = opciones, selected = areas_actuales,
                                      multiple = TRUE, empty_label = "Seleccione un área…",
                                      required = TRUE, ns = ns),
        title = "Editar registro",
        footer = racafeForms::racafeModalFooter(
          modalButton("Cancelar"),
          racafeForms::racafeButtonSave("guardar_edicion", "Guardar", ns = ns)
        )
      ))
    })

    observeEvent(input$eliminar_fila, {
      fila <- .seleccionar_fila(input$eliminar_fila)
      showModal(racafeForms::racafeModal(
        tags$p(fila$Titulo[[1]]),
        tags$p("Esta acción no se puede deshacer."),
        title = "¿Eliminar registro?",
        size = "aviso",
        footer = racafeForms::racafeModalFooter(
          modalButton("Cancelar"),
          racafeForms::racafeButtonDelete("confirmar_eliminar", "Sí, eliminar", ns = ns)
        )
      ))
    })

    observeEvent(input$guardar_edicion, {
      fila <- .fila_accion(); req(fila)
      nuevo_titulo <- stringr::str_squish(input$edit_titulo %||% "")
      nuevo_desc   <- stringr::str_squish(input$edit_desc   %||% "")
      nueva_ruta   <- trimws(input$edit_ruta %||% "")
      if (!nzchar(nuevo_desc) || !nzchar(nueva_ruta)) {
        showNotification("Descripción y ruta son obligatorios.", type = "error"); return()
      }
      areas <- unique(input$edit_area %||% character())
      opciones <- c(groups_r()$name, .separar_areas(fila$Area[[1]]))
      if (!length(areas) || anyNA(areas) || any(!nzchar(trimws(areas))) || !all(areas %in% opciones)) {
        showNotification("Seleccione al menos un área válida.", type = "error")
        return()
      }
      error_ruta <- validar_ruta_script(nueva_ruta)
      if (!is.null(error_ruta)) {
        showNotification(error_ruta, type = "error"); return()
      }
      nueva_ruta <- normalizePath(nueva_ruta, mustWork = TRUE)
      registrados <- CargarDatos("CONTROLAPPS")
      if (.ruta_ya_registrada(nueva_ruta, registrados, ruta_anterior = fila$RutaScript[[1]])) {
        showNotification("Esta ruta de script ya está registrada.", type = "warning")
        return()
      }
      df_editado <- tibble::tibble(
        guid        = fila$guid[[1]],
        APPtitle    = fila$APPtitle[[1]],
        Titulo      = nuevo_titulo,
        Link        = fila$Link[[1]],
        RutaScript  = nueva_ruta,
        Descripcion = nuevo_desc,
        Area        = paste(areas, collapse = ", ")
      )
      ReemplazarDatos(df_editado, "CONTROLAPPS", llaves = list(RutaScript = fila$RutaScript[[1]]))
      trigger_apps(trigger_apps() + 1L)
      .fila_accion(NULL); removeModal()
      showNotification("Registro actualizado.", type = "message")
    })
    
    observeEvent(input$confirmar_eliminar, {
      fila <- .fila_accion(); req(fila)
      EliminarDatos("CONTROLAPPS", llaves = list(RutaScript = fila$RutaScript[[1]]))
      trigger_apps(trigger_apps() + 1L)
      .fila_accion(NULL); removeModal()
      showNotification("Registro eliminado.", type = "message")
    })
  })
}
