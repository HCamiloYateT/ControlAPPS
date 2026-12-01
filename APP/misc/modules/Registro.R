RegistroUI <- function(id) {
  ns <- NS(id)
  bs4TabItem(
    tabName = "TablaGeneral",
    fluidRow(
      bs4Card(title = "Registro de Aplicación", status = "white", solidHeader = TRUE, width = 12,
              racafeShiny::ListaDesplegable(inputId = "guid", "GUID", choices = character(0),
                                            multiple = FALSE, ns = ns, selected = NULL),
              fluidRow(
                column(4, shinyjs::disabled(textInput(ns("APPtitle"), "Nombre",  placeholder = "Se completa al seleccionar GUID"))),
                column(4, shinyjs::disabled(textInput(ns("Titulo"),   "Título",  placeholder = "Se completa al seleccionar GUID"))),
                column(4, shinyjs::disabled(textInput(ns("Link"),     "Link",    placeholder = "Se completa al seleccionar GUID")))
              ),
              fluidRow(
                column(4, textInput(ns("RutaScript"),  "Ruta",        placeholder = "Ruta del script")),
                column(4, textInput(ns("Descripcion"), "Descripción", placeholder = "Ej: Reporte mensual de cartera")),
                column(4, racafeShiny::ListaDesplegable(inputId = "Area", "Área", choices = character(0),
                                                        multiple = TRUE, ns = ns, selected = NULL))
              ),
              tags$div(style = "display:flex; gap:8px;",
                       racafeShiny::Boton(ns("agregar_registro"),   "Agregar", icono = "plus",   align = "left", color_fondo = "#C0392B"),
                       racafeShiny::Boton(ns("limpiar_formulario"), "Limpiar", icono = "eraser", align = "left", color_fondo = "#6C757D")
              )
      )
    ),
    fluidRow(
      bs4Card(title = "Aplicaciones con Control", status = "white", solidHeader = TRUE,
              width = 12, collapsed = TRUE,
              racafeModulos::TablaReactable2UI(ns("tbl_registros"))
      )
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
      ct <- isolate(content_r())
      gr <- isolate(groups_r())
      shinyWidgets::updatePickerInput(session, "guid",
                                      choices  = if (!is.null(ct)) stats::setNames(ct$guid, ct$guid) else character(),
                                      selected = NULL)
      shinyWidgets::updatePickerInput(session, "Area",
                                      choices  = if (!is.null(gr)) stats::setNames(gr$name, gr$name) else character())
    }, once = TRUE)
    
    observeEvent(input$guid, {
      req(nzchar(input$guid %||% ""))
      fila <- .content_idx()[[input$guid]]
      if (is.null(fila)) return()
      updateTextInput(session, "APPtitle", value = fila$name  %||% "")
      updateTextInput(session, "Titulo",   value = fila$title %||% "")
      updateTextInput(session, "Link",     value = stringr::str_replace(
        fila$vanity_url %||% fila$content_url %||% "",
        stringr::fixed(URL_CONNECT_INTERNA), URL_CONNECT_PUBLICA
      ))
    })
    
    # Datos de APPS ----
    df_apps <- reactive({
      trigger_apps()
      df <- CargarDatos("CONTROLAPPS")
      df$Editar   <- rep("btn", nrow(df))
      df$Eliminar <- rep("btn", nrow(df))
      df
    })
    
    # Agregar Registro ----
    observeEvent(input$agregar_registro, {
      nuevo <- tibble::tibble(
        guid        = stringr::str_squish(input$guid        %||% ""),
        APPtitle    = stringr::str_squish(input$APPtitle    %||% ""),
        Titulo      = stringr::str_squish(input$Titulo      %||% ""),
        Link        = stringr::str_squish(input$Link        %||% ""),
        RutaScript  = stringr::str_squish(input$RutaScript  %||% ""),
        Descripcion = stringr::str_squish(input$Descripcion %||% ""),
        Area        = stringr::str_squish(paste(input$Area  %||% "", collapse = ", "))
      )
      if (any(!nzchar(unlist(nuevo)))) {
        showNotification("Todos los campos son obligatorios.", type = "error"); return()
      }
      error_ruta <- validar_ruta_script(nuevo$RutaScript)
      if (!is.null(error_ruta)) {
        showNotification(error_ruta, type = "error"); return()
      }
      if (nuevo$RutaScript %in% df_apps()$RutaScript) {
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
      shinyWidgets::updatePickerInput(session, "guid", selected = character())
      shinyWidgets::updatePickerInput(session, "Area", selected = character())
    }
    observeEvent(input$limpiar_formulario, .limpiar())
    
    # Tabla ----
    tabla_registros <- racafeModulos::TablaReactable2(
      id             = "tbl_registros",
      data           = df_apps,
      titulo         = "Registros",
      id_col         = "guid",
      modo_seleccion = "celda",
      cols_activos   = c("Editar", "Eliminar"),
      searchable     = TRUE,
      sortable       = FALSE,
      page_size      = 15L,
      columnas       = NULL,
      col_specs      = list(
        Descripcion = reactable::colDef(name = "Descripción"),
        Link = reactable::colDef(
          name = "Link", html = TRUE, width = 90,
          cell = function(value) {
            if (is.na(value) || !nzchar(value)) return("\u2014")
            as.character(tags$a(href = value, target = "_blank", rel = "noopener", "Abrir"))
          }
        ),
        Editar = reactable::colDef(
          name = "", html = TRUE, width = 50,
          cell = function(value) {
            as.character(tags$span(style = "cursor:pointer;color:#1D4ED8;", title = "Editar", icon("pen")))
          }
        ),
        Eliminar = reactable::colDef(
          name = "", html = TRUE, width = 50,
          cell = function(value) {
            as.character(tags$span(style = "cursor:pointer;color:#C0392B;", title = "Eliminar", icon("trash")))
          }
        )
      )
    )
    
    # Acciones de tabla: Editar / Eliminar ----
    observeEvent(tabla_registros$seleccion(), {
      sel <- tabla_registros$seleccion()
      req(sel)
      .fila_accion(sel$fila)
      
      if (sel$col == "Editar") {
        showModal(htmltools::tagAppendAttributes(
          modalDialog(
            title = "Editar Registro",
            textInput(ns("edit_titulo"), "Título",      value = sel$fila$Titulo[[1]],     width = "100%"),
            textInput(ns("edit_desc"),   "Descripción", value = sel$fila$Descripcion[[1]], width = "100%"),
            textInput(ns("edit_ruta"),   "Ruta",        value = sel$fila$RutaScript[[1]], width = "100%"),
            footer = tagList(
              modalButton("Cancelar"),
              racafeShiny::Boton(ns("guardar_edicion"), "Guardar", icono = "save", color_fondo = "#C0392B")
            )
          ),
          class = "subventana3"
        ))
      } else if (sel$col == "Eliminar") {
        showModal(htmltools::tagAppendAttributes(
          modalDialog(
            title = "¿Eliminar registro?",
            tags$p(sel$fila$Titulo[[1]]),
            tags$p(style = "color:#6c757d;font-size:0.85em;margin-bottom:0;",
                   "Esta acción no se puede deshacer."),
            footer = tagList(
              modalButton("Cancelar"),
              racafeShiny::Boton(ns("confirmar_eliminar"), "Sí, eliminar", icono = "trash", color_fondo = "#dc3545")
            )
          ),
          class = "aviso"
        ))
      }
    })
    
    observeEvent(input$guardar_edicion, {
      fila <- .fila_accion(); req(fila)
      nuevo_titulo <- stringr::str_squish(input$edit_titulo %||% "")
      nuevo_desc   <- stringr::str_squish(input$edit_desc   %||% "")
      nueva_ruta   <- stringr::str_squish(input$edit_ruta   %||% "")
      if (!nzchar(nuevo_desc) || !nzchar(nueva_ruta)) {
        showNotification("Descripción y ruta son obligatorios.", type = "error"); return()
      }
      error_ruta <- validar_ruta_script(nueva_ruta)
      if (!is.null(error_ruta)) {
        showNotification(error_ruta, type = "error"); return()
      }
      df_editado <- tibble::tibble(
        guid        = fila$guid[[1]],
        APPtitle    = fila$APPtitle[[1]],
        Titulo      = nuevo_titulo,
        Link        = fila$Link[[1]],
        RutaScript  = nueva_ruta,
        Descripcion = nuevo_desc,
        Area        = fila$Area[[1]]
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