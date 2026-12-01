RegistroUI <- function(id) {
  ns <- NS(id)
  bs4TabItem(
    tabName = "TablaGeneral",
    fluidRow(
      bs4Card(title = "Registro de Aplicación", status = "white", solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(ns("guid"), "GUID", choices = character(),
                                        selected = character(), width = "100%",
                                        options = shinyWidgets::pickerOptions(title = "Seleccione una aplicación…",
                                                                               liveSearch = TRUE)),
              fluidRow(
                column(4, racafeForms::racafeInputText("APPtitle", "Nombre", readonly = TRUE, ns = ns)),
                column(4, racafeForms::racafeInputText("Titulo", "Título", readonly = TRUE, ns = ns)),
                column(4, racafeForms::racafeInputText("Link", "Enlace", readonly = TRUE, ns = ns))
              ),
              fluidRow(
                column(4, racafeForms::racafeInputText("RutaScript", "Ruta", placeholder = "Ruta del script",
                                                      required = TRUE, ns = ns)),
                column(4, racafeForms::racafeInputText("Descripcion", "Descripción", required = TRUE, ns = ns)),
                column(4, shinyWidgets::pickerInput(ns("Area"), "Área", choices = character(), multiple = TRUE,
                                                    width = "100%",
                                                    options = shinyWidgets::pickerOptions(
                                                      title = "Seleccione un área…", liveSearch = TRUE)))
              ),
              racafeForms::racafeActionBar(right = tagList(
                htmltools::tagAppendAttributes(
                  racafeForms::racafeButton("limpiar_formulario", NULL, icon = "eraser", variant = "secondary",
                                            title = "Limpiar", ns = ns), `aria-label` = "Limpiar"),
                htmltools::tagAppendAttributes(
                  racafeForms::racafeButton("agregar_registro", NULL, icon = "plus", title = "Agregar", ns = ns),
                  `aria-label` = "Agregar")
              ))
      )
    ),
    fluidRow(
      bs4Card(title = "Aplicaciones con Control", status = "white", solidHeader = TRUE,
              width = 12, collapsed = TRUE,
              tags$div(class = "controlapps-vancouver controlapps-registro",
                       racafeModulos::TablaVancouverUI(ns("tbl_registros")))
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
                                      selected = character())
      shinyWidgets::updatePickerInput(session, "Area",
                                      choices = if (!is.null(gr)) stats::setNames(gr$name, gr$name) else character(),
                                      selected = character())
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
      df$Acciones <- rep("", nrow(df))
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
          areas <- trimws(strsplit(valor, ",", fixed = TRUE)[[1]])
          tagList(lapply(areas[nzchar(areas)], function(area) {
            tags$span(class = "badge badge-light border controlapps-area", area)
          }))
        }),
        Acciones = list(cell = function(valor, i) {
          ruta <- df_apps()$RutaScript[[i]]
          racafeForms::racafeActionBar(wrap = FALSE, left = tagList(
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
      fila <- dplyr::filter(df_apps(), RutaScript == ruta)
      req(nrow(fila) == 1L)
      .fila_accion(fila)
      fila
    }

    observeEvent(input$editar_fila, {
      fila <- .seleccionar_fila(input$editar_fila)
      showModal(racafeForms::racafeModal(
        racafeForms::racafeInputText("edit_titulo", "Título", value = fila$Titulo[[1]], ns = ns),
        racafeForms::racafeInputText("edit_desc", "Descripción", value = fila$Descripcion[[1]],
                                     required = TRUE, ns = ns),
        racafeForms::racafeInputText("edit_ruta", "Ruta", value = fila$RutaScript[[1]], required = TRUE, ns = ns),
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
