function(input, output, session) {
  
  # Usuario y grupo ----
  usuario <- reactive({
    if (is.null(session$user)) "HCYATE" else stringr::str_to_upper(session$user)
  })
  grupo <- reactive({
    if (is.null(session$groups)) GRUPO_ADMIN else stringr::str_to_upper(session$groups)
  })
  .es_admin <- isolate(grupo()) == stringr::str_to_upper(GRUPO_ADMIN)

  
  # Reactivos ----
  
  # Posit Connect
  .trigger_content <- reactiveVal(0L)
  content_r <- reactive({
    .trigger_content()
    if (is.null(conexion_connect)) return(NULL)
    tryCatch(connectapi::get_content(conexion_connect), error = function(e) NULL)
  })
  groups_r <- reactive({
    if (is.null(conexion_connect)) return(NULL)
    tryCatch(connectapi::get_groups(conexion_connect), error = function(e) NULL)
  })
  
  # CONTROLAPPS
  .trigger_apps <- reactiveVal(0L)
  
  # Menu ----
  output$menu_principal <- renderMenu({
    bs4SidebarMenu(id = "menu_principal",
                   if (.es_admin) bs4SidebarMenuItem("Registro", tabName = "TablaGeneral", icon = icon("clipboard-list")),
                   bs4SidebarMenuItem("Control", tabName = "Ejecucion", icon = icon("gears"), selected = TRUE)
                   )
    })
  
  # Header ----
  output$user <- renderUI({
    racafeShiny::FormatearTexto(HTML(usuario()), negrita = TRUE, tamano_pct = 0.75,
                                alineacion = "center", color = "#999")
  })
  output$group <- renderUI({
    racafeShiny::FormatearTexto(HTML(grupo()), negrita = TRUE, tamano_pct = 0.75,
                                alineacion = "center", color = "#999")
  })
  
  # Modulos ----
  if (.es_admin) {
    Registro(ID_MOD_REGISTRO,
             content_r = content_r,
             groups_r = groups_r,
             trigger_apps = .trigger_apps)}
  
  Control(ID_MOD_CONTROL,
          grp = grupo,
          content_r = content_r,
          trigger_apps = .trigger_apps,
          trigger_content = .trigger_content)
}