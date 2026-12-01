body <- bs4DashBody(
  includeCSS(paste0(URL_RECURSOS_COMPARTIDOS, "/Styles/style.css")),
  includeCSS(paste0(URL_RECURSOS_COMPARTIDOS, "/Styles/controlapps.css")),
  includeScript(paste0(URL_RECURSOS_COMPARTIDOS, "/Scripts/shiny-row-actions.js")),
  racafeForms::racafeFormsDependencies(),
  use_waiter(),
  useShinyjs(),
  bs4TabItems(
    RegistroUI(ID_MOD_REGISTRO),
    ControlUI(ID_MOD_CONTROL)
    )
  )
