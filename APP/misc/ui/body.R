body <- bs4DashBody(
  includeCSS("https://raw.githubusercontent.com/HCamiloYateT/Compartido/refs/heads/main/Styles/style.css"),
  racafeForms::racafeFormsDependencies(),
  tags$head(tags$link(rel = "stylesheet", href = "tabla-vancouver.css")),
  use_waiter(),
  useShinyjs(),
  bs4TabItems(
    RegistroUI(ID_MOD_REGISTRO),
    ControlUI(ID_MOD_CONTROL)
    )
  )
