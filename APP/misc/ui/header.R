header <- bs4DashNavbar(status = "white", border = FALSE, sidebarIcon = icon("bars"),
                        title = dashboardBrand(title = tit_app,
                                               href = "https://analitica.racafe.com/PortalAnalitica/",
                                               image = "https://raw.githubusercontent.com/HCamiloYateT/Compartido/refs/heads/main/img/logo2.png"),
                        controlbarIcon = icon("gears"),
                        leftUi = tagList(
                          tags$li(class = "dropdown controlapps-sesion",
                                  tags$span(uiOutput("user")),
                                  tags$span(class = "controlapps-sesion-separador", "|"),
                                  tags$span(uiOutput("group"))
                                  )
                          )
                        )
