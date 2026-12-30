body <- bs4Dash::bs4DashBody(
  .recursos_compartidos,
  racafeShiny::racafeLoaderUI(startup = FALSE, busy = TRUE,
    triggers = c(actualizar = "BTN_Actualizar", consultar = "demo-consultar",
                 guardar = "demo-guardar", validar = "demo-fallar"),
    animaciones = list(
      calculando = racafeShiny::racafePreloaderAnimado("general"),
      actualizar = racafeShiny::racafePreloaderAnimado("actualizar"),
      consultar = racafeShiny::racafePreloaderAnimado("consultar"),
      guardar = racafeShiny::racafePreloaderAnimado("guardar"),
      validar = racafeShiny::racafePreloaderAnimado("validar")
    )),
  bs4Dash::bs4TabItems(
    bs4Dash::bs4TabItem(tabName = "Inicio", shiny::tags$main(class = "template-main",
      shiny::h1(tit_app), shiny::textOutput("ultima_actualizacion"), .demo_ui("demo"))),
    bs4Dash::bs4TabItem(tabName = "TablaGeneral", shiny::tags$main(class = "template-main",
      shiny::h1("Importaciones"), racafeForms::racafePanel("Tabla de importaciones",
        shiny::p("Añada aquí su módulo de importaciones; no se consultan servicios externos.")))),
    bs4Dash::bs4TabItem(tabName = "SerieTiempo", shiny::tags$main(class = "template-main",
      shiny::h1("Serie de tiempo"), racafeForms::racafePanel("Histórico",
        shiny::p("Añada aquí su módulo de series de tiempo; no se consultan servicios externos."))))))
