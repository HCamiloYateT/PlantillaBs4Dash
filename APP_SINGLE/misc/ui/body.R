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
  shiny::tags$main(class = "template-main",
    shiny::h1(tit_app), shiny::p("Formulario corporativo y resultados locales, sin navegación lateral."),
    shiny::textOutput("ultima_actualizacion"), .demo_ui("demo")))
