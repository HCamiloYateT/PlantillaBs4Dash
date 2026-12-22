body <- bs4Dash::bs4DashBody(
  .assets,
  shiny::includeCSS("www/template.css"),
  # Interacciones de Compartido: tooltips, también con el nombre de cada opción del sidebar colapsado.
  shiny::tags$span(hidden = NA, `data-rf-interactions` = "true"),
  shiny::includeScript("www/compartido/Scripts/interactions.js"),
  racafeShiny::racafeLoaderUI(startup = FALSE, busy = TRUE,
    triggers = c(actualizar = "BTN_Actualizar", consultar = "demo-consultar",
                 guardar = "demo-guardar", validar = "demo-fallar")),
  bs4Dash::bs4TabItems(
    bs4Dash::bs4TabItem(tabName = "Inicio", shiny::tags$main(class = "template-main",
      shiny::h1(tit_app), shiny::textOutput("ultima_actualizacion"), .demo_ui("demo"))),
    bs4Dash::bs4TabItem(tabName = "TablaGeneral", shiny::tags$main(class = "template-main",
      shiny::h1("Importaciones"), racafeForms::racafePanel("Tabla de importaciones",
        shiny::p("Añada aquí su módulo de importaciones; no se consultan servicios externos.")))),
    bs4Dash::bs4TabItem(tabName = "SerieTiempo", shiny::tags$main(class = "template-main",
      shiny::h1("Serie de tiempo"), racafeForms::racafePanel("Histórico",
        shiny::p("Añada aquí su módulo de series de tiempo; no se consultan servicios externos."))))))
