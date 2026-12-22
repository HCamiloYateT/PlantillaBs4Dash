body <- bs4Dash::bs4DashBody(
  .assets,
  shiny::includeCSS("www/template.css"),
  # Interacciones de Compartido: tooltips, también con el nombre de cada opción del sidebar colapsado.
  shiny::tags$span(hidden = NA, `data-rf-interactions` = "true"),
  shiny::includeScript("www/compartido/Scripts/interactions.js"),
  racafeShiny::racafeLoaderUI(startup = FALSE, busy = TRUE,
    triggers = c(actualizar = "BTN_Actualizar", consultar = "demo-consultar",
                 guardar = "demo-guardar", validar = "demo-fallar")),
  shiny::tags$main(class = "template-main",
    shiny::h1(tit_app), shiny::p("Formulario corporativo y resultados locales, sin navegación lateral."),
    shiny::textOutput("ultima_actualizacion"), .demo_ui("demo")))
