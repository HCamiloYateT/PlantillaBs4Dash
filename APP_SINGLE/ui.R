# Layout bs4Dash; recursos externos opcionales desactivados ----
ui <- bs4Dash::bs4DashPage(title = tit_app, dark = NULL, help = NULL, scrollToTop = TRUE,
  preloader = racafeShiny::racafePreloader(type = "inicio", text = "Cargando aplicación…"),
  header = header, sidebar = bs4Dash::bs4DashSidebar(disable = TRUE), body = body, footer = footer)
shiny::tagList(htmltools::suppressDependencies("ionicons", "googlefonts"), ui)
