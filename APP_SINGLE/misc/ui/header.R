# Encabezado: identidad y acciones a la izquierda, menús a la derecha ----
header <- bs4Dash::bs4DashNavbar(status = "white", border = FALSE,
  title = bs4Dash::dashboardBrand(title = tit_app, href = url_portal, image = .logo_url),
  leftUi = shiny::tags$li(class = "dropdown template-user",
    shiny::uiOutput("user", inline = TRUE), shiny::tags$span(`aria-hidden` = "true", "|"),
    shiny::uiOutput("groups", inline = TRUE),
    racafeShiny::Boton("BTN_Actualizar", label = NULL, icono = "sync", size = "xxs", titulo = "Actualizar",
                       color_fondo = "#6c757d", color_hover = "#DA291C"),
    shiny::tagAppendAttributes(
      racafeForms::racafeButtonDownload("BTN_Descargar", label = NULL, size = "xxs"),
      title = "Descargar registros", `aria-label` = "Descargar registros"),
    shiny::tagAppendAttributes(
      racafeForms::racafeButton("BTN_Ayuda", NULL, icon = "circle-question", variant = "secondary", size = "xxs",
                                title = "Ayuda"),
      `aria-label` = "Ayuda")),
  rightUi = racafeModulos::MenuHeaderUI("menu_avisos", icon = shiny::icon("bell"), title = "Avisos"))
# Solo se retiran los botones de sidebar y controlbar; identidad, acciones y menús permanecen en el navbar.
header <- htmltools::tagQuery(header)$find(".nav-link")$filter(function(x, i) {
  !is.null(htmltools::tagGetAttribute(x, "data-widget"))
})$parent()$remove()$allTags()
