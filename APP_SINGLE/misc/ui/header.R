# Encabezado: identidad y acciones a la izquierda, menús a la derecha ----
header <- bs4Dash::bs4DashNavbar(status = "white", border = FALSE,
  # Solo el logo enlaza al portal; dashboardBrand() enlazaría también el título.
  title = shiny::tags$div(class = "brand-link template-brand",
    shiny::tags$a(href = url_portal, target = "_blank",
      shiny::tags$img(src = paste0(.url_compartido, "/img/logo2.png"), alt = "Portal de analítica")),
    shiny::tags$span(class = "brand-text", tit_app)),
  leftUi = shiny::tags$li(class = "dropdown template-user",
    shiny::uiOutput("user", inline = TRUE),
    shiny::tags$span(class = "template-user-separador", `aria-hidden` = "true", "|"),
    shiny::uiOutput("groups", inline = TRUE),
    shiny::tags$div(class = "template-acciones",
      shiny::tagAppendAttributes(
        racafeForms::racafeButton("BTN_Actualizar", NULL, icon = "sync", variant = "ghost", size = "md",
                                  title = "Actualizar"),
        `aria-label` = "Actualizar"),
      shiny::tagAppendAttributes(
        racafeForms::racafeButtonDownload("BTN_Descargar", label = NULL, variant = "ghost", size = "md"),
        title = "Descargar registros", `aria-label` = "Descargar registros"),
      shiny::tagAppendAttributes(
        racafeForms::racafeButton("BTN_Ayuda", NULL, icon = "circle-question", variant = "ghost", size = "md",
                                  title = "Ayuda"),
        `aria-label` = "Ayuda"))),
  rightUi = racafeModulos::MenuHeaderUI("menu_avisos", icon = shiny::icon("bell"), title = "Avisos"))
# Solo se retiran los botones de sidebar y controlbar; identidad, acciones y menús permanecen en el navbar.
header <- htmltools::tagQuery(header)$find(".nav-link")$filter(function(x, i) {
  !is.null(htmltools::tagGetAttribute(x, "data-widget"))
})$parent()$remove()$allTags()
