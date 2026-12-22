# Navegación: inicio y grupos con subítems ----
sidebar <- bs4Dash::bs4DashSidebar(status = "danger", expandOnHover = FALSE,
  # Con el sidebar colapsado, el nombre de la opción aparece a la derecha del icono, sin taparlo.
  shiny::tags$script(shiny::HTML(
    '$(function() { $(".main-sidebar").tooltip({selector: "[title]", placement: "right", container: "body",
      boundary: "window", trigger: "hover"}); });')),
  bs4Dash::bs4SidebarMenu(id = "menu_principal",
    bs4Dash::bs4SidebarMenuItem("Inicio", tabName = "Inicio", icon = shiny::icon("house"), selected = TRUE),
    bs4Dash::bs4SidebarMenuItem("Operación", icon = shiny::icon("truck-fast"),
      bs4Dash::bs4SidebarMenuSubItem("Importaciones", tabName = "TablaGeneral", icon = shiny::icon("table"))),
    bs4Dash::bs4SidebarMenuItem("Análisis", icon = shiny::icon("chart-line"),
      bs4Dash::bs4SidebarMenuSubItem("Histórico", tabName = "SerieTiempo", icon = shiny::icon("clock-rotate-left")))))
