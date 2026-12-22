function(input, output, session) {
  # Estado de cada sesión ----
  actualizacion <- shiny::reactiveVal(0L)
  usuario <- shiny::reactive({
    user <- session$user
    if (is.null(user) || !length(user) || is.na(user[[1]]) || !nzchar(trimws(user[[1]]))) return("HCYATE")
    stringr::str_to_upper(trimws(as.character(user[[1]])))
  })
  grupos <- shiny::reactive(.template_groups(session$groups))
  # Identidad del encabezado: un badge para el usuario y uno por cada grupo ----
  output$user <- shiny::renderUI(shiny::tags$span(class = "badge badge-secondary", usuario()))
  output$groups <- shiny::renderUI(lapply(grupos(), function(grupo) {
    shiny::tags$span(class = "badge badge-light text-dark", grupo)
  }))
  output$ultima_actualizacion <- shiny::renderText(paste("Actualizaciones de esta sesión:", actualizacion()))
  shiny::observeEvent(input$BTN_Actualizar, {
    actualizacion(actualizacion() + 1L)
    racafeForms::racafeNotify(session, "Información actualizada", "Datos de demostración en memoria.",
                              type = "success")
  })
  registros <- .demo_server("demo", actualizacion)
  # Acciones compactas del encabezado ----
  output$BTN_Descargar <- shiny::downloadHandler("registros.csv", function(file) {
    utils::write.csv(registros(), file, row.names = FALSE, fileEncoding = "UTF-8")
  })
  shiny::observeEvent(input$BTN_Ayuda, {
    racafeForms::racafeNotify(session, tit_app, "Plantilla con datos de demostración en memoria.")
  })
  # Menú de avisos: el detalle se abre en un modal ----
  racafeModulos::MenuHeaderServer("menu_avisos", items_r = .demo_avisos, key_cols = "id", badgeStatus_r = "danger",
    headerText = "Avisos", modal_size = "m",
    modal_titulo_fn = function(sel) .demo_avisos$label[.demo_avisos$id == sel$id],
    modal_contenido_fn = function(sel) shiny::p(.demo_avisos$detalle[.demo_avisos$id == sel$id]))
}
