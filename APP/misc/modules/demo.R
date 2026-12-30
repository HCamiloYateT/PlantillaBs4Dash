# Módulo de demostración sin servicios externos ----
## Datos en memoria ----
.demo_datos <- data.frame(
  origen = c("Huila", "Huila", "Nariño", "Nariño", "Cauca", "Cauca", "Tolima", "Tolima"),
  producto = c("Excelso", "Supremo", "Excelso", "Supremo", "Excelso", "Supremo", "Excelso", "Supremo"),
  sacos = c(1250, 840, 960, 410, 1530, 275, 690, 320),
  valor = c(412500.5, 294000, 326400.75, 147600, 504900, 99000.25, 220800, 112000)
)
.demo_avisos <- data.frame(
  id = c("corte", "guia"), label = c("Corte de información disponible", "Guía de la plantilla"),
  detalle = c("Los datos de demostración se cargaron en memoria.",
              "Reemplace este menú por los avisos del proyecto.")
)
## Filtros y acciones del controlbar; comparten namespace con el módulo ----
.demo_filtros_ui <- function(id, ns = shiny::NS(id)) {
  racafeForms::racafeForm(id = "filtros", ns = ns, size = "compact", variant = "plain",
    racafeForms::racafeInputSelect("filtro_origen", "Origen", unique(.demo_datos$origen), multiple = TRUE,
                                   empty_label = "Todos", ns = ns),
    racafeForms::racafeInputSelect("filtro_producto", "Producto", unique(.demo_datos$producto), multiple = TRUE,
                                   empty_label = "Todos", ns = ns),
    racafeForms::racafeFormFooter(
      racafeForms::racafeButton("aplicar_filtros", "Aplicar filtros", icon = "check", ns = ns)))
}
.demo_acciones_ui <- function(id, ns = shiny::NS(id)) {
  racafeForms::racafeButton("restablecer_filtros", "Restablecer filtros", icon = "rotate-left",
                            variant = "secondary", ns = ns)
}
## Interfaz y servidor ----
.demo_ui <- function(id, ns = shiny::NS(id)) {
  shiny::tagList(
    shiny::fluidRow(class = "mb-3", shiny::column(4,
      racafeModulos::cajaValor_ui(ns("sacos"), icono = "boxes-stacked", texto = "Sacos", mostrar_boton = FALSE))),
    racafeForms::racafePanel("Registros", racafeModulos::TablaReactable2UI(ns("tabla"))),
    shiny::uiOutput(ns("indicadores")),
    racafeForms::racafePanel("Información general",
      racafeForms::racafeInfoGrid(
        racafeForms::racafeInfoItem("Fuente", "Datos simulados en memoria"),
        racafeForms::racafeInfoItem("Formato", "1,234.56"))),
    racafeForms::racafePanel("Formulario de demostración",
      racafeForms::racafeForm(id = "form", ns = ns, variant = "plain",
        racafeForms::racafeFormRow(
          racafeForms::racafeInputText("nombre", "Nombre", value = "Solicitud de prueba",
                                       required = TRUE, ns = ns),
          racafeForms::racafeInputNumeric("valor", "Valor", value = 1234.56, format = "number",
                                          required = TRUE, ns = ns)),
        racafeForms::racafeFormFooter(
          racafeForms::racafeButton("consultar", "Consultar", ns = ns),
          racafeForms::racafeButton("guardar", "Guardar en memoria", ns = ns),
          racafeForms::racafeButton("fallar", "Probar error controlado", ns = ns),
          racafeForms::racafeButtonDownload("exportar", "Descargar CSV", validate = TRUE, ns = ns))),
      shiny::textOutput(ns("resultado")),
      shiny::tags$div(id = ns("panel"), class = "template-programmatic-panel",
        shiny::p("El guardado usa un objeto loader limitado a este panel."))),
    racafeForms::racafePanel("Convención numérica", shiny::tableOutput(ns("numeros"))))
}
.demo_server <- function(id, actualizacion) {
  shiny::moduleServer(id, function(input, output, session) {
    resultado <- shiny::reactiveVal("Sin operaciones")
    guardados <- shiny::reactiveVal(0L)
    # Registros vigentes: solo cambian al aplicar los filtros; sin selección se incluyen todos.
    registros <- shiny::bindEvent(shiny::reactive({
      filas <- .demo_datos
      if (length(input$filtro_origen)) filas <- filas[filas$origen %in% input$filtro_origen, ]
      if (length(input$filtro_producto)) filas <- filas[filas$producto %in% input$filtro_producto, ]
      filas
    }), input$aplicar_filtros, ignoreNULL = FALSE)
    shiny::observeEvent(input$restablecer_filtros, {
      racafeForms::racafeResetForm(session, "filtros")
      racafeForms::racafeNotify(session, "Filtros restablecidos", "Pulse «Aplicar filtros» para actualizar los datos.")
    })
    # Estándar de KPI y tabla: ambos consumen el mismo reactivo.
    racafeModulos::cajaValor_server("sacos", shiny::reactive(sum(registros()$sacos)), formato = "coma")
    # El formato en-US fija coma de miles y punto decimal; el predeterminado del módulo es es-CO.
    racafeModulos::TablaReactable2("tabla", data = registros, modo_seleccion = "ninguno", mostrar_nota = FALSE,
      col_labels = c(origen = "Origen", producto = "Producto", sacos = "Sacos", valor = "Valor"),
      col_specs = list(
        sacos = reactable::colDef(format = reactable::colFormat(separators = TRUE, digits = 0, locales = "en-US")),
        valor = reactable::colDef(format = reactable::colFormat(separators = TRUE, digits = 2, locales = "en-US"))))
    validation <- racafeForms::racafeFormValidation(input, form = .demo_ui(id, ns = session$ns), session = session)
    racafeForms::racafeDownloadHandler("exportar", validation, "demostracion.csv", function(file, values) {
      utils::write.csv(data.frame(nombre = values$nombre, valor = values$valor), file, row.names = FALSE)
    }, session = session)
    tarjeta <- racafeShiny::racafePreloaderAnimado("guardar")
    loader <- racafeShiny::racafeLoader(session, id = "panel", preloader = tarjeta)
    # Los datos de cálculo permanecen numéricos; el formato se aplica solo en outputs.
    datos <- shiny::reactive({
      shiny::req(is.numeric(input$valor), length(input$valor) == 1L, is.finite(input$valor))
      list(nombre = input$nombre, valor = input$valor, actualizacion = actualizacion())
    })
    output$indicadores <- shiny::renderUI({
      racafeForms::racafeMetricGrid(
        racafeForms::racafeMetric(racafeShiny::ObtenerFormato("numero")(datos()$valor), "Valor"),
        racafeForms::racafeMetric(as.character(guardados()), "Guardados en esta sesión"),
        racafeForms::racafeMetric(as.character(actualizacion()), "Actualizaciones"))
    })
    output$resultado <- shiny::renderText(resultado())
    output$numeros <- shiny::renderTable({
      valores <- c(1234, 1234.56, 1234567.89, -1234567.89, .125)
      data.frame(Presentación = vapply(valores, function(valor) {
        format(valor, digits = 15, big.mark = ",", decimal.mark = ".", scientific = FALSE, trim = TRUE)
      }, character(1)), check.names = FALSE)
    }, striped = TRUE, bordered = FALSE)
    shiny::observeEvent(input$consultar, {
      if (!validation$validate()) return()
      valor <- datos()$valor * 2
      resultado(paste("Resultado:", racafeShiny::ObtenerFormato("numero")(valor)))
      racafeForms::racafeNotify(session, "Consulta terminada", "Los valores reactivos siguen siendo numéricos.",
                                type = "success")
    })
    save_local <- function(fail = FALSE) {
      on.exit(loader$hide(), add = TRUE)
      if (fail) stop("Error de demostración")
      guardados(guardados() + 1L)
      resultado(paste("Guardado en memoria:", datos()$nombre))
    }
    schedule_save <- function(fail = FALSE) {
      if (!validation$validate()) return(invisible(NULL))
      loader$show()
      # La pausa de demo devuelve el control para que el navegador pinte el waiter.
      # No convierte cálculos pesados en trabajo paralelo ni simula progreso.
      later::later(function() {
        if (session$isClosed()) return(invisible(NULL))
        shiny::withReactiveDomain(session, shiny::isolate({
          tryCatch({
            save_local(fail)
            racafeForms::racafeNotify(session, "Registro guardado", type = "success")
          }, error = function(error) {
            resultado("Error controlado; aplicación disponible")
            racafeForms::racafeNotify(session, conditionMessage(error), type = "error")
          }, finally = loader$hide())
        }))
      }, delay = .8)
    }
    shiny::observeEvent(input$guardar, schedule_save())
    shiny::observeEvent(input$fallar, schedule_save(fail = TRUE))
    registros
  })
}
