# PlantillaBs4Dash

Base de UI para las aplicaciones Shiny de Racafé: layout bs4Dash, identidad corporativa, formularios, tablas, loaders
y avisos ya integrados con los paquetes internos. Trae datos de demostración en memoria; no usa APIs, bases de datos
ni correo.

| Plantilla | Carpeta | Cuándo usarla |
| --- | --- | --- |
| Dashboard | `APP` | Varias vistas, navegación lateral y filtros en el controlbar |
| Página única | `APP_SINGLE` | Una sola vista, sin sidebar ni controlbar |

Son independientes: cada carpeta es una app completa y no referencia a la otra.

**Contenido:** [Inicio rápido](#inicio-rápido) · [Instalación](#instalación) · [Arquitectura](#arquitectura) ·
[Agregar un módulo](#agregar-un-módulo) · [Patrones](#patrones) · [Quitar la demo](#quitar-la-demo) ·
[Recursos de Compartido](#recursos-de-compartido) · [Despliegue](#despliegue) ·
[Solución de problemas](#solución-de-problemas) · [Contribuir](#contribuir)

## Inicio rápido

Con las [dependencias](#instalación) instaladas y Git en el `PATH`:

```r
source("https://raw.githubusercontent.com/HCamiloYateT/PlantillaBs4Dash/main/utils/descargar_plantilla.R",
       encoding = "UTF-8")
DescargarPlantillaBs4Dash("dashboard", destino = "ruta/existente") # crea APP; use "single" para APP_SINGLE
shiny::runApp("ruta/existente/APP")
```

`DescargarPlantillaBs4Dash()` descarga la app elegida con los estándares del equipo (`.gitignore` y `AGENTS.md`, las
instrucciones para agentes de código) y falla si la carpeta de destino ya existe; nunca
sobrescribe. Acepta `ref` (rama o etiqueta) y `repo` (otro origen).

Después, edite `misc/parametros.R`:

| Objeto | Uso |
| --- | --- |
| `tit_app` | Título de la app y de la pestaña del navegador |
| `badge_estado` | `prototipo`, `pruebas`, `staging`, `produccion`, `demo`, `mantenimiento` o `ninguno` |
| `url_portal` | Destino del logo |

`shiny.autoreload` está desactivado: reinicie la app para ver los cambios.

## Instalación

Requiere R >= 4.1.0, `racafeShiny` >= 1.5.0 y `racafeForms` >= 0.8.0. `global.R` comprueba paquetes y versiones al
arrancar.

```r
install.packages(c("remotes", "gitcreds", "shiny", "bs4Dash", "reactable", "stringr", "later"))
gitcreds::gitcreds_set() # token de GitHub con permiso repo, para los paquetes privados

repo <- "HCamiloYateT/Libreria-Racafe"
remotes::install_github(repo, subdir = "racafeCore", dependencies = NA, upgrade = "never")
remotes::install_github(repo, subdir = "racafeGraph", dependencies = NA, upgrade = "never")
remotes::install_github(repo, subdir = "racafeShiny", dependencies = NA, upgrade = "never")
remotes::install_github(repo, subdir = "racafeForms", dependencies = NA, upgrade = "never")
remotes::install_github("HCamiloYateT/racafe", dependencies = NA, upgrade = "never")
remotes::install_github("HCamiloYateT/racafeModulos", dependencies = NA, upgrade = "never")
```

Respete el orden: unos paquetes dependen de otros. Reinicie R al terminar. Si usa `renv`, inicialícelo en el
proyecto derivado y agregue `!renv.lock` a su `.gitignore` para versionarlo.

## Arquitectura

```text
APP/
├── global.R               Locale, opciones, dependencias, datos y recursos de Compartido
├── ui.R                   Ensambla la página con los objetos de misc/ui
├── server.R               Identidad, acciones del encabezado y servidores de los módulos
└── misc/
    ├── parametros.R       Título, estado y enlace del portal
    ├── functions.R        Normalización de los grupos del usuario
    ├── modules/demo.R     Módulo de referencia
    └── ui/                header.R, body.R, footer.R, sidebar.R* y controlbar.R*
```

`*` Solo en `APP`.

**Arranque**

1. `global.R` configura la sesión de R y carga en el entorno global los objetos de `data/data.RData`, si existe. Un
   archivo ilegible se informa en consola y no detiene la app.
2. Lee los estilos y scripts de Compartido por HTTPS.
3. `racafeCore::load_modules()` ejecuta todos los `.R` de `misc/` en el entorno global, de la ruta menos profunda a la
   más profunda, y reintenta los que fallan por dependencias. No hay que registrar archivos nuevos. Si alguno no
   carga, el arranque se detiene.
4. `ui.R` construye la página y `server.R` se ejecuta una vez por sesión.

**Flujo de datos de la demo (`APP`):** los filtros del controlbar alimentan un único reactivo, `registros`, que solo se
recalcula con **Aplicar filtros**. De él se sirven el KPI, la tabla y la descarga del encabezado; así todos muestran
siempre las mismas filas.

## Agregar un módulo

Ejemplo completo: una vista **Ventas** con una tabla.

**1. `misc/modules/ventas.R`**

```r
# Módulo de ventas ----
.ventas_datos <- data.frame(ciudad = c("Bogotá", "Medellín", "Cali"), valor = c(1500000, 980000, 720000))

.ventas_ui <- function(id, ns = shiny::NS(id)) {
  racafeForms::racafePanel("Ventas por ciudad", racafeModulos::TablaReactable2UI(ns("tabla")))
}

.ventas_server <- function(id, datos) {
  shiny::moduleServer(id, function(input, output, session) {
    # El formato en-US fija coma de miles y punto decimal; el predeterminado del módulo es es-CO.
    racafeModulos::TablaReactable2("tabla", data = datos, modo_seleccion = "ninguno", mostrar_nota = FALSE,
      col_labels = c(ciudad = "Ciudad", valor = "Valor"),
      col_specs = list(
        valor = reactable::colDef(format = reactable::colFormat(separators = TRUE, digits = 0, locales = "en-US"))))
  })
}
```

**2. `misc/ui/body.R`**, dentro de `bs4TabItems()`:

```r
    bs4Dash::bs4TabItem(tabName = "Ventas", shiny::tags$main(class = "template-main",
      shiny::h1("Ventas"), .ventas_ui("ventas"))),
```

**3. `misc/ui/sidebar.R`**, dentro de `bs4SidebarMenu()`:

```r
    bs4Dash::bs4SidebarMenuItem("Ventas", tabName = "Ventas", icon = shiny::icon("coins")),
```

**4. `server.R`**, una sola vez por sesión:

```r
  .ventas_server("ventas", shiny::reactive(.ventas_datos))
```

Tenga en cuenta:

- `tabName` debe coincidir en el body y el sidebar, sin espacios, puntos ni tildes. El ID del módulo debe coincidir en
  UI y server.
- Pase los datos como **reactivo**, sin paréntesis: `registros`, no `registros()`.
- Use `ns()` en todos los IDs de la UI del módulo; dentro de `moduleServer()` use el ID local.
- En `APP_SINGLE` omita el paso 3 y agregue `.ventas_ui("ventas")` dentro de `tags$main()`.

## Patrones

### Datos

Los objetos de `data/data.RData` son compartidos por todas las sesiones del proceso: úselos como solo lectura. El
estado de cada usuario va en `reactive()` o `reactiveVal()` dentro de `server`, nunca en `global.R`.

### Control de versiones

`.gitignore` ignora todo y admite solo `.R`, `.py`, `.Rmd`, `.qmd` y `_quarto.yml`, además de `README.md`, `AGENTS.md`,
`LICENSE` y el propio `.gitignore`. Los HTML, PDF y demás resultados de los informes no se versionan.
Quedan fuera `RData`, `rds`, `json`, `csv`, imágenes y credenciales.

- Para admitir otro archivo, agregue una excepción, por ejemplo `!consultas/*.sql`.
- Un archivo que ya está en Git se sigue versionando; retírelo con `git rm --cached archivo`.
- Ningún `.gitignore` revisa el contenido: no escriba credenciales dentro de los scripts.

### Números

`OutDec = "."` y `scipen = 999`. Conserve los valores numéricos en inputs, reactivos y cálculos; aplique el formato
`1,234.56` solo en la salida, con `racafeShiny::ObtenerFormato("numero")`, `format()` o `reactable::colFormat()`.

### Formularios

- Declare `required = TRUE` en los campos y cree un solo `racafeForms::racafeFormValidation()` por formulario.
- Llame `validate()` antes de consultar o guardar.
- Para descargas validadas, combine `racafeButtonDownload(validate = TRUE)` con `racafeDownloadHandler()`.
- Dentro de un `racafePanel()`, use `racafeForm(variant = "plain")` para no duplicar el borde.
- `racafeForms::racafeFormsGallery()` abre la galería de componentes; ejecútela en una sesión de R aparte.

### Loaders y avisos

- `racafeLoaderUI()` se instala una sola vez, en `body.R`. Para cubrir una acción, agregue a `triggers` el ID completo
  del botón: `consultar = "ventas-consultar"`.
- Para cubrir solo un panel, use `racafeShiny::racafeLoader()` y ciérrelo tanto en éxito como en error. Vea
  `schedule_save()` en `demo.R`.
- El loader no hace asíncrono el proceso: un cálculo largo bloquea a todas las sesiones del mismo proceso de R.
- Informe resultados con `racafeForms::racafeNotify(session, "Título", "Mensaje", type = "success")`.

### Usuario y grupos

`session$user` y `session$groups` los entrega el servidor. Sin ellos, por ejemplo en local, se muestran `HCYATE` y
`ANALÍTICA`. Cada grupo aparece como un badge.

> [!IMPORTANT]
> Es información visual, no autorización. Valide los permisos en el servidor, en cada operación que los requiera, y no
> tome los valores de reserva como una identidad válida.

## Quitar la demo

Elimine primero las referencias y al final el archivo; de lo contrario, la app no arranca.

| Archivo | Cambio |
| --- | --- |
| `misc/ui/body.R` | Quite `.demo_ui("demo")` y los `triggers` que empiezan por `demo-` |
| `misc/ui/controlbar.R` (solo `APP`) | Reemplace `.demo_filtros_ui()` y `.demo_acciones_ui()` |
| `server.R` | Quite `registros <- .demo_server(...)` y use su reactivo en `output$BTN_Descargar` |
| `server.R` | Reemplace `.demo_avisos` en `MenuHeaderServer()` por una tabla con `id`, `label` y `detalle` |
| `misc/modules/demo.R` | Elimínelo |

Para confirmar, busque `demo_` y `demo-` en la carpeta de la app.

## Recursos de Compartido

No hay carpeta `www/`. `global.R` lee los recursos de la rama `main` de
[HCamiloYateT/Compartido](https://github.com/HCamiloYateT/Compartido) mediante `.url_compartido`:

| Recurso | Uso |
| --- | --- |
| `Styles/style.css` | Estilo corporativo. Es un archivo generado: edite sus fuentes, no el resultado |
| `Styles/plantilla.css` | Layout de esta plantilla (clases `template-`) |
| `Scripts/` | `clipboard.js`, `forms.js` e `interactions.js` |
| `img/logo2.png`, `img/logo.png` | Logo del encabezado y del pie |

- El CSS y los scripts se incrustan al arrancar; los logos los pide el navegador.
- Al leer `main`, un cambio en Compartido llega a las apps en su siguiente arranque, también si trae un error. Si
  necesita una versión estable en producción, reemplace `refs/heads/main` por el SHA de un commit en
  `.url_compartido`.
- No copie estos recursos dentro de la app. Los cambios de estilo van en Compartido.

## Despliegue

- Instale en el servidor los mismos paquetes y versiones.
- Permita HTTPS a `raw.githubusercontent.com` desde el servidor (sin él, la app no arranca) y desde los navegadores
  (sin él, no se ven los logos).
- Deje `verbose` y `debug` en `FALSE` en `global.R`.
- La zona horaria se fija en `America/Bogota`. Si el servidor no tiene locale en español, use `format_fecha_es()` en
  las fechas visibles.
- Guarde credenciales en variables de entorno, nunca en el código.

## Solución de problemas

Para obtener más detalle, active `verbose` y `debug` en `global.R`.

| Síntoma | Causa probable |
| --- | --- |
| `Instale las dependencias: ...` o `Actualice racafe...` | Falta un paquete o la versión es anterior a la mínima |
| `Instale la copia actualizada de racafeForms` | Su versión no exporta las funciones requeridas; reinstálela |
| Error 401 o 404 en `install_github()` | Token ausente, vencido o sin acceso al repositorio |
| `cannot open the connection` al arrancar | Sin acceso a `raw.githubusercontent.com` |
| `No se pudieron cargar: ...` | Error en un script de `misc/`; la causa aparece antes, junto a `[FAIL]` |
| Vista vacía | `tabName` distinto en el body y el sidebar |
| La tabla o el KPI no aparecen | ID distinto entre UI y server, o falta `ns()` |
| El botón no muestra el loader | El ID en `triggers` no incluye el prefijo del módulo |

## Contribuir

- Trabaje en una rama y abra un pull request.
- Aplique en `APP` y `APP_SINGLE` todo lo que tengan en común, y pruebe ambas antes de integrar.
- Use los componentes públicos de los paquetes Racafé con `paquete::funcion()`; no los reimplemente en las apps.
- Mantenga líneas de hasta 120 caracteres y comentarios en español que expliquen la finalidad de cada bloque.

Licencia [MIT](LICENSE).
