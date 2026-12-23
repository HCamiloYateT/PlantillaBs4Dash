# PlantillaBs4Dash

Punto de partida para crear aplicaciones web de Racafé con R. Usted copia una carpeta, le cambia el nombre y le
agrega sus datos; el encabezado, los colores, los logos, los botones y los avisos ya vienen listos.

No necesita saber Shiny para empezar. Siga las secciones en orden y tendrá una app funcionando.

**Contenido**

1. [¿Qué es esto?](#1-qué-es-esto)
2. [¿Cuál plantilla elijo?](#2-cuál-plantilla-elijo)
3. [Antes de empezar](#3-antes-de-empezar)
4. [Instalar los paquetes](#4-instalar-los-paquetes)
5. [Descargar la plantilla](#5-descargar-la-plantilla)
6. [Abrir la app](#6-abrir-la-app)
7. [Conocer la pantalla](#7-conocer-la-pantalla)
8. [¿Qué archivo toco?](#8-qué-archivo-toco)
9. [Primer cambio: título y estado](#9-primer-cambio-título-y-estado)
10. [Crear su primera pantalla](#10-crear-su-primera-pantalla)
11. [Recetas rápidas](#11-recetas-rápidas)
12. [Quitar la demostración](#12-quitar-la-demostración)
13. [Algo falló: qué hacer](#13-algo-falló-qué-hacer)
14. [Reglas de oro](#14-reglas-de-oro)
15. [Glosario](#15-glosario)
16. [Detalles técnicos](#16-detalles-técnicos)

## 1. ¿Qué es esto?

Piense en una casa modelo: tiene paredes, luz y agua, y usted pone los muebles.

- **La casa** es esta plantilla: menú, encabezado, pie de página, formularios y tablas con el estilo de Racafé.
- **Los muebles** son sus datos y sus pantallas.

La plantilla trae una demostración con datos inventados. No se conecta a bases de datos, no envía correos y no
guarda nada: al cerrar la app, todo vuelve al inicio. Puede oprimir cualquier botón sin riesgo.

## 2. ¿Cuál plantilla elijo?

| Si su app... | Use | Carpeta |
| --- | --- | --- |
| Tiene varias pantallas y necesita un menú | **Dashboard** | `APP` |
| Cabe en una sola pantalla | **Página única** | `APP_SINGLE` |

¿No está seguro? Elija **Dashboard**: permite agregar pantallas después.

Las dos son independientes. Solo necesita una.

## 3. Antes de empezar

Necesita cuatro cosas:

| Qué | Para qué | Cómo saber si ya lo tiene |
| --- | --- | --- |
| **R** 4.1.0 o superior | Ejecuta la app | En la consola de R, escriba `R.version.string` |
| **RStudio** (recomendado) | Editar los archivos con comodidad | Ábralo desde el menú de su computador |
| **Internet** | Instalar paquetes y cargar los estilos y logos | Abra cualquier página web |
| **Acceso a los repositorios de Racafé** | Instalar los paquetes de la empresa | Pídalo a Analítica con su usuario de GitHub |

**¿Dónde escribo los comandos?** En RStudio, en el panel **Console**, junto al símbolo `>`. Copie el bloque, péguelo
y oprima Enter.

## 4. Instalar los paquetes

Se hace **una sola vez** por computador. Un paquete es un conjunto de funciones listas para usar.

### Paso 1. Conectar R con GitHub

Algunos paquetes de Racafé son privados: GitHub debe saber quién es usted.

```r
install.packages(c("remotes", "gitcreds"))
```

Abra [esta página de GitHub](https://github.com/settings/tokens/new?scopes=repo&description=R), baje hasta el final,
oprima **Generate token** y copie el texto que aparece. Después ejecute lo siguiente y pegue ese texto cuando R lo
pida:

```r
gitcreds::gitcreds_set()
```

`gitcreds` necesita Git; si le dice que no lo encuentra, instálelo desde <https://git-scm.com> y reinicie RStudio.

> [!WARNING]
> El token funciona como una contraseña. No lo escriba en el código, no lo envíe por chat y no lo suba a GitHub.

### Paso 2. Instalar los paquetes públicos

```r
install.packages(c("shiny", "bs4Dash", "reactable", "stringr", "later"))
```

### Paso 3. Instalar los paquetes de Racafé

Respete el orden, porque unos dependen de otros. Puede tardar varios minutos.

```r
repo <- "HCamiloYateT/Libreria-Racafe"
remotes::install_github(repo, subdir = "racafeCore", dependencies = NA, upgrade = "never")
remotes::install_github(repo, subdir = "racafeGraph", dependencies = NA, upgrade = "never")
remotes::install_github(repo, subdir = "racafeShiny", dependencies = NA, upgrade = "never")
remotes::install_github(repo, subdir = "racafeForms", dependencies = NA, upgrade = "never")
remotes::install_github("HCamiloYateT/racafe", dependencies = NA, upgrade = "never")
remotes::install_github("HCamiloYateT/racafeModulos", dependencies = NA, upgrade = "never")
```

### Paso 4. Comprobar

Reinicie R (en RStudio: **Session > Restart R**) y ejecute:

```r
paquetes <- c("shiny", "bs4Dash", "reactable", "stringr", "later",
              "racafeCore", "racafeShiny", "racafeForms", "racafeModulos")
setdiff(paquetes, rownames(installed.packages()))
```

Si responde `character(0)`, no falta nada. Si aparece un nombre, ese paquete no se instaló: repita su línea y lea
el mensaje de error.

## 5. Descargar la plantilla

### Opción A: desde R (recomendada)

Necesita Git. Primero elija una carpeta **que ya exista**; aquí se usa `C:/Proyectos` como ejemplo. En las rutas use
`/`, no `\`.

```r
archivo <- tempfile(fileext = ".R")
download.file("https://raw.githubusercontent.com/HCamiloYateT/PlantillaBs4Dash/main/utils/descargar_plantilla.R",
              archivo, mode = "wb")
source(archivo)

# Dashboard: crea la carpeta APP
DescargarPlantillaBs4Dash("dashboard", destino = "C:/Proyectos")

# Página única: crea la carpeta APP_SINGLE
DescargarPlantillaBs4Dash("single", destino = "C:/Proyectos")
```

Ejecute solo la línea de la plantilla que eligió. Al terminar verá `Plantilla disponible en: ...`.

La función nunca reemplaza una carpeta existente. Si ya hay una `APP` en ese lugar, se detiene y le avisa.

### Opción B: con el navegador, sin Git

1. En la página de este repositorio, oprima el botón verde **Code** y luego **Download ZIP**.
2. Descomprima el archivo.
3. Copie la carpeta `APP` o `APP_SINGLE` a su carpeta de proyectos. Lo demás no lo necesita.

Puede cambiarle el nombre a la carpeta, por ejemplo `VentasPorCiudad`.

## 6. Abrir la app

```r
shiny::runApp("C:/Proyectos/APP")
```

Se abre una ventana con la app. Si prefiere verla en el navegador, oprima **Open in Browser**.

| Para... | Haga esto |
| --- | --- |
| Cerrar la app | Oprima el botón rojo **Stop** de la consola, o la tecla Esc |
| Ver un cambio que hizo en un archivo | Guarde el archivo, cierre la app y ábrala de nuevo |

> [!NOTE]
> Los cambios no aparecen solos: siempre hay que cerrar y volver a abrir la app.

## 7. Conocer la pantalla

Así se ve el Dashboard (`APP`):

```text
┌───────────────┬───────────────────────────────────────────┬──────────────┐
│ (logo) DEMO   │ ≡  HCYATE | ANALÍTICA   ⟳  ⭳  ?     🔔  ⚙ │              │
├───────────────┼───────────────────────────────────────────┤  Filtros     │
│ Inicio        │                                           │  Acciones    │
│ Operación   < │   Aquí va el contenido:                   │              │
│ Análisis    < │   indicadores, tablas y formularios       │              │
│               │                                           │              │
│               ├───────────────────────────────────────────┤              │
│               │ [DEMO]                        logo Racafé │              │
└───────────────┴───────────────────────────────────────────┴──────────────┘
   Sidebar          Encabezado, contenido y pie                Controlbar
```

| Parte | Qué hace |
| --- | --- |
| Logo | Abre el Portal de Analítica en otra pestaña |
| ≡ | Encoge o agranda el menú izquierdo |
| HCYATE \| ANALÍTICA | Usuario y grupos de quien entró. En su computador siempre aparecen estos valores de ejemplo |
| ⟳ | Actualiza. En la demostración, solo suma uno a un contador |
| ⭳ | Descarga la tabla en un archivo CSV, que abre en Excel |
| ? | Muestra un mensaje de ayuda |
| 🔔 | Lista de avisos |
| ⚙ | Abre el panel derecho con los filtros. Los filtros se aplican al oprimir **Aplicar filtros** |
| [DEMO] | Indica el estado de la app: demostración, pruebas, producción, etc. |

La página única (`APP_SINGLE`) es igual, pero sin el menú izquierdo ni el panel derecho.

## 8. ¿Qué archivo toco?

Una app tiene dos mitades: la **UI**, que es lo que se ve, y el **server**, que es lo que piensa y calcula.

```text
APP/
├── global.R               Preparación: revisa paquetes y carga datos y estilos
├── ui.R                   Une las partes de la pantalla
├── server.R               Lógica general: usuario, botones del encabezado y módulos
├── data/                  Aquí puede poner sus datos (data.RData)
└── misc/
    ├── parametros.R       ★ Título, enlace del logo y estado de la app
    ├── values.R           Valores fijos de su proyecto
    ├── factores.R         Vacío: úselo si necesita definir categorías
    ├── functions.R        Funciones de apoyo, como el texto de los grupos
    ├── modules/
    │   └── demo.R         ★ La demostración. Aquí irán sus propios módulos
    └── ui/
        ├── header.R       Encabezado
        ├── sidebar.R      ★ Menú izquierdo
        ├── body.R         ★ Contenido de cada pantalla
        ├── controlbar.R   Panel derecho
        ├── footer.R       Pie de página
        └── preloader.R    Animación de carga
```

Los archivos con ★ son los que más va a usar. Los demás casi nunca se tocan.

`APP_SINGLE` tiene los mismos archivos, excepto `data/`, `factores.R`, `sidebar.R` y `controlbar.R`.

**No tiene que registrar los archivos nuevos.** Todo archivo `.R` que guarde dentro de `misc/` se carga solo al
abrir la app.

## 9. Primer cambio: título y estado

Abra `misc/parametros.R`:

```r
tit_app <- "DEMO"
badge_estado <- "demo"
url_portal <- "https://analitica.racafe.com/PortalAnalitica/"
```

Cambie el texto **entre comillas**, sin borrar las comillas:

```r
tit_app <- "Ventas por ciudad"
badge_estado <- "pruebas"
```

Guarde, cierre la app y ábrala de nuevo. Cambiaron el título y la etiqueta del pie.

Estados disponibles, escritos así, en minúscula y sin tildes:

`prototipo` · `pruebas` · `staging` · `produccion` · `demo` · `mantenimiento` · `ninguno`

## 10. Crear su primera pantalla

Vamos a agregar al Dashboard una pantalla **Ventas** con una tabla. Son cuatro pasos: crear, mostrar, conectar y
agregar al menú.

Un **módulo** es una pieza completa de la app, con su parte visible (`_ui`) y su parte que calcula (`_server`).

### Paso 1. Crear el módulo

Cree el archivo `misc/modules/ventas.R` y pegue esto:

```r
# Módulo de ventas ----
## Datos de ejemplo ----
.ventas_datos <- data.frame(
  ciudad = c("Bogotá", "Medellín", "Cali"),
  valor = c(1500000, 980000, 720000)
)

## Lo que se ve ----
.ventas_ui <- function(id, ns = shiny::NS(id)) {
  racafeForms::racafePanel("Ventas por ciudad", racafeModulos::TablaReactable2UI(ns("tabla")))
}

## Lo que calcula ----
.ventas_server <- function(id, datos) {
  shiny::moduleServer(id, function(input, output, session) {
    racafeModulos::TablaReactable2("tabla", data = datos, modo_seleccion = "ninguno", mostrar_nota = FALSE,
      col_labels = c(ciudad = "Ciudad", valor = "Valor"),
      col_specs = list(
        valor = reactable::colDef(format = reactable::colFormat(separators = TRUE, digits = 0, locales = "en-US"))))
  })
}
```

### Paso 2. Mostrarlo en el contenido

En `misc/ui/body.R`, busque `bs4Dash::bs4TabItems(` y pegue esto **justo debajo**. No olvide la coma final:

```r
    bs4Dash::bs4TabItem(tabName = "Ventas", shiny::tags$main(class = "template-main",
      shiny::h1("Ventas"), .ventas_ui("ventas"))),
```

### Paso 3. Conectar el cálculo

En `server.R`, busque `registros <- .demo_server("demo", actualizacion)` y pegue debajo:

```r
  .ventas_server("ventas", shiny::reactive(.ventas_datos))
```

### Paso 4. Agregarlo al menú

En `misc/ui/sidebar.R`, busque la línea de `"Inicio"` y pegue debajo:

```r
    bs4Dash::bs4SidebarMenuItem("Ventas", tabName = "Ventas", icon = shiny::icon("coins")),
```

Guarde todo, cierre la app y ábrala. Ya tiene la opción **Ventas** en el menú.

> [!IMPORTANT]
> Dos nombres deben coincidir exactamente, incluidas las mayúsculas:
>
> - `tabName = "Ventas"` en `body.R` y en `sidebar.R`. Si no coinciden, la pantalla sale vacía.
>   Use nombres sin espacios, puntos ni tildes.
> - `"ventas"` en `.ventas_ui("ventas")` y en `.ventas_server("ventas", ...)`. Si no coinciden, la tabla no aparece.

**En la página única** no hay menú. Haga los pasos 1 y 3; en `body.R`, reemplace `.demo_ui("demo")` por
`.demo_ui("demo"), .ventas_ui("ventas")`.

### Usar sus propios datos

La app carga sola el archivo `data/data.RData` al abrir. Para crearlo, por ejemplo desde un CSV:

```r
ventas <- read.csv("C:/Proyectos/ventas.csv")
dir.create("C:/Proyectos/APP/data", showWarnings = FALSE)
save(ventas, file = "C:/Proyectos/APP/data/data.RData")
```

Después, en `server.R`, cambie `.ventas_datos` por `ventas`. Su tabla debe tener las columnas `ciudad` y `valor`; si
se llaman distinto, ajuste esos nombres en `col_labels` y `col_specs`.

> [!CAUTION]
> Git **no** ignora `data/data.RData`. Si sube su proyecto a GitHub, también subirá los datos. Para evitarlo, agregue
> la línea `data.RData` al archivo `.gitignore` de su proyecto (créelo si no existe) **antes** del primer commit.

## 11. Recetas rápidas

| Quiero... | Haga esto |
| --- | --- |
| Cambiar el título | `tit_app` en `misc/parametros.R` |
| Cambiar la etiqueta del pie | `badge_estado` en `misc/parametros.R` |
| Cambiar a dónde lleva el logo | `url_portal` en `misc/parametros.R` |
| Cambiar un icono | El nombre dentro de `shiny::icon("...")`. Búsquelo en [Font Awesome](https://fontawesome.com/search?o=r&m=free) |
| Agregar una opción al menú | Copie un `bs4SidebarMenuItem` en `misc/ui/sidebar.R` y su `bs4TabItem` en `misc/ui/body.R` |
| Agrupar opciones en el menú | Ponga `bs4SidebarMenuSubItem` dentro de un `bs4SidebarMenuItem`, como en "Operación" |
| Cambiar los filtros | `.demo_filtros_ui` y `registros` en `misc/modules/demo.R` |
| Cambiar los avisos de la campana | `.demo_avisos` en `misc/modules/demo.R` |
| Cambiar el mensaje de ayuda | `input$BTN_Ayuda` en `server.R` |
| Cambiar lo que hace Actualizar | `input$BTN_Actualizar` en `server.R` |
| Mostrar un aviso en pantalla | `racafeForms::racafeNotify(session, "Título", "Mensaje", type = "success")` |
| Cambiar colores, tamaños o logos | No se hace aquí: vea [Estilos y logos](#estilos-y-logos) |

**Ver ejemplos de formularios.** En una sesión de R sin ninguna app abierta:

```r
racafeForms::racafeFormsGallery()
```

Abre una galería con campos, botones y validaciones que puede copiar.

## 12. Quitar la demostración

Hágalo cuando su propia pantalla ya funcione. **Primero** quite lo que usa la demostración y **al final** borre el
archivo; al revés, la app no abre.

| Orden | Archivo | Qué quitar o cambiar |
| --- | --- | --- |
| 1 | `misc/ui/body.R` | `.demo_ui("demo")` y los tres botones que empiezan por `demo-` en `triggers` |
| 2 | `misc/ui/controlbar.R` (solo `APP`) | Cambie `.demo_filtros_ui("demo")` y `.demo_acciones_ui("demo")` por su contenido |
| 3 | `server.R` | La línea `registros <- .demo_server(...)` |
| 4 | `server.R` | En `output$BTN_Descargar`, cambie `registros()` por sus datos |
| 5 | `server.R` | En `MenuHeaderServer`, cambie `.demo_avisos` por sus avisos: una tabla con `id`, `label` y `detalle` |
| 6 | `misc/modules/demo.R` | Borre el archivo |

En el paso 1, `triggers` debe quedar así:

```r
triggers = c(actualizar = "BTN_Actualizar")
```

Para confirmar que no quedó nada, busque `demo_` en toda la carpeta (en RStudio: **Edit > Find in Files**).

## 13. Algo falló: qué hacer

Lea el **primer** mensaje rojo de la consola y búsquelo aquí:

| Mensaje o síntoma | Qué significa | Solución |
| --- | --- | --- |
| `Instale las dependencias: ...` | Faltan los paquetes que menciona | Repita la [sección 4](#4-instalar-los-paquetes) para esos paquetes |
| `Actualice racafeShiny a >= ...` o `Actualice racafeForms a >= ...` | Tiene una versión vieja | Repita su línea del paso 3 de la sección 4 y reinicie R |
| `Instale la copia actualizada de racafeForms` | A su versión le faltan funciones | Reinstale `racafeForms` y reinicie R |
| `HTTP error 404` o `401` al instalar | GitHub no lo reconoce o no tiene permiso | Repita el paso 1 de la sección 4; si sigue, pida acceso al repositorio |
| `cannot open the connection` o `no se puede abrir la conexión` al abrir la app | R no pudo leer los estilos | Revise internet. En la red de la empresa, pida acceso a `raw.githubusercontent.com` |
| `No se pudieron cargar: ...` | Hay un error en el archivo que menciona | Más arriba, junto a `[FAIL]`, está la causa. Suele ser una coma o un paréntesis |
| `unexpected symbol` o `unexpected ')'` | Falta o sobra una coma, comilla o paréntesis | Revise la línea indicada y la anterior |
| `argument is missing` o `argument is empty` | Sobra una coma, casi siempre antes de un `)` | Quite esa coma |
| `could not find function ".ventas_ui"` | El nombre está mal escrito o el archivo no está en `misc/` | Compare el nombre letra por letra |
| `El destino ya existe` | Ya hay una carpeta con ese nombre | Elija otro `destino` o renombre la carpeta anterior |
| `Git no está instalado` | Falta Git | Instálelo desde <https://git-scm.com> y reinicie RStudio, o use la opción B |
| `renv no esta inicializado` | Es un aviso, no un error | Ignórelo |
| Mi cambio no aparece | La app sigue con la versión anterior | Guarde, cierre y abra la app; en el navegador oprima Ctrl+F5 |
| Una pantalla sale vacía | Los `tabName` no coinciden | Vea el recuadro de la [sección 10](#10-crear-su-primera-pantalla) |
| No aparecen los logos | El navegador no llega a GitHub | Pida acceso a `raw.githubusercontent.com` |

**¿Sigue sin funcionar?** En `global.R`, cambie `verbose <- FALSE` y `debug <- FALSE` por `TRUE` y abra la app otra
vez: la consola dará más detalles. Vuelva a dejarlos en `FALSE` al terminar.

**Para pedir ayuda**, envíe el primer mensaje de error completo, el archivo que cambió y el resultado de
`sessionInfo()`. Revise antes que no incluya contraseñas ni datos de clientes.

## 14. Reglas de oro

1. **Cambie una cosa a la vez** y abra la app después de cada cambio. Si algo se daña, sabrá qué fue.
2. **Nunca escriba contraseñas ni tokens en el código.**
3. **No suba datos reales a GitHub.**
4. **Los números se guardan como números.** `1500000` es un número; `"1,500,000"` es texto y no se puede sumar. El
   formato se aplica solo al mostrarlos: coma para miles y punto para decimales (`1,234.56`).
5. **El grupo que aparece arriba no da permisos.** Es solo un texto. Si una acción es delicada, valide el permiso en
   `server.R`.
6. **No guarde datos de un usuario en `global.R`.** Lo que está allí lo comparten todos los que usan la app.

## 15. Glosario

| Palabra | En palabras sencillas |
| --- | --- |
| **Shiny** | Herramienta para hacer páginas web con R |
| **bs4Dash** | Paquete que da la forma de tablero: menú, encabezado y pie |
| **UI** | Lo que se ve en pantalla |
| **Server** | La parte que calcula y responde a los botones |
| **Módulo** | Una pieza de la app con su UI y su server, que se puede reutilizar |
| **ID** | El nombre interno de un elemento. No se puede repetir dentro del mismo módulo |
| **`ns()`** | Le pone el apellido del módulo al ID, para que dos módulos no se confundan |
| **Reactivo** | Un valor que se recalcula solo cuando cambia aquello de lo que depende |
| **Sidebar** | El menú izquierdo |
| **Controlbar** | El panel derecho |
| **Badge** | Una etiqueta pequeña de color |
| **Loader** | La animación que aparece mientras algo carga |
| **Sesión** | La visita de una persona. Cada pestaña abierta es una sesión distinta |
| **Repositorio** | Una carpeta de proyecto guardada en GitHub, con su historial |
| **Token** | Una clave que identifica su cuenta de GitHub |

## 16. Detalles técnicos

Esta parte es para quien mantiene la plantilla o publica apps. Si apenas empieza, puede saltarla.

<details>
<summary><b>Qué ocurre al abrir la app</b></summary>

1. `global.R` fija zona horaria, idioma y opciones, y comprueba los paquetes y sus versiones mínimas.
2. Carga `data/data.RData` si existe. Si el archivo está dañado, escribe el error en la consola y continúa.
3. Lee los estilos y scripts de Compartido.
4. `racafeCore::load_modules()` ejecuta todos los `.R` de `misc/`. Si alguno falla, la app se detiene y lo nombra.
5. `ui.R` arma la página y `server.R` se ejecuta una vez por cada sesión.

</details>

### Estilos y logos

No hay carpeta `www/`: los estilos, scripts y logos se leen de la rama `main` de
[HCamiloYateT/Compartido](https://github.com/HCamiloYateT/Compartido) cada vez que la app arranca.

| Recurso en Compartido | Uso |
| --- | --- |
| `Styles/style.css` | Estilo general de Racafé. Es un archivo generado: no se edita directamente |
| `Styles/plantilla.css` | Ajustes propios de esta plantilla |
| `Scripts/` | `clipboard.js`, `forms.js` e `interactions.js` |
| `img/logo2.png` y `img/logo.png` | Logo del título y logo del pie |

Un cambio en Compartido llega a **todas** las apps que usan ese archivo en su siguiente arranque. No copie esos
recursos dentro de su app.

### Publicar en un servidor

- Instale en el servidor los mismos paquetes de la sección 4.
- El servidor necesita acceso HTTPS a `raw.githubusercontent.com`; sin él, la app no arranca. El navegador de cada
  usuario también lo necesita para ver los logos.
- El usuario y los grupos llegan en `session$user` y `session$groups`, si el servidor los entrega. Si no, se
  muestran HCYATE y ANALÍTICA. Es información visual, no autorización.
- Si el servidor no tiene idioma español, use `format_fecha_es()` para mostrar fechas.

### Versiones mínimas

R 4.1.0, `racafeShiny` 1.5.0 y `racafeForms` 0.8.0. `racafeModulos` requiere además el paquete privado `racafe`.
Si usa `renv`, inicialícelo en su proyecto y versione su propio `renv.lock`.

### Animaciones de carga

- `ui.R` muestra la animación inicial y `body.R` instala una sola vez `racafeShiny::racafeLoaderUI()`.
- Para que un botón muestre la animación, agréguelo a `triggers` en `body.R` con su ID completo:
  `modulo-boton`, por ejemplo `consultar = "ventas-consultar"`.
- Para cubrir solo un panel, use `racafeShiny::racafeLoader()` y ciérrelo siempre, también si hay error. El ejemplo
  está en `save_local` y `schedule_save`, dentro de `demo.R`.
- La animación no acelera el proceso ni muestra el avance real.

### Formularios

- Marque los campos obligatorios con `required = TRUE`.
- Cree un solo `racafeForms::racafeFormValidation()` por formulario y llame `validate()` antes de guardar o consultar.
- Para descargas que exigen datos válidos, use `racafeButtonDownload(validate = TRUE)` con `racafeDownloadHandler()`.

### Opciones de descarga

`DescargarPlantillaBs4Dash()` acepta `ref`, para bajar otra rama o etiqueta, y `repo`, para usar otro origen. Copia
primero a una carpeta temporal y solo publica la app cuando la copia está completa.

### Contribuir

Para mejorar la plantilla, lea [CONTRIBUTING.md](CONTRIBUTING.md). El código se distribuye bajo licencia
[MIT](LICENSE).
