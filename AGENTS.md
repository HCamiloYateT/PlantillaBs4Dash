# Instrucciones para agentes

Aplican a todo el repositorio. Una instrucción expresa del usuario prevalece sobre este archivo.

## Proyecto

Dos apps Shiny independientes sobre bs4Dash y los paquetes corporativos Racafé, con datos de demostración en memoria.
El [README](README.md) explica la arquitectura, los patrones y el despliegue; consultar solo la sección pertinente.

| Necesidad | Punto de entrada |
| --- | --- |
| Título, estado o enlace del portal | `*/misc/parametros.R` |
| Encabezado, contenido o pie | `*/misc/ui/header.R`, `body.R`, `footer.R` |
| Menú o filtros laterales | `APP/misc/ui/sidebar.R`, `controlbar.R` |
| Lógica general y servidores de módulos | `*/server.R` |
| Módulo de referencia | `*/misc/modules/demo.R` |
| Dependencias, opciones y carga de datos | `*/global.R` |
| Estilos, scripts y logos | Repositorio `HCamiloYateT/Compartido`, no este |
| Descarga de plantillas | `utils/descargar_plantilla.R` |

### Invariantes

- `APP` y `APP_SINGLE` se ejecutan por separado y no se referencian entre sí. Aplicar en ambas todo cambio común.
- `racafeCore::load_modules()` carga todos los `.R` de `misc/` en el entorno global: no agregar `source()` ni dejar allí
  scripts sueltos, pruebas o copias.
- No crear `www/` ni copiar recursos de Compartido. Si el cambio es de estilo, indicar que corresponde a
  `Styles/plantilla.css` de ese repositorio y no modificarlo sin autorización.
- Mantener `output$user`, `output$groups`, `BTN_Actualizar`, el preloader, los loaders y las notificaciones.
- `session$user` y `session$groups` son información visual, no autorización.
- `.gitignore` admite solo los tipos de archivo listados. No usar `git add -f` ni ampliar la lista sin solicitud.

## Alcance

- Resolver la solicitud con el cambio más pequeño que funcione desde el punto de entrada real.
- Preservar la arquitectura, los contratos, el estilo y los cambios locales preexistentes.
- Ajustar el esfuerzo al riesgo. Para una edición puntual, localizar, editar y verificar.
- Ampliar la exploración solo cuando una dependencia, un error o el alcance lo justifique.
- Ante una ambigüedad menor, elegir la opción más conservadora e informarla. Preguntar solo si las alternativas cambian
  el resultado, los datos o los permisos.
- Informar los problemas ajenos a la solicitud sin corregirlos.

## Lectura y herramientas

- Usar primero el archivo, ruta, símbolo o mensaje de error dado por el usuario.
- Buscar coincidencias con `rg -n` en el directorio pertinente. Usar `rg --files` solo si falta la ruta.
- Leer primero el bloque relevante. Ampliar a sus llamadas directas si hace falta entender el flujo.
- Antes de cambiar o eliminar una función, un ID o un reactivo, buscar todos sus usos en ambas apps.
- Evitar árboles completos, archivos generados y relecturas de contenido que sigue vigente.
- Agrupar consultas independientes. Ejecutar en secuencia las que dependan de un resultado previo.
- Consultar documentación, historial o pruebas cuando resuelvan una duda concreta.
- Revisar `git status --short`, `git diff --stat` y el diff de los archivos pertinentes según necesidad.

## Salida de terminal

- Si RTK ya está disponible y soporta el comando, usarlo para resumir Git, búsquedas y logs.
- Si RTK no está disponible, usar comandos nativos con rutas, rangos y filtros específicos.
- Empezar por el estado, código de salida y fragmento relevante. Ante un fallo, recuperar el error exacto y el contexto
  necesario.
- Mantener el código de salida al filtrar comandos. Una salida corta o vacía no demuestra éxito.
- Proyectar solo los campos necesarios de JSON. En datos tabulares, preferir esquema, conteos y una muestra acotada.
- Evitar volcar archivos, logs, objetos reactivos, variables de entorno o datos de clientes completos.
- Usar `rtk gain` solo si se solicita medir ahorro. Dejar instalaciones, hooks y proxies fuera del alcance por defecto.

## Cambios de código

- Antes de escribir, usar la primera opción que cubra el caso:
  1. Código existente del proyecto.
  2. Componente público de `racafeForms`, `racafeShiny`, `racafeModulos` o `racafeCore`.
  3. Función estándar de R o componente nativo de Shiny o bs4Dash.
  4. Otra dependencia ya instalada.
- Confirmar nombre y argumentos de los componentes en la fuente o en el paquete instalado; no inventarlos. Si no se
  pueden consultar, seguir un uso existente en el repositorio e informarlo.
- Corregir en el módulo propietario. Mantener IDs, namespaces, contratos reactivos y reglas de negocio.
- Evitar helpers de un solo uso, abstracciones, dependencias y archivos nuevos sin necesidad concreta.
- Mantener comentarios, formato y convenciones del código existente. Limitar el diff a las líneas del cambio.
- Preservar validaciones, manejo de errores, accesibilidad y controles de acceso.

### Estilo R

- Llamar funciones externas como `paquete::funcion()`; no agregar `library()`.
- Líneas de hasta 120 caracteres. Asignar con `<-` y mantener la llamada en una línea si cabe.
- Comentarios en español, con tildes y ñ, que expliquen la finalidad del bloque. Secciones con `# Título ----`.
- Prefijo `.` para objetos privados del módulo: `.ventas_ui()`, `.ventas_server()`, `.ventas_datos`.

### Shiny

- Usar `ns()` en todos los IDs de la UI de un módulo e IDs locales dentro de `moduleServer()`.
- Pasar reactivos entre módulos sin evaluarlos: `registros`, no `registros()`.
- Derivar valores con `reactive()`; reservar `observeEvent()` para efectos. No crear observers dentro de observers.
- Compartir un mismo reactivo entre KPI, tabla y descarga para que muestren las mismas filas.
- Mantener el estado de cada usuario dentro de `server`. Tratar los objetos de `global.R` como solo lectura.
- Registrar en `triggers` solo botones con acción de servidor. Cerrar los loaders explícitos también ante error.
- Conservar los valores numéricos en cálculos y aplicar el formato `1,234.56` solo en la salida.

## Seguridad y datos

- No escribir credenciales, tokens ni datos de clientes en código, commits, ejemplos o respuestas.
- Validar en el servidor los permisos y las entradas de toda operación sensible; ocultar un control no es un permiso.
- Parametrizar las consultas SQL. Hacer las escrituras relacionadas dentro de una transacción.
- No ejecutar escrituras, correos ni llamadas a servicios productivos para validar un cambio.
- Pedir confirmación antes de una acción destructiva o irreversible no solicitada.

## Validación

- Para cambios pequeños, revisar el diff y hacer como máximo una comprobación sintáctica focalizada.
- Si cambia lógica de negocio, permisos, escrituras o contratos reactivos, validar de forma puntual el comportamiento
  afectado.
- Reservar suites completas, pruebas de integración, E2E y navegador para solicitudes expresas.
- Evitar instalar dependencias solo para pruebas o repetir una comprobación sin cambios relevantes.
- Si faltan los paquetes Racafé o el acceso a `raw.githubusercontent.com`, no simular el arranque: informarlo como
  pendiente.
- Distinguir entre código que parsea, comportamiento comprobado y validación pendiente.

Comprobación sintáctica, sin dependencias. Reemplazar la ruta por el archivo modificado:

```sh
Rscript -e 'invisible(parse("APP/server.R", encoding = "UTF-8"))'
```

## Git

- Trabajar en una rama desde `main`. No hacer push directo a `main`, integrar pull requests ni reescribir historial
  ajeno.
- Hacer commits acotados, con mensaje en español que describa el resultado.
- Agregar archivos por ruta y revisar lo preparado antes de confirmar.
- Abrir los pull requests como borrador, salvo indicación contraria.

## Documentación y comunicación

- Crear o actualizar documentación únicamente por solicitud expresa. Si un cambio deja el README incorrecto, informarlo.
- Informar la rama de trabajo y los casos dudosos conservados al entregar una limpieza.
- Evitar subagentes para tareas simples y mantener los avances breves, centrados en hallazgos, decisiones o bloqueos.
- Usar español técnico y directo. Conservar literales los comandos, rutas, identificadores y errores relevantes.
- Si se pide un ajuste puntual, entregar el fragmento exacto. Si se pide el script completo, entregarlo completo.
- Evitar repetir el pedido, narrar pasos rutinarios o reproducir en el chat un diff ya disponible.

## Entrega

Antes de entregar, confirmar que:

- El cambio cubre la solicitud y no incluye líneas ajenas a ella.
- Lo común quedó igual en `APP` y `APP_SINGLE`.
- No quedan referencias a elementos eliminados o renombrados.

Informar archivos modificados o eliminados, cambio realizado, validación ejecutada y pendientes relevantes. Máximo 150
palabras en la respuesta final, salvo solicitud expresa de mayor detalle o de un entregable completo.
