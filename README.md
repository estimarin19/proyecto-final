# Las ASADAS de Costa Rica: aplicación web interactiva

**Estibadiz Marin Morales**  
Proyecto final · PF-0953 Programación en R · II ciclo lectivo 2026  
Programa de Posgrado en Geografía, Universidad de Costa Rica

Aplicación shiny para explorar el padrón de las Asociaciones Administradoras de Sistemas de Acueductos y Alcantarillados Comunales (ASADAS) publicado por ARESEP. Permite filtrar las 1 305 asociaciones por provincia y por tipo de sistema, y muestra su ubicación, las ASADAS por cada 10 000 habitantes de cada cantón, los cantones con más asociaciones y la lista de registros. El documento computacional, con estructura de artículo, presenta los datos, los métodos, la aplicación y los hallazgos.

- **Aplicación:** <https://estimarin19.shinyapps.io/proyecto-final/>
- **Documento computacional:** <https://estimarin19.github.io/proyecto-final/>

## Contenido del repositorio

- `aplicacion/app.R`: la aplicación shiny.
- `aplicacion/datos/asadas_aresep.csv`: padrón de ASADAS de ARESEP, exportado del portal de datos abiertos el 3 de setiembre de 2026.
- `index.qmd` e `index.html`: el documento computacional y su versión generada con Render, publicada con GitHub Pages.
- `imagenes/aplicacion.png`: captura de la aplicación que se usa en el documento.

## Fuentes de los datos

- Autoridad Reguladora de los Servicios Públicos, Intendencia de Agua. (2019). *Acueducto comunales (ASADAS)* [conjunto de datos; licencia CC BY-SA 4.0]. <https://aresep.go.cr/datos-abiertos/acueducto-comunales-asadas/>
- Instituto Geográfico Nacional. (s. f.). *Límite cantonal 1:5000* [capa WFS]. Sistema Nacional de Información Territorial. <https://geos.snitcr.go.cr/be/IGN_5_CO/wfs>. Se lee desde el [repositorio del curso](https://github.com/pf0953-programacionr/2026-ii).
- Instituto Nacional de Estadística y Censos. (2023). *Resultados de la Estimación de Población y Vivienda 2022*. Se lee desde el [repositorio del curso](https://github.com/pf0953-programacionr/2026-ii).

## Declaración de uso de asistentes de inteligencia artificial

Utilicé el asistente de inteligencia artificial Claude (Anthropic) con fines de asistencia y aprendizaje, como en las tareas, para preparar y depurar el código de R de la aplicación (preparación de los datos, filtros, expresión reactiva y salidas) y del documento, y apoyar la redacción del documento y de este archivo.
