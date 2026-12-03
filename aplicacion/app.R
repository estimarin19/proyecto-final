# Las ASADAS de Costa Rica: aplicación shiny del proyecto final
# PF-0953 Programación en R (II ciclo 2026), Universidad de Costa Rica
# Autora: Estibadiz Marin Morales
#
# Permite explorar el padrón de ASADAS de ARESEP (2019) por provincia y por
# tipo de sistema: un mapa, un gráfico y una tabla responden a los filtros.

# Paquetes ---------------------------------------------------------------
library(shiny)
library(bslib)
library(tidyverse)
library(sf)
library(DT)
library(plotly)
library(leaflet)

# Datos (se ejecuta una sola vez, al iniciar la aplicación) --------------
url_curso <- "https://raw.githubusercontent.com/pf0953-programacionr/2026-ii/main/datos/"

# Población de 2022 por cantón (INEC)
poblacion_cantones <- read_csv(
  paste0(url_curso, "cantones.csv"),
  show_col_types = FALSE
) |>
  select(provincia, canton, poblacion)

# Cantones del IGN (CRTM05), con dos nombres corregidos para que coincidan
# con los del INEC, y con su población
cantones <- st_read(paste0(url_curso, "cantones.gpkg"), quiet = TRUE) |>
  mutate(
    canton = case_when(
      canton == "León Cortés Castro" ~ "León Cortés",
      canton == "Vázquez de Coronado" ~ "Vásquez de Coronado",
      .default = canton
    )
  ) |>
  left_join(poblacion_cantones, by = c("provincia", "canton"))

# Padrón de ASADAS de ARESEP: la tabla con coordenadas CRTM05 se convierte
# en una capa de puntos, y el cantón y la provincia de cada ASADA se
# obtienen de sus coordenadas con una unión espacial
# (medir en CRTM05, dibujar en WGS84)
asadas <- read_csv("datos/asadas_aresep.csv", show_col_types = FALSE) |>
  select(
    id = `Id Asada`,
    operador = Operador,
    tipo_sistema = `Tipo de Sistema`,
    distrito = Distrito,
    telefono = Teléfono,
    correo = Correo,
    x = X,
    y = Y
  ) |>
  mutate(
    nombre = str_squish(str_remove(operador, "^\\d{5}-\\d{4}_")),
    tipo_sistema = str_to_sentence(tipo_sistema),
    distrito = str_replace_all(str_to_title(distrito), " De ", " de "),
    telefono = str_replace(telefono, "SIN INFORMACIÓN", "Sin información"),
    correo = str_replace(correo, "SIN INFORMACIÓN", "Sin información")
  ) |>
  st_as_sf(coords = c("x", "y"), crs = 5367) |>
  st_transform(8908) |>
  st_join(select(cantones, provincia, canton)) |>
  # Una ASADA cae justo sobre el límite entre dos cantones: queda una fila
  distinct(id, .keep_all = TRUE) |>
  st_transform(4326)

# Cantones simplificados (tolerancia de 100 m, en CRTM05) y en WGS84,
# para el mapa web
cantones_mapa <- cantones |>
  st_simplify(dTolerance = 100) |>
  st_transform(4326)

# Opciones de los dos controles, calculadas a partir de los datos
provincias <- sort(unique(asadas$provincia))
tipos <- sort(unique(asadas$tipo_sistema))

# Población por provincia, para la tasa de la caja de valor
poblacion_provincias <- poblacion_cantones |>
  group_by(provincia) |>
  summarize(poblacion = sum(poblacion))

# Colores del tipo de sistema (los mismos de las tareas 2 y 3) y paletas
colores_tipo <- c(
  "Gravedad" = "#2a78d6",
  "Bombeo" = "#eb6834",
  "Mixto" = "#1baf7a",
  "Sin información" = "#5a5955"
)

paleta_tipo <- colorFactor(palette = unname(colores_tipo[tipos]), levels = tipos)

paleta_tasa <- colorBin(
  palette = "YlGnBu",
  domain = c(0, 30),
  bins = c(0, 1, 2.5, 5, 10, 20, 30),
  na.color = "#d9d9d9"
)

# Textos de la tabla interactiva en español
idioma_tabla <- list(
  thousands = " ",
  search = "Buscar:",
  lengthMenu = "Mostrar _MENU_ ASADAS",
  info = "Mostrando _START_ a _END_ de _TOTAL_ ASADAS",
  infoEmpty = "No hay ASADAS",
  infoFiltered = "(filtradas de _MAX_)",
  zeroRecords = "No se encontraron coincidencias",
  paginate = list(previous = "Anterior", `next` = "Siguiente")
)

# Interfaz de usuario ----------------------------------------------------
ui <- page_sidebar(
  title = "Las ASADAS de Costa Rica",
  sidebar = sidebar(
    selectInput(
      inputId = "provincia",
      label = "Provincia",
      choices = c("Todas", provincias)
    ),
    checkboxGroupInput(
      inputId = "tipo",
      label = "Tipo de sistema",
      choices = tipos,
      selected = tipos
    ),
    helpText(
      "Fuentes: padrón de ASADAS de ARESEP (2019), límites cantonales",
      "del IGN (s. f.) y población de 2022 del INEC (2023)."
    )
  ),
  layout_columns(
    value_box(title = "ASADAS", value = textOutput("asadas")),
    value_box(
      title = "ASADAS por 10 000 habitantes",
      value = textOutput("tasa")
    ),
    value_box(title = "Operan por bombeo", value = textOutput("bombeo")),
    fill = FALSE
  ),
  layout_columns(
    card(
      card_header("Ubicación de las ASADAS y ASADAS por 10 000 habitantes"),
      leafletOutput("mapa", height = 480),
      full_screen = TRUE
    ),
    card(
      card_header("Cantones con más ASADAS, por tipo de sistema"),
      plotlyOutput("grafico", height = 480),
      full_screen = TRUE
    ),
    col_widths = c(7, 5)
  ),
  card(
    card_header("Lista de ASADAS"),
    DTOutput("tabla"),
    full_screen = TRUE
  ),
  fillable = FALSE
)

# Servidor ---------------------------------------------------------------
server <- function(input, output, session) {
  # Expresión reactiva: las ASADAS que cumplen los dos filtros
  asadas_filtradas <- reactive({
    filtradas <- filter(asadas, tipo_sistema %in% input$tipo)

    if (input$provincia != "Todas") {
      filtradas <- filter(filtradas, provincia == input$provincia)
    }

    filtradas
  })

  # Cajas de valor
  output$asadas <- renderText({
    scales::number(nrow(asadas_filtradas()), big.mark = " ")
  })

  output$tasa <- renderText({
    if (input$provincia == "Todas") {
      poblacion <- sum(poblacion_provincias$poblacion)
    } else {
      poblacion <- poblacion_provincias |>
        filter(provincia == input$provincia) |>
        pull(poblacion)
    }

    scales::number(nrow(asadas_filtradas()) / poblacion * 10000, accuracy = 0.1)
  })

  output$bombeo <- renderText({
    validate(need(nrow(asadas_filtradas()) > 0, "Sin ASADAS"))

    porcentaje <- 100 * mean(asadas_filtradas()$tipo_sistema == "Bombeo")
    paste0(scales::number(porcentaje, accuracy = 1), " %")
  })

  # Mapa
  output$mapa <- renderLeaflet({
    validate(need(nrow(asadas_filtradas()) > 0, "No hay ASADAS con estos filtros."))

    # ASADAS por cantón en la selección y su tasa por 10 000 habitantes
    asadas_canton <- asadas_filtradas() |>
      st_drop_geometry() |>
      count(provincia, canton, name = "asadas")

    cantones_tasa <- cantones_mapa |>
      left_join(asadas_canton, by = c("provincia", "canton")) |>
      mutate(
        asadas = replace_na(asadas, 0),
        tasa = if_else(asadas > 0, asadas / poblacion * 10000, NA)
      )

    if (input$provincia != "Todas") {
      cantones_tasa <- filter(cantones_tasa, provincia == input$provincia)
    }

    # Extensión del mapa: la de las ASADAS seleccionadas
    extension <- st_bbox(asadas_filtradas())

    leaflet() |>
      addProviderTiles(providers$Esri.WorldGrayCanvas, group = "Fondo gris (Esri)") |>
      addTiles(group = "OpenStreetMap") |>
      addPolygons(
        data = cantones_tasa,
        fillColor = ~paleta_tasa(tasa),
        fillOpacity = 0.6,
        color = "white",
        weight = 0.8,
        label = ~if_else(
          asadas > 0,
          paste0(canton, ": ", asadas, " ASADAS, ", round(tasa, 1), " por 10 000 hab."),
          paste0(canton, ": sin ASADAS en la selección")
        ),
        group = "ASADAS por 10 000 hab."
      ) |>
      addCircleMarkers(
        data = asadas_filtradas(),
        radius = 3,
        color = ~paleta_tipo(tipo_sistema),
        fillOpacity = 0.85,
        stroke = FALSE,
        label = ~paste0(nombre, " (", tipo_sistema, ")"),
        popup = ~paste0(
          "<b>", nombre, "</b><br>",
          "Distrito: ", distrito, " (", canton, ", ", provincia, ")<br>",
          "Tipo de sistema: ", tipo_sistema, "<br>",
          "Teléfono: ", telefono, "<br>",
          "Correo: ", correo
        ),
        group = "ASADAS"
      ) |>
      addLegend(
        position = "bottomright",
        pal = paleta_tasa,
        values = cantones_tasa$tasa,
        title = "ASADAS por<br>10 000 hab.",
        na.label = "Sin ASADAS",
        opacity = 0.7,
        group = "ASADAS por 10 000 hab."
      ) |>
      addLegend(
        position = "bottomleft",
        pal = paleta_tipo,
        values = tipos,
        title = "Tipo de sistema",
        opacity = 0.9,
        group = "ASADAS"
      ) |>
      addLayersControl(
        baseGroups = c("Fondo gris (Esri)", "OpenStreetMap"),
        overlayGroups = c("ASADAS", "ASADAS por 10 000 hab.")
      ) |>
      addScaleBar(position = "bottomleft", options = scaleBarOptions(imperial = FALSE)) |>
      fitBounds(
        extension[["xmin"]], extension[["ymin"]],
        extension[["xmax"]], extension[["ymax"]]
      )
  })

  # Gráfico
  output$grafico <- renderPlotly({
    validate(need(nrow(asadas_filtradas()) > 0, "No hay ASADAS con estos filtros."))

    asadas_canton_tipo <- asadas_filtradas() |>
      st_drop_geometry() |>
      count(canton, tipo_sistema, name = "asadas")

    # Los diez cantones con más ASADAS en la selección
    cantones_principales <- asadas_canton_tipo |>
      group_by(canton) |>
      summarize(total = sum(asadas)) |>
      slice_max(total, n = 10, with_ties = FALSE) |>
      pull(canton)

    grafico <- asadas_canton_tipo |>
      filter(canton %in% cantones_principales) |>
      ggplot(aes(
        x = asadas,
        y = fct_reorder(canton, asadas, .fun = sum),
        fill = tipo_sistema,
        text = paste0(canton, "<br>", tipo_sistema, ": ", asadas, " ASADAS")
      )) +
      geom_col(position = position_stack(reverse = TRUE)) +
      scale_fill_manual(values = colores_tipo) +
      labs(x = "Cantidad de ASADAS", y = NULL, fill = "Tipo de sistema") +
      theme_minimal()

    # Leyenda horizontal debajo del gráfico, para que no tape las barras
    # cuando la tarjeta es angosta
    ggplotly(grafico, tooltip = "text") |>
      layout(legend = list(orientation = "h", x = 0, y = -0.18, yanchor = "top")) |>
      config(locale = "es", displaylogo = FALSE)
  })

  # Tabla
  output$tabla <- renderDT({
    validate(need(nrow(asadas_filtradas()) > 0, "No hay ASADAS con estos filtros."))

    asadas_filtradas() |>
      st_drop_geometry() |>
      select(nombre, provincia, canton, distrito, tipo_sistema, telefono, correo) |>
      datatable(
        rownames = FALSE,
        colnames = c(
          "ASADA", "Provincia", "Cantón", "Distrito", "Tipo de sistema",
          "Teléfono", "Correo electrónico"
        ),
        options = list(pageLength = 5, dom = "ftip", language = idioma_tabla)
      )
  })
}

# Aplicación -------------------------------------------------------------
shinyApp(ui = ui, server = server)
