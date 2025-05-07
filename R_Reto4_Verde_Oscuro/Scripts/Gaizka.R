# Librerías necesarias
library(shiny)
library(dplyr)
library(ggplot2)
library(DT)
library(shinythemes)
library(shinyjs)
library(plotly)

# Cargar datos con ruta relativa
ruta_datos <- file.path("Datos", "Transformados", "compras_por_cliente.RDS")
if (!file.exists(ruta_datos)) stop("❌ El archivo de datos no se encuentra en la ruta especificada.")
data <- readRDS(ruta_datos)

# Validación y transformación de columnas
required_cols <- c("frecuencia_compra", "promedio_articulos_por_compra", "articulos_diferentes_total", "id_cliente_enc", "articulo_mas_comprado")
missing_cols <- setdiff(required_cols, colnames(data))
if (length(missing_cols) > 0) stop(paste("❌ Faltan columnas:", paste(missing_cols, collapse = ", ")))

data <- data %>%
  mutate(
    frecuencia_compra = suppressWarnings(as.numeric(as.character(frecuencia_compra))),
    promedio_articulos_por_compra = suppressWarnings(as.numeric(as.character(promedio_articulos_por_compra))),
    articulos_diferentes = suppressWarnings(as.numeric(as.character(articulos_diferentes_total))),
    frecuencia_rango = cut(frecuencia_compra, breaks = c(-Inf, 25, 50, 75, Inf),
                           labels = c("Baja (≤25)", "Media (26–50)", "Alta (51–75)", "Muy alta (>75)"), right = TRUE),
    promedio_rango = cut(promedio_articulos_por_compra, breaks = c(-Inf, 25, 50, 75, Inf),
                         labels = c("Pocos (≤25)", "Normal (26–50)", "Muchos (51–75)", "Excesivo (>75)"), right = TRUE),
    articulos_rango = cut(articulos_diferentes, breaks = c(-Inf, 25, 50, 75, Inf),
                          labels = c("Muy pocos (≤25)", "Pocos (26–50)", "Varios (51–75)", "Muchos (>75)"), right = TRUE),
    cliente_num = row_number()
  )

if (anyNA(data[c("frecuencia_compra", "promedio_articulos_por_compra", "articulos_diferentes")])) {
  warning("⚠️ Se detectaron valores NA en las columnas transformadas.")
}

# Interfaz
ui <- fluidPage(
  useShinyjs(),
  theme = shinytheme("flatly"),
  titlePanel("🔍 Análisis de Clientes - Perfil de Compra"),
  sidebarLayout(
    sidebarPanel(
      h4("Filtros de cliente"),
      selectInput("frecuencia_cat", "📊 Rango de frecuencia de compra:", choices = levels(data$frecuencia_rango), selected = levels(data$frecuencia_rango), multiple = TRUE),
      selectInput("promedio_cat", "🛒 Promedio de artículos por compra:", choices = levels(data$promedio_rango), selected = levels(data$promedio_rango), multiple = TRUE),
      selectInput("articulos_cat", "📦 Rango de artículos diferentes:", choices = levels(data$articulos_rango), selected = levels(data$articulos_rango), multiple = TRUE),
      selectInput("cliente", "👤 Seleccionar cliente:", choices = c("Ninguno", paste0("Cliente ", data$cliente_num, " (ID: ", data$id_cliente_enc, ")")), selected = "Ninguno"),
      selectInput("top_n", "Número de productos a mostrar:", choices = c(5, 10, 20, 30, 40, 50), selected = 10),
      numericInput("n_clusters", "Número de clusters para agrupamiento:", value = 4, min = 2, max = 10)
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("📊 Perfil de Clientes",
                 tabsetPanel(
                   tabPanel("📈 Frecuencia de Compra", plotOutput("scatterPlotFrecuencia")),
                   tabPanel("🛒 Promedio de Artículos", plotOutput("scatterPlotPromedio")),
                   tabPanel("📦 Artículos Diferentes", plotOutput("scatterPlotArticulos")),
                   tabPanel("🏆 Top Productos", plotOutput("graficoProductos"))
                 )
        ),
        tabPanel("🤖 Agrupamiento y recomendaciones",
                 tabsetPanel(
                   tabPanel("🌐 Visualización 3D", plotlyOutput("grafico3D", height = "600px")),
                   tabPanel("🔮 Recomendaciones", verbatimTextOutput("recomendaciones"))
                 )
        ),
        tabPanel("📋 Tabla de clientes filtrados", DTOutput("tablaClientes")),
        tabPanel("🔎 Detalle de cliente", uiOutput("detalleCliente"))
      )
    )
  )
)

# Servidor
server <- function(input, output, session) {
  
  observe({
    if (input$cliente == "Ninguno") {
      enable("frecuencia_cat"); enable("promedio_cat"); enable("articulos_cat")
    } else {
      disable("frecuencia_cat"); disable("promedio_cat"); disable("articulos_cat")
    }
  })
  
  datos_filtrados <- reactive({
    if (input$cliente == "Ninguno") {
      data %>% filter(
        frecuencia_rango %in% input$frecuencia_cat,
        promedio_rango %in% input$promedio_cat,
        articulos_rango %in% input$articulos_cat
      )
    } else data
  })
  
  datos_clusterizados <- reactive({
    df_clust <- data %>% select(frecuencia_compra, promedio_articulos_por_compra, articulos_diferentes) %>% scale()
    kmeans_result <- kmeans(df_clust, centers = input$n_clusters, nstart = 25)
    data_clust <- as.data.frame(df_clust)
    data_clust$cluster <- as.factor(kmeans_result$cluster)
    data_clust$id_cliente_enc <- data$id_cliente_enc
    data_clust
  })
  
  cliente_datos <- reactive({
    if (input$cliente != "Ninguno") {
      id_real <- gsub(".*ID: (.*)\\)", "\\1", input$cliente)
      cliente_base <- data %>% filter(id_cliente_enc == id_real)
      cluster_info <- datos_clusterizados() %>% filter(id_cliente_enc == id_real) %>% select(cluster)
      if (nrow(cluster_info) > 0) {
        cliente_base$cluster <- cluster_info$cluster
      } else {
        cliente_base$cluster <- NA
      }
      cliente_base
    } else NULL
  })
  
  output$scatterPlotFrecuencia <- renderPlot({
    df <- datos_filtrados()
    cliente_info <- cliente_datos()
    validate(need(nrow(df) > 0, "⚠️ No hay datos para mostrar."))
    p <- ggplot(df, aes(x = frecuencia_compra, fill = frecuencia_rango)) +
      geom_histogram(binwidth = 2, color = "black", alpha = 0.7) +
      labs(title = "📊 Distribución de Frecuencia de Compra", x = "Frecuencia", y = "Número de Clientes", fill = "Rango") +
      theme_minimal()
    if (!is.null(cliente_info)) p <- p + geom_vline(xintercept = cliente_info$frecuencia_compra, color = "red", linetype = "dashed")
    p
  })
  
  output$scatterPlotPromedio <- renderPlot({
    df <- datos_filtrados()
    cliente_info <- cliente_datos()
    validate(need(nrow(df) > 0, "⚠️ No hay datos para mostrar."))
    p <- ggplot(df, aes(x = promedio_articulos_por_compra, fill = promedio_rango)) +
      geom_density(alpha = 0.6) +
      labs(title = "🛒 Densidad del Promedio de Artículos", x = "Promedio", y = "Densidad", fill = "Categoría") +
      theme_minimal()
    if (!is.null(cliente_info)) p <- p + geom_vline(xintercept = cliente_info$promedio_articulos_por_compra, color = "red", linetype = "dashed")
    p
  })
  
  output$scatterPlotArticulos <- renderPlot({
    df <- datos_filtrados()
    cliente_info <- cliente_datos()
    validate(need(nrow(df) > 0, "⚠️ No hay datos para mostrar."))
    p <- ggplot(df, aes(x = articulos_rango, y = articulos_diferentes)) +
      geom_jitter(width = 0.2, alpha = 0.4, size = 2, color = "black") +
      labs(title = "📦 Clientes por Categoría de Artículos Diferentes", x = "Rango", y = "Cantidad de Artículos") +
      theme_minimal()
    if (!is.null(cliente_info)) p <- p + geom_point(data = cliente_info, aes(x = articulos_rango, y = articulos_diferentes), color = "red", size = 4)
    p
  })
  
  output$graficoProductos <- renderPlot({
    df <- cliente_datos()
    validate(need(!is.null(df), "⚠️ Selecciona un cliente para ver sus productos más comprados."))
    top_n <- as.numeric(input$top_n)
    productos <- df %>% pull(articulo_mas_comprado) %>% unlist() %>% table() %>% sort(decreasing = TRUE)
    productos_df <- head(data.frame(Producto = names(productos), Frecuencia = as.numeric(productos)), top_n)
    ggplot(productos_df, aes(x = reorder(Producto, Frecuencia), y = Frecuencia)) +
      geom_col(fill = "steelblue") +
      coord_flip() +
      labs(title = paste("🏆 Top", top_n, "Productos del Cliente"), x = "Producto", y = "Frecuencia") +
      theme_minimal()
  })
  
  output$grafico3D <- renderPlotly({
    df <- datos_clusterizados()
    plot_ly(df, x = ~frecuencia_compra, y = ~promedio_articulos_por_compra, z = ~articulos_diferentes,
            color = ~cluster, colors = "Set1", type = "scatter3d", mode = "markers",
            marker = list(size = 10), text = ~paste("ID Cliente:", id_cliente_enc)) %>%
      layout(title = "🌐 Agrupamiento de Clientes en 3D")
  })
  
  output$recomendaciones <- renderPrint({
    df <- cliente_datos()
    validate(need(!is.null(df), "⚠️ Selecciona un cliente para ver recomendaciones."))
    cat("🔮 Recomendaciones para el cliente seleccionado:\n")
    if (df$frecuencia_compra < 20) cat("- Incentivar mayor frecuencia de compra con descuentos por visitas recurrentes.\n")
    if (df$promedio_articulos_por_compra < 10) cat("- Promocionar ventas cruzadas para aumentar el ticket medio.\n")
    if (df$articulos_diferentes < 15) cat("- Sugerir nuevos productos según categoría preferida.\n")
    cat("- Revisar historial para ofrecer promociones personalizadas.\n")
  })
  
  output$tablaClientes <- renderDT({
    df <- datos_filtrados()
    datatable(df[, c("id_cliente_enc", "frecuencia_compra", "promedio_articulos_por_compra", "articulos_diferentes")],
              options = list(pageLength = 10), rownames = FALSE)
  })
  
  output$detalleCliente <- renderUI({
    df <- cliente_datos()
    if (is.null(df)) return(h5("Selecciona un cliente para ver el detalle."))
    
    recomendaciones <- c()
    if (df$frecuencia_compra < 20) recomendaciones <- c(recomendaciones, "- Incentivar mayor frecuencia de compra con descuentos por visitas recurrentes.")
    if (df$promedio_articulos_por_compra < 10) recomendaciones <- c(recomendaciones, "- Promocionar ventas cruzadas para aumentar el ticket medio.")
    if (df$articulos_diferentes < 15) recomendaciones <- c(recomendaciones, "- Sugerir nuevos productos según categoría preferida.")
    recomendaciones <- c(recomendaciones, "- Revisar historial para ofrecer promociones personalizadas.")
    
    wellPanel(
      h4("👤 Detalle del Cliente"),
      tags$ul(
        tags$li(strong("ID Cliente:"), df$id_cliente_enc),
        tags$li(strong("Frecuencia de compra:"), df$frecuencia_compra),
        tags$li(strong("Promedio de artículos por compra:"), df$promedio_articulos_por_compra),
        tags$li(strong("Artículos diferentes totales:"), df$articulos_diferentes),
        tags$li(strong("Cluster asignado:"), df$cluster)
      ),
      br(),
      h5("🔮 Recomendaciones personalizadas:"),
      tags$ul(
        lapply(recomendaciones, tags$li)
      )
    )
  })
  
}

shinyApp(ui, server)

