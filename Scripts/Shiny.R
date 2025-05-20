# ======================
# LIBRERÍAS
# ======================
library(shiny)
library(dplyr)
library(ggplot2)
library(DT)
library(shinythemes)
library(shinyWidgets)
library(shinyjs)
library(plotly)
library(fmsb)
library(cluster)
library(factoextra)

# ======================
# CONFIGURACIÓN INICIAL
# ======================
# Paleta de colores
paleta_colores <- c(
  "#E60026",  
  "#005AA7",  
  "#F2F2F2", 
  "#333333",  
  "#7BBE3A"   
)

# ======================
# CARGA DE DATOS
# ======================
# Cargar datos con ruta relativa
ruta_datos <- file.path("Datos", "Transformados", "compras_por_cliente.RDS")
if (!file.exists(ruta_datos)) stop("❌ El archivo de datos no se encuentra en la ruta especificada.")
data <- readRDS(ruta_datos)

# Validación y transformación de columnas
required_cols <- c("frecuencia_compra", "promedio_articulos_por_compra", "articulos_diferentes_total", "id_cliente_enc", "articulo_mas_comprado")
missing_cols <- setdiff(required_cols, colnames(data))
if (length(missing_cols) > 0) stop(paste("❌ Faltan columnas:", paste(missing_cols, collapse = ", ")))

# Transformación de datos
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

# ======================
# INTERFAZ DE USUARIO
# ======================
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
      selectInput("top_n", "Número de productos a mostrar:", choices = c(5, 10, 20, 30, 40, 50), selected = 10)
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("📊 Perfil de Clientes",
                 tabsetPanel(
                   tabPanel("📈 Frecuencia de Compra", downloadButton("descargar_frecuencia", "Descargar 📥"), plotOutput("scatterPlotFrecuencia")),
                   tabPanel("🛒 Promedio de Artículos", downloadButton("descargar_histograma", "Descargar 📥"), plotOutput("graficoHistPromedios")),
                   tabPanel("📦 Artículos Diferentes", downloadButton("descargar_barras_articulos", "Descargar 📥"), plotOutput("graficoRangoArticulos")),
                   tabPanel("🏆 Top Productos", downloadButton("descargar_productos", "Descargar 📥"), plotOutput("graficoProductos")),
                   tabPanel("🌐 Radar de Cliente", downloadButton("descargar_cliente", "Descargar 📥"), plotOutput("graficoRadar"))
                 )
        ),
        tabPanel("🤖 Agrupamiento",
                 tabsetPanel(
                   tabPanel("🌐 Visualización 3D", downloadButton("descargar_3D", "Descargar 📥"), plotlyOutput("grafico3D", height = "600px")),
                   tabPanel("🌐 Radar por Cluster", downloadButton("descargar_cluster", "Descargar 📥"), plotOutput("graficoRadarCluster", height = "600px", width = "100%"), br(), uiOutput("textoRadarCluster"))
                 )
        ),
        tabPanel("📋 Tabla de clientes filtrados", DTOutput("tablaClientes")),
        tabPanel("🔎 Detalle de cliente", uiOutput("detalleCliente")),
        
        # Nueva pestaña añadida
        tabPanel("🧠 Evaluación algoritmos recomendación",
                 tabsetPanel(
                   tabPanel("📈 Precision-Recall", 
                            downloadButton("descargar_precision_recall", "Descargar 📥"), 
                            plotOutput("plotPrecisionRecall")),
                   tabPanel("📉 Indicadores error", 
                            downloadButton("descargar_indicadores_error", "Descargar 📥"), 
                            plotOutput("plotIndicadoresError"))
                 )
        )
      )
    )
  )
)


# ======================
# SERVIDOR
# ======================
server <- function(input, output, session) {
  
  # ======================
  # REACTIVOS
  # ======================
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
    columnas_usar <- c("frecuencia_compra", "promedio_articulos_por_compra", "articulos_diferentes")
    df_clust <- data %>% select(all_of(columnas_usar))
    df_scaled <- scale(df_clust)
    colnames(df_scaled) <- columnas_usar
    data_clust <- as.data.frame(df_scaled)
    kmeans_result <- kmeans(df_scaled, centers = 5, nstart = 25)
    data_clust$cluster <- as.factor(kmeans_result$cluster)
    data_clust$id_cliente_enc <- data$id_cliente_enc
    data_clust
  })
  
  radar_por_cluster <- reactive({
    clust_data <- datos_clusterizados()
    resumen <- clust_data %>%
      group_by(cluster) %>%
      summarise(
        Frecuencia = mean(frecuencia_compra, na.rm = TRUE),
        Promedio = mean(promedio_articulos_por_compra, na.rm = TRUE),
        Artículos = mean(articulos_diferentes, na.rm = TRUE)
      )
    max_vals <- apply(resumen[, -1], 2, max)
    resumen_norm <- resumen
    resumen_norm[, -1] <- sweep(resumen[, -1], 2, max_vals, FUN = "/")
    resumen_norm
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
  
  # ======================
  # GRÁFICOS
  # ======================
  output$scatterPlotFrecuencia <- renderPlot({
    df <- datos_filtrados()
    cliente_info <- cliente_datos()
    validate(need(nrow(df) > 0, "⚠ No hay datos para mostrar."))
    p <- ggplot(df, aes(x = frecuencia_compra, fill = frecuencia_rango)) +
      geom_histogram(binwidth = 2, fill = "red", color = "red", alpha = 0.7) +
      labs(title = "📊 Distribución de Frecuencia de Compra", x = "Frecuencia", y = "Número de Clientes", fill = "Rango") +
      theme_minimal()+ theme(legend.position = "none")
    if (!is.null(cliente_info)) p <- p + geom_vline(xintercept = cliente_info$frecuencia_compra, color = "red", linetype = "dashed")
    p
  })
  
  output$graficoHistPromedios <- renderPlot({
    data_filtrada <- data %>%
      filter(
        frecuencia_rango %in% input$frecuencia_cat,
        promedio_rango %in% input$promedio_cat,
        articulos_rango %in% input$articulos_cat
      )
    
    cliente_valor <- if (input$cliente != "Ninguno") {
      data %>%
        filter(paste0("Cliente ", cliente_num, " (ID: ", id_cliente_enc, ")") == input$cliente) %>%
        pull(promedio_articulos_por_compra)
    } else {
      NA
    }
    
    p <- ggplot(data_filtrada, aes(x = promedio_articulos_por_compra)) +
      geom_histogram(aes(y = ..density..), fill = paleta_colores[2], bins = 30, alpha = 0.8) +  # Normaliza para superponer densidad
      geom_density(color = "black", size = 1.2, adjust = 1.2) +  # Línea suavizada encima
      labs(
        title = "Distribución del Promedio de Artículos por Compra",
        x = "Promedio de artículos por compra",
        y = "Densidad"
      ) +
      theme_minimal()
    
    if (!is.na(cliente_valor) && length(cliente_valor) > 0) {
      p <- p + geom_vline(xintercept = cliente_valor, color = paleta_colores[1], linetype = "dashed", size = 1.2)
    }
    
    p
  })
  
  
  output$graficoRangoArticulos <- renderPlot({
    data_filtrada <- data %>%
      filter(
        frecuencia_rango %in% input$frecuencia_cat,
        promedio_rango %in% input$promedio_cat,
        articulos_rango %in% input$articulos_cat
      )
    
    cliente_valor <- if (input$cliente != "Ninguno") {
      data %>%
        filter(paste0("Cliente ", cliente_num, " (ID: ", id_cliente_enc, ")") == input$cliente) %>%
        pull(articulos_diferentes)
    } else {
      NA
    }
    
    max_valor <- max(data_filtrada$articulos_diferentes, na.rm = TRUE)
    limite_superior <- max_valor * 1.2  # Aumentamos 20% el tope del eje Y
    
    p <- ggplot(data_filtrada, aes(x = "", y = articulos_diferentes)) +
      geom_boxplot(fill = paleta_colores[2], alpha = 0.7, width = 0.3) +
      coord_cartesian(ylim = c(0, 400)) +  # Ajusta el eje Y
      labs(
        title = "Distribución de Artículos Diferentes Comprados",
        x = NULL,
        y = "Cantidad de artículos diferentes"
      ) +
      theme_minimal(base_size = 14)  # texto un poco más grande
    
    if (!is.na(cliente_valor) && length(cliente_valor) > 0) {
      p <- p + geom_point(aes(x = "", y = cliente_valor),
                          color = paleta_colores[1],
                          size = 4,
                          shape = 18)
    }
    
    p
  })
  
  
  output$graficoProductos <- renderPlot({
    df <- cliente_datos()
    top_n <- as.numeric(input$top_n)
    if (is.null(df)) {
      df <- datos_filtrados()
      titulo <- paste("🌍 Top", top_n, "Productos Globales")
    } else {
      titulo <- paste("🏆 Top", top_n, "Productos del Cliente")
    }
    validate(
      need("articulo_mas_comprado" %in% colnames(df), "La columna 'articulo_mas_comprado' no existe."),
      need(nrow(df) > 0, "⚠️ No hay datos disponibles.")
    )
    productos <- unlist(df$articulo_mas_comprado)
    productos_tabla <- table(productos)
    productos_df <- sort(productos_tabla, decreasing = TRUE) %>%
      head(top_n) %>%
      as.data.frame()
    colnames(productos_df) <- c("Producto", "Frecuencia")
    ggplot(productos_df, aes(x = reorder(Producto, Frecuencia), y = Frecuencia)) +
      geom_col(fill = "#2C6B8E") +
      coord_flip() +
      labs(title = titulo, x = "Producto", y = "Frecuencia") +
      theme_minimal(base_size = 14)
  })
  
  output$graficoRadar <- renderPlot({
    df <- cliente_datos()
    validate(need(!is.null(df), "⚠️ Selecciona un cliente para ver su perfil en radar."))
    
    max_values <- apply(data[, c("frecuencia_compra", "promedio_articulos_por_compra", "articulos_diferentes")], 2, max, na.rm = TRUE)
    min_values <- rep(0, 3)
    
    radar_data <- rbind(
      max_values,
      min_values,
      df[, c("frecuencia_compra", "promedio_articulos_por_compra", "articulos_diferentes")]
    )
    colnames(radar_data) <- c("Frecuencia", "Promedio", "Artículos")
    
    radarchart(radar_data,
               axistype = 1,
               pcol = rgb(0.2, 0.5, 0.5, 0.9),
               pfcol = rgb(0.2, 0.5, 0.5, 0.5),
               plwd = 4,
               cglcol = "grey", cglty = 1, axislabcol = "black",
               caxislabels = seq(0, max(max_values), length.out = 5),
               cglwd = 0.8,
               vlcex = 1.2,
               title = paste("🌐 Perfil Radar - Cliente", df$id_cliente_enc)
    )
  })
  
  output$graficoRadarCluster <- renderPlot({
    df <- radar_por_cluster()
    validate(need(nrow(df) >= 1, "⚠️ No hay datos para graficar."))
    df <- head(df, 5)
    data_radar <- df[, 2:4]
    data_radar <- rbind(
      rep(1, ncol(data_radar)),
      rep(0, ncol(data_radar)),
      data_radar
    )
    colnames(data_radar) <- c("Frecuencia", "Promedio", "Artículos")
    radarchart(data_radar,
               axistype = 1,
               pcol = paleta_colores[1:nrow(df)],
               pfcol = scales::alpha(paleta_colores[1:nrow(df)], 0.3),
               plwd = 3,
               plty = 1,
               cglcol = "grey", cglty = 1, cglwd = 0.8,
               axislabcol = "black", caxislabels = seq(0, 1, 0.25),
               vlcex = 1.2,
               pty = 0,
               pch = NA
    )
    
    legend("topright",
           legend = paste("Cluster", df$cluster),
           col = paleta_colores[1:nrow(df)],
           lty = 1, lwd = 3, bty = "n")
  })
  
  output$textoRadarCluster <- renderUI({
    HTML("
    <div style='padding-top:10px;'>
      <h5>📌 Interpretación:</h5>
      <ul>
        <li><b>Frecuencia:</b> Número de veces que el cliente compra en un periodo.</li>
        <li><b>Promedio:</b> Cantidad media de artículos comprados por compra</li>
        <li><b>Artículos:</b> Diversidad de productos distintos comprados.</li>
        </div>
  ")
  })
  
  
  output$grafico3D <- renderPlotly({
    df <- datos_clusterizados()
    plot_ly(df, x = ~frecuencia_compra, y = ~promedio_articulos_por_compra, z = ~articulos_diferentes,
            color = ~cluster, colors = paleta_colores, type = "scatter3d", mode = "markers",
            marker = list(size = 10), text = ~paste("ID Cliente:", id_cliente_enc)) %>%
      layout(title = "🌐 Agrupamiento de Clientes en 3D")
  })
  
  # ======================
  # TABLAS
  # ======================
  output$tablaClientes <- renderDT({
    df <- datos_filtrados()
    datatable(df[, c("id_cliente_enc", "frecuencia_compra", "promedio_articulos_por_compra", "articulos_diferentes")],
              options = list(pageLength = 10), rownames = FALSE)
  })
  
  # ======================
  # DETALLES DE CLIENTE
  # ======================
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
      h4("🔮 Recomendaciones:"),
      tags$ul(lapply(recomendaciones, tags$li))
    )
  })
  
  # ======================
  # DESCARGAS
  # ======================
  output$descargar_frecuencia <- downloadHandler(
    filename = function() {
      paste0("frecuencia_compra_", Sys.Date(), ".png")
    },
    content = function(file) {
      ggsave(file, plot = {
        df <- datos_filtrados()
        cliente_info <- cliente_datos()
        p <- ggplot(df, aes(x = frecuencia_compra, fill = frecuencia_rango)) +
          geom_histogram(binwidth = 2, color = "black", alpha = 0.7) +
          scale_fill_manual(values = paleta_colores) +
          labs(title = "📊 Distribución de Frecuencia de Compra", x = "Frecuencia", y = "Número de Clientes", fill = "Rango") +
          theme_minimal()
        if (!is.null(cliente_info)) p <- p + geom_vline(xintercept = cliente_info$frecuencia_compra, color = "red", linetype = "dashed")
        p
      }, device = "png")
    }
  )
  
  output$descargar_histograma <- downloadHandler(
    filename = function() {
      paste0("distribucion_promedios_", Sys.Date(), ".png")
    },
    content = function(file) {
      ggsave(file, plot = last_plot(), device = "png", width = 8, height = 5)
    }
  )
  
  output$descargar_barras_articulos <- downloadHandler(
    filename = function() {
      paste0("rango_articulos_diferentes_", Sys.Date(), ".png")
    },
    content = function(file) {
      ggsave(file, plot = last_plot(), device = "png", width = 8, height = 5)
    }
  )
  
  output$descargar_productos <- downloadHandler(
    filename = function() {
      paste0("top_productos_", Sys.Date(), ".png")
    },
    content = function(file) {
      ggsave(file, plot = {
        df <- cliente_datos()
        top_n <- as.numeric(input$top_n)
        productos <- df %>% pull(articulo_mas_comprado) %>% unlist() %>% table() %>% sort(decreasing = TRUE)
        productos_df <- head(data.frame(Producto = names(productos), Frecuencia = as.numeric(productos)), top_n)
        ggplot(productos_df, aes(x = reorder(Producto, Frecuencia), y = Frecuencia)) +
          geom_col(fill = "steelblue") +
          scale_fill_manual(values = paleta_colores) +
          coord_flip() +
          labs(title = paste("🏆 Top", top_n, "Productos del Cliente"), x = "Producto", y = "Frecuencia") +
          theme_minimal()
      }, device = "png")
    }
  )
  
  output$descargar_cliente <- downloadHandler(
    filename = function() {
      paste0("radar_cliente_", Sys.Date(), ".png")
    },
    content = function(file) {
      png(file, width = 700, height = 700)
      df <- cliente_datos()
      
      max_values <- apply(data[, c("frecuencia_compra", "promedio_articulos_por_compra", "articulos_diferentes")], 2, max, na.rm = TRUE)
      min_values <- rep(0, 3)
      
      radar_data <- rbind(
        max_values,
        min_values,
        df[, c("frecuencia_compra", "promedio_articulos_por_compra", "articulos_diferentes")]
      )
      colnames(radar_data) <- c("Frecuencia", "Promedio", "Artículos")
      
      radarchart(radar_data,
                 axistype = 1,
                 pcol = rgb(0.2, 0.5, 0.5, 0.9),
                 pfcol = rgb(0.2, 0.5, 0.5, 0.5),
                 plwd = 4,
                 cglcol = "grey", cglty = 1, axislabcol = "black",
                 caxislabels = seq(0, max(max_values), length.out = 5),
                 cglwd = 0.8,
                 vlcex = 1.2,
                 title = paste("🌐 Perfil Radar - Cliente", df$id_cliente_enc)
      )
      dev.off()
    }
  )
  
  output$descargar_3D <- downloadHandler(
    filename = function() {
      paste0("grafico_3d_", Sys.Date(), ".png")
    },
    content = function(file) {
      plot <- plot_ly(datos_clusterizados(), x = ~frecuencia_compra, y = ~promedio_articulos_por_compra, z = ~articulos_diferentes,
                      color = ~cluster, colors = paleta_colores, type = "scatter3d", mode = "markers",
                      marker = list(size = 10), text = ~paste("ID Cliente:", id_cliente_enc)) %>%
        layout(title = "🌐 Agrupamiento de Clientes en 3D")
      
      export(plot, file = file)
    }
  )
  
  output$descargar_cluster <- downloadHandler(
    filename = function() {
      paste0("radar_cluster_", Sys.Date(), ".png")
    },
    content = function(file) {
      png(file, width = 700, height = 700)
      df <- radar_por_cluster()
      data_radar <- df[, 2:4]
      data_radar <- rbind(
        rep(1, ncol(data_radar)),
        rep(0, ncol(data_radar)),
        data_radar
      )
      colnames(data_radar) <- c("Frecuencia", "Promedio", "Artículos")
      radarchart(data_radar,
                 axistype = 1,
                 pcol = paleta_colores[1:nrow(df)],
                 pfcol = scales::alpha(paleta_colores[1:nrow(df)], 0.3),
                 plwd = 3,
                 plty = 1,
                 cglcol = "grey", cglty = 1, cglwd = 0.8,
                 axislabcol = "black", caxislabels = seq(0, 1, 0.25),
                 vlcex = 1.2,
                 pty = 0,
                 pch = NA
      )
      
      legend("topright",
             legend = paste("Cluster", df$cluster),
             col = paleta_colores[1:nrow(df)],
             lty = 1, lwd = 3, bty = "n")
      dev.off()
    }
  )
}

# ======================
# EJECUCIÓN DE LA APP
# ======================
shinyApp(ui, server)



# Evaluacion algoritmos recomendacion
# -- Precision-Recall - 1 Grafico
# -- Indicadores error -1 Grafico