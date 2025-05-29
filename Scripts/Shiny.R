library(shiny)
library(shinyjs)
library(shinyWidgets)
library(bslib)
library(ggplot2)
library(plotly)
library(DT)
library(dplyr)
library(fmsb)
library(glue)
library(tidyr)
library(recommenderlab)
# ======================
# CONFIGURACIÓN INICIAL - Estilo Eroski
# ======================
paleta_colores <- c(
  "#E2001A",  # Rojo Eroski
  "#A5000B",  # Rojo oscuro
  "#FFFFFF",  # Blanco
  "#808080",  # Gris claro
  "#333333"   # Gris oscuro
)

# ======================
# CARGA Y PREPARACIÓN DE DATOS
# ======================
ruta_datos <- file.path("Datos", "Transformados", "compras_por_cliente.RDS")
if (!file.exists(ruta_datos)) stop("❌ El archivo de datos no se encuentra en la ruta especificada.")
data <- readRDS(ruta_datos)

required_cols <- c("frecuencia_compra", "promedio_articulos_por_compra", "articulos_diferentes_total", "id_cliente_enc", "articulo_mas_comprado")
missing_cols <- setdiff(required_cols, colnames(data))
if (length(missing_cols) > 0) stop(paste("❌ Faltan columnas:", paste(missing_cols, collapse = ", ")))

data <- data %>%
  mutate(
    frecuencia_compra = suppressWarnings(as.numeric(as.character(frecuencia_compra))),
    promedio_articulos_por_compra = suppressWarnings(as.numeric(as.character(promedio_articulos_por_compra))),
    articulos_diferentes = suppressWarnings(as.numeric(as.character(articulos_diferentes_total))),
    frecuencia_rango = cut(frecuencia_compra, breaks = c(-Inf, 25, 50, 75, Inf),
                           labels = c("Baja (≤25)", "Media (26-50)", "Alta (51-75)", "Muy alta (>75)"), right = TRUE),
    promedio_rango = cut(promedio_articulos_por_compra, breaks = c(-Inf, 25, 50, 75, Inf),
                         labels = c("Pocos (≤25)", "Normal (26-50)", "Muchos (51-75)", "Excesivo (>75)"), right = TRUE),
    articulos_rango = cut(articulos_diferentes, breaks = c(-Inf, 25, 50, 75, Inf),
                          labels = c("Muy pocos (≤25)", "Pocos (26-50)", "Varios (51-75)", "Muchos (>75)"), right = TRUE),
    cliente_num = row_number()
  )

# Crear carpeta www si no existe
if (!dir.exists("www")) {
  dir.create("www")
}

# Copiar la imagen a la carpeta www (si no está ya ahí)
if (!file.exists(file.path("www", "foto.jpg"))) {
  file.copy("ruta/origen/foto.jpg", "www/foto.jpg", overwrite = TRUE)
}

load_image_base64 <- function(image_name) {
  image_path <- file.path("www", image_name)
  if (!file.exists(image_path)) {
    warning("Imagen no encontrada: ", image_path)
    return(NULL)
  }
  img_base64 <- base64enc::base64encode(image_path)
  paste0("data:image/jpeg;base64,", img_base64)
}

# Cargar todas las imágenes
img_gaizka <- load_image_base64("foto.jpg")
img_ander <- load_image_base64("ander.jpg")
img_diego <- load_image_base64("diego.jpg")
img_maren <- load_image_base64("maren.jpg")


# Cargar datos para los gráficos de evaluación de algoritmos
matriz_final_rec <- readRDS("Datos/Resultados/matriz_final.rds")
rmeans <- rowMeans(matriz_final_rec)
cmeans <- colMeans(matriz_final_rec)
rcounts <- rowCounts(matriz_final_rec)
ccounts <- colCounts(matriz_final_rec)

# Reducir la dimensionalidad de la matriz
matriz_red <- matriz_final_rec[rowCounts(matriz_final_rec) > 80,]
matriz_red <- matriz_red[,colCounts(matriz_final_rec) > 300]
rmeans_red <- rowMeans(matriz_red)
cmeans_red <- colMeans(matriz_red)
rcounts_red <- rowCounts(matriz_red)
ccounts_red <- colCounts(matriz_red)

# Cargar los resultados de evaluación de los algoritmos
eval_topN <- readRDS("Datos/Resultados/eval_topN.rds")
eval_ratings <- readRDS("Datos/Resultados/eval_ratings.rds")

# Función auxiliar para convertir los resultados de la evaluación a un dataframe
eval_a_df <- function(eval_list) {
  dfs <- list()
  algs <- names(eval_list)
  
  for (i in seq_along(eval_list)) {
    df <- as.data.frame(getConfusionMatrix(eval_list[[i]])[[1]])
    df$algoritmo <- algs[i]
    dfs[[i]] <- df
  }
  
  df_combinado <- do.call(rbind, dfs)
  df_combinado <- df_combinado[, c("algoritmo", setdiff(names(df_combinado), "algoritmo"))]
  return(df_combinado)
}

# Preparar los dataframes para los gráficos específicos de recomendadores
df_eval_topN <- eval_a_df(eval_topN)
df_eval_topN$algoritmo <- factor(df_eval_topN$algoritmo, levels = unique(df_eval_topN$algoritmo))

df_eval_ratings <- eval_a_df(eval_ratings)
df_eval_ratings$algoritmo <- factor(df_eval_ratings$algoritmo, levels = unique(df_eval_ratings$algoritmo))
df_long <- pivot_longer(
  data = df_eval_ratings, 
  cols = c(RMSE, MSE, MAE), 
  names_to = "indicador", 
  values_to = "valor"
)

# Función para crear histogramas
crear_histograma <- function(datos, titulo = "Histograma", xlab = "Valor", ylab = "Frecuencia", bins = 10) {
  df <- data.frame(valor = datos)
  
  ggplot(df, aes(x = valor)) +
    geom_histogram(bins = bins, fill = "#E60026", color = "black", alpha = 0.7) +
    labs(title = titulo, x = xlab, y = ylab) +
    theme_minimal() +
    theme(plot.title = element_text(hjust = 0.5, face = "bold"))
}

# ======================
# INTERFAZ DE USUARIO
# ======================
ui <- fluidPage(
  useShinyjs(),
  theme = bslib::bs_theme(
    version = 5,
    bg = "#FFFFFF",
    fg = "#333333",
    primary = "#E2001A",
    secondary = "#A5000B",
    base_font = font_google("Open Sans"),
    heading_font = font_google("Open Sans")
  ),
  tags$head(
    tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.0.0/css/all.min.css"),
    tags$style(HTML("
      /* Estilos generales */
      body { 
        font-family: 'Open Sans', sans-serif; 
        color: #333333; 
        background-color: #F5F5F5;
      }
      
      /* Portada */
      .hero-section {
        background: linear-gradient(to right, #E2001A, #A5000B);
        color: white;
        padding: 4rem 2rem;
        margin-bottom: 2rem;
        text-align: center;
        border-radius: 0;
      }
      .hero-title { 
        font-size: 2.8rem; 
        font-weight: 700;
        text-shadow: 1px 1px 3px rgba(0,0,0,0.3);
      }
      .hero-subtitle {
        font-size: 1.4rem;
        opacity: 0.9;
      }
      
      /* Botón hero */
      .hero-btn {
        background-color: white;
        color: #E2001A;
        font-size: 1.1rem;
        padding: 0.8rem 2rem;
        border-radius: 4px;
        font-weight: 600;
        border: none;
        transition: all 0.3s ease;
      }
      .hero-btn:hover {
        background-color: #F5F5F5;
        transform: translateY(-2px);
        box-shadow: 0 4px 8px rgba(0,0,0,0.1);
      }
      
      /* Botón volver */
      .back-btn {
        background-color: #E2001A;
        color: white;
        font-size: 1rem;
        padding: 0.6rem 1.5rem;
        border-radius: 4px;
        font-weight: 600;
        border: none;
        transition: all 0.3s ease;
        margin-bottom: 20px;
      }
      .back-btn:hover {
        background-color: #A5000B;
        color: white;
      }
      
      /* Tarjetas de características */
      .feature-container {
        display: flex;
        justify-content: center;
        flex-wrap: wrap;
        gap: 20px;
        padding: 20px 0;
        max-width: 1200px;
        margin: 0 auto;
      }
      .feature-card {
        border: none;
        border-radius: 4px;
        box-shadow: 0 2px 10px rgba(0,0,0,0.08);
        border-top: 4px solid #E2001A;
        padding: 20px;
        width: 300px;
        cursor: pointer;
        transition: all 0.3s ease;
        background: white;
        height: 100%;
        display: flex;
        flex-direction: column;
      }
      .feature-card:hover {
        transform: translateY(-5px);
        box-shadow: 0 8px 20px rgba(0,0,0,0.1);
      }
      .feature-icon {
        color: #E2001A;
        font-size: 2.5rem;
        margin-bottom: 1rem;
      }
      
      /* Subportadas */
      .subportada {
        background-color: white;
        padding: 3rem 2rem;
        border-radius: 8px;
        box-shadow: 0 4px 20px rgba(0,0,0,0.1);
        margin: 2rem auto;
        max-width: 1200px;
      }
      .subportada-title {
        color: #E2001A;
        font-size: 2.2rem;
        margin-bottom: 1.5rem;
        text-align: center;
      }
      .subportada-content {
        font-size: 1.1rem;
        line-height: 1.6;
      }
      
      /* Paneles principales */
      .main-panel {
        background-color: white;
        border-radius: 4px;
        box-shadow: 0 0 20px rgba(0,0,0,0.05);
        padding: 2rem;
        border: 1px solid #EEEEEE;
      }
      .sidebar-panel {
        background-color: white;
        border-radius: 4px;
        box-shadow: 0 0 15px rgba(0,0,0,0.05);
        padding: 1.5rem;
        border: 1px solid #EEEEEE;
      }
      
      /* Pestañas */
      .nav-tabs {
        border-bottom: 2px solid #E2001A;
      }
      .nav-tabs .nav-link {
        border: none;
        color: #666666;
        font-weight: 600;
        padding: 0.8rem 1.5rem;
      }
      .nav-tabs .nav-link.active {
        color: #E2001A;
        border-bottom: 3px solid #E2001A;
        background: transparent;
      }
      
      /* Tarjetas de contenido */
      .card {
        border: none;
        border-radius: 4px;
        box-shadow: 0 2px 10px rgba(0,0,0,0.08);
        margin-bottom: 1.5rem;
        transition: all 0.3s ease;
        border-top: 3px solid #E2001A;
      }
      .card-header {
        background-color: #E2001A;
        color: white;
        font-weight: 600;
        border-radius: 4px 4px 0 0 !important;
        padding: 1rem 1.5rem;
      }
    "))
  ),
  
  # Portada Principal (sin imagen del logo)
  div(
    id = "portada_principal",
    div(
      class = "hero-section",
      div(
        class = "container text-center",
        h1(class = "hero-title", "Análisis de Clientes Eroski"),
        p(class = "hero-subtitle", "Descubre cómo compran nuestros clientes"),
        actionButton("ir_dashboard", "Acceder al Dashboard Completo", 
                     class = "btn btn-lg hero-btn")
      )
    ),
    
    div(
      class = "feature-container",
      # Bloque Segmentación (solo título/icono)
      div(
        class = "feature-card",
        id = "card_segmentacion",
        div(
          class = "text-center",
          div(class = "feature-icon", icon("user-tie", class = "fa-3x")),
          h3("Nuestro Cliente")
        )
      ),
      
      # Bloque Perfiles (solo título/icono)
      div(
        class = "feature-card",
        id = "card_perfiles",
        div(
          class = "text-center",
          div(class = "feature-icon", icon("users", class = "fa-3x")),
          h3("Nosotros")
        )
      ),
      
      # Bloque Tendencias (solo título/icono)
      div(
        class = "feature-card",
        id = "card_tendencias",
        div(
          class = "text-center",
          div(class = "feature-icon", icon("magnifying-glass-chart", class = "fa-3x")),
          h3("Resumen")
        )
      )
    )
  ),
  
  # Subportada Segmentación (sin cambios)
  hidden(
    div(
      id = "subportada_segmentacion",
      div(
        class = "container",
        actionButton("volver_segmentacion", "Volver", class = "back-btn"),
        div(
          class = "subportada",
          h2(class = "subportada-title", "Nuestro cliente"),
          div(
            class = "subportada-content",
            p("Eroski es una de las principales cooperativas de distribución en España, con más de 50 años de historia y un fuerte compromiso con la sostenibilidad y el comercio local. Actualmente estamos trabajando con ellos para reforzar su presencia en el mercado digital y mejorar la experiencia de sus clientes, aprovechando su amplia red y su modelo de negocio único."),
            p("4 Líneas principales de productos:"),
            tags$ul(
              tags$li("Alimentación fresca: Frutas, verduras, carnes y pescados de proveedores locales, con amplia selección de productos ecológicos."),
              tags$li("Gran consumo: Marca blanca Eroski (calidad-premio) y líderes nacionales en alimentación, droguería y limpieza."),
              tags$li("Electrodomésticos y electrónica: Sección destacada en hipermercados con productos de hogar y tecnología básica."),
              tags$li("Textil y hogar: Moda familiar (Txemi), complementos y artículos para el hogar a precios competitivos.")
            ),
            p("Con una red de más de 1.500 establecimientos, Eroski ofrece uno de los surtidos más completos del mercado español, combinando productos de gran consumo con especialidades regionales. Su apuesta por la marca propia (que representa el 40% de su surtido) es clave en su estrategia."),
            p("Ademas, su compromiso con la innovación y la calidad sigue siendo un referente en el sector.")
          )
        )
      )
    )
  ),
  
  # Subportada Perfiles (sin cambios)
  hidden(
    div(
      id = "subportada_perfiles",
      div(
        class = "container",
        actionButton("volver_perfiles", "Volver", class = "back-btn"),
        div(
          class = "subportada",
          h2(class = "subportada-title", "¿Quiénes somos?"),
          div(
            class = "subportada-content",
            p("Somos el equipo de análisis de datos de Eroski..."),
            
            # Contenedor de fichas mejorado
            div(
              class = "team-container",
              style = "display: flex; flex-wrap: wrap; justify-content: center; gap: 30px; margin-top: 40px;",
              
              # --- Fila 1 ---
              div(style = "display: flex; justify-content: center; gap: 30px; width: 100%;",
                  # Ficha 1 (Gaizka)
                  div(class = "team-card",
                      style = "width: 280px; background: white; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1); overflow: hidden;",
                      div(style = "background: #E2001A; height: 180px; display: flex; justify-content: center; align-items: center; overflow: hidden;",
                          if (!is.null(img_gaizka)) {
                            img(src = img_gaizka, style = "height: 100%; width: auto; object-fit: cover;")
                          } else {
                            div(style = "color: white;", "Imagen no disponible")
                          }
                      ),
                      div(style = "padding: 20px; text-align: center;",
                          h4("Gaizka San Miguel", style = "color: #E2001A; margin: 10px 0; font-size: 20px; font-weight: bold;"),
                          p(style = "font-style: italic; color: #333; border-top: 1px solid #eee; padding-top: 15px; margin: 0;", 
                            "«Siempre se amable»")
                      )
                  ),
                  
                  # Ficha 2
                  div(class = "team-card",
                      style = "width: 280px; background: white; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1); overflow: hidden;",
                      div(style = "background: #E2001A; height: 180px; display: flex; justify-content: center; align-items: center; overflow: hidden;",
                          if (!is.null(img_ander)) {
                            img(src = img_ander, style = "height: 100%; width: auto; object-fit: cover;")
                          } else {
                            div(style = "color: white;", "Imagen no disponible")
                          }
                      ),
                      div(style = "padding: 20px; text-align: center;",
                          h4("Ander Duñabeitia", style = "color: #E2001A; margin: 10px 0; font-size: 20px; font-weight: bold;"),
                          p(style = "font-style: italic; color: #333; border-top: 1px solid #eee; padding-top: 15px; margin: 0;", 
                            "«Ten disciplina»")
                      )
                  ),
                  
                  # Ficha 3
                  div(class = "team-card",
                      style = "width: 280px; background: white; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1); overflow: hidden;",
                      div(style = "background: #E2001A; height: 180px; display: flex; justify-content: center; align-items: center; overflow: hidden;",
                          if (!is.null(img_diego)) {
                            img(src = img_diego, style = "height: 100%; width: auto; object-fit: cover;")
                          } else {
                            div(style = "color: white;", "Imagen no disponible")
                          }
                      ),
                      div(style = "padding: 20px; text-align: center;",
                          h4("Diego Palacios", style = "color: #E2001A; margin: 10px 0; font-size: 20px; font-weight: bold;"),
                          p(style = "font-style: italic; color: #333; border-top: 1px solid #eee; padding-top: 15px; margin: 0;", 
                            "«Escalando se llega alto»")
                      )
                  )
              ),
              
              # --- Fila 2 ---
              div(style = "display: flex; justify-content: center; gap: 30px; width: 100%; margin-top: 30px;",
                  # Ficha 4
                  div(class = "team-card",
                      style = "width: 280px; background: white; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1); overflow: hidden;",
                      div(style = "background: #E2001A; height: 180px; display: flex; justify-content: center; align-items: center; overflow: hidden;",
                          if (!is.null(img_maren)) {
                            img(src = img_maren, style = "height: 100%; width: auto; object-fit: cover;")
                          } else {
                            div(style = "color: white;", "Imagen no disponible")
                          }
                      ),
                      div(style = "padding: 20px; text-align: center;",
                          h4("Maren Basterrechea", style = "color: #E2001A; margin: 10px 0; font-size: 20px; font-weight: bold;"),
                          p(style = "font-style: italic; color: #333; border-top: 1px solid #eee; padding-top: 15px; margin: 0;", 
                            "«Lo difícil solo tarda un poco más»")
                      )
                  ),
                  
                  # Ficha 5
                  div(class = "team-card",
                      style = "width: 280px; background: white; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1); overflow: hidden;",
                      div(style = "background: #E2001A; height: 180px; display: flex; justify-content: center; align-items: center; overflow: hidden;",
                          if (!is.null(img_gaizka)) {
                            img(src = img_gaizka, style = "height: 100%; width: auto; object-fit: cover;")
                          } else {
                            div(style = "color: white;", "Imagen no disponible")
                          }
                      ),
                      div(style = "padding: 20px; text-align: center;",
                          h4("Gaizka San Miguel", style = "color: #E2001A; margin: 10px 0; font-size: 20px; font-weight: bold;"),
                          p(style = "font-style: italic; color: #333; border-top: 1px solid #eee; padding-top: 15px; margin: 0;", 
                            "«Siempre se amable»")
                      )
                  ),
                  
                  # Ficha 6
                  div(class = "team-card",
                      style = "width: 280px; background: white; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1); overflow: hidden;",
                      div(style = "background: #E2001A; height: 180px; display: flex; justify-content: center; align-items: center; overflow: hidden;",
                          if (!is.null(img_gaizka)) {
                            img(src = img_gaizka, style = "height: 100%; width: auto; object-fit: cover;")
                          } else {
                            div(style = "color: white;", "Imagen no disponible")
                          }
                      ),
                      div(style = "padding: 20px; text-align: center;",
                          h4("Gaizka San Miguel", style = "color: #E2001A; margin: 10px 0; font-size: 20px; font-weight: bold;"),
                          p(style = "font-style: italic; color: #333; border-top: 1px solid #eee; padding-top: 15px; margin: 0;", 
                            "«Siempre se amable»")
                      )
                  )
              )
              )
            )
          )
        )
      )
    ),
  
  # Subportada Tendencias (sin cambios)
  hidden(
    div(
      id = "subportada_tendencias",
      div(
        class = "container",
        actionButton("volver_tendencias", "Volver", class = "back-btn"),
        div(
          class = "subportada",
          h2(class = "subportada-title", "Resumen"),
          div(
            class = "subportada-content",
            p("Descubre de forma clara y visual cómo compran tus clientes con esta herramienta analítica. Podrás explorar:"),
            tags$ul(
              tags$li("Patrones de compra: Frecuencia, artículos por compra y diversidad de productos adquiridos."),
              tags$li("Segmentación automática: Agrupación de clientes por comportamiento con visualizaciones interactivas en 3D."),
              tags$li("Perfiles detallados: Compara clientes individuales con el comportamiento general o con grupos específicos."),
              tags$li("Tendencias clave: Identifica los productos más comprados y su distribución entre diferentes segmentos.")
            ),
            p("Diseñado para facilitar la interpretación de datos, este dashboard combina gráficos intuitivos con filtros personalizables, permitiéndote adaptar la visualización según tus necesidades. Ideal para equipos comerciales y de marketing que buscan insights accionables sin necesidad de análisis complejos."),
            p("Todo esto está a tu alcance. Haz clic en 'Ver gráficos de tendencias' y comienza a analizar."),
            div(
              class = "text-center",
              actionButton("ir_graficos_tendencias", "Ver Gráficos", 
                           class = "btn btn-lg hero-btn",
                           style = "margin-top: 20px;")
            )
          )
        )
      )
    )
  ),
  
  # Panel Analítico Principal (con nuevas pestañas para los gráficos)
  hidden(
    div(
      id = "panel_principal",
      div(
        class = "container-fluid",
        div(
          class = "row",
          # Sidebar (columna izquierda)
          div(
            class = "col-md-3",
            div(
              class = "sidebar-panel",
              h4("Filtros de Cliente", style = "color: #E2001A; margin-top: 0;"),
              pickerInput(
                "frecuencia_cat", 
                "Rango de frecuencia de compra:", 
                choices = levels(data$frecuencia_rango), 
                selected = levels(data$frecuencia_rango),
                multiple = TRUE,
                options = list(`actions-box` = TRUE)
              ),
              pickerInput(
                "promedio_cat", 
                "Promedio de artículos por compra:", 
                choices = levels(data$promedio_rango), 
                selected = levels(data$promedio_rango),
                multiple = TRUE,
                options = list(`actions-box` = TRUE)
              ),
              pickerInput(
                "articulos_cat", 
                "Rango de artículos diferentes:", 
                choices = levels(data$articulos_rango), 
                selected = levels(data$articulos_rango),
                multiple = TRUE,
                options = list(`actions-box` = TRUE)
              ),
              pickerInput(
                "cliente", 
                "Seleccionar cliente específico:", 
                choices = c("Ninguno", paste0("Cliente ", data$cliente_num, " (ID: ", data$id_cliente_enc, ")")), 
                selected = "Ninguno",
                options = list(`live-search` = TRUE)
              ),
              pickerInput(
                "top_n", 
                "Número de productos a mostrar:", 
                choices = c(5, 10, 20, 30, 40, 50), 
                selected = 10
              ),
              actionButton("volver_portada", "Volver a Portada", class = "back-btn")
            )
          ),
          
          # Main content (columna derecha)
          div(
            class = "col-md-9",
            div(
              class = "main-panel",
              tabsetPanel(
                id = "main_tabs",
                
                # Pestaña 1: Perfil de Clientes
                tabPanel(
                  "Perfil de Clientes",
                  tabsetPanel(
                    tabPanel(
                      "Frecuencia de Compra",
                      div(
                        class = "card",
                        div(class = "card-header", "Distribución de Frecuencia de Compra"),
                        div(class = "card-body", plotOutput("scatterPlotFrecuencia"))
                      )
                    ),
                    tabPanel(
                      "Promedio de Artículos",
                      div(
                        class = "card",
                        div(class = "card-header", "Distribución del Promedio de Artículos"),
                        div(class = "card-body", plotOutput("graficoHistPromedios"))
                      )
                    ),
                    tabPanel(
                      "Artículos Diferentes",
                      div(
                        class = "card",
                        div(class = "card-header", "Distribución de Artículos Diferentes"),
                        div(class = "card-body", plotOutput("graficoRangoArticulos"))
                      )
                    ),
                    tabPanel(
                      "Productos Más Comprados",
                      div(
                        class = "card",
                        div(class = "card-header", "Productos Más Comprados"),
                        div(class = "card-body", plotOutput("graficoProductos"))
                      )
                    ),
                    tabPanel(
                      "Perfil Radar",
                      div(
                        class = "card",
                        div(class = "card-header", "Perfil Radar del Cliente"),
                        div(class = "card-body", plotOutput("graficoRadar", height = "600px"))
                      )
                    )
                  )
                ),
                
                # Pestaña 2: Agrupamiento
                tabPanel(
                  "Agrupamiento",
                  tabsetPanel(
                    tabPanel(
                      "Visualización 3D",
                      div(
                        class = "card",
                        div(class = "card-header", "Agrupamiento de Clientes en 3D"),
                        div(class = "card-body", plotlyOutput("grafico3D", height = "600px"))
                      )
                    ),
                    tabPanel(
                      "Radar por Cluster",
                      div(
                        class = "card",
                        div(class = "card-header", "Perfil de Clusters"),
                        div(
                          class = "card-body",
                          plotOutput("graficoRadarCluster", height = "600px"),
                          uiOutput("textoRadarCluster")
                        )
                      )
                    ),
                    tabPanel(
                      "Detalle de Clusters",
                      div(
                        class = "card",
                        div(class = "card-header", "Características de los Clusters"),
                        div(class = "card-body", uiOutput("detalleClusters"))
                      )
                    )
                  )
                ),
                
                # Pestaña 3: Evaluación de Algoritmos (actualizada con nuevos gráficos)
                tabPanel(
                  "Evaluación de Algoritmos",
                  tabsetPanel(
                    tabPanel(
                      "Estadísticos de Datos",
                      fluidRow(
                        column(6, h3("Estadísticos de Matriz Completa")),
                        column(6, h3("Estadísticos de Matriz Reducida"))
                      ),
                      fluidRow(
                        column(6, plotOutput("hist_rmeans", height = "300px")),
                        column(6, plotOutput("hist_rmeans_red", height = "300px"))
                      ),
                      fluidRow(
                        column(6, plotOutput("hist_cmeans", height = "300px")),
                        column(6, plotOutput("hist_cmeans_red", height = "300px"))
                      ),
                      fluidRow(
                        column(6, plotOutput("hist_rcounts", height = "300px")),
                        column(6, plotOutput("hist_rcounts_red", height = "300px"))
                      ),
                      fluidRow(
                        column(6, plotOutput("hist_ccounts", height = "300px")),
                        column(6, plotOutput("hist_ccounts_red", height = "300px"))
                      )
                    ),
                    tabPanel(
                      "Precision-Recall",
                      div(
                        class = "card",
                        div(class = "card-header", "Curva Precision-Recall"),
                        div(class = "card-body", plotOutput("plot_precision_recall", height = "500px"))
                      )
                    ),
                    tabPanel(
                      "Indicadores de Error",
                      div(
                        class = "card",
                        div(class = "card-header", "Indicadores de Error"),
                        div(class = "card-body", plotOutput("plot_metrics_ratings", height = "500px"))
                      )
                    )
                  )
                ),
                
                # Pestaña 4: Tabla de Clientes
                tabPanel(
                  "Tabla de Clientes",
                  div(
                    class = "card",
                    div(class = "card-header", "Datos de Clientes Filtrados"),
                    div(class = "card-body", DTOutput("tablaClientes"))
                  )
                ),
                
                # Pestaña 5: Detalle de Cliente
                tabPanel(
                  "Detalle de Cliente",
                  div(
                    class = "card",
                    div(class = "card-header", "Información Detallada del Cliente"),
                    div(class = "card-body", uiOutput("detalleCliente"))
                  )
                )
              )
            )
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
  # Navegación entre portadas
  observeEvent(input$ir_dashboard, {
    hide("portada_principal")
    show("panel_principal")
  })
  
  observeEvent(input$volver_portada, {
    hide("panel_principal")
    show("portada_principal")
  })
  
  # Navegación a subportadas desde la portada
  observeEvent(input$card_segmentacion, {
    hide("portada_principal")
    show("subportada_segmentacion")
  })
  
  observeEvent(input$card_perfiles, {
    hide("portada_principal")
    show("subportada_perfiles")
  })
  
  observeEvent(input$card_tendencias, {
    hide("portada_principal")
    show("subportada_tendencias")
  })
  
  # Botones de volver desde subportadas
  observeEvent(input$volver_segmentacion, {
    hide("subportada_segmentacion")
    show("portada_principal")
  })
  
  observeEvent(input$volver_perfiles, {
    hide("subportada_perfiles")
    show("portada_principal")
  })
  
  observeEvent(input$volver_tendencias, {
    hide("subportada_tendencias")
    show("portada_principal")
  })
  
  # Navegación a gráficos desde subportadas
  observeEvent(input$ir_graficos_segmentacion, {
    hide("subportada_segmentacion")
    show("panel_principal")
    updateTabsetPanel(session, "main_tabs", selected = "Agrupamiento")
  })
  
  observeEvent(input$ir_graficos_perfiles, {
    hide("subportada_perfiles")
    show("panel_principal")
    updateTabsetPanel(session, "main_tabs", selected = "Perfil de Clientes")
  })
  
  observeEvent(input$ir_graficos_tendencias, {
    hide("subportada_tendencias")
    show("panel_principal")
    updateTabsetPanel(session, "main_tabs", selected = "Perfil de Clientes")
    updateTabsetPanel(session, "main_tabs", selected = "Productos Más Comprados")
  })
  
  # Hacer las tarjetas clickeables
  runjs('
    $("#card_segmentacion").css("cursor", "pointer");
    $("#card_perfiles").css("cursor", "pointer");
    $("#card_tendencias").css("cursor", "pointer");
    
    $("#card_segmentacion").click(function() {
      Shiny.setInputValue("card_segmentacion", Math.random());
    });
    
    $("#card_perfiles").click(function() {
      Shiny.setInputValue("card_perfiles", Math.random());
    });
    
    $("#card_tendencias").click(function() {
      Shiny.setInputValue("card_tendencias", Math.random());
    });
  ')
  
  # Reactivos principales
  datos_reactivos <- reactiveValues(
    filtrados = NULL,
    clusterizados = NULL,
    cliente = NULL
  )
  
  # Cálculo inicial y reactividad
  observe({
    # Datos filtrados
    if (is.null(input$cliente) || input$cliente == "Ninguno") {
      datos_reactivos$filtrados <- data %>%
        filter(
          frecuencia_rango %in% input$frecuencia_cat,
          promedio_rango %in% input$promedio_cat,
          articulos_rango %in% input$articulos_cat
        )
    } else {
      datos_reactivos$filtrados <- data
    }
    
    # Datos clusterizados (se calcula una sola vez)
    if (is.null(datos_reactivos$clusterizados)) {
      columnas_usar <- c("frecuencia_compra", "promedio_articulos_por_compra", "articulos_diferentes")
      df_clust <- data %>% select(all_of(columnas_usar))
      df_scaled <- scale(df_clust)
      kmeans_result <- kmeans(df_scaled, centers = 5, nstart = 25)
      data_clust <- df_clust
      data_clust$cluster <- as.factor(kmeans_result$cluster)
      data_clust$id_cliente_enc <- data$id_cliente_enc
      datos_reactivos$clusterizados <- data_clust
    }
    
    # Datos del cliente seleccionado
    if (!is.null(input$cliente) && input$cliente != "Ninguno") {
      id_real <- gsub(".*ID: (.*)\\)", "\\1", input$cliente)
      cliente_base <- data %>% filter(id_cliente_enc == id_real)
      cluster_info <- datos_reactivos$clusterizados %>% 
        filter(id_cliente_enc == id_real) %>% 
        select(cluster)
      
      if (nrow(cluster_info) > 0) {
        cliente_base$cluster <- cluster_info$cluster
      } else {
        cliente_base$cluster <- NA
      }
      datos_reactivos$cliente <- cliente_base
    } else {
      datos_reactivos$cliente <- NULL
    }
  })
  
  # Gráficos reactivos
  
  output$hist_rmeans <- renderPlot({
    crear_histograma(rmeans, 
                     titulo = "Promedio de unidades compradas por Usuario", 
                     xlab = "Promedio", 
                     ylab = "Cantidad de Usuarios")
  })
  
  output$hist_cmeans <- renderPlot({
    crear_histograma(cmeans, 
                     titulo = "Promedio de unidades compradas por Item", 
                     xlab = "Promedio", 
                     ylab = "Cantidad de Items")
  })
  
  output$hist_rcounts <- renderPlot({
    crear_histograma(rcounts, 
                     titulo = "Conteo de items comprados por Usuario", 
                     xlab = "Número de Items", 
                     ylab = "Cantidad de Usuarios")
  })
  
  output$hist_ccounts <- renderPlot({
    crear_histograma(ccounts, 
                     titulo = "Conteo de unidades compradas por Item", 
                     xlab = "Número de Usuarios", 
                     ylab = "Cantidad de Items")
  })
  
  # --- Histograms de la Matriz Reducida ---
  output$hist_rmeans_red <- renderPlot({
    crear_histograma(rmeans_red, 
                     titulo = "Promedio de unidades compradas por Usuario (Reducido)", 
                     xlab = "Promedio", 
                     ylab = "Cantidad de Usuarios")
  })
  
  output$hist_cmeans_red <- renderPlot({
    crear_histograma(cmeans_red, 
                     titulo = "Promedio de unidades compradas por Item (Reducido)", 
                     xlab = "Promedio", 
                     ylab = "Cantidad de Items")
  })
  
  output$hist_rcounts_red <- renderPlot({
    crear_histograma(rcounts_red, 
                     titulo = "Conteo de items comprados por Usuario (Reducido)", 
                     xlab = "Número de Items", 
                     ylab = "Cantidad de Usuarios")
  })
  
  output$hist_ccounts_red <- renderPlot({
    crear_histograma(ccounts_red, 
                     titulo = "Conteo de unidades compradas por Item (Reducido)", 
                     xlab = "Número de Usuarios", 
                     ylab = "Cantidad de Items")
  })
  
  # --- Gráficos de Evaluación de Recomendadores ---
  
  # Gráfico de Precision-Recall
  output$plot_precision_recall <- renderPlot({
    ggplot(df_eval_topN, aes(x = recall, y = precision)) +
      geom_line(aes(color = algoritmo), linewidth = 0.57) +
      geom_point(aes(color = algoritmo, shape = algoritmo), size = 2.8) +
      labs(
        title = "Comparación Precision-Recall por Algoritmo",
        x = "Recall",
        y = "Precision",
        color = "Algoritmo",
        shape = "Algoritmo"
      ) +
      scale_shape_manual(values = 1:length(unique(df_eval_topN$algoritmo))) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.title = element_text(face = "bold")
      )
  })
  
  # Gráfico de Métricas de Ratings (RMSE, MSE, MAE)
  output$plot_metrics_ratings <- renderPlot({
    ggplot(df_long, aes(x = algoritmo, y = valor, fill = algoritmo)) +
      geom_col(width = 0.7) +
      facet_wrap(~ indicador, scales = "free_y", nrow = 1) +
      labs(
        title = "Comparación de Métricas por Algoritmo",
        x = "Algoritmo",
        y = "Valor"
      ) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
        axis.text.x = element_text(angle = 45, hjust = 1),
        strip.text = element_text(face = "bold"),
        legend.position = "none"
      )
  })
  
  output$scatterPlotFrecuencia <- renderPlot({
    req(datos_reactivos$filtrados)
    df <- datos_reactivos$filtrados
    cliente_info <- datos_reactivos$cliente
    
    p <- ggplot(df, aes(x = frecuencia_compra)) +
      geom_histogram(binwidth = 2, fill = paleta_colores[1], alpha = 0.8) +
      labs(x = "Frecuencia de compra", y = "Número de Clientes") +
      theme_minimal()
    
    if (!is.null(cliente_info)) {
      p <- p + 
        geom_vline(xintercept = cliente_info$frecuencia_compra, 
                   color = paleta_colores[5], linetype = "dashed", size = 1.5) +
        annotate("text", x = cliente_info$frecuencia_compra, y = 0, 
                 label = round(cliente_info$frecuencia_compra, 1), 
                 vjust = 1.5, hjust = -0.2, color = paleta_colores[5], size = 5)
    }
    p
  })
  
  output$graficoHistPromedios <- renderPlot({
    df <- datos_reactivos$filtrados
    cliente_valor <- if (!is.null(datos_reactivos$cliente)) {
      datos_reactivos$cliente$promedio_articulos_por_compra
    } else NA
    
    p <- ggplot(df, aes(x = promedio_articulos_por_compra)) +
      geom_histogram(fill = paleta_colores[1], bins = 30, alpha = 0.8) +
      labs(x = "Promedio de artículos por compra", y = "Número de clientes") +
      theme_minimal()
    
    if (!is.na(cliente_valor)) {
      p <- p + 
        geom_vline(xintercept = cliente_valor, color = paleta_colores[5], linetype = "dashed", size = 1.5) +
        annotate("text", x = cliente_valor, y = 0, 
                 label = round(cliente_valor, 1), 
                 vjust = 1.5, hjust = -0.2, color = paleta_colores[5], size = 5)
    }
    p
  })
  
  output$graficoRangoArticulos <- renderPlot({
    df <- datos_reactivos$filtrados
    cliente_valor <- if (!is.null(datos_reactivos$cliente)) {
      datos_reactivos$cliente$articulos_diferentes
    } else NA
    
    p <- ggplot(df, aes(x = "", y = articulos_diferentes)) +
      geom_boxplot(fill = paleta_colores[1], alpha = 0.7, width = 0.3) +
      coord_cartesian(ylim = c(0, 400)) +
      labs(x = NULL, y = "Promedio de cantidad de artículos diferentes") +
      theme_minimal(base_size = 14)
    
    if (!is.na(cliente_valor)) {
      p <- p + 
        geom_point(aes(x = "", y = cliente_valor),
                   color = paleta_colores[5], size = 4, shape = 18) +
        annotate("text", x = "", y = cliente_valor, 
                 label = round(cliente_valor, 1), 
                 vjust = -1.5, color = paleta_colores[5], size = 5)
    }
    p
  })
  
  output$graficoProductos <- renderPlot({
    if (is.null(datos_reactivos$cliente) && is.null(datos_reactivos$filtrados)) {
      return(
        ggplot() + 
          annotate("text", x = 0.5, y = 0.5, label = "NINGUNO", size = 10, color = "gray") + 
          theme_void() +
          labs(title = "Indicador de Clientes")
      )
    }
    df <- if (!is.null(datos_reactivos$cliente)) datos_reactivos$cliente else datos_reactivos$filtrados
    if (is.null(df$articulo_mas_comprado) || length(df$articulo_mas_comprado) == 0) {
      return(
        ggplot() + 
          annotate("text", x = 0.5, y = 0.5, label = "SIN PRODUCTOS", size = 10, color = "gray") + 
          theme_void()
      )
    }
    productos <- unlist(df$articulo_mas_comprado)
    productos_tabla <- table(productos)
    if (length(productos_tabla) == 0) {
      return(
        ggplot() + 
          annotate("text", x = 0.5, y = 0.5, label = "SIN DATOS", size = 10, color = "gray") + 
          theme_void()
      )
    }
    top_n <- min(as.numeric(input$top_n), length(productos_tabla))  # Evita pedir más de lo disponible
    productos_df <- data.frame(
      Producto = names(productos_tabla),
      Frecuencia = as.numeric(productos_tabla),
      stringsAsFactors = FALSE
    )
    productos_df <- productos_df[order(-productos_df$Frecuencia), ]
    productos_df <- head(productos_df, top_n)
    ggplot(productos_df, aes(x = reorder(Producto, Frecuencia), y = Frecuencia)) +
      geom_col(fill = paleta_colores[1]) +
      coord_flip() +
      labs(
        title = ifelse(!is.null(datos_reactivos$cliente),
                       paste("🏆 Top", top_n, "Productos del Cliente"),
                       paste("🌍 Top", top_n, "Productos Globales")),
        x = "Producto", 
        y = "Frecuencia"
      ) +
      theme_minimal(base_size = 14)
  })
  
  output$graficoRadar <- renderPlot({
    req(datos_reactivos$cliente)
    df <- datos_reactivos$cliente
    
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
               pcol = paleta_colores[1],
               pfcol = scales::alpha(paleta_colores[1], 0.3),
               plwd = 4,
               cglcol = "grey", cglty = 1, axislabcol = "black",
               caxislabels = round(seq(0, max(max_values), length.out = 5)),
               cglwd = 0.8,
               vlcex = 1.2,
               title = paste("🌐 Perfil Radar - Cliente", df$id_cliente_enc)
    )
  })
  
  output$grafico3D <- renderPlotly({
    df <- datos_reactivos$clusterizados
    plot_ly(df, 
            x = ~frecuencia_compra, 
            y = ~promedio_articulos_por_compra, 
            z = ~articulos_diferentes,
            color = ~cluster, 
            colors = paleta_colores[1:5],
            type = "scatter3d", 
            mode = "markers",
            marker = list(size = 5),
            text = ~paste("ID Cliente:", id_cliente_enc)) %>%
      layout(scene = list(xaxis = list(title = 'Frecuencia'),
                          yaxis = list(title = 'Artículos/compra'),
                          zaxis = list(title = 'Artículos diferentes')))
  })
  
  output$graficoRadarCluster <- renderPlot({
    df <- datos_reactivos$clusterizados
    
    resumen <- df %>%
      group_by(cluster) %>%
      summarise(
        Frecuencia = mean(frecuencia_compra, na.rm = TRUE),
        Promedio = mean(promedio_articulos_por_compra, na.rm = TRUE),
        Artículos = mean(articulos_diferentes, na.rm = TRUE)
      )
    
    data_radar <- rbind(
      rep(max(resumen[, -1]) * 1.1, 3),
      rep(0, 3),
      resumen[, -1]
    )
    colnames(data_radar) <- c("Frecuencia", "Promedio", "Artículos")
    
    radarchart(data_radar,
               axistype = 1,
               pcol = paleta_colores[1:nrow(resumen)],
               pfcol = scales::alpha(paleta_colores[1:nrow(resumen)], 0.3),
               plwd = 3,
               cglcol = "grey",
               caxislabels = round(seq(0, max(data_radar), length.out = 5)),
               title = "🌐 Perfil de Clusters"
    )
    
    legend("topright", legend = paste("Cluster", resumen$cluster), 
           col = paleta_colores[1:nrow(resumen)], pch = 19)
  })
  
  output$textoRadarCluster <- renderUI({
    HTML("
    <div class='well' style='background-color: #F5F5F5; padding: 15px; border-radius: 8px;'>
      <h5 style='color: #E2001A;'>📌 Interpretación:</h5>
      <ul>
        <li><b>Frecuencia:</b> Número de veces que el cliente compra en un periodo.</li>
        <li><b>Promedio:</b> Cantidad media de artículos comprados por compra</li>
        <li><b>Artículos:</b> Diversidad de productos distintos comprados.</li>
      </ul>
    </div>
    ")
  })
  
  output$detalleClusters <- renderUI({
    resumen <- datos_reactivos$clusterizados %>%  
      group_by(cluster) %>%
      summarise(
        n_clientes = n(),
        frecuencia_promedio = round(mean(frecuencia_compra, na.rm = TRUE), 1),
        articulos_promedio = round(mean(promedio_articulos_por_compra, na.rm = TRUE), 1),
        diversidad_promedio = round(mean(articulos_diferentes, na.rm = TRUE), 1)
      )
    
    tagList(
      lapply(1:nrow(resumen), function(i) {
        div(
          class = "well",
          style = glue("background-color: #E2001A; color: white; margin-bottom: 15px; border-left: 5px solid #A5000B;"),
          h4(paste("Cluster", resumen$cluster[i])),
          p(icon("users"), paste("Clientes:", resumen$n_clientes[i])),
          p(icon("shopping-cart"), paste("Frecuencia promedio:", resumen$frecuencia_promedio[i], "compras/mes")),
          p(icon("box"), paste("Artículos por compra:", resumen$articulos_promedio[i], "unidades")),
          p(icon("boxes"), paste("Productos diferentes:", resumen$diversidad_promedio[i]))
        )
      })
    )
  })
  
  output$tablaClientes <- renderDT({
    datatable(
      datos_reactivos$filtrados[, c("id_cliente_enc", "frecuencia_compra", "promedio_articulos_por_compra", "articulos_diferentes")],
      options = list(pageLength = 10, scrollX = TRUE),
      rownames = FALSE
    ) %>% formatRound(columns = 2:4, digits = 1)
  })
  
  output$detalleCliente <- renderUI({
    df <- datos_reactivos$cliente
    if (is.null(df)) return(h4("Selecciona un cliente para ver su detalle", style = "color: #666;"))
    
    tagList(
      h4(paste("👤 Cliente ID:", df$id_cliente_enc), style = "color: #E2001A;"),
      hr(),
      fluidRow(
        column(6,
               div(
                 class = "well",
                 h5("Métricas clave:"),
                 p(strong("Frecuencia de compra:"), df$frecuencia_compra, "compras/mes"),
                 p(strong("Promedio de artículos por compra:"), df$promedio_articulos_por_compra, "unidades"),
                 p(strong("Artículos diferentes totales:"), df$articulos_diferentes, "productos")
               )
        ),
        column(6,
               div(
                 class = "well",
                 style = glue("background-color: #E2001A; color: white; border-left: 5px solid #A5000B;"),
                 h5("Segmento:"),
                 p(strong("Cluster asignado:"), df$cluster)
               )
        )
      )
    )
  })
  
  # Gráficos para la pestaña de evaluación de algoritmos (placeholders)
  output$plotPrecisionRecall <- renderPlot({
    ggplot() + 
      geom_point(aes(x = c(0.1, 0.3, 0.5, 0.7, 0.9), y = c(0.8, 0.7, 0.6, 0.5, 0.4)), 
                 color = paleta_colores[1], size = 3) +
      geom_line(aes(x = c(0.1, 0.3, 0.5, 0.7, 0.9), y = c(0.8, 0.7, 0.6, 0.5, 0.4)), 
                color = paleta_colores[1]) +
      labs(title = "Curva Precision-Recall", x = "Recall", y = "Precision") +
      theme_minimal()
  })
  
  output$plotIndicadoresError <- renderPlot({
    ggplot() + 
      geom_col(aes(x = c("RMSE", "MAE"), y = c(0.5, 0.3)), 
               fill = paleta_colores[c(1, 5)], width = 0.5) +
      labs(title = "Indicadores de Error", x = "Métrica", y = "Valor") +
      theme_minimal()
  })
}

# Ejecutar la aplicación
shinyApp(ui, server)

