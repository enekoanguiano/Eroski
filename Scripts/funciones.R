################################ FUNCIONES API #################################
# Las siguientes funciones se usan en el script API.R

# Función para asegurarse de que el cliente exista en los datos
comprobar_cliente <- function(id_cliente) {
  if (id_cliente %in% rownames(sparse_matriz_bin)) return(TRUE)
  else return(FALSE)
}


# Función para asegurarse que no se piden más o menos recomendaciones de las posibles
comprobar_n_recomendaciones <- function(n_recomendaciones, id_cliente, rerecommend) {
  n_maximo <- length(colnames(sparse_matriz_bin))
  if (!rerecommend) {
    comprados <- colnames(sparse_matriz_bin)[as.logical(sparse_matriz_bin[rownames(sparse_matriz_bin) == id_cliente,])]
    n_comprados <- length(comprados)
    n_maximo <- n_maximo - n_comprados
  }
  
  if (n_recomendaciones > 0 & n_recomendaciones <= n_maximo) return(TRUE)
  else return(FALSE)
}


# Función para recomendar productos
# Si el parámetro rerecommend es TRUE puede rerecomendar productos, si no no,
# Se basa en el codigo utilizado para los objetivos
recomendar_productos <- function(id_cliente, n_recomendaciones, rerecommend) {
  mo <- sparse_matriz_bin[rownames(sparse_matriz_bin) %in% id_cliente,, drop = FALSE]
  
  if (rerecommend == TRUE) {
    preds <- modelo_wrmf_prods$predict(mo, k = n_recomendaciones, not_recommend = NULL) 
  }
  else {
    preds <- modelo_wrmf_prods$predict(mo, k = n_recomendaciones, not_recommend = mo)
  }
  
  attr_preds <- attr(preds,'ids')
  preds_df <- data.frame(id_cliente = rownames(attr_preds), cod_est = as.vector(attr_preds), row.names = c())
  preds_nombres <- inner_join(preds_df, maestro, by = "cod_est")
  return(preds_nombres)
}



########################## FUNCIONES RECOMENDACIONES ###########################
# La función "comprobar_preds" se usa en el script Recomendaciones_binarizado.R
# con el objetivo de comprobar si las recomendaciones realizadas con $predict
# coinciden con las que serían en función del producto matricial U·V
# Para ello tiene en cuenta: las matrices U y V, la matriz empleada para el
# objetivo (con los filtrados necesarios realizados), las predicciones obtenidas
# y un parámetro T/F que tiene en cuenta si puede rerecomendar productos o no
# para filtrar el producto obtenido mediante U·V y que no recomiende un producto
# ya adquirido
comprobar_preds <- function(u, v, mo, preds, rerecommend) {
  just <- u %*% v
  comprobaciones <- c()
  
  
  for (c in rownames(mo)) {
    just_c <- just[rownames(just) == c,, drop = F]
    if (rerecommend == F) {
      comprados <- colnames(mo)[as.logical(mo[rownames(mo) == c,])]
      just_c <- just_c[,!colnames(just_c) %in% comprados, drop = F]
    }
    item <- colnames(just_c)[max.col(just_c)]
    
    pred <- preds[preds$id_cliente_enc == c, "cod_est"]
    
    comprobaciones <- c(comprobaciones, pred == item)
  }
  
  return(comprobaciones)
}


# La función "crear_histograma" agiliza la creación de histogramas con ggplot2
# para el script Evaluacion_Recomendadores.R
crear_histograma <- function(datos, titulo = "Histograma", xlab = "Valor", ylab = "Frecuencia", bins = 10) {
  df <- data.frame(valor = datos)
  
  ggplot(df, aes(x = valor)) +
    geom_histogram(bins = bins, fill = "#E60026", color = "black", alpha = 0.7) +
    labs(title = titulo, x = xlab, y = ylab) +
    theme_minimal()
}


# "eval_a_df" se encarga de pasada la lista de las evaluaciones, ponerla con un
# formato de dataframe y poder usar los resultados en gráficos con ggplot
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



############################# FUNCIONES APP SHINY ##############################
# Las siguientes funciones son utilizads en el script ShinyApp.R aunque a parte
# de estas, "eval_a_df" y "crear_histograma" de recomendadores también se usan.

# Función para leer y cargar las imagenes que se utilizan en la app
load_image_base64 <- function(image_name) {
  image_path <- here("www", image_name)
  if (!file.exists(image_path)) {
    warning("Imagen no encontrada: ", image_path)
    return(NULL)
  }
  img_base64 <- base64enc::base64encode(image_path)
  paste0("data:image/jpeg;base64,", img_base64)
}


# Obtiene los productos que están en el top segun su frecuencia
get_top_products <- function(productos, top_global) {
  productos <- unlist(productos)
  productos <- productos[!productos %in% top_global]
  
  if (length(productos) == 0) return(data.frame(Producto = "No disponible", Frecuencia = 0))
  
  freq <- as.data.frame(table(productos)) %>% 
    arrange(desc(Freq))
  
  head(freq, 3)
}
