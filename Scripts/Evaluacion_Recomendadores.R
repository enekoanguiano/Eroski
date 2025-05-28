library(dplyr)
library(tidyr)
library(ggplot2)
library(recommenderlab)



################################# CARGAR DATOS #################################
matriz_final <- readRDS("Datos/Resultados/matriz_final.rds")



################################# ESTADISTICOS #################################
# Estadisticos e histogramas a nivel usuario/item
max(as(matriz_final, "matrix"), na.rm = T); min(as(matriz_final, "matrix"), na.rm = T)

rmeans <- rowMeans(matriz_final)
cmeans <- colMeans(matriz_final)

rcounts <- rowCounts(matriz_final)
ccounts <- colCounts(matriz_final)


# HISTOGRAMAS:
crear_histograma <- function(datos, titulo = "Histograma", xlab = "Valor", ylab = "Frecuencia", bins = 10) {
  df <- data.frame(valor = datos)
  
  ggplot(df, aes(x = valor)) +
    geom_histogram(bins = bins, fill = "#E60026", color = "black", alpha = 0.7) +
    labs(title = titulo, x = xlab, y = ylab) +
    theme_minimal()
}

crear_histograma(rmeans, titulo = "Promedio de unidades compradas por Usuario", xlab = "Promedio", ylab = "Cantidad de Usuarios")
crear_histograma(cmeans, titulo = "Promedio de unidades compradas por Item", xlab = "Promedio", ylab = "Cantidad de Items")
crear_histograma(rcounts, titulo = "Conteo de items comprados por Usuario", xlab = "Número de Items", ylab = "Cantidad de Usuarios")
crear_histograma(ccounts, titulo = "Conteo de unidades compradas por Item", xlab = "Número de Usuarios", ylab = "Cantidad de Items")


# REDUCIR MÁS LA DIMENSIONALIDAD PARA COMPARAR ALGORITMOS:
dim(matriz_final)
matriz_red <- matriz_final[rowCounts(matriz_final) > 80,]
matriz_red <- matriz_red[,colCounts(matriz_final) > 300]
dim(matriz_red)

rmeans_red <- rowMeans(matriz_red)
cmeans_red <- colMeans(matriz_red)

rcounts_red <- rowCounts(matriz_red)
ccounts_red <- colCounts(matriz_red)

# HISTOGRAMAS REDUCIDOS:
crear_histograma(rmeans_red, 
                 titulo = "Promedio de unidades compradas por Usuario (Reducido)", 
                 xlab = "Promedio", 
                 ylab = "Cantidad de Usuarios")

crear_histograma(cmeans_red, 
                 titulo = "Promedio de unidades compradas por Item (Reducido)", 
                 xlab = "Promedio", 
                 ylab = "Cantidad de Items")

crear_histograma(rcounts_red, 
                 titulo = "Conteo de items comprados por Usuario (Reducido)", 
                 xlab = "Número de Items", 
                 ylab = "Cantidad de Usuarios")

crear_histograma(ccounts_red, 
                 titulo = "Conteo de unidades compradas por Item (Reducido)", 
                 xlab = "Número de Usuarios", 
                 ylab = "Cantidad de Items")



################################ RECOMENDADORES ################################
min(rcounts_red)
set.seed(12); e <- evaluationScheme(matriz_red, method = "split", train = 0.8,
                                    given = 67, goodRating = 1)

algos <- list("Random" = list(name = "RANDOM", param = NULL),
              "Popular" = list(name = "POPULAR", param = NULL),
              "UBCF_10nn" = list(name = "UBCF", param = list(nn = 10)), # (nn --> Number of Neighbours)
              "UBCF_50nn" = list(name = "UBCF", param = list(nn = 50)),
              "IBCF_Pearson" = list(name = "IBCF", param = list(method = "Pearson")),
              "SVDF_k5" = list(name = "SVDF",  param = list(k = 5)), # k --> Nº Factores Latentes
              "SVDF_k10" = list(name = "SVDF",  param = list(k = 10)),
              "SVDF_k20" = list(name = "SVDF",  param = list(k = 20)))
algos

# Realizar predicciones --> ratings / topNList
# TOP N:
eval_topN <- readRDS("Datos/Resultados/eval_topN.rds")
#eval_topN <- evaluate(e, algos, type = "topNList", n = c(1,3,5))
#saveRDS(eval_topN, "Datos/Resultados/eval_topN.rds")

plot(eval_topN, "prec/rec")
getConfusionMatrix(eval_topN[["Random"]])[[1]]
getConfusionMatrix(eval_topN[["Popular"]])[[1]]
getConfusionMatrix(eval_topN[["UBCF_10nn"]])[[1]]
getConfusionMatrix(eval_topN[["UBCF_50nn"]])[[1]]
getConfusionMatrix(eval_topN[["IBCF_Pearson"]])[[1]]
getConfusionMatrix(eval_topN[["SVDF_k5"]])[[1]]
getConfusionMatrix(eval_topN[["SVDF_k10"]])[[1]]
getConfusionMatrix(eval_topN[["SVDF_k20"]])[[1]]

# Para pasar los datos a formato dataframe y poder hacer los gráficos con ggplot2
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

df_eval_topN <- eval_a_df(eval_topN)
df_eval_topN$algoritmo <- factor(df_eval_topN$algoritmo, levels = unique(df_eval_topN$algoritmo))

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



# RATINGS:
eval_ratings <- readRDS("Datos/Resultados/eval_ratings.rds")
#eval_ratings <- evaluate(e, algos, type = "ratings", n = c(1,3,5))
#saveRDS(eval_ratings, "Datos/Resultados/eval_ratings.rds")

plot(eval_ratings, "prec/rec")
getConfusionMatrix(eval_ratings[["Random"]])[[1]]
getConfusionMatrix(eval_ratings[["Popular"]])[[1]]
getConfusionMatrix(eval_ratings[["UBCF_10nn"]])[[1]]
getConfusionMatrix(eval_ratings[["UBCF_50nn"]])[[1]]
getConfusionMatrix(eval_ratings[["IBCF_Pearson"]])[[1]]
getConfusionMatrix(eval_ratings[["SVDF_k5"]])[[1]]
getConfusionMatrix(eval_ratings[["SVDF_k10"]])[[1]]
getConfusionMatrix(eval_ratings[["SVDF_k20"]])[[1]]


df_eval_ratings <- eval_a_df(eval_ratings)
df_eval_ratings$algoritmo <- factor(df_eval_ratings$algoritmo, levels = df_eval_ratings$algoritmo)
df_long <- pivot_longer(
  data = df_eval_ratings, 
  cols = c(RMSE, MSE, MAE), 
  names_to = "indicador", 
  values_to = "valor"
)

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

