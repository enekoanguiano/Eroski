library(dplyr)
library(tidyr)
library(purrr)
library(naniar)
library(plotly)
library(stringr)
library(ggplot2)
library(lubridate)
library(wordcloud2)
library(recommenderlab)



################################# CARGAR DATOS #################################
tickets <- readRDS("Datos/Originales/tickets_enc.RDS")
maestro <- readRDS("Datos/Originales/maestroestr.RDS")
objetivos <- readRDS("Datos/Originales/objetivos.RDS")



############################# ANALISIS DE MISSINGS #############################
miss_var_summary(tickets) # NO HAY NA-s



############################ ANALISIS DE VARIABLES #############################
summary(tickets)
str(tickets)

tickets$dia <- ymd(tickets$dia)

# Datos de septiembre a noviembre de 2022


# TICKET
# - ID_ticket
# - Fecha
# - Id_producto
# - Id_cliente
# Puede haber varias instancias para el mismo ticket, referenciando en cada una
# diferentes productos
tickets_agrupados <- tickets %>% 
  group_by(dia, num_ticket, id_cliente_enc) %>% 
  summarise(Num_productos = n())

tickets_unicos <- tickets_agrupados %>% 
  distinct(dia, num_ticket, .keep_all = T)

tickets_dupes <- setdiff(tickets_agrupados, tickets_unicos)
sum(tickets_dupes$num_ticket %in% tickets_unicos$num_ticket)

cods_disponibles <- setdiff(c(10000:99999), tickets_unicos$num_ticket)
tickets_dupes_nuevos <- tickets_dupes
for (n in 1:nrow(tickets_dupes_nuevos)) {
  tickets_dupes_nuevos$num_ticket[n] <- cods_disponibles[n]
}
# Antes salian que todas existian, ahora hay que comprobar que haya cambiado
sum(tickets_dupes_nuevos$num_ticket %in% tickets_unicos$num_ticket) # 0, no se repiten


diccionario_cods <- cbind(tickets_dupes, Num_nuevo = tickets_dupes_nuevos$num_ticket)
{
  bp <- txtProgressBar(min = 1, max = nrow(diccionario_cods), style = 3, width = 80, char = "=")
  for (cod in 1:nrow(diccionario_cods)) {
    ddia <- diccionario_cods[cod, ]$dia
    dnum_ticket <- diccionario_cods[cod, ]$num_ticket
    did_cliente_enc <- diccionario_cods[cod, ]$id_cliente_enc
    dnum_nuevo <- diccionario_cods[cod, ]$Num_nuevo
    
    # print(diccionario_cods[cod,])
    # print(ddia)
    # print(dnum_ticket)
    # print(did_cliente_enc)
    
    tickets[tickets$dia == ddia & 
              tickets$num_ticket == dnum_ticket &
              tickets$id_cliente_enc == did_cliente_enc, ] <- tickets %>% 
      filter(dia == ddia) %>% 
      filter(num_ticket == dnum_ticket) %>% 
      filter(id_cliente_enc == did_cliente_enc) %>% 
      mutate(num_ticket = dnum_nuevo)
    
    setTxtProgressBar(bp, cod)
  }
  close(bp)
}

saveRDS(tickets, "Datos/Transformados/tickets.RDS")
tickets <- readRDS("Datos/Transformados/tickets.RDS")


ggplot(tickets, aes(y = dia)) +
  geom_boxplot()


tickets_nombres <- inner_join(tickets, maestro, by = "cod_est")

# N tickets por cliente
# N compras por articulo

compras_articulos <- tickets_nombres %>% 
  group_by(descripcion) %>% 
  summarise(N_compras = n()) %>% 
  arrange(desc(N_compras)) %>% 
  head(100)

wordcloud2(data = compras_articulos, size = 0.2, shape = "circle")

# POR CLIENTE
# Frecuencia de compra
# Promedio de número de articulos por compra
# Articulos diferentes adquiridos en todo el lapso temporal
# Articulo más comprado
# Dia de la semana más frecuentado



############################## CREACION COLUMNAS ###############################
compras_por_cliente <- tickets_nombres %>%
  mutate(dia_semana = wday(dia, label = TRUE, abbr = FALSE)) %>%  
  group_by(id_cliente_enc) %>%
  summarise(
    frecuencia_compra = round(mean(diff(sort(unique(dia)))), 0), 
    promedio_articulos_por_compra = n() / n_distinct(num_ticket), 
    articulos_diferentes_compra = n_distinct(cod_est)/n_distinct(num_ticket),
    articulos_diferentes_total = n_distinct(cod_est),  
    articulo_mas_comprado = names(which.max(table(descripcion))),  
    dia_mas_frecuente = names(which.max(table(dia_semana)))  
  ) %>% 
  mutate(frecuencia_compra = ifelse(is.na(frecuencia_compra), 0, frecuencia_compra))

head(compras_por_cliente)

summary(select(compras_por_cliente, frecuencia_compra, 
               promedio_articulos_por_compra, 
               articulos_diferentes_compra, 
               articulos_diferentes_total))

articulos_favoritos <- compras_por_cliente %>%
  group_by(articulo_mas_comprado) %>%
  summarise(n = n()) %>%
  arrange(desc(n))

articulos_mas_comprados<-articulos_favoritos[1:100,]

articulos_menos_comprados<-articulos_favoritos[1300:1441,]

saveRDS(compras_por_cliente, "Datos/Transformados/compras_por_cliente.RDS")
compras_por_cliente <- readRDS("Datos/Transformados/compras_por_cliente.RDS")

df_cluster <- compras_por_cliente %>% 
  select(-c(id_cliente_enc, articulo_mas_comprado, dia_mas_frecuente)) %>% 
  mutate(frecuencia_compra = as.numeric(frecuencia_compra))
str(df_cluster)

df_cluster_scaled <- as.data.frame(scale(df_cluster, center = T, scale = T))


tot_withinss <- map_dbl(1:10, function(k) {
  set.seed(17); model <- kmeans(x = df_cluster_scaled, centers = k)
  model$tot.withinss
})

# Crear dataframe con resultados
elbow_df <- data.frame(k = 1:10, tot_withinss = tot_withinss)

# Graficar curva del método del codo
elbow_plot <- plot_ly(data = elbow_df,
                      x = ~k,
                      y = ~tot_withinss,
                      type = "scatter",
                      mode = "lines+markers",
                      line = list(color = "#5E667C"),
                      marker = list(size = 10,
                                    color = c(rep("#1E294A", 4), "#00AC9C", rep("#1E294A", 5)))) %>% 
  layout(
    title = "Método del Codo",
    xaxis = list(title = "Número de Clusters (k)",
                 tickvals = c(1:10)),
    yaxis = list(title = "Suma de distancias Intra-cluster"),
    margin = list(l = 60, r = 15, b = 60, t = 50),
    annotations = list(
      x = 5,  # Valor de k=5
      y = elbow_df$tot_withinss[elbow_df$k == 5]-14000,
      text = "K elegida",
      showarrow = FALSE,
      xanchor = "center",
      yshift = 10,  # Desplazamiento vertical
      font = list(color = "#00AC9C", size = 16)
    )
  ); elbow_plot


# Visto el gráfico se elige k = 5
set.seed(17); kMeans <- kmeans(df_cluster_scaled, 5)
clusters_kmeans <- as.factor(kMeans$cluster)

# Número de instancias por cluster
inst_clus_kmeans <- table(clusters_kmeans)

df_cluster <- mutate(df_cluster, cluster = clusters_kmeans)
compras_por_cliente <- mutate(compras_por_cliente, cluster = clusters_kmeans)

centroides <- df_cluster %>% 
  group_by(cluster) %>% 
  summarise_all(mean)
saveRDS(centroides, "Datos/Resultados/centroides.rds")
centroides <- readRDS("Datos/Resultados/centroides.rds")

distrib_clusters <- compras_por_cliente %>% 
  group_by(cluster) %>% 
  summarise(n())

prods_tot_clust <- compras_por_cliente %>% 
  group_by(cluster, articulo_mas_comprado) %>% 
  summarise(N_compras = n()) %>% 
  arrange(desc(N_compras)) %>% 
  slice_head(n=20)
saveRDS(prods_tot_clust, "Datos/Resultados/prods_tot_clust.rds")
prods_tot_clust <- readRDS("Datos/Resultados/prods_tot_clust.rds")

dia_clust <- compras_por_cliente %>% 
  group_by(cluster, dia_mas_frecuente) %>% 
  summarise(N_dias = n()) %>% 
  arrange(desc(N_dias)) %>% 
  slice_head(n=7)
saveRDS(dia_clust, "Datos/Resultados/dia_clust.rds")
dia_clust <- readRDS("Datos/Resultados/dia_clust.rds")


summary(compras_por_cliente)
reducido <- compras_por_cliente %>% 
  # Frecuencia de compra < 60
  filter(frecuencia_compra < quantile(frecuencia_compra, 0.90)) %>% 
  # 12 < Promedio articulos < 100
  filter(between(promedio_articulos_por_compra, quantile(promedio_articulos_por_compra, 0.05), quantile(promedio_articulos_por_compra, 0.95))) %>% 
  # 5 < Articulos diferentes < 50
  filter(between(articulos_diferentes_compra, quantile(articulos_diferentes_compra, 0.1), quantile(articulos_diferentes_compra, 0.95))) %>%
  # 20 < Articulos diferentes total < 200
  filter(between(articulos_diferentes_total, quantile(articulos_diferentes_total, 0.1), quantile(articulos_diferentes_total, 0.95)))


objetivos_clientes <- c(objetivos$objetivo2$obj, objetivos$objetivo4$obj)
tickets_matriz <- tickets %>% 
  filter(id_cliente_enc %in% reducido$id_cliente_enc | id_cliente_enc %in% objetivos_clientes) %>% 
  select(id_cliente_enc, cod_est)


tickets_matriz_agrupado <- tickets_matriz %>% 
  group_by(id_cliente_enc, cod_est) %>% 
  summarise(N_compras = n())

df_matriz <- data.frame(pivot_wider(tickets_matriz_agrupado, 
                                    names_from = "cod_est", 
                                    values_from = "N_compras",
                                    names_prefix = "id_"))
dim(df_matriz)
rownames(df_matriz) <- df_matriz[,1]
df_matriz <- df_matriz[,-c(1)]
matriz <- as(df_matriz, "matrix")

length(unique(tickets$cod_est))
length(unique(tickets$id_cliente_enc))

rrm <- as(matriz, "realRatingMatrix")
summary(colCounts(rrm))
objetivos_productos <- c(objetivos$objetivo1$obj, objetivos$objetivo3$obj)
matriz_final <- rrm[,colCounts(rrm) >= 148]
dim(matriz_final)
saveRDS(matriz_final, "Datos/Resultados/matriz_final.rds")
matriz_final <- readRDS("Datos/Resultados/matriz_final.rds")

matriz <- as(matriz_final, "matrix")
matriz[is.na(matriz)] <- 0
saveRDS(matriz, "Datos/Resultados/matriz.rds")
matriz <- readRDS("Datos/Resultados/matriz.rds")


# Comprobar que los productos y clientes para los objetivos existan en la matriz
# Objetivos productos
objetivos$objetivo1$obj %in% str_extract(colnames(matriz_final), "\\d+")
objetivos$objetivo3$obj %in% str_extract(colnames(matriz_final), "\\d+")

# Objetivos clientes
objetivos$objetivo2$obj %in% unique(tickets_matriz$id_cliente_enc)
objetivos$objetivo4$obj %in% unique(tickets_matriz$id_cliente_enc)



############################### RECOMENDACIONES ################################
# Estadisticos e histogramas a nivel usuario/item
max(matriz, na.rm = T); min(matriz, na.rm = T)

rmeans <- rowMeans(matriz_final)
cmeans <- colMeans(matriz_final)

rcounts <- rowCounts(matriz_final)
ccounts <- colCounts(matriz_final)

hist(rmeans)
hist(cmeans)
hist(rcounts)
hist(ccounts)

min(rcounts)
set.seed(12); e <- evaluationScheme(matriz_final, method = "split", train = 0.8, 
                                    given = 11, goodRating = 1)

algos <- list("random" = list(name = "RANDOM", param = NULL),
              #"ReRecommend" = list(name = "RERECOMMEND", param= NULL),
              "UBCF_10nn" = list(name = "UBCF", param = list(nn = 10)), # (nn --> Number of Neighbours)
              "UBCF_50nn" = list(name = "UBCF", param = list(nn = 50)),
              "IBCF_Pearson" = list(name = "IBCF", param = list(method = "Pearson")),
              "SVDF_k50" = list(name = "SVDF",  param = list(k = 50)), # k --> Nº Factores Latentes
              "SVDF_k100" = list(name = "SVDF",  param = list(k = 100)),
              "SVDF_k200" = list(name = "SVDF",  param = list(k = 200)))


# Realizar predicciones --> ratings / topNList
algos
eval_topN <- evaluate(e, algos, type = "topNList", n = c(1,3,5))
plot(eval_topN,"prec/rec")
getConfusionMatrix(eval_topN[["random"]])[[1]]
getConfusionMatrix(eval_topN[["UBCF_10nn"]])[[1]]
getConfusionMatrix(eval_topN[["UBCF_50nn"]])[[1]]
getConfusionMatrix(eval_topN[["IBCF_Pearson"]])[[1]]
getConfusionMatrix(eval_topN[["SVDF_k50"]])[[1]]
getConfusionMatrix(eval_topN[["SVDF_k100"]])[[1]]
getConfusionMatrix(eval_topN[["SVDF_k200"]])[[1]]

eval_ratings <- evaluate(e, algos, type = "ratings", n = c(1,3,5))
plot(eval_ratings,"prec/rec")s
getConfusionMatrix(eval_topN[["random"]])[[1]]
getConfusionMatrix(eval_topN[["UBCF_10nn"]])[[1]]
getConfusionMatrix(eval_topN[["UBCF_50nn"]])[[1]]
getConfusionMatrix(eval_topN[["IBCF_Pearson"]])[[1]]
getConfusionMatrix(eval_topN[["SVDF_k50"]])[[1]]
getConfusionMatrix(eval_topN[["SVDF_k100"]])[[1]]
getConfusionMatrix(eval_topN[["SVDF_k200"]])[[1]]




library(rsparse)
# Creamos el modelo WRMF -------------------------------------------------------
modelo_wrmf <- WRMF$new(rank = 10L, lambda = 0.1, feedback = 'implicit')
modelo_wrmf$fit_transform(matriz, n_iter = 1000L, convergence_tol=0.000001)
#-------------------------------------------------------------------------------
#-------------------------------------------------------------------------------
# Predecir producto que le falta en la compra
mo1 <- matriz[,str_extract(colnames(matriz), "\\d+") == objetivos$objetivo1$obj, drop = F]
colnames(mo1) <- str_c("id_", objetivos$objetivo1$obj)
preds_o1 <- modelo_wrmf$predict(mo1, k=1, not_recommend = mo1)
preds
attr(preds,'ids')