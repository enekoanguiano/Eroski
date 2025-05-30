library(dplyr)
library(purrr)
library(plotly)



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
      y = elbow_df$tot_withinss[elbow_df$k == 5]-18000,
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
compras_por_cliente_cluster <- mutate(compras_por_cliente, cluster = clusters_kmeans)
saveRDS(compras_por_cliente_cluster, "Datos/Resultados/compras_por_cliente_cluster.RDS")


centroides <- df_cluster %>% 
  group_by(cluster) %>% 
  summarise_all(mean)
saveRDS(centroides, "Datos/Resultados/centroides.rds")
centroides <- readRDS("Datos/Resultados/centroides.rds")

distrib_clusters <- compras_por_cliente_cluster %>% 
  group_by(cluster) %>% 
  summarise(n())

prods_tot_clust <- compras_por_cliente_cluster %>% 
  group_by(cluster, articulo_mas_comprado) %>% 
  summarise(N_compras = n()) %>% 
  arrange(desc(N_compras)) %>% 
  slice_head(n=20)
saveRDS(prods_tot_clust, "Datos/Resultados/prods_tot_clust.rds")
prods_tot_clust <- readRDS("Datos/Resultados/prods_tot_clust.rds")

dia_clust <- compras_por_cliente_cluster %>% 
  group_by(cluster, dia_mas_frecuente) %>% 
  summarise(N_dias = n()) %>% 
  arrange(desc(N_dias)) %>% 
  slice_head(n=7)
saveRDS(dia_clust, "Datos/Resultados/dia_clust.rds")
dia_clust <- readRDS("Datos/Resultados/dia_clust.rds")
