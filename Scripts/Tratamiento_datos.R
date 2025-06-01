library(dplyr)
library(tidyr)
library(naniar)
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

tickets <- readRDS("Datos/Transformados/tickets_temp.RDS")
# TARDA EN EJECUTAR, DESCOMENTAR SI SE QUIERE PROBAR
# cods_disponibles <- setdiff(c(10000:99999), tickets_unicos$num_ticket)
# tickets_dupes_nuevos <- tickets_dupes
# for (n in 1:nrow(tickets_dupes_nuevos)) {
#   tickets_dupes_nuevos$num_ticket[n] <- cods_disponibles[n]
# }
# # Antes salian que todas existian, ahora hay que comprobar que haya cambiado
# sum(tickets_dupes_nuevos$num_ticket %in% tickets_unicos$num_ticket) # 0, no se repiten
# 
# 
# diccionario_cods <- cbind(tickets_dupes, Num_nuevo = tickets_dupes_nuevos$num_ticket)
# {
#   bp <- txtProgressBar(min = 1, max = nrow(diccionario_cods), style = 3, width = 80, char = "=")
#   for (cod in 1:nrow(diccionario_cods)) {
#     ddia <- diccionario_cods[cod, ]$dia
#     dnum_ticket <- diccionario_cods[cod, ]$num_ticket
#     did_cliente_enc <- diccionario_cods[cod, ]$id_cliente_enc
#     dnum_nuevo <- diccionario_cods[cod, ]$Num_nuevo
#     
#     # print(diccionario_cods[cod,])
#     # print(ddia)
#     # print(dnum_ticket)
#     # print(did_cliente_enc)
#     
#     tickets[tickets$dia == ddia & 
#               tickets$num_ticket == dnum_ticket &
#               tickets$id_cliente_enc == did_cliente_enc, ] <- tickets %>% 
#       filter(dia == ddia) %>% 
#       filter(num_ticket == dnum_ticket) %>% 
#       filter(id_cliente_enc == did_cliente_enc) %>% 
#       mutate(num_ticket = dnum_nuevo)
#     
#     setTxtProgressBar(bp, cod)
#   }
#   close(bp)
# }
# saveRDS(tickets, "Datos/Transformados/tickets_temp.RDS")


# Vincular los nombres de los productos con los ids:
tickets_nombres <- inner_join(tickets, maestro, by = "cod_est")

compras_articulos <- tickets_nombres %>% 
  group_by(descripcion) %>% 
  summarise(N_compras = n()) %>% 
  arrange(desc(N_compras)) %>% 
  head(100)

wordcloud2(data = compras_articulos, size = 0.2, shape = "circle")



############################## CREACION COLUMNAS ###############################
# A continuación se crean diferentes variables a utilizar en el clustering:
compras_por_cliente <- readRDS("Datos/Transformados/compras_por_cliente.RDS")
# TARDA EN EJECUTAR, DESCOMENTAR SI SE QUIERE PROBAR
# compras_por_cliente <- tickets_nombres %>%
#   mutate(dia_semana = wday(dia, label = TRUE, abbr = FALSE)) %>%  
#   group_by(id_cliente_enc) %>%
#   summarise(
#     frecuencia_compra = round(mean(diff(sort(unique(dia)))), 0), 
#     promedio_articulos_por_compra = n() / n_distinct(num_ticket), 
#     articulos_diferentes_compra = n_distinct(cod_est)/n_distinct(num_ticket),
#     articulos_diferentes_total = n_distinct(cod_est),  
#     articulo_mas_comprado = names(which.max(table(descripcion))),  
#     dia_mas_frecuente = names(which.max(table(dia_semana)))  
#   ) %>% 
#   mutate(frecuencia_compra = ifelse(is.na(frecuencia_compra), 0, frecuencia_compra))
# 
# saveRDS(compras_por_cliente, "Datos/Transformados/compras_por_cliente.RDS")


head(compras_por_cliente)

summary(compras_por_cliente)

articulos_favoritos <- compras_por_cliente %>%
  group_by(articulo_mas_comprado) %>%
  summarise(n = n()) %>%
  arrange(desc(n))

articulos_mas_comprados <- head(articulos_favoritos, 100)
articulos_menos_comprados <- tail(articulos_favoritos, 100)


reducido <- compras_por_cliente %>% 
  # Frecuencia de compra < 60
  filter(frecuencia_compra < quantile(frecuencia_compra, 0.90)) %>% 
  # 12 < Promedio articulos < 100
  filter(between(promedio_articulos_por_compra, quantile(promedio_articulos_por_compra, 0.05), quantile(promedio_articulos_por_compra, 0.95))) %>% 
  # 5 < Articulos diferentes < 50
  filter(between(articulos_diferentes_compra, quantile(articulos_diferentes_compra, 0.1), quantile(articulos_diferentes_compra, 0.95))) %>%
  # 20 < Articulos diferentes total < 200
  filter(between(articulos_diferentes_total, quantile(articulos_diferentes_total, 0.1), quantile(articulos_diferentes_total, 0.95)))


# A partir de ahora y utilizando algunas de las variables recién creadas se crea
# la matriz de usuarios/items que se va a utilizar en los recomendadores:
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
prods_ultima_compras_clientes_obj4 <- c()
for (c in objetivos$objetivo4$obj) {
  tickets_matriz <- tickets %>% 
    filter(id_cliente_enc == c) %>% 
    filter(dia == max(dia))
  
  tickets_matriz_agrupado <- tickets_matriz %>% 
    group_by(cod_est) %>% 
    summarise(dia, N_compras = n()) %>% 
    select(cod_est, N_compras) %>% 
    mutate(cod_est = str_c("id_", cod_est))
  
  prods_ultima_compras_clientes_obj4 <- c(prods_ultima_compras_clientes_obj4, tickets_matriz_agrupado$cod_est)
}
matriz_final <- rrm[,colCounts(rrm) >= 148 | colnames(rrm) %in% prods_ultima_compras_clientes_obj4]
dim(matriz_final)
saveRDS(matriz_final, "Datos/Resultados/matriz_final.rds")



#################################### EXTRA #####################################
# CAMBIAR AÑADIR "id_" A TODOS LOS ID-S PARA QUE ESTEN IGUAL QUE EN LA MATRIZ
tickets <- tickets %>% 
  mutate(cod_est = paste0("id_", cod_est))
saveRDS(tickets, "Datos/Transformados/tickets.RDS")

maestro <- maestro %>% 
  mutate(cod_est = paste0("id_", cod_est))
saveRDS(maestro, "Datos/Transformados/maestro.RDS")


# Comprobar que los productos y clientes para los objetivos existan en la matriz
# Objetivos productos
objetivos$objetivo1$obj %in% str_extract(colnames(matriz_final), "\\d+")
objetivos$objetivo3$obj %in% str_extract(colnames(matriz_final), "\\d+")

# Objetivos clientes
objetivos$objetivo2$obj %in% rownames(matriz_final)
objetivos$objetivo4$obj %in% rownames(matriz_final)
