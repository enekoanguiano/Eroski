library(dplyr)
library(stringr)
library(rsparse)



################################# CARGAR DATOS #################################
objetivos <- readRDS("Datos/Originales/objetivos.RDS")
tickets <- readRDS("Datos/Transformados/tickets.RDS")
maestro <- readRDS("Datos/Transformados/maestro.RDS")
matriz_final <- readRDS("Datos/Resultados/matriz_final.rds")
compras_por_cliente_cluster <- readRDS("Datos/Resultados/compras_por_cliente_cluster.RDS")


matriz <- as(matriz_final, "matrix")
matriz[is.na(matriz)] <- 0
saveRDS(matriz, "Datos/Resultados/matriz.rds")


compras <- which(matriz > 0, arr.ind = TRUE)
sparse_matriz_bin <- Matrix::sparseMatrix(
  i = compras[, 1],
  j = compras[, 2],
  x = 1,
  dims = dim(matriz),
  dimnames = dimnames(matriz)
)



################################## OBJETIVO 1 ##################################
# Item concreto a los 10 mejores clientes para el mismo; comprado o no
id_objetivo1 <- str_c("id_", objetivos$objetivo1$obj)
tmatriz <- t(sparse_matriz_bin)


# CREACIÓN DEL MODELO:
set.seed(12); modelo_wrmf_clientes <- WRMF$new(rank = 10L, lambda = 0.1, feedback = 'implicit')
set.seed(12); item_emb_t <- modelo_wrmf_clientes$fit_transform(tmatriz, n_iter = 1000L, convergence_tol=0.000001)
user_emb_t <- modelo_wrmf_clientes$components


# RECOMENDACIONES CON PREDICT
mo1 <- tmatriz[rownames(tmatriz) %in% id_objetivo1, , drop = F]
mo1 <- as(mo1, "sparseMatrix")

set.seed(12); preds_o1 <- modelo_wrmf_clientes$predict(mo1, k = 10)
preds_o1
attr_preds_o1 <- attr(preds_o1,'ids')
preds_o1_df <- data.frame(id_cliente_enc = as.vector(attr_preds_o1), cod_est = id_objetivo1)
preds_o1_nombres <- inner_join(preds_o1_df, maestro, by = "cod_est")
preds_o1_cluster <- inner_join(preds_o1_nombres, compras_por_cliente_cluster, by = "id_cliente_enc")
preds_o1_cluster


# JUSTIFICACIONES
# Se multiplica al reves, porque la matriz estaba transpuesta
uv1 <- item_emb_t[rownames(item_emb_t) %in% id_objetivo1,,drop = F] %*% user_emb_t
preds_o1_cluster$id_cliente_enc %in% colnames(uv1)[head(sort(uv1, decreasing = T, index.return = T)$ix, 10)]
# Si se cogen los 10 mejores clientes 8 de 10 predichos coinciden, pero cogiendo
# los mejores 15 todos los predichos estan en los calculados a mano
preds_o1_cluster$id_cliente_enc %in% colnames(uv1)[head(sort(uv1, decreasing = T, index.return = T)$ix, 15)]
saveRDS(preds_o1_cluster, "Datos/Resultados/preds_o1_cluster.RDS")

# PRODUCTOS MÁS SIMILARES A LA MASA DE PIZZA
items_sim_o1_index <- item_emb_t %*% item_emb_t[rownames(item_emb_t) == id_objetivo1,] %>%
  sort(decreasing = TRUE, index.return = T)

items_sim_o1 <- rownames(item_emb_t)[items_sim_o1_index$ix]
df_items_sim_o1 <- data.frame(cod_est = items_sim_o1) %>% 
  inner_join(maestro, by = "cod_est") %>% 
  head(20)

lista_parecidos_comprados_o1 <- list()
for (c in preds_o1_cluster$id_cliente_enc) {
  comprados <- colnames(t(tmatriz))[as.logical(t(tmatriz)[rownames(t(tmatriz)) == c,])]
  parecidos_comprados <- comprados[comprados %in% df_items_sim_o1$cod_est]
  lista_parecidos_comprados_o1[[c]] <- maestro[maestro$cod_est %in% parecidos_comprados, "descripcion"]
}
lista_parecidos_comprados_o1[[9]] # EJEMPLO PARA LA PRESENTACION




################################## OBJETIVO 2 ##################################
# Producto no comprado para 10 clientes determinados
id_objetivo2 <- objetivos$objetivo2$obj


# CREACIÓN DEL MODELO:
set.seed(12); modelo_wrmf_prods_o2 <- WRMF$new(rank = 5L, lambda = 0.1, feedback = 'implicit')
set.seed(12); user_emb_o2 <- modelo_wrmf_prods_o2$fit_transform(sparse_matriz_bin, n_iter = 1000L, convergence_tol=0.000001)
item_emb_o2 <- modelo_wrmf_prods_o2$components


# RECOMENDACIONES CON PREDICT
mo2 <- sparse_matriz_bin[rownames(sparse_matriz_bin) %in% id_objetivo2,]

set.seed(12); preds_o2 <- modelo_wrmf_prods_o2$predict(mo2, k = 1, not_recommend = mo2)
preds_o2
attr_preds_o2 <- attr(preds_o2,'ids')
preds_o2_df <- data.frame(id_cliente_enc = rownames(attr_preds_o2), cod_est = attr_preds_o2, row.names = c())
preds_o2_nombres <- inner_join(preds_o2_df, maestro, by = "cod_est")
preds_o2_cluster <- inner_join(preds_o2_nombres, compras_por_cliente_cluster, by = "id_cliente_enc")
preds_o2_cluster


# JUSTIFICACIONES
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

set.seed(12); just_o2 <- comprobar_preds(user_emb_o2[rownames(user_emb_o2) %in% id_objetivo2,],
                item_emb_o2,
                mo2,
                preds_o2_cluster,
                F)
just_o2
# Todas coinciden
saveRDS(preds_o2_cluster, "Datos/Resultados/preds_o2_cluster.RDS")


# PRODUCTOS MÁS PARECIDOS AL RECOMENDADO
lista_parecidos_comprados_o2 <- list()
for (c in preds_o2_cluster$id_cliente_enc) {
  items_sim_o2_index <- item_emb_o2[,colnames(item_emb_o2) == preds_o2_cluster[preds_o2_cluster$id_cliente_enc == c, "cod_est"]] %*% item_emb_o2 %>%
    sort(decreasing = TRUE, index.return = T)
  
  items_sim_o2 <- colnames(item_emb_o2)[items_sim_o2_index$ix]
  df_items_sim_o2 <- data.frame(cod_est = items_sim_o2) %>% 
    inner_join(maestro, by = "cod_est") %>% 
    head(20)
  
  comprados <- colnames(sparse_matriz_bin)[as.logical(sparse_matriz_bin[rownames(sparse_matriz_bin) == c,])]
  parecidos_comprados <- comprados[comprados %in% df_items_sim_o2$cod_est]
  lista_parecidos_comprados_o2[[c]]$recomendado <- preds_o2_cluster[preds_o2_cluster$id_cliente_enc == c, "descripcion"]
  lista_parecidos_comprados_o2[[c]]$parecidos_comprados <- maestro[maestro$cod_est %in% parecidos_comprados, "descripcion"]
}
# EJEMPLOS PARA LA PRESENTACION
lista_parecidos_comprados_o2[[2]]
lista_parecidos_comprados_o2[[9]]


# VER SI EL ITEM RECOMENDADO LO TIENEN LOS 5 CLIENTES MAS PARECIDOS
for (c in preds_o2_cluster$id_cliente_enc) {
  # Calcular y coger los 5 clientes más parecidos a cada usuario
  users_sim_o2_index <- user_emb_o2 %*% user_emb_o2[rownames(user_emb_o2) == c,] %>%
    sort(decreasing = TRUE, index.return = T)
  
  users_sim_o2 <- head(rownames(user_emb_o2)[users_sim_o2_index$ix], 5)
  
  # Guardar los productos comprados por cada cliente parecido
  comprados_clientes_similares <- c()
  for (cs in users_sim_o2) {
    comprados_cliente_similar <- colnames(sparse_matriz_bin)[as.logical(sparse_matriz_bin[rownames(sparse_matriz_bin) == cs,])]
    comprados_clientes_similares <- c(comprados_clientes_similares, comprados_cliente_similar)
  }
  comprados_clientes_similares_unicos <- unique(comprados_clientes_similares)
  
  # Recuperar el producto recomendado
  recomendado <- preds_o2_cluster[preds_o2_cluster$id_cliente_enc == c, "cod_est"]
  
  # Comprobar si el producto recomendado lo han comprado los parecidos
  print(recomendado %in% comprados_clientes_similares_unicos)
}




################################## OBJETIVO 3 ##################################
# A cada cliente uno de 20 productos dados
id_objetivo3 <- str_c("id_", objetivos$objetivo3$obj)
# Descripción de los productos a recomendar:
prods_promocion <- data.frame(cod_est = id_objetivo3) %>% inner_join(maestro, by = "cod_est")


# CREACIÓN DEL MODELO:
set.seed(12); modelo_wrmf_prods_o3 <- WRMF$new(rank = 15L, lambda = 0.1, feedback = 'implicit')
set.seed(12); user_emb_03 <- modelo_wrmf_prods_o3$fit_transform(sparse_matriz_bin, n_iter = 1000L, convergence_tol=0.000001)
item_emb_03 <- modelo_wrmf_prods_o3$components


# RECOMENDACIONES CON PREDICT
mo3 <- sparse_matriz_bin
excluir <- colnames(mo3)[!colnames(mo3) %in% id_objetivo3]

set.seed(12); preds_o3 <- modelo_wrmf_prods_o3$predict(mo3, k = 1, items_exclude = excluir, not_recommend = NULL)
preds_o3
attr_preds_o3 <- attr(preds_o3,'ids')
preds_o3_df <- data.frame(id_cliente_enc = rownames(attr_preds_o3), cod_est = attr_preds_o3, row.names = c())
preds_o3_nombres <- inner_join(preds_o3_df, maestro, by = "cod_est")
preds_o3_cluster <- inner_join(preds_o3_nombres, compras_por_cliente_cluster, by = "id_cliente_enc")
preds_o3_cluster

prods_promocion_recomendados <- unique(preds_o3_cluster$descripcion)
prods_promocion_recomendados
prods_promocion_NO_recomendados <- setdiff(prods_promocion$descripcion, prods_promocion_recomendados)
prods_promocion_NO_recomendados
# Con 15 factores latenter recomienda 20/20, con 10 19/20 y con 5 12/20


# JUSTIFICACIONES
set.seed(12); just_o3 <- comprobar_preds(user_emb_03,
                item_emb_03[,colnames(item_emb_03) %in% id_objetivo3],
                mo3,
                preds_o3_cluster,
                T)
sum(just_o3); sum(!just_o3) # Todas coinciden
saveRDS(preds_o3_cluster, "Datos/Resultados/preds_o3_cluster.RDS")


# PRODUCTOS MÁS PARECIDOS AL RECOMENDADO
lista_parecidos_comprados_o3 <- list()
for (c in preds_o3_cluster$id_cliente_enc) {
  items_sim_o3_index <- item_emb_03[,colnames(item_emb_03) == preds_o3_cluster[preds_o3_cluster$id_cliente_enc == c, "cod_est"]] %*% item_emb_03 %>%
    sort(decreasing = TRUE, index.return = T)
  
  items_sim_o3 <- colnames(item_emb_03)[items_sim_o3_index$ix]
  df_items_sim_o3 <- data.frame(cod_est = items_sim_o3) %>% 
    inner_join(maestro, by = "cod_est") %>% 
    head(20)
  
  comprados <- colnames(sparse_matriz_bin)[as.logical(sparse_matriz_bin[rownames(sparse_matriz_bin) == c,])]
  parecidos_comprados <- comprados[comprados %in% df_items_sim_o3$cod_est]
  lista_parecidos_comprados_o3[[c]]$recomendado <- preds_o3_cluster[preds_o3_cluster$id_cliente_enc == c, "descripcion"]
  lista_parecidos_comprados_o3[[c]]$parecidos_comprados <- maestro[maestro$cod_est %in% parecidos_comprados, "descripcion"]
}
# EJEMPLOs POSIBLES PARA LA PRESENTACION
lista_parecidos_comprados_o3[["0079984b08316a6c59ffc60f2bf2f0fe"]]
lista_parecidos_comprados_o3[["00f0971c1d6850eedfc0edfa6e8db1c9"]]




################################## OBJETIVO 4 ##################################
# Prodcuto olvidado en la ultima compra de cada uno de los 10 clientes dados
id_objetivo4 <- objetivos$objetivo4$obj

# CREACIÓN DEL MODELO:
set.seed(12); modelo_wrmf_prods_o4 <- WRMF$new(rank = 5L, lambda = 0.1, feedback = 'implicit')
set.seed(12); user_emb_o4 <- modelo_wrmf_prods_o4$fit_transform(sparse_matriz_bin, n_iter = 1000L, convergence_tol=0.000001)
item_emb_o4 <- modelo_wrmf_prods_o4$components

# CONSGUIR ULTIMAS COMPRAS:
# Creo una lista vacia y en el bucle itero cada usuario del objetivo buscando el
# la última compra realizada y guardando en la lista un df con la cantidad de 
# cada producto comprado ese dia
ultimas_compras <- list()
for (c in id_objetivo4) {
  tickets_matriz <- tickets %>% 
    filter(id_cliente_enc == c) %>% 
    filter(dia == max(dia))
  
  tickets_matriz_agrupado <- tickets_matriz %>% 
    group_by(cod_est) %>% 
    summarise(dia, N_compras = n()) %>% 
    select(cod_est, N_compras)
  
  ultimas_compras[[c]] <- tickets_matriz_agrupado
}

# Creo una matriz vacia con las mismas columnas que se ha entrenado el modelo
# y le pongo los nombres de las columnas y filas que les corresponden
mo4 <- matrix(0, ncol = ncol(sparse_matriz_bin), nrow = length(id_objetivo4))
colnames(mo4) <- colnames(sparse_matriz_bin)
rownames(mo4) <- id_objetivo4

# Con un for hago que para cada cliente y para cada producto comprado, ponga en
# la matriz en la fila y columna correspondiente la cantidad comprada
for (cliente in id_objetivo4) {
  compra <- ultimas_compras[[cliente]]
  for (prod in compra$cod_est) {
    producto <- filter(compra, cod_est == prod)
    mo4[cliente, prod] <- 1
  }
}

mo4 <- as(mo4, "sparseMatrix")


# RECOMENDACIONES CON PREDICT
preds_o4 <- modelo_wrmf_prods_o4$predict(mo4, k = 1, not_recommend = mo4)
preds_o4
attr_preds_o4 <- attr(preds_o4,'ids')
#preds_o4_df <- data.frame(id_cliente_enc = rownames(attr_preds_o4), cod_est = attr_preds_o4, row.names = c())


# RECOMENDACIONES A MANO
# Se decide hacerlas a mano porque con el predict se ha visto como no coge las
# mejores puntuaciones. Además, se obtienen mejores resultados en función de si
# los clientes habían comprado previamente el producto haciendolo mediante el
# producto de u·v.
just <- user_emb_o4 %*% item_emb_o4
preds_a_mano_o4 <- c()

for (c in rownames(mo4)) {
  just_c <- just[rownames(just) == c,, drop = F]
  
  comprados <- colnames(mo4)[as.logical(mo4[rownames(mo4) == c,])]
  just_c <- just_c[,!colnames(just_c) %in% comprados, drop = F]
  
  item <- colnames(just_c)[max.col(just_c)]
  
  preds_a_mano_o4 <- c(preds_a_mano_o4, item)
}
preds_o4_df <- data.frame(id_cliente_enc = rownames(attr_preds_o4), cod_est = preds_a_mano_o4, row.names = c())
preds_o4_nombres <- inner_join(preds_o4_df, maestro, by = "cod_est")
preds_o4_cluster <- inner_join(preds_o4_nombres, compras_por_cliente_cluster, by = "id_cliente_enc")
preds_o4_cluster


# JUSTIFICACIONES
set.seed(12); just_o4 <- comprobar_preds(user_emb_o4[rownames(user_emb_o4) %in% id_objetivo4,],
                           item_emb_o4,
                           mo4,
                           preds_o4_cluster,
                           F)
sum(just_o4); sum(!just_o4)
saveRDS(preds_o4_cluster, "Datos/Resultados/preds_o4_cluster.RDS")


# PRODUCTOS MÁS PARECIDOS AL RECOMENDADO
lista_parecidos_ultima_compra_o4 <- list()
for (c in preds_o4_cluster$id_cliente_enc) {
  # Buscar items más similares al recomendado:
  items_sim_o4_index <- item_emb_o4[,colnames(item_emb_o4) == preds_o4_cluster[preds_o4_cluster$id_cliente_enc == c, "cod_est"]] %*% item_emb_o4 %>%
    sort(decreasing = TRUE, index.return = T)
  
  items_sim_o4 <- colnames(item_emb_o4)[items_sim_o4_index$ix]
  df_items_sim_o4 <- data.frame(cod_est = items_sim_o4) %>% 
    inner_join(maestro, by = "cod_est") %>% 
    head(15)
  
  # Rescatar productos comprados en la ultima compra
  comprados <- colnames(mo4)[as.logical(mo4[rownames(mo4) == c,])]
  
  # Ver si de los 20 más similares ha comprado alguno y guardarlo en una lista
  parecidos_comprados <- comprados[comprados %in% df_items_sim_o4$cod_est]
  lista_parecidos_ultima_compra_o4[[c]]$recomendado <- preds_o4_cluster[preds_o4_cluster$id_cliente_enc == c, "descripcion"]
  lista_parecidos_ultima_compra_o4[[c]]$parecidos_comprados <- maestro[maestro$cod_est %in% parecidos_comprados, "descripcion"]
}
lista_parecidos_ultima_compra_o4[[2]] # EJEMPLO PARA LA PRESENTACION


# MIRAR SI LOS ITEMS RECOMENDADO LOS HA COMPRADO PREVIAMENTE
for (c in preds_o4_cluster$id_cliente_enc) {
  recomendado <- preds_o4_cluster[preds_o4_cluster$id_cliente_enc == c, "cod_est"]
  comprados <- colnames(sparse_matriz_bin)[as.logical(sparse_matriz_bin[rownames(sparse_matriz_bin) == c,])]
  
  print(recomendado %in% comprados)
}
