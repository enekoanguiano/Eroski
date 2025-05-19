library(dplyr)
library(stringr)
library(rsparse)



################################# CARGAR DATOS #################################
objetivos <- readRDS("Datos/Originales/objetivos.RDS")
tickets <- readRDS("Datos/Transformados/tickets.RDS")
maestro <- readRDS("Datos/Originales/maestroestr.RDS")
matriz_final <- readRDS("Datos/Resultados/matriz_final.rds")
compras_por_cliente_cluster <- readRDS("Datos/Resultados/compras_por_cliente_cluster.RDS")


matriz <- as(matriz_final, "matrix")
matriz[is.na(matriz)] <- 0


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
tmatriz <- t(matriz)

modelo_wrmf_clientes <- WRMF$new(rank = 10L, lambda = 0.1, feedback = 'implicit')
modelo_wrmf_clientes$fit_transform(tmatriz, n_iter = 1000L, convergence_tol=0.000001)

mo1 <- tmatriz[rownames(tmatriz) %in% id_objetivo1, , drop = F]
mo1 <- as(mo1, "sparseMatrix")

preds_o1 <- modelo_wrmf_clientes$predict(mo1, k = 10)
preds_o1
attr_preds_o1 <- attr(preds_o1,'ids')
preds_o1_df <- data.frame(id_cliente_enc = as.vector(attr_preds_o1), cod_est = objetivos$objetivo1$obj)
preds_o1_nombres <- inner_join(preds_o1_df, maestro, by = "cod_est")
preds_o1_cluster <- inner_join(preds_o1_nombres, compras_por_cliente_cluster, by = "id_cliente_enc")
preds_o1_cluster
saveRDS(preds_o1_cluster, "Datos/Resultados/preds_o1_cluster.RDS")



################################## OBJETIVO 2 ##################################
# Producto no comprado para 10 clientes determinados
id_objetivo2 <- objetivos$objetivo2$obj
mo2 <- sparse_matriz_bin[rownames(sparse_matriz_bin) %in% id_objetivo2,]

set.seed(12); modelo_wrmf_prods <- WRMF$new(rank = 5L, lambda = 0.1, feedback = 'implicit')
set.seed(12); user_emb_o2 <- modelo_wrmf_prods$fit_transform(sparse_matriz_bin, n_iter = 1000L, convergence_tol=0.000001)
#sim_u_o2 <- similarity(as(user_emb_o2, "realRatingMatrix"))

item_emb_o2 <- modelo_wrmf_prods$components
#sim_i_o2 <- similarity(as(item_emb_o2, "realRatingMatrix"), which="items")


# PREDICIONES CON PREDICT
set.seed(12); preds_o2 <- modelo_wrmf_prods$predict(mo2, k = 1, not_recommend = mo2)
preds_o2
attr_preds_o2 <- attr(preds_o2,'ids')
preds_o2_df <- data.frame(id_cliente_enc = rownames(attr_preds_o2), cod_est = attr_preds_o2, row.names = c()) %>% 
  mutate(cod_est = str_extract(cod_est, "[:digit:]+"))
preds_o2_nombres <- inner_join(preds_o2_df, maestro, by = "cod_est")
preds_o2_cluster <- inner_join(preds_o2_nombres, compras_por_cliente_cluster, by = "id_cliente_enc")
preds_o2_cluster
saveRDS(preds_o2_cluster, "Datos/Resultados/preds_o2_cluster.RDS")
preds_o2_cluster <- readRDS("Datos/Resultados/preds_o2_cluster.RDS")


# JUSTIFICACIONES
just_preds_o2 <- user_emb_o2[rownames(user_emb_o2) %in% id_objetivo2,] %*% item_emb_o2
colnames(just_preds_o2)[which.max(just_preds_o2[1,])]
colnames(just_preds_o2)[just_preds_o2[1,] == max(just_preds_o2[1,])]
max(just_preds_o2[1,])
just_preds_o2[1,"id_11040303"]
colnames(just_preds_o2)[just_preds_o2[1,] >= just_preds_o2[1,"id_11040303"]]
colnames(just_preds_o2)[which.min(just_preds_o2[1,])]

paste0("id_", preds_o2_cluster$cod_est) == colnames(just_preds_o2)[max.col(just_preds_o2)]



################################## OBJETIVO 3 ##################################
# A cada cliente uno de 20 productos dados
id_objetivo3 <- str_c("id_", objetivos$objetivo3$obj)

mo3 <- matriz
mo3 <- as(mo3, "sparseMatrix")

excluir <- colnames(mo3)[!colnames(mo3) %in% id_objetivo3]

preds_o3 <- modelo_wrmf_prods$predict(mo3, k = 1, items_exclude = excluir)
preds_o3
sum(attr(preds_o3,'ids') %in% id_objetivo3)
unique(attr(preds_o3,'ids'))

attr_preds_o3 <- attr(preds_o3,'ids')
preds_o3_df <- data.frame(id_cliente_enc = rownames(attr_preds_o3), cod_est = attr_preds_o3, row.names = c()) %>% 
  mutate(cod_est = str_extract(cod_est, "[:digit:]+"))
preds_o3_nombres <- inner_join(preds_o3_df, maestro, by = "cod_est")
preds_o3_cluster <- inner_join(preds_o3_nombres, compras_por_cliente_cluster, by = "id_cliente_enc")
preds_o3_cluster
saveRDS(preds_o3_cluster, "Datos/Resultados/preds_o3_cluster.RDS")



################################## OBJETIVO 4 ##################################
# Prodcuto olvidado en la ultima compra de cada uno de los 10 clientes dados
id_objetivo4 <- objetivos$objetivo4$obj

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
    select(cod_est, N_compras) %>% 
    mutate(cod_est = str_c("id_", cod_est))
  
  ultimas_compras[[c]] <- tickets_matriz_agrupado
}

# Creo una matriz vacia con las mismas columnas que se ha entrenado el modelo
# y le pongo los nombres de las columnas y filas que les corresponden
mo4 <- matrix(0, ncol = ncol(matriz), nrow = length(id_objetivo4))
colnames(mo4) <- colnames(matriz)
rownames(mo4) <- id_objetivo4

# Con un for hago que para cada cliente y para cada producto comprado, ponga en
# la matriz en la fila y columna correspondiente la cantidad comprada
for (cliente in id_objetivo4) {
  compra <- ultimas_compras[[cliente]]
  for (prod in compra$cod_est) {
    producto <- filter(compra, cod_est == prod)
    mo4[cliente, prod] <- producto$N_compras
  }
}

mo4 <- as(mo4, "sparseMatrix")

preds_o4 <- modelo_wrmf_prods$predict(mo4, k = 1, not_recommend = mo4)
preds_o4
attr_preds_o4 <- attr(preds_o4,'ids')
preds_o4_df <- data.frame(id_cliente_enc = rownames(attr_preds_o4), cod_est = attr_preds_o4, row.names = c()) %>% 
  mutate(cod_est = str_extract(cod_est, "[:digit:]+"))
preds_o4_nombres <- inner_join(preds_o4_df, maestro, by = "cod_est")
preds_o4_cluster <- inner_join(preds_o4_nombres, compras_por_cliente_cluster, by = "id_cliente_enc")
preds_o4_cluster
saveRDS(preds_o4_cluster, "Datos/Resultados/preds_o4_cluster.RDS")





# Ver historial de compras para los clientes y justificarlos, productos iguales
# y similares


# Mirar lo de implicito en las recomendaciones (cuantas veces lo ha comprado)
