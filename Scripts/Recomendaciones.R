library(stringr)
library(rsparse)
library(recommenderlab)
library(dplyr)
library(lubridate)
library(tidyr)

objetivos <- readRDS("Datos/Originales/objetivos.RDS")
matriz_final <- readRDS("Datos/Resultados/matriz_final.rds")
maestro <- readRDS("Datos/Originales/maestroestr.RDS")
tickets <- readRDS("Datos/Originales/tickets_enc.RDS")

matriz <- as(matriz_final, "matrix")
matriz[is.na(matriz)] <- 0
saveRDS(matriz, "Datos/Resultados/matriz.rds")
matriz <- readRDS("Datos/Resultados/matriz.rds")


############################### RECOMENDACIONES ################################
# # Estadisticos e histogramas a nivel usuario/item
# max(matriz, na.rm = T); min(matriz, na.rm = T)
# 
# rmeans <- rowMeans(matriz_final)
# cmeans <- colMeans(matriz_final)
# 
# rcounts <- rowCounts(matriz_final)
# ccounts <- colCounts(matriz_final)
# 
# hist(rmeans)
# hist(cmeans)
# hist(rcounts)
# hist(ccounts)
# 
# min(rcounts)
# set.seed(12); e <- evaluationScheme(matriz_final, method = "split", train = 0.8, 
#                                     given = 11, goodRating = 1)
# 
# algos <- list("random" = list(name = "RANDOM", param = NULL),
#               #"ReRecommend" = list(name = "RERECOMMEND", param= NULL),
#               "UBCF_10nn" = list(name = "UBCF", param = list(nn = 10)), # (nn --> Number of Neighbours)
#               "UBCF_50nn" = list(name = "UBCF", param = list(nn = 50)),
#               "IBCF_Pearson" = list(name = "IBCF", param = list(method = "Pearson")),
#               "SVDF_k50" = list(name = "SVDF",  param = list(k = 50)), # k --> Nº Factores Latentes
#               "SVDF_k100" = list(name = "SVDF",  param = list(k = 100)),
#               "SVDF_k200" = list(name = "SVDF",  param = list(k = 200)))
# 
# 
# # Realizar predicciones --> ratings / topNList
# algos
# eval_topN <- evaluate(e, algos, type = "topNList", n = c(1,3,5))
# plot(eval_topN,"prec/rec")
# getConfusionMatrix(eval_topN[["random"]])[[1]]
# getConfusionMatrix(eval_topN[["UBCF_10nn"]])[[1]]
# getConfusionMatrix(eval_topN[["UBCF_50nn"]])[[1]]
# getConfusionMatrix(eval_topN[["IBCF_Pearson"]])[[1]]
# getConfusionMatrix(eval_topN[["SVDF_k50"]])[[1]]
# getConfusionMatrix(eval_topN[["SVDF_k100"]])[[1]]
# getConfusionMatrix(eval_topN[["SVDF_k200"]])[[1]]
# 
# eval_ratings <- evaluate(e, algos, type = "ratings", n = c(1,3,5))
# plot(eval_ratings,"prec/rec")s
# getConfusionMatrix(eval_topN[["random"]])[[1]]
# getConfusionMatrix(eval_topN[["UBCF_10nn"]])[[1]]
# getConfusionMatrix(eval_topN[["UBCF_50nn"]])[[1]]
# getConfusionMatrix(eval_topN[["IBCF_Pearson"]])[[1]]
# getConfusionMatrix(eval_topN[["SVDF_k50"]])[[1]]
# getConfusionMatrix(eval_topN[["SVDF_k100"]])[[1]]
# getConfusionMatrix(eval_topN[["SVDF_k200"]])[[1]]
# 
# 
# 
# 
# # Creamos el modelo WRMF -------------------------------------------------------
# modelo_wrmf <- WRMF$new(rank = 10L, lambda = 0.1, feedback = 'implicit')
# modelo_wrmf$fit_transform(matriz, n_iter = 1000L, convergence_tol=0.000001)
# #-------------------------------------------------------------------------------
# # Predecir producto que le falta en la compra
# prod_objetivo1 <- str_c("id_", objetivos$objetivo1$obj)
# mo1 <- matriz
# mo1[, !(colnames(mo1) %in% prod_objetivo1)] <- 0
# mo1 <- as(mo1, "sparseMatrix")
# #mo1 <- matriz[,str_extract(colnames(matriz), "\\d+") %in% objetivos$objetivo1$obj, drop = F]
# preds_o1 <- modelo_wrmf$predict(mo1, k = 10, not_recommend = NULL)
# preds_o1
# attr(preds_o1,'ids')




# OBJETIVO 1
prod_objetivo1 <- str_c("id_", objetivos$objetivo1$obj)
tmatriz <- t(matriz)
#tmatriz <- as(tmatriz, "sparseMatrix")

modelo_wrmf_clientes <- WRMF$new(rank = 10L, lambda = 0.1, feedback = 'implicit')
modelo_wrmf_clientes$fit_transform(tmatriz, n_iter = 1000L, convergence_tol=0.000001)

mo1 <- tmatriz[rownames(tmatriz) %in% prod_objetivo1, , drop = F]
mo1 <- as(mo1, "sparseMatrix")

preds_o1 <- modelo_wrmf_clientes$predict(mo1, k = 10)
preds_o1
attr(preds_o1,'ids')


# OBJETIVO 2
modelo_wrmf_prods <- WRMF$new(rank = 10L, lambda = 0.1, feedback = 'implicit')
modelo_wrmf_prods$fit_transform(matriz, n_iter = 1000L, convergence_tol=0.000001)

prod_objetivo2 <- objetivos$objetivo2$obj
mo2 <- matriz[rownames(matriz) %in% prod_objetivo2,]
mo2 <- as(mo2,"sparseMatrix")

preds_o2 <- modelo_wrmf_prods$predict(mo2, k = 1, not_recommend = mo2)
preds_o2
attr(preds_o2,'ids')



# OBJETIVO 3
prod_objetivo3 <- str_c("id_", objetivos$objetivo3$obj)

mo3 <- matriz
mo3 <- as(mo3, "sparseMatrix")

excluir <- colnames(mo3)[!colnames(mo3) %in% prod_objetivo3]

preds_o3 <- modelo_wrmf_prods$predict(mo3, k = 1, items_exclude = excluir)
preds_o3


attr(preds_o3,'ids')
sum(attr(preds_o3,'ids') %in% prod_objetivo3)
unique(attr(preds_o3,'ids'))

# OBJETIVO 4

obj4<-objetivos[[4]]$obj

tickets_filtrados <- tickets[tickets$id_cliente_enc %in% obj4, ]

tickets_filtrados_agrupados<- tickets_filtrados%>%  
  group_by(id_cliente_enc, cod_est) %>% 
  summarise(N_compras = n())


tickets_filtrados <- tickets_filtrados %>%
  mutate(fecha = ymd(dia)) 

ultimos_tickets <- tickets_filtrados %>%
  group_by(id_cliente_enc) %>%
  filter(fecha == max(fecha)) %>%
  ungroup()

historial_tickets <- anti_join(tickets_filtrados, ultimos_tickets, by = "num_ticket")


tickets_matriz_agrupado <- historial_tickets %>%
  group_by(id_cliente_enc, cod_est) %>%
  summarise(N_compras = n(), .groups = "drop")

df_matriz <- pivot_wider(
  tickets_matriz_agrupado, 
  names_from = "cod_est", 
  values_from = "N_compras", 
  values_fill = 0,
  names_prefix = "id_"
)

matriz_sparse_o4 <- as(as.matrix(df_matriz[,-1]), "dgCMatrix")
rownames(matriz_sparse_o4) <- df_matriz$id_cliente_enc


modelo_wrmf_o4 <- WRMF$new(rank = 10L, lambda = 0.1, feedback = 'implicit')
modelo_wrmf_o4$fit_transform(matriz_sparse_o4, n_iter = 1000L, convergence_tol = 1e-6)

preds_o4 <- modelo_wrmf_o4$predict(matriz_sparse_o4, k = 1)

clientes <- rownames(matriz_sparse_o4)
productos_predichos <- attr(preds_o4, "ids")

recomendaciones_o4 <- data.frame(
  id_cliente_enc = clientes,
  producto_olvidado = productos_predichos
)

recomendaciones_o4 <- recomendaciones_o4 %>%
  mutate(cod_est = str_remove(producto_olvidado, "id_")) %>%
  left_join(maestro %>% select(cod_est, descripcion), by = "cod_est") %>%
  select(id_cliente_enc, cod_est, descripcion)



