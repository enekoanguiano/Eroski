library(dplyr)
library(ggplot2)
library(recommenderlab)



################################# CARGAR DATOS #################################
tickets <- readRDS("Datos/Transformados/tickets.RDS")
matriz_final <- readRDS("Datos/Resultados/matriz_final.rds")
matriz <- readRDS("Datos/Resultados/matriz.rds")

dim(matriz)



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

# REDUCIR MÁS LA DIMENSIONALIDAD PARA COMPARAR ALGORITMOS:
matriz_red <- matriz_final[rowCounts(matriz_final) > 75,]
matriz_red <- matriz_red[,colCounts(matriz_final) > 300]

rmeans_red <- rowMeans(matriz_red)
cmeans_red <- colMeans(matriz_red)

rcounts_red <- rowCounts(matriz_red)
ccounts_red <- colCounts(matriz_red)

hist(rmeans_red)
hist(cmeans_red)
hist(rcounts_red)
hist(ccounts_red)

min(rcounts_red)
set.seed(12); e <- evaluationScheme(matriz_red, method = "split", train = 0.8,
                                    given = 56, goodRating = 1)

algos <- list("random" = list(name = "RANDOM", param = NULL),
              "UBCF_10nn" = list(name = "UBCF", param = list(nn = 10)), # (nn --> Number of Neighbours)
              "UBCF_50nn" = list(name = "UBCF", param = list(nn = 50)),
              "IBCF_Pearson" = list(name = "IBCF", param = list(method = "Pearson")),
              "SVDF_k5" = list(name = "SVDF",  param = list(k = 5)), # k --> Nº Factores Latentes
              "SVDF_k10" = list(name = "SVDF",  param = list(k = 10)),
              "SVDF_k20" = list(name = "SVDF",  param = list(k = 20)))


# Realizar predicciones --> ratings / topNList
algos
eval_topN <- evaluate(e, algos, type = "topNList", n = c(1,3,5))
saveRDS(eval_topN, "Datos/Resultados/eval_topN.rds")
plot(eval_topN, "prec/rec")
getConfusionMatrix(eval_topN[["random"]])[[1]]
getConfusionMatrix(eval_topN[["UBCF_10nn"]])[[1]]
getConfusionMatrix(eval_topN[["UBCF_50nn"]])[[1]]
getConfusionMatrix(eval_topN[["IBCF_Pearson"]])[[1]]
getConfusionMatrix(eval_topN[["SVDF_k5"]])[[1]]
getConfusionMatrix(eval_topN[["SVDF_k10"]])[[1]]
getConfusionMatrix(eval_topN[["SVDF_k20"]])[[1]]

eval_ratings <- evaluate(e, algos, type = "ratings", n = c(1,3,5))
saveRDS(eval_ratings, "Datos/Resultados/eval_ratings.rds")
plot(eval_ratings, "prec/rec")
getConfusionMatrix(eval_topN[["random"]])[[1]]
getConfusionMatrix(eval_topN[["UBCF_10nn"]])[[1]]
getConfusionMatrix(eval_topN[["UBCF_50nn"]])[[1]]
getConfusionMatrix(eval_topN[["IBCF_Pearson"]])[[1]]
getConfusionMatrix(eval_topN[["SVDF_k5"]])[[1]]
getConfusionMatrix(eval_topN[["SVDF_k10"]])[[1]]
getConfusionMatrix(eval_topN[["SVDF_k20"]])[[1]]
