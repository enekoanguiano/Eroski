library(dplyr)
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

