library(dplyr)
library(crayon)
library(rsparse)
library(stringr)
library(plumber)



# HAY QUE EJECUTAR PRIMERO EL SCRIPT DE rds2csv.R (En caso de que los datos
# requeridos no exitsan ya en la carpeta)
matriz <- read.csv("../Datos/Transformados/matriz.csv")
rownames(matriz) <- matriz$X
matriz <- matriz[,-c(1)]
compras <- which(matriz > 0, arr.ind = TRUE)
sparse_matriz_bin <- Matrix::sparseMatrix(
  i = compras[, 1],
  j = compras[, 2],
  x = 1,
  dims = dim(matriz),
  dimnames = dimnames(matriz)
)

maestro <- read.csv("../Datos/Transformados/maestro.csv")


# ENTRENAR EL MODELO PARA PODER HACER PREDICCIONES
set.seed(12); modelo_wrmf_prods <- WRMF$new(rank = 10L, lambda = 0.1, feedback = 'implicit')
set.seed(12); user_emb <- modelo_wrmf_prods$fit_transform(sparse_matriz_bin, n_iter = 1000L, convergence_tol=0.000001)



################################## FUNCIONES ###################################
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
# Si el parámetro rerecommend es TRUE puede rerecomendar productos, si no no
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



############################### ARQUITECTURA API ###############################
#* @apiTitle API de Recomendación de Productos Personalizados
#* @apiDescription Esta API ofrece recomendaciones inteligentes de productos para clientes en función de su historial de compras, utilizando un modelo WRMF (Weighted Regularized Matrix Factorization). Incluye dos endpoints principales: uno que recomienda productos relevantes sin importar si ya fueron comprados, y otro que sugiere exclusivamente productos nuevos. Ideal para sistemas de fidelización, personalización y marketing predictivo.

# Endpoint para obtener productos recomendados sin importar si ya fueron comprados
#* @get /cualquier_producto
#* @param id_cliente:character ID del cliente.
#* @param n_recomendaciones:int Número de recomendaciones deseadas
function(id_cliente = "0000595d5253705a2bf0c6f05ccbb800", n_recomendaciones = 1) {
  n_recomendaciones <- as.integer(n_recomendaciones)
  
  if (!comprobar_cliente(id_cliente)) {
    error_msg <- "ERROR: ID de cliente no válido."
    cat(paste0(bold(red(error_msg))), "\n")
    return(error_msg)
  } else if (!comprobar_n_recomendaciones(n_recomendaciones, id_cliente, T)) {
    error_msg <- "ERROR: Número de recomendaciones excede el número de productos disponibles o es menor que 1."
    cat(paste0(bold(red(error_msg))), "\n")
    return(error_msg)
  }
  
  resultado <- recomendar_productos(id_cliente, n_recomendaciones, rerecommend = T)
  return(resultado)
}


#* @get /producto_nuevo
#* @param id_cliente:character ID del cliente.
#* @param n_recomendaciones:int Número de recomendaciones deseadas
#* @response dataframe
function(id_cliente = "0000595d5253705a2bf0c6f05ccbb800", n_recomendaciones = 1) {
  n_recomendaciones <- as.integer(n_recomendaciones)
  
  if (!comprobar_cliente(id_cliente)) {
    error_msg <- "ERROR: ID de cliente no válido."
    cat(paste0(bold(red(error_msg))), "\n")
    return(error_msg)
  } else if (!comprobar_n_recomendaciones(n_recomendaciones, id_cliente, F)) {
    error_msg <- "ERROR: Número de recomendaciones excede el número de productos disponibles o es menor que 1."
    cat(paste0(bold(red(error_msg))), "\n")
    return(error_msg)
  }
  
  resultado <- recomendar_productos(id_cliente, n_recomendaciones, rerecommend = F)
  return(resultado)
}
