# Input: ID de un cliente
# Output: Recomendación de producto


library(plumber)
library(dplyr)
library(rsparse)
library(stringr)
library(recommenderlab)

matriz <- read.csv("../Datos/Resultados/matriz.csv")

tickets <- read.csv("../Datos/Resultados/tickets.csv")

maestro<- read.csv("../Datos/Originales/maestroestr.csv")

dim(matriz)
rownames(matriz) <- matriz[,1]
matriz <- matriz[,-c(1)]
matriz <- as(matriz, "matrix")
matriz <- as(matriz, "sparseMatrix")

modelo_wrmf_prods <- WRMF$new(rank = 10L, lambda = 0.1, feedback='implicit')    
modelo_wrmf_prods$fit_transform(matriz, n_iter = 1000L, convergence_tol=0.000001) 



################################## FUNCIONES ###################################

comprobar_cliente <- function(tickets, id_cliente_enc, n_recomendaciones) {
  cliente_datos <- tickets[tickets$id_cliente_enc == id_cliente_enc, ]

  if (nrow(cliente_datos) == 0) {
    return(FALSE)
  }
 
  n_productos <- length(unique(cliente_datos$cod_est))
  
  if (n_recomendaciones <= n_productos) {
    return(TRUE)
  } else {
    return(FALSE)
  }
}

#Función para recomendar cualquier producto al cliente, lo haya comprado o no
recomendar_producto_cliente <- function(id_cliente_enc, matriz, modelo, maestro, numero_recomendaciones) {
  
  preds <- modelo$predict(matriz, k = numero_recomendaciones, not_recommend = matriz)
  attr_preds <- attr(preds, "ids")
  
  preds_df <- data.frame(
    id_cliente_enc = rownames(attr_preds),
    cod_est = as.vector(attr_preds),
    stringsAsFactors = FALSE
  ) %>%
    mutate(cod_est = str_extract(cod_est, "[:digit:]+"))
  
 
  preds_nombres <- inner_join(preds_df, maestro, by = "cod_est")
  
  preds_cluster <- inner_join(preds_nombres, compras_por_cliente_cluster, by = "id_cliente_enc")
  
  resultado <- preds_cluster %>%
    filter(id_cliente_enc == id_cliente_enc) %>%
    slice_head(n = numero_recomendaciones)
  
  return(resultado)
}

#Función para recomendar un producto que no haya comprado todavia
recomendar_producto_cliente_no_recomendado <- function(id_cliente_enc, matriz, modelo, maestro, numero_recomendaciones) {
  
  
  preds <- modelo$predict(matriz, k = numero_recomendaciones, not_recommend = NULL)
  attr_preds <- attr(preds, "ids")
  
  preds_df <- data.frame(
    id_cliente_enc = rownames(attr_preds),
    cod_est = as.vector(attr_preds),
    stringsAsFactors = FALSE
  ) %>%
    mutate(cod_est = str_extract(cod_est, "[:digit:]+"))
  
  
  preds_nombres <- inner_join(preds_df, maestro, by = "cod_est")
  
  preds_cluster <- inner_join(preds_nombres, compras_por_cliente_cluster, by = "id_cliente_enc")
  
  resultado <- preds_cluster %>%
    filter(id_cliente_enc == id_cliente_enc) %>%
    slice_head(n = numero_recomendaciones)
  
  return(resultado)
}

############################### ARQUITECTURA API ###############################
#* @apiTitle API de Recomendación de Productos Personalizados
#* @apiDescription Esta API ofrece recomendaciones inteligentes de productos para clientes en función de su historial de compras, utilizando un modelo WRMF (Weighted Regularized Matrix Factorization).  Incluye dos endpoints principales: uno que recomienda productos relevantes sin importar si ya fueron comprados, y otro que sugiere exclusivamente productos nuevos. Ideal para sistemas de fidelización, personalización y marketing predictivo.


# Endpoint para obtener productos recomendados sin importar si ya fueron comprados
#* @get /cualquier_producto
#* @param id_cliente:characater ID del cliente (ejemplo: 8291ca9f70c048be9861eb8b9ac4f2d5)
#* @param n_recomendaciones:int Número de recomendaciones deseadas
#* @response Lista de productos recomendados
function(id_cliente = "8291ca9f70c048be9861eb8b9ac4f2d5", n_recomendaciones = 1) {
  id_cliente <- as.character(id_cliente)
  n_recomendaciones <- as.integer(n_recomendaciones)
  
  if (!comprobar_cliente(tickets, id_cliente, n_recomendaciones)) {
    stop(list(message = "ID de cliente no válido o número de recomendaciones excede el número de productos disponibles."))
  }
  
  resultado <- recomendar_producto_cliente(id_cliente, matriz, modelo_wrmf_prods, maestro, n_recomendaciones)
  return(resultado)
}

#* @get /producto_nuevo
#* @param id_cliente:character ID del cliente (ejemplo: 8291ca9f70c048be9861eb8b9ac4f2d5)
#* @param n_recomendaciones:int Número de recomendaciones deseadas
#* @response list Lista de productos recomendados que aún no ha comprado
function(id_cliente = "8291ca9f70c048be9861eb8b9ac4f2d5", n_recomendaciones = 1) {
  id_cliente <- as.character(id_cliente)
  n_recomendaciones <- as.integer(n_recomendaciones)
  
  if (!comprobar_cliente(tickets, id_cliente, n_recomendaciones)) {
    stop(list(message = "ID de cliente no válido o número de recomendaciones excede el número de productos disponibles."))
  }
  
  resultado <- recomendar_producto_cliente_no_recomendado(id_cliente, matriz, modelo_wrmf_prods, maestro, n_recomendaciones)
  return(resultado)
}











