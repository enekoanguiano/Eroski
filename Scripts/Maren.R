# Input: ID de un cliente
# Output: Recomendación de producto


library(plumber)
library(dplyr)
library(rsparse)
library(stringr)

matriz_final <- readRDS("Datos/Resultados/matriz_final.rds")
tickets <- readRDS("Datos/Transformados/tickets.RDS")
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
recomendar_productos_sin_exclusion <- function(id_cliente, tickets, matriz, modelo_wrmf_prods, n_recomendaciones = 1) {
  compras_cliente <- tickets %>% 
    filter(id_cliente_enc == id_cliente) %>% 
    group_by(cod_est) %>% 
    summarise(N_compras = n(), .groups = "drop") %>%
    mutate(cod_est = str_c("id_", cod_est))
 
  mo <- matrix(0, ncol = ncol(matriz), nrow = 1)
  colnames(mo) <- colnames(matriz)
  rownames(mo) <- id_cliente
  
  for (prod in compras_cliente$cod_est) {
    if (prod %in% colnames(mo)) {
      mo[id_cliente, prod] <- compras_cliente$N_compras[compras_cliente$cod_est == prod]
    }
  }
  
  mo <- as(mo, "sparseMatrix")
  
  predicciones <- modelo_wrmf_prods$predict(mo, k = n_recomendaciones, not_recommend = NULL)
  return(predicciones)
}

#Función para recomendar un producto que no haya comprado todavia
recomendar_productos_nuevos <- function(id_cliente, tickets, matriz, modelo_wrmf_prods, n_recomendaciones = 1) {
  compras_cliente <- tickets %>% 
    filter(id_cliente_enc == id_cliente) %>% 
    group_by(cod_est) %>% 
    summarise(N_compras = n(), .groups = "drop") %>%
    mutate(cod_est = str_c("id_", cod_est))

  mo <- matrix(0, ncol = ncol(matriz), nrow = 1)
  colnames(mo) <- colnames(matriz)
  rownames(mo) <- id_cliente
  
  for (prod in compras_cliente$cod_est) {
    if (prod %in% colnames(mo)) {
      mo[id_cliente, prod] <- compras_cliente$N_compras[compras_cliente$cod_est == prod]
    }
  }

  mo <- as(mo, "sparseMatrix")
  
  predicciones <- modelo_wrmf_prods$predict(mo, k = n_recomendaciones, not_recommend = mo)
  return(predicciones)
}

############################### ARQUITECTURA API ###############################
#* @apiTitle API de Recomendación de Productos Personalizados
#* @apiDescription Esta API ofrece recomendaciones inteligentes de productos para clientes en función de su historial de compras, utilizando un modelo WRMF (Weighted Regularized Matrix Factorization).  
#* Incluye dos endpoints principales: uno que recomienda productos relevantes sin importar si ya fueron comprados, y otro que sugiere exclusivamente productos nuevos.  
#* Ideal para sistemas de fidelización, personalización y marketing predictivo.


# Endpoint para obtener productos recomendados sin importar si ya fueron comprados
#* @get /cualquier_producto
#* @param id_cliente:int ID del cliente
#* @param n_recomendacione:int Número de recomendaciones deseadas
#* @response list Lista de productos recomendados
function(id_cliente, n_recomendaciones = 1) {
  id_cliente <- as.integer(id_cliente)
  n_recomendaciones <- as.integer(n_recomendaciones)
  
  if (!comprobar_cliente(tickets, id_cliente, n_recomendaciones)) {
    stop(list(message = "ID de cliente no válido o número de recomendaciones excede el número de productos disponibles."))
    
  }
  
  resultado <- recomendar_productos_sin_exclusion(id_cliente, tickets, matriz_final, modelo_wrmf_prods, n_recomendaciones)
  return(resultado)
}

#* @get /producto_nuevo
#* @param id_cliente:int ID del cliente
#* @param n_recomendaciones:int Número de recomendaciones deseadas
#* @response list Lista de productos recomendados que aún no ha comprado
function(id_cliente, n_recomendaciones = 1) {
  id_cliente <- as.integer(id_cliente)
  n_recomendaciones <- as.integer(n_recomendaciones)
  
  if (!comprobar_cliente(tickets, id_cliente, n_recomendaciones)) {
    stop(list(message = "ID de cliente no válido o número de recomendaciones excede el número de productos disponibles."))
    
  }
  
  resultado <- recomendar_productos_nuevos(id_cliente, tickets, matriz_final, modelo_wrmf_prods, n_recomendaciones)
  return(resultado)
}













