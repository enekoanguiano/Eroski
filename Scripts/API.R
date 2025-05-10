# Input: ID de un cliente
# Output: Recomendación de producto

# Ideas propuestas:
# - @get /cualquier_producto
#   @param id_cliente
#   @param n_recomendaciones
#   --> Recomienda cualquier producto al cliente, lo haya comprado o no

# - @get /producto_nuevo
#   @param id_cliente
#   @param n_recomendaciones
#   --> Recomienda un producto que no haya comprado todavia


# A tener en cuenta:
# - Comprobar si el id_cliente existe en la db, si no existe notificarlo
# - El n_recomendaciones debe ser menor/igual al total de productos recomendables


# Como hacerlo:
# - Crea 3 funciones: Una para cada @get y otra que compruebe si el id_cliente
# existe y el n_recomendaciones es posible.

# Para las funciones de @ get:
# - Coges el codigo del objetivo 4 de ultimas compras, pero en vez de en un for 
# lo metes en la función. De ese codigo quita el filtro que hace que pille solo 
# la ultima compra.
# Dentro de esa misma función el resto del codigo es igual, desde donde crea mo4 
# hasta donde da las recomendaciones. 
# Lo unico que puede cambiar es la k en el predict, que va a ser
# la que se haya seleccionado en n_recomendaciones. 
# En /producto_nuevo el parametro de predict not_recommend = {nombre de la matriz}



############################## EJEMPLO API RETO 3 ##############################
############################### CARGAR LIBRERIAS ###############################
library(plumber)
library(kknn) # En este caso pon la de rsparse y añade dplyr ta stringr ere



################################# CARGAR DATOS #################################
pca22 <- readRDS("../Modelos/PCA_22.rds")
centroides <- read.csv("../Datos/Resultados/centroides_22.csv")
# En vez de esto carga matriz_final.rds de Datos/Resultados y tickets.RDS de 
# Datos/Transformados


# Definir las variables de interés
variables_interes <- c("ROA", "ROE", "EBITDA", "Intensidad_mano_obra",
                       "Oportunidad_crecimiento", "Fondo_Maniobra",
                       "Liquidez", "Solvencia", "Endeudamiento",
                       "Endeudamiento_cp", "Endeudamiento_lp",
                       "Tangibilidad", "Intangibilidad", "Independencia")

# Definir el dataframe de recomendaciones
recomendaciones <- read.csv("../Datos/Resultados/recomendaciones.csv")



################################## FUNCIONES ###################################
# Esta función por ejemplo podria ser la que verifica si el id_cliente existe y 
# si n_recomendaciones es posible
comprobar_rangos <- function(datos, tipo) {
  if (tipo == "ratios") {
    rangos <- data.frame(ROA = c(-0.1, 0.25),
                         ROE = c(-0.15, 0.35),
                         EBITDA = c(-50, 450),
                         Intensidad_mano_obra = c(0, 0.7),
                         Oportunidad_crecimiento = c(0, 0.3),
                         Liquidez = c(0, 4),
                         Solvencia = c(0, 5),
                         Endeudamiento = c(0, 1),
                         Independencia = c(0, 10),
                         Endeudamiento_cp = c(0, 1),
                         Endeudamiento_lp = c(0, 1),
                         Tangibilidad = c(0, 1),
                         Intangibilidad = c(0, 1))
    
    comprobaciones <- list()
    for (rango in colnames(rangos)) {
      if (rangos[,rango][1] <= datos[, rango] & datos[, rango] <= rangos[,rango][2]) comprobaciones[[rango]] <- TRUE
      else comprobaciones[[rango]] <- FALSE
    }
    
    if (sum(unlist(comprobaciones)) == length(colnames(rangos))) return(TRUE)
    else return(FALSE)
    
  } else if (tipo == "clusters") {
    if (datos %in% recomendaciones$Cluster) return(TRUE)
    else return(FALSE)
  }
}
# ESTO SOLO LO HICE PARA PROBAR LA FUNCION ANTES DE INICIALIZAR LA API Y TODO
# Si quieres hazlo para ver que funciona y luego ya lo juntas con la API
# datosPRueba <- data.frame(ROA = 0.11,
#                           ROE = 0.17,
#                           EBITDA = 141,
#                           Intensidad_mano_obra = 0.3,
#                           Oportunidad_crecimiento = 0.008,
#                           Fondo_Maniobra = 2124,
#                           Liquidez = 2.13,
#                           Solvencia = 1.24,
#                           Endeudamiento = 0.41,
#                           Independencia = 2.27,
#                           Endeudamiento_cp = 0.84,
#                           Endeudamiento_lp = 0.15,
#                           Tangibilidad = 0.15,
#                           Intangibilidad = 0.15)
# comprobar_rangos(datosPRueba, "ratios")
# comprobar_rangos("1", "clusters")


# Función para predecir el cluster a partir de los ratios
predecir_cluster <- function(datos) {
  pca <- predict(pca22, newdata = datos)
  proyeccion <- as.data.frame(pca)[, 1:11]
  
  preds <- kknn(cluster ~ ., train = centroides, test = proyeccion, k = 1, distance = 2)
  cluster_predicho <- fitted(preds)
  
  return(as.integer(cluster_predicho))
}
# predecir_cluster(datosPRueba)

# Función para obtener productos recomendados a partir del cluster
obtener_productos <- function(cluster) {
  productos_recomendados <- recomendaciones[cluster, ]$Producto
  return(productos_recomendados)
}
# obtener_productos(5)



############################### ARQUITECTURA API ###############################
#* @apiTitle API de Proyección PCA y Clustering
#* @apiDescription Recibe datos, los proyecta con PCA y asigna clusters con k-NN.


# Endpoint para predecir el cluster
#* @get /cluster
#* Por defecto los valores son los centroides del cluster 1. ---> CAMBIA EL TEXTO ESTE
#* @param ROA:float Rango: -0.1 a 0.25
#* @param ROE:float Rango: -0.15 a 0.35
#* @param EBITDA:float Rango: -50 a 450
#* @param Intensidad_mano_obra:float Rango: 0 a 0.7
#* @param Oportunidad_crecimiento:float Rango: 0 a 0.3
#* @param Fondo_Maniobra:float Fondo de maniobra expresado en miles de euros
#* @param Liquidez:float Rango: 0 a 4
#* @param Solvencia:float Rango: 0 a 5
#* @param Endeudamiento:float Rango: 0 a 1
#* @param Endeudamiento_cp:float Rango: 0 a 1
#* @param Endeudamiento_lp:float Rango: 0 a 1
#* @param Independencia:float Rango: 0 a 10
#* @param Tangibilidad:float Rango: 0 a 1
#* @param Intangibilidad:float Rango: 0 a 1
#* @response float
function(ROA = 0.11, ROE = 0.17, EBITDA = 141, Intensidad_mano_obra = 0.3, 
         Oportunidad_crecimiento = 0.008, Fondo_Maniobra = 2124, Liquidez = 2.13, 
         Solvencia = 1.24, Endeudamiento = 0.41, Endeudamiento_cp = 0.84, Endeudamiento_lp = 0.15,
         Independencia = 2.27, Tangibilidad = 0.15, Intangibilidad = 0.15) {
  datos <- data.frame(ROA = ROA,
                      ROE = ROE,
                      EBITDA = EBITDA,
                      Intensidad_mano_obra = Intensidad_mano_obra,
                      Oportunidad_crecimiento = Oportunidad_crecimiento,
                      Fondo_Maniobra = Fondo_Maniobra,
                      Liquidez = Liquidez,
                      Solvencia = Solvencia,
                      Endeudamiento = Endeudamiento,
                      Independencia = Independencia,
                      Endeudamiento_cp = Endeudamiento_cp,
                      Endeudamiento_lp = Endeudamiento_lp,
                      Tangibilidad = Tangibilidad,
                      Intangibilidad = Intangibilidad)
  
  for (ratio in colnames(datos)) datos[, ratio] <- as.numeric(datos[, ratio])
  
  if (comprobar_rangos(datos, "ratios") == FALSE) stop("Los rangos de los ratios no son correctos")
  else {
    cluster_predicho <- predecir_cluster(datos)
    return(cluster_predicho)
  }
}



# Endpoint para obtener productos recomendados
#* @get /productos
#* Por defecto es el primer cluster.
#* @param cluster:int Número del 1 al 5
function(cluster = 1) {
  if (comprobar_rangos(cluster, "clusters") == FALSE) stop("Los rangos de los ratios no son correctos")
  else {
    productos <- obtener_productos(cluster)
    return(productos)
  }
}



# Endpoint completo que devuelve el cluster y los productos recomendados
#* @get /completo
#* Por defecto los valores son los centroides del cluster 1.
#* @param ROA:float Rango: -0.1 a 0.25
#* @param ROE:float Rango: -0.15 a 0.35
#* @param EBITDA:float Rango: -50 a 450
#* @param Intensidad_mano_obra:float Rango: 0 a 0.7
#* @param Oportunidad_crecimiento:float Rango: 0 a 0.3
#* @param Fondo_Maniobra:float Fondo de maniobra expresado en miles de euros
#* @param Liquidez:float Rango: 0 a 4
#* @param Solvencia:float Rango: 0 a 5
#* @param Endeudamiento:float Rango: 0 a 1
#* @param Endeudamiento_cp:float Rango: 0 a 1
#* @param Endeudamiento_lp:float Rango: 0 a 1
#* @param Independencia:float Rango: 0 a 10
#* @param Tangibilidad:float Rango: 0 a 1
#* @param Intangibilidad:float Rango: 0 a 1
function(ROA = 0.11, ROE = 0.17, EBITDA = 141, Intensidad_mano_obra = 0.3, 
         Oportunidad_crecimiento = 0.008, Fondo_Maniobra = 2124, Liquidez = 2.13, 
         Solvencia = 1.24, Endeudamiento = 0.41, Endeudamiento_cp = 0.84, Endeudamiento_lp = 0.15,
         Independencia = 2.27, Tangibilidad = 0.15, Intangibilidad = 0.15) {
  datos <- data.frame(ROA = ROA,
                      ROE = ROE,
                      EBITDA = EBITDA,
                      Intensidad_mano_obra = Intensidad_mano_obra,
                      Oportunidad_crecimiento = Oportunidad_crecimiento,
                      Fondo_Maniobra = Fondo_Maniobra,
                      Liquidez = Liquidez,
                      Solvencia = Solvencia,
                      Endeudamiento = Endeudamiento,
                      Independencia = Independencia,
                      Endeudamiento_cp = Endeudamiento_cp,
                      Endeudamiento_lp = Endeudamiento_lp,
                      Tangibilidad = Tangibilidad,
                      Intangibilidad = Intangibilidad)
  
  for (ratio in colnames(datos)) datos[, ratio] <- as.numeric(datos[, ratio])
  
  if (comprobar_rangos(datos, "ratios") == FALSE) stop("Los rangos de los ratios no son correctos")
  else {
    cluster_predicho <- predecir_cluster(datos)
    
    productos <- obtener_productos(cluster_predicho)
    
    respuesta <- list(Cluster = cluster_predicho, Productos_recomendados = productos)
    
    return(respuesta)
  }
}
