################################ EXPLICACIONES #################################
# Algunos scripts como Tratamiento_datos.R o Evaluacion_Recomendadores.R
# tienen fragmentos de código comentados para que no tarde mucho en ejecutar.
# En esos caso lo que se hace es cargar el archivo .RDS que se crearía y comentar
# la parte que tarda y en la que se guarda. Para comprobar su funcionamiento,
# basta con descomentar dicha parte (está indicado en dicho caso) y ejecutar.
# Mientras que en algunos casos se cuenta con una barra de progreso, en otros no,
# por lo que no se puede saber el progreso que lleva con precisión.

# En el script funciones.R se recopilan todas las funciones utilizadas en el
# proyecto, se especifica que hacen y en que script(s) están. Sin embargo desde
# funciones.R solo se pueden cargar, no utilizar, ya que no se cargan ni los 
# datos ni las librerias necesarias para ello.

# No hay un script llamado listas.R, ya que en este caso lo único que haría
# sería cargar las listas creadas en otros scripts. Por ello a continución se
# indica donde están:
# - En "Recomendaciones_binarizado.R" para cada justificación de objetivo
# --> Se guardan en "Datos/Resultados/preds_o{n}_cluster.RDS"
# - En "Evaluación_Recomendadores.R" para las evaluaciones
# --> Se guardan en "Datos/Resultados": "eval_ratings.rds" y "eval_topN.rds"

# La API es necesario ejecutarla abriendo el script "API.R" y dandole al 
# botón "Run API" que se encuentra en la parte superior derecha de la interfaz
# de edición de códido en RStudio.

# La App de Shiny es recomendable ejecutarla abriendo el script "ShinyApp.R" y 
# dandole al botón "Run App" que se encuentra en la parte superior derecha de la 
# interfaz de edición de códido en RStudio. Además, sobre todo la primera vez,
# tarda más de lo normal en cargar. Se ruega paciencia.

# En el directorio "Datos/Originales" están los datos que nos proporciona EROSKI:
# - Los identificadores de productos con su descripción: "maestroestr.RDS"
# - Los identificadores de productos o usuarios para objetivos: "objetivos.RDS"
# - Los datos de los tickets: "tickets_enc.RDS"

# En el directorio "Datos/Transformados" están:
# - Los datos utilizados para el clustering: "compras_por_cliente.RDS"
# Los siguientes son iguales, pero se ha añadido "id_" antes del identificador:
# - Los datos de los tickets (con la limpieza realizada): "tickets.RDS"
# - Los identificadores de productos con su descripción: "maestro.RDS"
# - El mismo de arriba, pero en .csv para que funcione la api: "maetsro.csv"
# - La matriz para recomendaciones que se usa en la API: "matriz.csv"
# 

# En el directorio "Datos/Resultados" están:
# - Los centroides de los clusters (con las variables originales): "centroides.rds"
# - Los datos de los clientes con el cluster adjudicado: "compras_por_cliente_cluster.RDS"
# - Datos sobre el dia mas frecuente por cluster: "dia_clust.rds"
# - Los productos más comprados por cluster: "prods_tot_clust.rds"
# - La matriz para recomendadores (formato realRatingMatrix): "matriz_final.rds"
# - La matriz_final en formato matrix: "matriz.rds"
# - La lista con las evluaciones usando ratings: "eval_ratings.rds"
# - La lista con las evluaciones usando topN: "eval_topN
# - Las recomendaciones para cada objetivo junto a datos sobre el cliente: "preds_o{n}_cluster.RDS"

# En el directorio "Graficos" tan solo está la paleta, ya que los gráficos han
# sido descargados desde la app de shiny y no desde codigo.

# El direcotrio "www" contiene las imagenes que se usan en la app de shiny.

# Si se quitan los datos (excepto los originales) y se quiere ejecutar desde 0
# se debe descomentar los procesos que tardan anteriormente mencionados y 
# ejecutar el codigo con el orden que se ejecuta abajo en los source.



############################### LIMPIAR ENTORNO ################################
rm(list=ls())



############################# LIBRERIAS UTILIZADAS #############################
required_packages <- c(
  "dplyr",
  "crayon",
  "stringr",
  "rsparse",
  "plumber",
  "tidyr",
  "foreign",
  "lubridate",
  "arules",
  "purrr",
  "plotly",
  "ggplot2",
  "recommenderlab",
  "shiny",
  "shinyjs",
  "shinyWidgets",
  "bslib",
  "DT",
  "fmsb",
  "glue",
  "here",
  "naniar",
  "wordcloud2"
)

# Cargar cada paquete usando REQUIERE:
sapply(required_packages, require, character.only = TRUE)

# Instalar los que haga faltan:
required_packages_not_installed <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(required_packages_not_installed)) install.packages(required_packages_not_installed)



################################## EJECUCION ###################################
# Limpiar entorno
rm(list=ls())


# TRATAMIENTO DE DATOS Y CLUSTERING
{
  # Tratamiento de datos: Se cargan todos los datos, se hace la limpieza de id-s, 
  # se crean variables a cada cliente para el clustering y se crea la matriz
  # para recomendaciones junto a otras modificaciones y creaciones adicionales.
  source("Scripts/Tratamiento_datos.R")
  
  # Con los datos ya depurados para cada cliente se hace el clustering:
  source("Scripts/Clustering.R")
}

rm(list=ls())

# RECOMENDACIONES
{
  # A continuación se evaluan diferentes algoritmos de recomendación:
  source("Scripts/Evaluacion_Recomendadores.R")
  # Y se hacen las recomendaciones para los objetivos:
  source("Scripts/Recomendaciones_binarizado.R")
}

rm(list=ls())

# ADICIONALES
{
  # Para las campañas de marketing se utilizan reglas de asociación con el fin
  # de encontrar patrones de compra por cluster (solo se hace en el 1 de ejemplo):
  source("Scripts/Reglas_asociacion.R")
}

rm(list=ls())

# La API y la App de Shiny mejor ejecutarlas desde el propio script:
# API:
# - "Scripts/rds2csv.R" # Primero ejecutar este si no estan los datos
# - "Scripts/API.R"
# Shiny:
# - "Scripts/ShinyApp.R"
