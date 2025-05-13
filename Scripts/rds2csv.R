# Script para guardar el archivo rds como un csv y que funcione la API
matriz <- readRDS("Datos/Resultados/matriz.rds")
write.csv(matriz, "Datos/Resultados/matriz.csv")
