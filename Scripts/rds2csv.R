# Script para guardar el archivo rds como un csv y que funcione la API
matriz_final <- readRDS("Datos/Resultados/matriz_final.rds")
matriz <- as(matriz_final, "matrix")
matriz[is.na(matriz)] <- 0
write.csv(matriz, "Datos/Transformados/matriz.csv")


maestro <- readRDS("Datos/Transformados/maestro.RDS")
write.csv(as.data.frame(maestro), "Datos/Transformados/maestro.csv", row.names = F)
