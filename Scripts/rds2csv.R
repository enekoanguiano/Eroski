# Script para guardar el archivo rds como un csv y que funcione la API
matriz <- readRDS("Datos/Resultados/matriz.rds")
write.csv(matriz, "Datos/Transformados/matriz.csv")


maestro <- readRDS("Datos/Transformados/maestro.RDS")
write.csv(as.data.frame(maestro), "Datos/Transformados/maestro.csv", row.names = F)
