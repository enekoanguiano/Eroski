# Script para guardar el archivo rds como un csv y que funcione la API
matriz <- readRDS("Datos/Resultados/matriz.rds")
write.csv(matriz, "Datos/Resultados/matriz.csv")

tickets <- readRDS("Datos/Transformados/tickets.RDS")
write.csv(tickets, "Datos/Resultados/tickets.csv")

maestro <- readRDS("Datos/Originales/maestroestr.RDS")

write.csv(maestro, "Datos/Originales/maestroestr.csv")
