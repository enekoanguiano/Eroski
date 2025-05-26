library(dplyr)
library(tidyr)
library(foreign)
library(stringr)
library(lubridate)

matriz <- readRDS("Datos/Resultados/matriz.rds")
tickets <- readRDS("Datos/Transformados/tickets.RDS")
maestro <- readRDS("Datos/Originales/maestroestr.RDS")
clientes<-readRDS("Datos/Resultados/compras_por_cliente_cluster.RDS")
clientes<- clientes%>%select('id_cliente_enc', 'cluster')

tickets<-inner_join(tickets, clientes, by='id_cliente_enc')


tickets_filtrado <- tickets %>% 
  filter(cluster == 1) %>% 
  filter(cod_est %in% str_extract(colnames(matriz), "[:digit:]+")) %>% 
  filter(id_cliente_enc %in% rownames(matriz))

tickets_asociaciones <- tickets_filtrado %>% 
  inner_join(maestro, by = "cod_est") %>% 
  mutate(descripcion = str_replace_all(descripcion, " ", "_")) %>% 
  group_by(id_cliente_enc, descripcion, dia) %>% 
  summarise(N_compras = n())

tickets_pivotado <- data.frame(
  pivot_wider(
    tickets_asociaciones,
    names_from = "descripcion",
    values_from = "N_compras"
  )
)

df_asociaciones <- tickets_pivotado %>% 
  select(-id_cliente_enc, -dia)
df_asociaciones[] <- lapply(df_asociaciones, function(x) {
  if(any(!is.na(x))) {
    factor(ifelse(!is.na(x), "t", NA), levels = "t")
  } else {
    x
  }
})

foreign::write.arff(df_asociaciones, "Datos/Resultados/tickets_asociaciones.arff")
# Con Weka no ha dejado hacerlo por memoria, asi que se hace en R


library(arules)
transacciones <- as(df_asociaciones, "transactions")

reglas <- apriori(transacciones, parameter = list(
  support = 0.001,  # Soporte mínimo 5%
  confidence = 0.7,
  minlen = 2,      # Reglas con al menos 2 items
  target = "rules"
))

inspect(head(reglas, 10))
inspect(reglas)

reglas_df <- as(reglas, "data.frame")
rules<- reglas_df$rules
rules
