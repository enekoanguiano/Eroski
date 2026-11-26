# Reto 4 - BDATA1 2024/25 – Dark Green Team

🇬🇧 English · [🇪🇸 Español](#versión-en-español)

This repository contains the complete development of Challenge 4 of the *Business Data Analytics 1* (BDATA1) course, academic year 2024/25 (Dark Green Team, "Equipo Verde Oscuro"). The project analyses Eroski customer data with the goal of building a personalised recommendation system and an interactive application using R and Shiny.

---

## 🧠 Project objectives

- Analyse the purchasing behaviour of Eroski customers.
- Develop a personalised product recommendation system.
- Implement an interactive web application with Shiny to visualise and explore the results.
- Document and present the findings in a clear and accessible way.

---

### 📂 Folder and file structure

```text
├── Datos/
│   ├── Originales/                    # Raw data provided by EROSKI
│   │   ├── maestroestr.RDS            # Product IDs with description
│   │   ├── objetivos.RDS              # Product/user IDs for the targets
│   │   └── tickets_enc.RDS            # Original tickets
│   ├── Transformados/                 # Clean and transformed data
│   │   ├── compras_por_cliente.RDS    # For clustering
│   │   ├── tickets.RDS                # Clean tickets (adds "id_")
│   │   ├── maestro.RDS                # Product master (adds "id_")
│   │   ├── maestro.csv                # CSV version for the API
│   │   └── matriz.csv                 # Recommendation matrix for the API
│   └── Resultados/                    # Analysis outputs
│       ├── centroides.rds             # Original cluster centroids
│       ├── compras_por_cliente_cluster.RDS   # Customers with their cluster
│       ├── dia_clust.rds              # Most frequent day per cluster
│       ├── prods_tot_clust.rds        # Most purchased products per cluster
│       ├── matriz_final.rds           # RealRatingMatrix for the recommenders
│       ├── matriz.rds                 # Final matrix in base R format
│       ├── eval_ratings.rds           # Recommender evaluation by rating
│       ├── eval_topN.rds              # Top-N recommender evaluation
│       └── preds_o{n}_cluster.RDS     # Predictions for each target
├── Graficos/                          # Colour palette (the charts were not uploaded to the repository)
├── Scripts/
│   ├── Tratamiento_datos.R           # Data cleaning and transformation
│   ├── Evaluacion_Recomendadores.R   # Evaluation of the recommendation models
│   ├── funciones.R                   # Definition of all the functions used
│   ├── API.R                         # API code with plumber
│   └── ShinyApp.R                    # Interactive Shiny app
├── www/                              # Images and static resources for Shiny
├── R_Reto4_Verde_Oscuro.Rproj        # RStudio project
```

---

## 📱 Shiny application

The application built with Shiny lets you:

- View a customer's purchase history.
- Get personalised recommendations in real time.
- Explore general statistics about purchasing behaviour.

To run the application:

1. Open the project `R_Reto4_Verde_Oscuro.Rproj` in RStudio.
2. Locate and open the script `ShinyApp.R` in `Scripts/`.
3. We recommend running it with the "Run App" button at the top right of the RStudio code editor.
4. If you prefer not to use the button, it can also be run manually.

⚠️ **NOTE:**  
The first run takes longer than usual, so please be patient. If the screen goes blank after you click something, close and reopen RStudio; that fixes it.

---

## API

#### Get the recommendation for a customer for any product (previously purchased or not)
```R
  GET /cualquier_producto
```

| Parameter    | Type     | Description               |
| :--------    | :------- | :-------------------------  |
| `id_cliente` | `string` | **Required**. Client ID|
| `n_recomendaciones` | `integer` | Number of recommendations desired for that client. Default 1|


#### Get the recommendation of a new product for the customer
```R
  GET /producto_nuevo
```

| Parameter    | Type     | Description                 |
| :--------    | :------- | :-------------------------  |
| `id_cliente` | `string` | **Required**. Client ID|
| `n_recomendaciones` | `integer` | Number of recommendations desired for that client. Default 1|

---

## Authors

This project was developed as a team (Dark Green Team) within the Business Data Analytics degree at Mondragon Unibertsitatea, 2024-2025:

- Eneko Anguiano
- Diego Palacios
- Ander Duñabeitia
- Gaizka San Miguel
- Maria Neagu
- Maren Basterrechea

## License

RETO 4 BDATA1 2024/25 by Equipo Verde Oscuro is licensed under [CC BY-NC-ND 4.0.](https://creativecommons.org/licenses/by-nc-nd/4.0/)

---
---

# Versión en español

[🇬🇧 English](#reto-4---bdata1-202425--dark-green-team) · 🇪🇸 Español

## Reto 4 - BDATA1 2024/25 – Equipo Verde Oscuro

Este repositorio contiene el desarrollo completo del Reto 4 del curso *Business Data Analytics 1* (BDATA1) correspondiente al año académico 2024/25. El proyecto se centra en el análisis de datos de clientes de Eroski, con el objetivo de construir un sistema de recomendación personalizado y una aplicación interactiva utilizando R y Shiny.

---

## 🧠 Objetivos del Proyecto

- Analizar el comportamiento de compra de los clientes de Eroski.
- Desarrollar un sistema de recomendación de productos personalizado.
- Implementar una aplicación web interactiva con Shiny para visualizar y explorar los resultados.
- Documentar y presentar los hallazgos de manera clara y accesible.

---

### 📂 Estructura de carpetas y ficheros

```text
├── Datos/
│   ├── Originales/                    # Datos crudos proporcionados por EROSKI
│   │   ├── maestroestr.RDS            # IDs de productos con descripción
│   │   ├── objetivos.RDS              # IDs de productos/usuarios para objetivos
│   │   └── tickets_enc.RDS            # Tickets originales
│   ├── Transformados/                 # Datos limpios y transformados
│   │   ├── compras_por_cliente.RDS    # Para clustering
│   │   ├── tickets.RDS                # Tickets limpios (añade “id_”)
│   │   ├── maestro.RDS                # Maestro de productos (añade “id_”)
│   │   ├── maestro.csv                # Versión CSV para la API
│   │   └── matriz.csv                 # Matriz de recomendación para API
│   └── Resultados/                    # Salidas de los análisis
│       ├── centroides.rds             # Centroides originales de clusters
│       ├── compras_por_cliente_cluster.RDS   # Clientes con su cluster
│       ├── dia_clust.rds              # Día más frecuente por cluster
│       ├── prods_tot_clust.rds        # Productos más comprados por cluster
│       ├── matriz_final.rds           # RealRatingMatrix para recomendadores
│       ├── matriz.rds                 # Matriz final en formato base R
│       ├── eval_ratings.rds           # Evaluación de recomendadores por rating
│       ├── eval_topN.rds              # Evaluación de recomendadores top-N
│       └── preds_o{n}_cluster.RDS     # Predicciones para cada objetivo
├── Graficos/                          # Paleta de colores (Los gráficos no se han subido al repositorio)
├── Scripts/
│   ├── Tratamiento_datos.R           # Limpieza y transformación de datos
│   ├── Evaluacion_Recomendadores.R   # Evaluación de modelos de recomendación
│   ├── funciones.R                   # Definición de todas las funciones usadas
│   ├── API.R                         # Código de la API con plumber
│   └── ShinyApp.R                    # App interactiva en Shiny
├── www/                              # Imágenes y recursos estáticos para Shiny
├── R_Reto4_Verde_Oscuro.Rproj        # Proyecto de RStudio
```

---

## 📱 Aplicación Shiny

La aplicación desarrollada con Shiny permite:

- Visualizar el historial de compras de un cliente.
- Obtener recomendaciones personalizadas en tiempo real.
- Explorar estadísticas generales del comportamiento de compra.

Para ejecutar la aplicación:

1. Abrir el proyecto `R_Reto4_Verde_Oscuro.Rproj` en RStudio.
2. Localizar y abrir el script "ShinyApp.R" ubicado en `Scripts/`.
3. Se recomienda ejecutarlo dandole al botón "RunApp" ubicado en la parte superior derecha del editor de código en RStudio.
4. Si no se quiere ejecutar como se indica en el paso previo, también se puede ejecutar a mano.

⚠️ **AVISO:**  
La primera vez que se ejecuta tarda más de lo habitual. Se ruega paciencia. Si al ejecutarla y darle a algo se quedase en blanco cerra y abrir RStudio; haciendo eso se arregla.

---

## API

#### Obtener la recomendación para el cliente de cualquier producto (comprado previamente o no)
```R
  GET /cualquier_producto
```

| Parameter    | Type     | Description               |
| :--------    | :------- | :-------------------------  |
| `id_cliente` | `string` | **Required**. Client ID|
| `n_recomendaciones` | `integer` | Number of recommendations desired for that client. Default 1|


#### Obtener la recomendación de un producto nuevo para el cliente
```R
  GET /producto_nuevo
```

| Parameter    | Type     | Description                 |
| :--------    | :------- | :-------------------------  |
| `id_cliente` | `string` | **Required**. Client ID|
| `n_recomendaciones` | `integer` | Number of recommendations desired for that client. Default 1|

---

## Autores

Este proyecto se desarrolló en equipo (Equipo Verde Oscuro) dentro del Grado en Business Data Analytics de Mondragon Unibertsitatea, curso 2024-2025:

- Eneko Anguiano
- Diego Palacios
- Ander Duñabeitia
- Gaizka San Miguel
- Maria Neagu
- Maren Basterrechea

## License

RETO 4 BDATA1 2024/24 2025 by Equipo Verde Oscuro is licensed under [CC BY-NC-ND 4.0.](https://creativecommons.org/licenses/by-nc-nd/4.0/)
