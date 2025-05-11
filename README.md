
# RETO 4 BDATA1 2024/24 - EQUIPO VERDE OSCURO

This repository contains the code and data used for the development of challenge 4 of the first course in *Businnes Data Anallytics* 24/25. It provides the answers to the problems proposed by *Eroski*.


## API Reference

#### Get the recommendation of any product (purchased or not)
```http
  GET /cualquier_producto
```

| Parameter    | Type     | Description               |
| :--------    | :------- | :-------------------------  |
| `id_cliente` | `string` | **Required**. Client ID|
| `n_recomendaciones` | `integer` | Number of recommendations desired for that client. Default 1|


#### Obtain a recommendation for a product not already purchased
```http
  GET /producto_nuevo
```

| Parameter    | Type     | Description                 |
| :--------    | :------- | :-------------------------  |
| `id_cliente` | `string` | **Required**. Client ID|
| `n_recomendaciones` | `integer` | Number of recommendations desired for that client. Default 1|


## License

RETO 4 BDATA1 2024/24 2025 by Equipo Verde Oscuro is licensed under [CC BY-NC-ND 4.0.](https://creativecommons.org/licenses/by-nc-nd/4.0/)