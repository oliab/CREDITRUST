# app.R - lanza el tablero de catalogo en el puerto 8050
library(plumber)
setwd("/home/ubuntu/Credito_sectores/tablero")
pr("api.R") |>
  pr_run(host = "0.0.0.0", port = 8050)
