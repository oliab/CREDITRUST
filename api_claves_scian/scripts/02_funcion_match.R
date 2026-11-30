## Proceso para hacer el match
## API KEY (removida)

library(readr)
library(dplyr)
library(httr)
library(jsonlite)
library(readxl)
library(stringr)


# Leer archivos

A <- read_csv("resultado_1.csv")
B  <- read_excel("catalogos/scian_2023_categorias_y_productos.xlsx",
                  sheet = "CLASE", skip = 1)

B <- B %>% filter(!is.na(Código))

# Definir columnas a usar
col_a <- A$name
col_b <- B$Título

# La llave NO va en el codigo. Se lee del entorno.
#
# OJO (ver README, "Deuda conocida" #1): el resultado de este Proceso 1 se
# descarta en plumber.R — la respuesta se arma completa desde el Proceso 2.
# La variable se llama OPENAI_API_KEY_MATCH y NO OPENAI_API_KEY a proposito:
# asi, mientras no se defina explicitamente, este proceso sigue cayendo a su
# rama de error (como lleva haciendo con la llave invalida que estaba aqui
# escrita) y no se gasta una llamada de gpt-4o-mini por actividad para tirar
# el resultado a la basura. Definirla solo si se decide revivir el Proceso 1.
openai_key <- Sys.getenv("OPENAI_API_KEY_MATCH", "")

#A <- A %>% filter(name!="Asalariado")

preguntar_openai <- function(texto_a, opciones_b_completas) {
  #Sys.sleep(1)
  # Paso 0: detectar match exacto (ignorando mayúsculas y espacios)
  match_exacto <- opciones_b_completas[
    trimws(tolower(opciones_b_completas)) == trimws(tolower(texto_a))
  ]

  if (length(match_exacto) > 0) {
    return(list(match = match_exacto[1], metodo = "exacto"))
  }

  # Paso 1: calcular distancias con adist y filtrar top 10
  distancias <- adist(texto_a, opciones_b_completas)
  top_idx <- order(distancias)[1:20]
  opciones_b <- opciones_b_completas[top_idx]

  # Paso 2: construir prompt
  prompt <- paste0(
    "Dado el nombre de empresa: \"", texto_a, "\"\n",
    "Selecciona la mejor coincidencia entre estas 20 opciones:\n",
    paste0(seq_along(opciones_b), ". ", opciones_b, collapse = "\n"),
    "\n\nResponde solo con el número."
  )

  # Paso 3: llamada al API
  res <- tryCatch({
    POST(
      url = "https://api.openai.com/v1/chat/completions",
      add_headers(Authorization = paste("Bearer", openai_key)),
      content_type_json(),
      body = toJSON(list(
        model = "gpt-4o-mini",
        messages = list(
          list(role = "system", content = "Eres un modelo que compara nombres de empresas."),
          list(role = "user", content = prompt)
        ),
        temperature = 0
      ), auto_unbox = TRUE)
    )
  }, error = function(e) return(NULL))

  if (is.null(res)) return(list(match = NA, metodo = "error"))

  respuesta <- tryCatch({
    content(res, as = "parsed")$choices[[1]]$message$content
  }, error = function(e) return(""))

  indice <- suppressWarnings(as.integer(str_extract(respuesta, "[0-9]+")))

  # length(indice)==1 primero: una respuesta vacia/NULL de OpenAI (ej. modelo
  # deprecado, error HTTP sin "choices") produce un vector de longitud cero en
  # vez de NA, y eso tronaba el if ("missing value where TRUE/FALSE needed").
  if (length(indice) == 1 && !is.na(indice) && indice >= 1 && indice <= length(opciones_b)) {
    return(list(match = opciones_b[indice], metodo = "openai"))
  } else {
    return(list(match = NA, metodo = "error"))
  }
}





# Aplicar a las primeras N filas (por costo y tiempo)

resultados <- A %>%
  rowwise() %>%
  mutate(
    resultado = list(preguntar_openai(name, B$Título)),
    razon_social_match = resultado$match,
    metodo_match = resultado$metodo
  ) %>%
  ungroup()

resultados <- resultados %>% select(-resultado)
write.csv(resultados, "resultados_match.csv", row.names = FALSE)
