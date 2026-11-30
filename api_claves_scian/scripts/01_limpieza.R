### Script de limpieza de información
### Tomo las categorías económicas y los porcentajes de los RFCs
## Output: csv con RFC y categorías


library(readr)
library(jsonlite)
library(stringr)
library(purrr)


# rfc <- rfc %>% select(Rfc,`Actividad Economica`)
# 
# colnames(rfc)[2]<-"econ"
# 
# 
# # Función para limpiar y extraer múltiples name-percentage por fila
# extraer_campos <- function(rfc, econ) {
#   # Paso 1: limpiar comillas dobles
#   limpio <- gsub('\"\"', '"', econ)
#   
#   # Paso 2: corregir campos tipo name"": → "name":
#   limpio <- gsub('([a-zA-Z0-9_]+)\"\\s*:', '"\\1":', limpio)
#   
#   # Paso 3: extraer todos los pares name-percentage si hay múltiples
#   name_list <- str_match_all(limpio, '"name":"(.*?)"')[[1]][,2]
#   perc_list <- str_match_all(limpio, '"percentage":([0-9]+)')[[1]][,2]
#   
#   if (length(name_list) == 0 || length(perc_list) == 0) return(NULL)
#   
#   # Construir data.frame
#   tibble(
#     Rfc = rfc,
#     name = name_list,
#     percentage = as.numeric(perc_list)
#   )
# }
# 
# # Aplicar a todo el data.frame
# resultado <- purrr::map2_dfr(rfc$Rfc, rfc$econ, extraer_campos)


