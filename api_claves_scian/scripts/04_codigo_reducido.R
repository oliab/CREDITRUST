## Proceso 2: Obtener Codigo Reducido y Titulo Codigo Reducido
## 1. Revisa contra catalogo final_datos_corregida.xlsx
## 2. Si no hay match, usa OpenAI Responses API con Vector Store (file_search)
## 3. Actualiza el catalogo con nuevas clasificaciones

library(dplyr)
library(readr)
library(readxl)
library(openxlsx)
library(httr2)
library(jsonlite)
library(stringr)
library(purrr)

# =============================================================================
# CATALOGO CANONICO DE SUBSECTORES (unica fuente de verdad codigo -> nombre)
# =============================================================================
# PORTADO 2026-09-02 desde 04_codigo_reducido.R.ARREGLADO_20260805 (solo la capa
# de validacion; el resto del revert del 5-ago se respeta). Sin esto, lo que
# devolvia la IA se usaba y se PERSISTIA sin validar: la IA contesta codigos
# NAICS de EE.UU. (423/441/511...) que no existen en el SCIAN mexicano, y
# quedaban cacheados para siempre en el catalogo.
subsectores_ref <- read_excel(
  "catalogos/scian_2023_categorias_y_productos.xlsx",
  sheet = "SUBSECTOR", skip = 1
) %>%
  filter(!is.na(`Código`)) %>%
  transmute(
    codigoSubsectorSCIAN = as.character(`Código`),
    nameSubsectorSCIAN   = str_remove(`Título`, "T\\s*$")
  )

# Centinelas: fuera del SCIAN pero validos para esta API. Nada sale en null.
#   999 -> ingreso por sueldo o pension, sin actividad economica clasificable
#   000 -> si habia actividad, pero ninguna fuente la mapeo a un subsector
#   980 -> la empresa no trae actividades economicas
# 000 y 980 NO son lo mismo para el consumidor: uno es falla de clasificacion,
# el otro es ausencia de insumo.
subsectores_ref <- bind_rows(
  subsectores_ref,
  tibble(
    codigoSubsectorSCIAN = c("999", "000", "980"),
    nameSubsectorSCIAN   = c("Persona física", "Sin clasificar",
                             "Sin actividades económicas")
  )
)

etiqueta_de <- function(cod) {
  subsectores_ref$nameSubsectorSCIAN[
    match(as.character(cod), subsectores_ref$codigoSubsectorSCIAN)]
}

es_subsector_valido <- function(cod) {
  as.character(cod) %in% subsectores_ref$codigoSubsectorSCIAN
}

# Normalizacion para comparar nombres de actividad sin que acentos, mayusculas
# o espacios de mas generen casi-duplicados en el catalogo.
normalizar_fuerte <- function(x) {
  y <- tolower(trimws(as.character(x)))
  y <- gsub("\\s+", " ", y)
  z <- iconv(y, to = "ASCII//TRANSLIT")
  y <- ifelse(is.na(z), y, z)
  trimws(gsub("[^a-z0-9 ]", "", y))
}

# =============================================================================
# PASO 1: Match contra catalogo precalculado
# =============================================================================
# rfc viene del ambiente global (definido en plumber.R)

catalogo <- read_excel("catalogos/final_datos_corregida.xlsx")
catalogo <- catalogo %>%
  mutate(name_limp = trimws(tolower(`Actividad del SAT`))) %>%
  # FIX bug B: el catalogo tiene filas duplicadas por Actividad del SAT
  # (verificado: 57 actividades con 2-4 duplicados, ej. "Alquiler de otros
  # inmuebles"). El left_join de abajo multiplicaba el percentage por cada
  # duplicado (55% -> 110%). Nos quedamos con la primera fila por actividad
  # para que cada actividad aporte su percentage a UN solo subsector.
  distinct(name_limp, .keep_all = TRUE)

rfc_proc2 <- rfc %>%
  mutate(name_limp = trimws(tolower(name)))

# Join contra catalogo
rfc_con_catalogo <- rfc_proc2 %>%
  left_join(
    catalogo %>% select(name_limp, `Codigo Reducido`, `Titulo Codigo Reducido`),
    by = "name_limp"
  )

# Separar matched vs unmatched
proc2_matched <- rfc_con_catalogo %>%
  filter(!is.na(`Codigo Reducido`)) %>%
  mutate(
    codigoSubsectorSCIAN = as.character(as.integer(`Codigo Reducido`)),
    # El catalogo tambien se valida: trae filas historicas con codigo invalido
    # y con titulo NA. El titulo canonico sale de la hoja SUBSECTOR, no del
    # catalogo, para no arrastrar los NA cacheados.
    # as.character() envuelve cada ifelse porque con 0 filas ifelse() devuelve
    # logical(0), y bind_rows revienta al combinar <logical> con <character>.
    codigoSubsectorSCIAN = as.character(
      ifelse(es_subsector_valido(codigoSubsectorSCIAN),
             codigoSubsectorSCIAN, "000")),
    nameSubsectorSCIAN = as.character(etiqueta_de(codigoSubsectorSCIAN))
  ) %>%
  select(Rfc, companyId, name, percentage, startDate,
         codigoSubsectorSCIAN, nameSubsectorSCIAN)

proc2_unmatched <- rfc_con_catalogo %>%
  filter(is.na(`Codigo Reducido`)) %>%
  select(Rfc, companyId, name, percentage, startDate)

# =============================================================================
# PASO 1.5: Centinela 980 e ingreso laboral 999, antes de gastar una llamada IA
# =============================================================================
vacio_proc2 <- function() {
  tibble(Rfc = character(), companyId = integer(), name = character(),
         percentage = numeric(), startDate = character(),
         codigoSubsectorSCIAN = character(), nameSubsectorSCIAN = character())
}

marcar <- function(df, cod) {
  if (nrow(df) == 0) return(vacio_proc2())
  df %>%
    mutate(codigoSubsectorSCIAN = as.character(cod),
           nameSubsectorSCIAN   = as.character(etiqueta_de(cod))) %>%
    select(Rfc, companyId, name, percentage, startDate,
           codigoSubsectorSCIAN, nameSubsectorSCIAN)
}

# 980: la empresa no traia EconomicActivities, asi que `name` es NA. Mandarlo a
# la IA era pagar una llamada para clasificar la cadena "NA".
sin_actividad <- is.na(proc2_unmatched$name)
proc2_sinactividad <- marcar(proc2_unmatched[sin_actividad, , drop = FALSE], "980")
proc2_unmatched <- proc2_unmatched[!sin_actividad, , drop = FALSE]

# 999: ingreso por sueldo o pension. Se detecta por PATRON y no por string
# exacto, porque el SAT usa muchas variantes ("Sueldos y salarios", "Ingresos
# por salarios", "Pension") que si no caian en "Sin clasificar".
# Va DESPUES del catalogo a proposito: asi "Agencias de empleo temporal"
# resuelve antes como negocio real (561) y esta regla no se lo traga.
# OJO: 999 no significa "el contribuyente es persona fisica" — una persona
# fisica con actividad empresarial sale con su sector real.
PATRONES_LABORALES <- paste(
  "^asalariad",
  "^jubilad",
  "^pensionad",
  "^pension$",
  "^salarios?$",
  "^sueldos?( y salarios?)?$",
  "^ingresos? por (sueldos?|salarios?|jubilacion|pension)",
  "^trabajo como empleado",
  sep = "|"
)

es_laboral <- grepl(PATRONES_LABORALES, normalizar_fuerte(proc2_unmatched$name))
proc2_laboral <- marcar(proc2_unmatched[es_laboral, , drop = FALSE], "999")
proc2_unmatched <- proc2_unmatched[!es_laboral, , drop = FALSE]

print(paste("Proceso 2 - Match directo catalogo:", nrow(proc2_matched)))
print(paste("Proceso 2 - Sin actividades (980):", nrow(proc2_sinactividad)))
print(paste("Proceso 2 - Ingreso laboral (999):", nrow(proc2_laboral)))
print(paste("Proceso 2 - Sin match (iran a Responses API):", nrow(proc2_unmatched)))

# =============================================================================
# PASO 2: Clasificar con OpenAI Assistants API (solo los sin match)
# =============================================================================

if (nrow(proc2_unmatched) > 0) {

  # Configuracion de OpenAI (Responses API)
  # MIGRACION 2026-09-02: OpenAI retiro la Assistants API. Tanto
  # /v1/assistants/<id> como la coleccion /v1/assistants responden 404 con
  # cuerpo vacio, con cualquier llave (la llave y el vector store siguen
  # vivos: /v1/models y /v1/vector_stores dan 200). Ese 404 tumbaba la
  # peticion COMPLETA cada vez que una actividad no estaba en el catalogo.
  # Se migro a /v1/responses, que lee el MISMO vector store con la tool
  # file_search — no hubo que recrear ni recargar nada. De paso desaparece el
  # ciclo thread -> message -> run -> poll: ahora es una sola llamada sincrona.
  api_key <- Sys.getenv("OPENAI_API_KEY")
  if (api_key == "") {
    ruta_key <- ".openai_key"
    if (file.exists(ruta_key)) {
      api_key <- trimws(readLines(ruta_key, warn = FALSE)[1])
    }
  }
  if (is.na(api_key) || api_key == "") {
    stop("No hay llave de OpenAI: define OPENAI_API_KEY o crea .openai_key")
  }

  VS_ID <- "vs_6973cdb8f3388191a25e000a7d7d9035"
  MODELO <- "gpt-4.1-nano"
  base_url <- "https://api.openai.com/v1"

  # Las instrucciones del sistema vivian en la config del assistant en OpenAI,
  # invisibles desde el codigo (y se perdieron con el). Ahora viajan aqui,
  # donde si se pueden leer y versionar.
  INSTRUCCIONES <- paste0(
    "Eres un clasificador de actividades economicas al catalogo SCIAN mexicano. ",
    "Consulta el catalogo adjunto con file_search antes de responder. ",
    "Responde unicamente con JSON valido, sin markdown."
  )

  clasificar_responses <- function(user_content) {
    payload <- list(
      model = MODELO,
      temperature = 0.15,
      instructions = INSTRUCCIONES,
      input = user_content,
      tools = list(list(
        type = "file_search",
        vector_store_ids = list(VS_ID)
      )),
      # Garantiza JSON puro; el parser de abajo conserva de todos modos el
      # limpiado de fences por si acaso.
      text = list(format = list(type = "json_object"))
    )

    resp <- request(paste0(base_url, "/responses")) |>
      req_headers(
        Authorization = paste("Bearer", api_key),
        "Content-Type" = "application/json"
      ) |>
      req_method("POST") |>
      req_body_json(payload) |>
      req_timeout(300) |>
      req_perform()

    body <- resp_body_json(resp)

    if (!is.null(body$status) && body$status != "completed") {
      stop(paste0("Responses API status=", body$status,
                  " error=", toJSON(body$error, auto_unbox = TRUE)))
    }

    # output trae el file_search_call y el message; solo interesa el texto
    # del message (content de tipo output_text).
    text_vals <- c()
    for (o in body$output) {
      if (!is.null(o$type) && o$type == "message") {
        for (p in o$content) {
          v <- p$text
          if (!is.null(v) && is.character(v)) text_vals <- c(text_vals, v)
        }
      }
    }
    paste(text_vals, collapse = "\n\n")
  }

  # Construir prompt
  lines <- paste0(
    seq_len(nrow(proc2_unmatched)),
    ") RFC: ", proc2_unmatched$Rfc,
    " | Actividad: ", proc2_unmatched$name
  )

  user_content <- paste0(
    "Clasifica las siguientes actividades economicas contra el catalogo de sectores SCIAN. ",
    "Devuelve SOLO JSON (sin markdown, sin bloques de codigo). ",
    "Formato esperado: ",
    "{\"results\":[{\"rfc\":\"...\",\"actividad\":\"...\",\"codigo\":\"...\",\"titulo\":\"...\",",
    "\"descripcion\":\"...\",\"confidence\":0.0}]}. ",
    "IMPORTANTE: Devuelve el RFC exactamente como te lo proporciono. ",
    "Lista de actividades:\n",
    paste(lines, collapse = "\n")
  )

  # Ejecutar Responses API
  print("Proceso 2 - Enviando a Responses API (file_search)...")
  # Si la llamada falla (red, rate limit, cambio de API), degrada a centinela
  # en vez de tumbar la peticion entera: sin este tryCatch los centinelas de
  # abajo nunca se alcanzan y el caller recibe {"error":...}.
  result_text <- tryCatch(
    clasificar_responses(user_content),
    error = function(e) {
      print(paste("Proceso 2 - Fallo la llamada a la IA:", e$message))
      ""
    }
  )

  # Parsear resultado
  proc2_ia <- tryCatch({
    json_limpio <- result_text %>%
      gsub("^```json\\s*", "", .) %>%
      gsub("```\\s*$", "", .) %>%
      trimws()

    resultado_parsed <- fromJSON(json_limpio)

    if (!is.null(resultado_parsed$results)) {
      df_ia <- as.data.frame(resultado_parsed$results)

      # VALIDACION de lo que devuelve la IA. Antes se tomaba tal cual: un
      # codigo NAICS (423/441/511...) o un "N/A" pasaban derecho a la respuesta
      # y al catalogo. Ahora todo codigo se contrasta contra la hoja SUBSECTOR
      # y lo que no exista cae al centinela 000, sin persistirse.
      df_ia <- df_ia %>%
        mutate(
          codigo_str = as.character(codigo),
          codigoSubsectorSCIAN = substr(codigo_str, 1, 3),
          valido_ia = es_subsector_valido(codigoSubsectorSCIAN),
          codigoSubsectorSCIAN = as.character(
            ifelse(valido_ia, codigoSubsectorSCIAN, "000")),
          nameSubsectorSCIAN = as.character(etiqueta_de(codigoSubsectorSCIAN))
        )

      if (any(!df_ia$valido_ia)) {
        print(paste("Proceso 2 - Codigos invalidos descartados de la IA:",
                    paste(unique(df_ia$codigo_str[!df_ia$valido_ia]),
                          collapse = ", ")))
      }

      # Unir con datos originales para tener Rfc, companyId, etc.
      if ("rfc" %in% names(df_ia)) {
        df_ia <- df_ia %>%
          rename(Rfc = rfc) %>%
          left_join(
            proc2_unmatched %>% select(Rfc, companyId, name, percentage, startDate),
            by = c("Rfc", "actividad" = "name")
          ) %>%
          # Si no matcheo por actividad, intentar solo por Rfc
          mutate(
            name = actividad,
            percentage = ifelse(is.na(percentage),
              proc2_unmatched$percentage[match(Rfc, proc2_unmatched$Rfc)],
              percentage)
          )
      }

      df_ia %>%
        select(Rfc, companyId, name, percentage, startDate,
               codigoSubsectorSCIAN, nameSubsectorSCIAN, codigo_str, valido_ia)
    } else {
      NULL
    }
  }, error = function(e) {
    print(paste("Proceso 2 - Error parseando respuesta IA:", e$message))
    NULL
  })

  # ==========================================================================
  # PASO 3: Actualizar catalogo con nuevas clasificaciones
  # ==========================================================================
  if (!is.null(proc2_ia) && nrow(proc2_ia) > 0) {

    # Solo se persiste lo que paso la validacion. El titulo y la descripcion
    # salen del catalogo SCIAN, no de la IA: asi no se vuelven a cachear los
    # titulos NA que ya habia. Un codigo valido pero equivocado todavia puede
    # colarse (la validacion es de forma, no de acierto) — sigue abierta la
    # decision de meter una cola de revision o gatear por confidence.
    nuevas_entradas <- proc2_ia %>%
      filter(valido_ia, !is.na(name)) %>%
      transmute(
        `Actividad del SAT` = name,
        `Codigo SCIAN de Actividad` = suppressWarnings(as.numeric(codigo_str)),
        `Descripcion de Codigo SCIAN` = nameSubsectorSCIAN,
        `Codigo Reducido` = suppressWarnings(as.numeric(codigoSubsectorSCIAN)),
        `Titulo Codigo Reducido` = nameSubsectorSCIAN
      ) %>%
      filter(!is.na(`Codigo Reducido`), !is.na(`Titulo Codigo Reducido`)) %>%
      distinct(`Actividad del SAT`, .keep_all = TRUE)

    # Comparacion normalizada: evita casi-duplicados que solo difieren en
    # acentos, mayusculas o espacios de mas.
    nuevas_entradas <- nuevas_entradas %>%
      filter(!(normalizar_fuerte(`Actividad del SAT`) %in%
                 normalizar_fuerte(catalogo$`Actividad del SAT`)))

    if (nrow(nuevas_entradas) > 0) {
      catalogo_actual <- read_excel("catalogos/final_datos_corregida.xlsx")
      catalogo_actualizado <- bind_rows(catalogo_actual, nuevas_entradas)
      write.xlsx(catalogo_actualizado, "catalogos/final_datos_corregida.xlsx", overwrite = TRUE)
      print(paste("Catalogo actualizado con", nrow(nuevas_entradas), "nuevas actividades"))
    }

    # Preparar resultado de IA para combinar
    proc2_ia_final <- proc2_ia %>%
      select(Rfc, companyId, name, percentage, startDate,
             codigoSubsectorSCIAN, nameSubsectorSCIAN)
  } else {
    proc2_ia_final <- tibble(
      Rfc = character(), companyId = integer(), name = character(),
      percentage = numeric(), startDate = character(),
      codigoSubsectorSCIAN = character(), nameSubsectorSCIAN = character()
    )
  }

} else {
  proc2_ia_final <- tibble(
    Rfc = character(), companyId = integer(), name = character(),
    percentage = numeric(), startDate = character(),
    codigoSubsectorSCIAN = character(), nameSubsectorSCIAN = character()
  )
}

# =============================================================================
# PASO 4: Combinar catalogo + IA y agrupar por RFC + codigoSubsectorSCIAN
# =============================================================================

# La lista autoritativa de actividades es proc2_unmatched (lo que mando el
# caller), no lo que conteste la IA: se le PEGA la respuesta por nombre
# normalizado. Asi la IA no puede duplicar filas — devolvia la actividad con
# otra redaccion, no cruzaba con el nombre original y la misma actividad se
# contaba dos veces (100% + 100% = 200%) — ni inventar actividades que nadie
# mando. Lo que no traiga respuesta valida cae al centinela 000: antes esas
# filas DESAPARECIAN y la suma de percentage dejaba de dar 100 en silencio.
ia_por_nombre <- proc2_ia_final %>%
  mutate(k = normalizar_fuerte(name)) %>%
  distinct(k, .keep_all = TRUE) %>%
  select(k, cod_ia = codigoSubsectorSCIAN)

proc2_resueltos <- proc2_unmatched %>%
  mutate(k = normalizar_fuerte(name)) %>%
  left_join(ia_por_nombre, by = "k") %>%
  mutate(
    codigoSubsectorSCIAN = as.character(ifelse(is.na(cod_ia), "000", cod_ia)),
    nameSubsectorSCIAN   = as.character(etiqueta_de(codigoSubsectorSCIAN))
  ) %>%
  select(Rfc, companyId, name, percentage, startDate,
         codigoSubsectorSCIAN, nameSubsectorSCIAN)

n_centinela <- sum(proc2_resueltos$codigoSubsectorSCIAN == "000")
if (n_centinela > 0) {
  print(paste("Proceso 2 - Sin clasificar (000):", n_centinela))
}

proc2_todos <- bind_rows(proc2_matched, proc2_sinactividad, proc2_laboral,
                         proc2_resueltos)

# Limpiar la "T" al final de los titulos que viene del catalogo SCIAN
proc2_todos <- proc2_todos %>%
  mutate(
    nameSubsectorSCIAN = str_remove(nameSubsectorSCIAN, "T\\s*$"),
    # `%in%` y no `==`: con name NA (el caso 980) el `==` devolvia NA y
    # borraba el nombre del subsector.
    nameSubsectorSCIAN = as.character(
      ifelse(name %in% "Asalariado", "Persona física", nameSubsectorSCIAN)),
    codigoSubsectorSCIAN = as.character(
      ifelse(name %in% "Asalariado", "999", codigoSubsectorSCIAN))
  )

resultado_codigo_reducido <- proc2_todos %>%
  group_by(Rfc, codigoSubsectorSCIAN, nameSubsectorSCIAN) %>%
  summarise(percentage = sum(percentage, na.rm = TRUE), .groups = "drop")

# Recuperar companyId y startDate
resultado_codigo_reducido <- proc2_todos %>%
  select(Rfc, companyId, startDate) %>%
  group_by(Rfc) %>%
  slice(1) %>%
  ungroup() %>%
  left_join(resultado_codigo_reducido, by = "Rfc")

print(paste("Proceso 2 completado. Total registros:", nrow(resultado_codigo_reducido)))
