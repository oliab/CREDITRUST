# plumber.R

#* @apiTitle Clasificación de Actividades Económicas
#* @apiDescription API que recibe un JSON con actividades económicas y devuelve resultados con dos procesos de clasificacion.

library(plumber)
library(dplyr)
library(readr)
library(readxl)
library(jsonlite)
library(stringr)
library(purrr)


#* Procesar actividades económicas
#* @post /procesar_actividades
#* @serializer unboxedJSON
#* @param req Request HTTP con JSON en el body
function(req) {
  tryCatch({

    datos_raw <- jsonlite::fromJSON(req$postBody, simplifyVector = FALSE)

    # Guardar el JSON recibido en archivo
    jsonlite::write_json(
      datos_raw,
      path = "datos_entrada.json",
      pretty = TRUE,
      auto_unbox = TRUE
    )

    datos_raw <- jsonlite::fromJSON("datos_entrada.json", simplifyVector = FALSE)

    # =========================================================================
    # PARSEAR JSON DE ENTRADA (igual que antes)
    # =========================================================================
    # Helper: lectura case-insensitive de claves del JSON
    pick <- function(obj, ...) {
      keys <- c(...)
      for (k in keys) {
        if (!is.null(obj[[k]])) return(obj[[k]])
      }
      NULL
    }

    # Reduce a escalar cualquier cosa que devuelva pick(). Los documentos de
    # Mongo omiten campos en vez de mandarlos en null (p.ej. CompanyName), y eso
    # reventaba el parser: un NULL en data.frame() daba "arguments imply
    # differing number of rows" y en ifelse() daba "replacement has length zero",
    # antes de clasificar nada.
    escalar <- function(x, vacio = NA_character_) {
      if (is.null(x) || length(x) == 0 || is.list(x)) return(vacio)
      x[[1]]
    }

    # El formato canonico es un arreglo de EMPRESAS
    # ([{Rfc, CompanyId, EconomicActivities:[...]}]), pero hay callers que mandan
    # el arreglo de ACTIVIDADES pelon, sin envoltorio. Se acepta y se trata como
    # una sola empresa sin Rfc conocido: la clasificacion no necesita el Rfc, y
    # rechazar la llamada dejaba al caller sin servicio. El Rfc sale null en la
    # respuesta, porque quien sabe a que RFC corresponde es el caller.
    if (length(datos_raw) > 0) {
      parece_actividad <- vapply(datos_raw, function(e) {
        is.list(e) &&
          is.null(pick(e, "Rfc", "rfc", "RFC")) &&
          is.null(pick(e, "EconomicActivities", "economicActivities")) &&
          !is.null(pick(e, "Name", "name"))
      }, logical(1))

      if (all(parece_actividad)) {
        print("Aviso: payload sin envoltorio de empresa; se asume UNA sola empresa sin Rfc.")

        # Sin Rfc no hay forma de separar empresas: si el arreglo pelon trae las
        # actividades de MAS DE UNA, se mezclan en un solo resultado y los
        # percentage se suman (dos empresas al 100% -> 200%). Es corrupcion
        # silenciosa, asi que al menos se deja rastro en el log.
        pcts <- vapply(datos_raw, function(a) {
          p <- pick(a, "Percentage", "percentage")
          if (is.null(p) || length(p) == 0) 0 else suppressWarnings(as.numeric(p[[1]]))
        }, numeric(1))
        ords <- vapply(datos_raw, function(a) {
          o <- pick(a, "Order", "order")
          if (is.null(o) || length(o) == 0) NA_integer_ else suppressWarnings(as.integer(o[[1]]))
        }, integer(1))

        total <- sum(pcts, na.rm = TRUE)
        if (total > 100.5) {
          print(paste0("ALERTA: los percentage suman ", round(total, 2),
                       " (>100). Probablemente el payload trae MAS DE UNA empresa y",
                       " se van a mezclar en un solo resultado. Manda el Rfc por empresa."))
        }
        if (any(duplicated(ords[!is.na(ords)]))) {
          print(paste0("ALERTA: hay Order duplicados (",
                       paste(ords, collapse = ","),
                       "); posible mezcla de mas de una empresa."))
        }

        datos_raw <- list(list(EconomicActivities = datos_raw))
      }
    }

    lista_filas <- list()
    i_fila <- 1

    for (empresa in datos_raw) {
      rfc_val <- escalar(pick(empresa, "Rfc", "rfc", "RFC"))
      id_val <- escalar(pick(empresa, "CompanyId", "companyId", "companyID"),
                        NA_integer_)
      name_val <- escalar(pick(empresa, "CompanyName", "companyName"))
      actividades <- pick(empresa, "EconomicActivities", "economicActivities")

      if (length(actividades) == 0) {
        lista_filas[[i_fila]] <- data.frame(
          Rfc = rfc_val,
          companyId = id_val,
          companyName = name_val,
          name = NA_character_,
          order = NA_integer_,
          startDate = NA_character_,
          endDate = NA_character_,
          percentage = NA_real_,
          stringsAsFactors = FALSE
        )
        i_fila <- i_fila + 1
      } else {
        for (actividad in actividades) {
          act_name <- pick(actividad, "Name", "name")
          act_order <- pick(actividad, "Order", "order")
          act_start <- pick(actividad, "StartDate", "startDate")
          act_pct <- pick(actividad, "Percentage", "percentage")
          lista_filas[[i_fila]] <- data.frame(
            Rfc = rfc_val,
            companyId = id_val,
            companyName = name_val,
            name = if (!is.null(act_name)) as.character(act_name) else NA_character_,
            order = if (!is.null(act_order)) as.integer(act_order) else NA_integer_,
            startDate = if (!is.null(act_start)) as.character(act_start) else NA_character_,
            endDate = NA_character_,
            percentage = if (!is.null(act_pct)) as.numeric(act_pct) else NA_real_,
            stringsAsFactors = FALSE
          )
          i_fila <- i_fila + 1
        }
      }
    }

    rfc <<- do.call(rbind, lista_filas)

    print(rfc)
    print("Inicia proceso ...")

    # =========================================================================
    # PROCESO 1: Original (fuzzy + GPT-3.5 → Categoria sector 2 digitos)
    # =========================================================================
    print("=== PROCESO 1: Clasificacion por Categoria (original) ===")
    write.csv(rfc, "resultado_1.csv", row.names = FALSE)
    source("scripts/02_funcion_match.R")
    source("scripts/03_merge_catalogos.R")
    # resultado_final contiene el JSON del proceso original

    # Parsear el JSON del proceso 1 para poder combinarlo
    proceso1 <- fromJSON(resultado_final)

    # =========================================================================
    # PROCESO 2: Codigo Reducido (catalogo + Assistants API con Vector Store)
    # =========================================================================
    print("=== PROCESO 2: Codigo Reducido (catalogo + Responses API) ===")
    source("scripts/04_codigo_reducido.R")
    # resultado_codigo_reducido contiene el dataframe del proceso 2

    # =========================================================================
    # CONSTRUIR RESPUESTA ANIDADA (sector -> subsectores) A PARTIR DE PROCESO 2
    # =========================================================================
    # NOTA DE DISEÑO: el Proceso 1 (02/03) se sigue ejecutando arriba (no se
    # borra, para no ampliar el radio de impacto del cambio), pero su
    # `scianSector` plano YA NO se usa para armar la respuesta. La respuesta
    # final se construye completa a partir de `resultado_codigo_reducido`
    # (Proceso 2, ya deduplicado en 04_codigo_reducido.R), derivando el sector
    # (2 digitos) desde el codigo de subsector (3 digitos) y reutilizando la
    # tabla `grupos` (creada en scripts/03_merge_catalogos.R, ya en el
    # ambiente global) para el nombre de sector. Esto arregla:
    #  (A) la falta de anidamiento sector/subsector,
    #  (B) el inflado de percentage por duplicados del catalogo (ver fix en 04),
    # y de paso garantiza que suma(subsectores) == percentage del sector y
    # suma(sectores) == 100 (siempre que las actividades de entrada sumen 100),
    # porque cada actividad aporta su percentage a exactamente un subsector.
    print("=== Construyendo jerarquia anidada sector/subsector ===")

    jerarquia <- resultado_codigo_reducido %>%
      mutate(
        # Centinelas de 04: viven fuera del catalogo SCIAN, asi que su sector
        # se asigna aqui a mano. Sin esto salian con name null o, peor, con un
        # codigoSectorSCIAN partido a la mitad ("N/").
        codigoSectorSCIAN = case_when(
          codigoSubsectorSCIAN == "999" ~ "99",
          codigoSubsectorSCIAN == "980" ~ "98",
          codigoSubsectorSCIAN == "000" ~ "00",
          TRUE ~ substr(codigoSubsectorSCIAN, 1, 2)
        )
      ) %>%
      left_join(grupos, by = c("codigoSectorSCIAN" = "Codigo")) %>%
      mutate(
        Categoria = case_when(
          # 999 no es "el contribuyente es persona fisica": marca ingreso por
          # sueldo o pension, sin actividad economica clasificable.
          codigoSubsectorSCIAN == "999" ~ "Persona física",
          # 980 y 000 no son lo mismo: uno es que no venian actividades, el
          # otro es que si venian y ninguna fuente pudo mapearlas.
          codigoSubsectorSCIAN == "980" ~ "Sin actividades económicas",
          codigoSubsectorSCIAN == "000" ~ "Sin clasificar",
          TRUE ~ Categoria
        ),
        # Red de seguridad: si el sector de 2 digitos no estuviera en `grupos`,
        # se usa el nombre del subsector antes que devolver un name en null.
        Categoria = ifelse(is.na(Categoria), nameSubsectorSCIAN, Categoria)
      )

    rfcs_unicos <- unique(jerarquia$Rfc)

    # Devuelve NA (que jsonlite serializa como null) cuando el valor no vino.
    # Sin esto, un Rfc/CompanyId ausente salia como el string "NA".
    o_null <- function(x) {
      if (length(x) == 0) return(NA)
      if (is.na(x) || identical(as.character(x), "NA")) return(NA)
      x
    }

    respuesta_combinada <- lapply(rfcs_unicos, function(r) {
      # `Rfc == r` da NA cuando r es NA y filtraria todo: hay que separarlo.
      datos_r <- if (is.na(r)) {
        jerarquia %>% filter(is.na(Rfc))
      } else {
        jerarquia %>% filter(Rfc == r)
      }
      company_id_r <- datos_r$companyId[1]
      start_date_r <- datos_r$startDate[1]

      # Agrupar subsectores dentro de cada sector, sumando su percentage
      # (D2: cada actividad ya aporta a UN solo subsector, por el distinct()
      # aplicado al catalogo en 04_codigo_reducido.R).
      sectores_df <- datos_r %>%
        group_by(codigoSectorSCIAN, Categoria) %>%
        summarise(
          percentage_sector = sum(percentage, na.rm = TRUE),
          subsectores = list(
            purrr::pmap(
              list(cod = codigoSubsectorSCIAN, nom = nameSubsectorSCIAN, pct = percentage),
              function(cod, nom, pct) {
                list(
                  codigoSubsectorSCIAN = cod,
                  nameSubsectorSCIAN = nom,
                  percentage = pct
                )
              }
            )
          ),
          .groups = "drop"
        ) %>%
        arrange(desc(percentage_sector)) %>%
        mutate(order = row_number())

      scianSector <- purrr::pmap(
        list(
          cod = sectores_df$codigoSectorSCIAN,
          nom = sectores_df$Categoria,
          ord = sectores_df$order,
          pct = sectores_df$percentage_sector,
          subs = sectores_df$subsectores
        ),
        function(cod, nom, ord, pct, subs) {
          list(
            codigoSectorSCIAN = cod,
            name = nom,
            order = ord,
            startDate = start_date_r,
            # FIX bug C: usar NA (no NULL) para que jsonlite serialice
            # "endDate": null en vez de "endDate": {}.
            endDate = NA,
            percentage = pct,
            subsectores = subs
          )
        }
      )

      list(
        Rfc = o_null(r),
        companyId = o_null(company_id_r),
        scianSector = scianSector
      )
    })

    print("Proceso terminado.")
    return(respuesta_combinada)

  }, error = function(e) {
    return(list(error = e$message))
  })
}
