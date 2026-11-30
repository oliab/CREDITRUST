# =============================================================================
# api.R  -  Endpoints del tablero de catalogo (plumber)  [CRUD completo]
# =============================================================================
suppressMessages({
  library(plumber); library(readxl); library(openxlsx)
  library(dplyr); library(stringr); library(jsonlite)
})
Sys.setlocale("LC_ALL", "C.UTF-8")

# Token de acceso a los endpoints /api/* (override con env TABLERO_TOKEN)
# Token de acceso a los endpoints /api/* del tablero.
#
# El valor de abajo es un PLACEHOLDER, no el token de produccion: define
# TABLERO_TOKEN en el entorno antes de arrancar (ver README, "Credenciales").
# Importa porque estos endpoints escriben y BORRAN filas del catalogo y el
# puerto 8050 escucha en 0.0.0.0, asi que dejar el placeholder equivale a no
# tener token. El mismo valor va en tablero/www/index.html.
TABLERO_TOKEN <- Sys.getenv("TABLERO_TOKEN", "CAMBIAR_ESTE_TOKEN")
if (identical(TABLERO_TOKEN, "CAMBIAR_ESTE_TOKEN")) {
  warning("TABLERO_TOKEN no definido: el tablero esta usando el placeholder ",
          "del repositorio. Cualquiera que alcance el :8050 puede escribir ",
          "en el catalogo.")
}

BASE  <- "/home/ubuntu/Credito_sectores"
CAT   <- file.path(BASE, "catalogos/final_datos_corregida.xlsx")
SCIAN <- file.path(BASE, "catalogos/scian_2023_categorias_y_productos.xlsx")
HTML  <- file.path(BASE, "tablero/www/index.html")

`%||%` <- function(a, b) if (is.null(a)) b else a
norm <- function(x) trimws(tolower(as.character(x)))

# --- cache de SCIAN oficial (se carga una sola vez al arrancar) --------------
message("Cargando SCIAN oficial en memoria...")
.clase <- read_excel(SCIAN, sheet = "CLASE", skip = 1)
names(.clase)[1:2] <- c("codigo", "titulo")
.clase <- .clase %>% filter(!is.na(codigo)) %>%
  mutate(codigo = as.character(codigo), titulo = str_remove(titulo, "T\\s*$")) %>%
  distinct(codigo, .keep_all = TRUE)

.subs <- read_excel(SCIAN, sheet = "SUBSECTOR", skip = 1)
names(.subs)[1:2] <- c("codigo", "titulo")
.subs <- .subs %>% filter(!is.na(codigo)) %>%
  mutate(codigo = as.character(codigo), titulo = str_remove(titulo, "T\\s*$")) %>%
  distinct(codigo, .keep_all = TRUE)
message("Listo. CLASE: ", nrow(.clase), " | SUBSECTOR: ", nrow(.subs))

leer_catalogo <- function() read_excel(CAT)

backup_cat <- function() {
  ts  <- format(Sys.time(), "%Y%m%d_%H%M%S")
  bak <- sub("\\.xlsx$", paste0(".backup_", ts, ".xlsx"), CAT)
  file.copy(CAT, bak, overwrite = FALSE)
  bak
}

# Valida un codigo de 6 digitos y deriva cod3/desc/tit_red. Devuelve lista.
derivar <- function(cod6) {
  cod6 <- gsub("\\.0$", "", trimws(as.character(cod6)))
  if (!grepl("^[0-9]{6}$", cod6))
    return(list(ok = FALSE, motivo = "Codigo no es de 6 digitos"))
  if (!(cod6 %in% .clase$codigo))
    return(list(ok = FALSE, motivo = "Codigo no existe en SCIAN oficial (CLASE)"))
  cod3 <- substr(cod6, 1, 3)
  list(ok = TRUE, cod6 = cod6, cod3 = cod3,
       desc    = .clase$titulo[match(cod6, .clase$codigo)],
       tit_red = .subs$titulo[match(cod3, .subs$codigo)])
}

# --- parseo robusto del body (acepta tit_red/desc opcionales) ----------------
parse_body <- function(req) {
  vacio <- data.frame(actividad = character(), codigo = character(),
                      tit_red = character(), desc = character(), stringsAsFactors = FALSE)
  b <- tryCatch(fromJSON(req$postBody, simplifyVector = TRUE), error = function(e) NULL)
  if (is.null(b)) return(vacio)
  if (is.data.frame(b)) {
    g <- function(col) if (col %in% names(b)) as.character(b[[col]]) else rep("", nrow(b))
    return(data.frame(actividad = as.character(b$actividad), codigo = as.character(b$codigo),
                      tit_red = g("tit_red"), desc = g("desc"), stringsAsFactors = FALSE))
  }
  gx <- function(k) vapply(b, function(x) as.character(x[[k]] %||% ""), character(1))
  data.frame(actividad = gx("actividad"), codigo = gx("codigo"),
             tit_red = gx("tit_red"), desc = gx("desc"), stringsAsFactors = FALSE)
}

# --- logica de validacion de altas (igual que el script 05) ------------------
validar_altas <- function(df) {
  vac <- list(nuevas = data.frame(), rechazadas = data.frame(), ya = data.frame())
  if (is.null(df) || nrow(df) == 0) return(vac)

  df$actividad <- trimws(as.character(df$actividad))
  df$cod6 <- gsub("\\.0$", "", trimws(as.character(df$codigo)))
  df$ovr_tit  <- if ("tit_red" %in% names(df)) trimws(as.character(df$tit_red)) else ""
  df$ovr_desc <- if ("desc"    %in% names(df)) trimws(as.character(df$desc))    else ""
  df <- df[df$actividad != "" & !is.na(df$actividad), , drop = FALSE]
  if (nrow(df) == 0) return(vac)

  df$mal_fmt <- !grepl("^[0-9]{6}$", df$cod6)
  df$existe  <- df$cod6 %in% .clase$codigo
  df$motivo  <- ifelse(df$mal_fmt, "Codigo no es de 6 digitos",
                ifelse(!df$existe, "Codigo no existe en SCIAN oficial (CLASE)", NA))

  rech <- df[!is.na(df$motivo), c("actividad", "cod6", "motivo"), drop = FALSE]
  val  <- df[is.na(df$motivo), , drop = FALSE]

  nuevas <- data.frame(); ya <- data.frame()
  if (nrow(val) > 0) {
    val$cod3    <- substr(val$cod6, 1, 3)
    # Texto libre si viene; si no, se deriva del SCIAN oficial
    der_desc <- .clase$titulo[match(val$cod6, .clase$codigo)]
    der_tit  <- .subs$titulo[match(val$cod3, .subs$codigo)]
    val$desc    <- ifelse(!is.na(val$ovr_desc) & val$ovr_desc != "", val$ovr_desc, der_desc)
    val$tit_red <- ifelse(!is.na(val$ovr_tit)  & val$ovr_tit  != "", val$ovr_tit,  der_tit)

    cat0    <- leer_catalogo()
    ya_mask <- norm(val$actividad) %in% norm(cat0$`Actividad del SAT`)
    ya      <- val[ya_mask, c("actividad", "cod6"), drop = FALSE]
    nuevas  <- val[!ya_mask, c("actividad", "cod6", "desc", "cod3", "tit_red"), drop = FALSE]
    nuevas  <- nuevas[!duplicated(norm(nuevas$actividad)), , drop = FALSE]
  }
  list(nuevas = nuevas, rechazadas = rech, ya = ya)
}

# =============================================================================
# FILTRO DE AUTENTICACION  (solo rutas /api/*)
# =============================================================================
#* @filter token
function(req, res) {
  if (grepl("^/api/", req$PATH_INFO)) {
    tok <- req$HTTP_X_TABLERO_TOKEN
    if (is.null(tok)) tok <- req$argsQuery$token
    if (is.null(tok) || !identical(as.character(tok), TABLERO_TOKEN)) {
      res$status <- 401
      return(list(error = "No autorizado: token invalido o ausente"))
    }
  }
  plumber::forward()
}

# =============================================================================
# ENDPOINTS
# =============================================================================

#* @get /
#* @serializer html
function() paste(readLines(HTML, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

#* Catalogo actual completo
#* @get /api/catalogo
#* @serializer unboxedJSON
function() {
  c <- leer_catalogo()
  list(total = nrow(c), rows = c)
}

#* Validar altas (no escribe)
#* @post /api/validar
#* @serializer unboxedJSON
function(req) {
  res <- validar_altas(parse_body(req))
  list(nuevas = res$nuevas, rechazadas = res$rechazadas, ya = res$ya,
       n_nuevas = nrow(res$nuevas), n_rech = nrow(res$rechazadas), n_ya = nrow(res$ya))
}

#* Aplicar altas (escribe con backup)
#* @post /api/aplicar
#* @serializer unboxedJSON
function(req) {
  res    <- validar_altas(parse_body(req))
  nuevas <- res$nuevas
  if (is.null(nuevas) || nrow(nuevas) == 0)
    return(list(ok = FALSE, msg = "No hay altas validas y nuevas para aplicar."))

  cat0 <- leer_catalogo()
  bak  <- backup_cat()
  add  <- data.frame(
    `Actividad del SAT`           = nuevas$actividad,
    `Codigo SCIAN de Actividad`   = as.numeric(nuevas$cod6),
    `Descripcion de Codigo SCIAN` = nuevas$desc,
    `Codigo Reducido`             = as.numeric(nuevas$cod3),
    `Titulo Codigo Reducido`      = nuevas$tit_red,
    check.names = FALSE, stringsAsFactors = FALSE
  )
  final <- bind_rows(cat0, add)
  write.xlsx(final, CAT, overwrite = TRUE)
  list(ok = TRUE, agregadas = nrow(add), backup = basename(bak), total = nrow(final))
}

#* Derivar textos oficiales a partir de un codigo SCIAN (para el boton "derivar")
#* @get /api/derivar
#* @serializer unboxedJSON
function(codigo = "") {
  d <- derivar(codigo)
  if (!d$ok) return(list(ok = FALSE, msg = d$motivo))
  list(ok = TRUE, cod6 = d$cod6, cod3 = d$cod3, desc = d$desc, tit_red = d$tit_red)
}

#* Modificar una fila existente. Acepta textos libres; si vienen vacios, deriva.
#* @post /api/modificar
#* @serializer unboxedJSON
function(req) {
  b <- tryCatch(fromJSON(req$postBody, simplifyVector = TRUE), error = function(e) NULL)
  if (is.null(b)) return(list(ok = FALSE, msg = "Body invalido"))
  key       <- trimws(as.character(b$key %||% ""))
  nueva_act <- trimws(as.character(b$actividad %||% key))
  der       <- derivar(b$codigo)
  if (!der$ok) return(list(ok = FALSE, msg = der$motivo))
  if (nueva_act == "") return(list(ok = FALSE, msg = "La actividad no puede quedar vacia"))

  # Textos libres: usar lo que mande el usuario; si viene vacio, derivar del codigo.
  desc <- trimws(as.character(b$desc %||% ""))
  tit  <- trimws(as.character(b$tit_red %||% ""))
  if (desc == "") desc <- der$desc
  if (tit  == "") tit  <- der$tit_red

  cat0 <- leer_catalogo()
  idx  <- which(norm(cat0$`Actividad del SAT`) == norm(key))
  if (length(idx) == 0) return(list(ok = FALSE, msg = "No se encontro la actividad a modificar"))

  if (norm(nueva_act) != norm(key)) {
    coll <- setdiff(which(norm(cat0$`Actividad del SAT`) == norm(nueva_act)), idx)
    if (length(coll) > 0)
      return(list(ok = FALSE, msg = "Ya existe otra fila con ese nombre de actividad"))
  }

  bak <- backup_cat()
  i <- idx[1]
  cat0$`Actividad del SAT`[i]           <- nueva_act
  cat0$`Codigo SCIAN de Actividad`[i]   <- as.numeric(der$cod6)
  cat0$`Descripcion de Codigo SCIAN`[i] <- desc
  cat0$`Codigo Reducido`[i]             <- as.numeric(der$cod3)
  cat0$`Titulo Codigo Reducido`[i]      <- tit
  write.xlsx(cat0, CAT, overwrite = TRUE)

  list(ok = TRUE, backup = basename(bak),
       fila = list(actividad = nueva_act, cod6 = der$cod6, cod3 = der$cod3,
                   desc = desc, tit_red = tit))
}

#* Borrar una o varias filas por nombre de actividad
#* @post /api/borrar
#* @serializer unboxedJSON
function(req) {
  b <- tryCatch(fromJSON(req$postBody, simplifyVector = TRUE), error = function(e) NULL)
  if (is.null(b)) return(list(ok = FALSE, msg = "Body invalido"))
  keys <- b$keys %||% b$key
  keys <- as.character(keys)
  if (length(keys) == 0 || all(trimws(keys) == ""))
    return(list(ok = FALSE, msg = "No se especificaron filas a borrar"))

  cat0 <- leer_catalogo()
  mask <- norm(cat0$`Actividad del SAT`) %in% norm(keys)
  n    <- sum(mask)
  if (n == 0) return(list(ok = FALSE, msg = "No se encontraron filas a borrar"))

  bak  <- backup_cat()
  cat0 <- cat0[!mask, , drop = FALSE]
  write.xlsx(cat0, CAT, overwrite = TRUE)
  list(ok = TRUE, borradas = n, backup = basename(bak), total = nrow(cat0))
}
