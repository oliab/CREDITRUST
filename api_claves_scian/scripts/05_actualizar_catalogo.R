#!/usr/bin/env Rscript
# =============================================================================
# 05_actualizar_catalogo.R
# Alta VALIDADA de actividades nuevas en catalogos/final_datos_corregida.xlsx
#
# Entrada (tu llenas): catalogos/altas_nuevas.csv  con 2 columnas:
#     "Actividad del SAT"  -> texto de la actividad tal como viene en el RFC
#     "Codigo SCIAN de Actividad" -> clave SCIAN de 6 digitos
#
# El script valida la clave contra el SCIAN oficial (INEGI) y DERIVA el resto:
#     Descripcion de Codigo SCIAN  <- titulo oficial de la CLASE (6 dig)
#     Codigo Reducido              <- 3 primeros digitos
#     Titulo Codigo Reducido       <- titulo del SUBSECTOR (3 dig)
#
# Uso:
#   Rscript scripts/05_actualizar_catalogo.R            # aplica cambios
#   Rscript scripts/05_actualizar_catalogo.R --dry-run  # solo valida, no escribe
# =============================================================================

suppressMessages({
  library(readxl); library(openxlsx); library(dplyr); library(stringr)
})
Sys.setlocale("LC_ALL", "C.UTF-8")
setwd("/home/ubuntu/Credito_sectores")

args    <- commandArgs(trailingOnly = TRUE)
DRY_RUN <- "--dry-run" %in% args

CAT   <- "catalogos/final_datos_corregida.xlsx"
SCIAN <- "catalogos/scian_2023_categorias_y_productos.xlsx"
ALTAS <- "catalogos/altas_nuevas.csv"
RECH  <- "catalogos/altas_rechazadas.csv"

norm <- function(x) trimws(tolower(x))

# ---- 1. leer altas ----------------------------------------------------------
if (!file.exists(ALTAS)) stop("No existe el archivo de altas: ", ALTAS)
altas <- read.csv(ALTAS, stringsAsFactors = FALSE, fileEncoding = "UTF-8",
                  check.names = FALSE)
names(altas) <- trimws(names(altas))
req_cols <- c("Actividad del SAT", "Codigo SCIAN de Actividad")
faltan <- setdiff(req_cols, names(altas))
if (length(faltan) > 0)
  stop("Al CSV le faltan columnas: ", paste(faltan, collapse = ", "))

altas <- altas %>%
  mutate(
    `Actividad del SAT` = trimws(as.character(`Actividad del SAT`)),
    cod6 = gsub("\\.0$", "", trimws(as.character(`Codigo SCIAN de Actividad`)))
  ) %>%
  filter(`Actividad del SAT` != "" & !is.na(`Actividad del SAT`))
cat("Filas en", ALTAS, ":", nrow(altas), "\n")
if (nrow(altas) == 0) stop("No hay filas con datos en el CSV de altas.")

# ---- 2. cargar catalogos oficiales (renombro por posicion: acentos) ---------
clase <- read_excel(SCIAN, sheet = "CLASE", skip = 1)
names(clase)[1:2] <- c("codigo", "titulo")
clase <- clase %>% filter(!is.na(codigo)) %>%
  mutate(codigo = as.character(codigo), titulo = str_remove(titulo, "T\\s*$")) %>%
  distinct(codigo, .keep_all = TRUE)

subs <- read_excel(SCIAN, sheet = "SUBSECTOR", skip = 1)
names(subs)[1:2] <- c("codigo", "titulo")
subs <- subs %>% filter(!is.na(codigo)) %>%
  mutate(codigo = as.character(codigo), titulo = str_remove(titulo, "T\\s*$")) %>%
  distinct(codigo, .keep_all = TRUE)

# ---- 3. validaciones --------------------------------------------------------
altas <- altas %>%
  mutate(
    mal_fmt = !grepl("^[0-9]{6}$", cod6),
    existe  = cod6 %in% clase$codigo,
    motivo_rechazo = case_when(
      mal_fmt ~ "Codigo no es de 6 digitos",
      !existe ~ "Codigo no existe en SCIAN oficial (CLASE)",
      TRUE    ~ NA_character_
    )
  )

rechazadas <- altas %>% filter(!is.na(motivo_rechazo))
validas    <- altas %>% filter(is.na(motivo_rechazo))

# ---- 4. derivar campos ------------------------------------------------------
validas <- validas %>%
  mutate(cod3 = substr(cod6, 1, 3)) %>%
  left_join(clase %>% select(codigo, titulo), by = c("cod6" = "codigo")) %>%
  rename(desc_scian = titulo) %>%
  left_join(subs %>% select(codigo, titulo), by = c("cod3" = "codigo")) %>%
  rename(tit_red = titulo)

nuevas <- validas %>% transmute(
  `Actividad del SAT`           = `Actividad del SAT`,
  `Codigo SCIAN de Actividad`   = as.numeric(cod6),
  `Descripcion de Codigo SCIAN` = desc_scian,
  `Codigo Reducido`             = as.numeric(cod3),
  `Titulo Codigo Reducido`      = tit_red
)

# ---- 5. quitar las que ya existen en el catalogo ----------------------------
catalogo   <- read_excel(CAT)
existentes <- norm(catalogo$`Actividad del SAT`)
dup        <- norm(nuevas$`Actividad del SAT`) %in% existentes
ya_estaban <- nuevas[dup, , drop = FALSE]
nuevas     <- nuevas[!dup, , drop = FALSE] %>%
  distinct(`Actividad del SAT`, .keep_all = TRUE)

# ---- 6. escribir (con backup) ----------------------------------------------
ts  <- format(Sys.time(), "%Y%m%d_%H%M%S")
bak <- sub("\\.xlsx$", paste0(".backup_", ts, ".xlsx"), CAT)

if (!DRY_RUN && nrow(nuevas) > 0) {
  file.copy(CAT, bak, overwrite = FALSE)
  final <- bind_rows(catalogo, nuevas)
  write.xlsx(final, CAT, overwrite = TRUE)
}
if (nrow(rechazadas) > 0)
  write.csv(rechazadas %>% select(`Actividad del SAT`, cod6, motivo_rechazo),
            RECH, row.names = FALSE, fileEncoding = "UTF-8")

# ---- 7. log -----------------------------------------------------------------
cat("\n===================== RESUMEN =====================\n")
cat("Modo:", ifelse(DRY_RUN, "DRY-RUN (no se escribio nada)", "APLICADO"), "\n")
cat("A agregar (validas y nuevas):", nrow(nuevas), "\n")
cat("Ya existian (omitidas):      ", nrow(ya_estaban), "\n")
cat("Rechazadas por validacion:   ", nrow(rechazadas), "\n")
if (nrow(rechazadas) > 0) {
  cat("  -> detalle en", RECH, ":\n")
  for (i in seq_len(nrow(rechazadas)))
    cat("     [", rechazadas$cod6[i], "] ", rechazadas$`Actividad del SAT`[i],
        " :: ", rechazadas$motivo_rechazo[i], "\n", sep = "")
}
if (nrow(nuevas) > 0) {
  cat("\nVista previa de altas:\n")
  print(as.data.frame(head(nuevas, 10)))
}
if (!DRY_RUN && nrow(nuevas) > 0) {
  cat("\nBackup creado: ", bak, "\n")
  cat("Filas catalogo: ", nrow(catalogo), " -> ", nrow(catalogo) + nrow(nuevas), "\n")
} else if (DRY_RUN) {
  cat("\n(Dry-run) Filas catalogo se mantienen en", nrow(catalogo), "\n")
}
cat("==================================================\n")
