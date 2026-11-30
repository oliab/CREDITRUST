suppressMessages({
  library(readxl)
  library(openxlsx)
  library(dplyr)
})

setwd("/home/ubuntu/Credito_sectores")
path <- "catalogos/final_datos_corregida.xlsx"
df <- read_excel(path)
cat("Filas iniciales:", nrow(df), "\n")

# Correcciones: Actividad SAT exacta -> (cod SCIAN, cod reducido, titulo reducido)
correcciones <- tibble::tribble(
  ~act, ~cod_scian, ~cod_red, ~tit_red, ~desc,
  "Presentación de espectáculos públicos deportivos profesionales y semiprofesionales",
    711211, 711,
    "Servicios artísticos, culturales y deportivos, y otros servicios relacionados",
    "Equipos deportivos profesionales y semiprofesionales",
  "Proveedores de acceso a Internet y servicios de búsqueda en la red",
    518210, 518,
    "Servicios de procesamiento de información, hospedaje y otros servicios relacionados",
    "Proveedores de acceso a Internet y servicios de búsqueda en la red",
  "Casas de cambio",
    523210, 523,
    "Actividades bursátiles, cambiarias y de inversión financiera",
    "Casas de cambio",
  "Socio o accionista",
    551111, 551,
    "Corporativos",
    "Tenedoras de acciones (excepto de grupos empresariales y financieros)",
  "Preparación e hilado de fibras blandas",
    313111, 313,
    "Fabricación de insumos textiles y acabado de textiles",
    "Preparación e hilado de fibras blandas",
  "Venta en territorio nacional de gasolina y diésel",
    468411, 468,
    "Comercio al por menor de vehículos de motor, refacciones, combustibles y lubricantes",
    "Comercio al por menor de gasolina y diésel",
  "Sociedades financieras populares",
    522440, 522,
    "Instituciones de intermediación crediticia y financiera no bursátil",
    "Sociedades financieras populares",
  "Sociedades y asociaciones de ahorro y préstamo autorizadas como Entidades de Ahorro y Préstamo",
    522450, 522,
    "Instituciones de intermediación crediticia y financiera no bursátil",
    "Sociedades de ahorro y préstamo",
  "Comercio de plaguicidas",
    434111, 434,
    "Comercio al por mayor de materias primas agropecuarias y forestales, para la industria, y materiales de desecho",
    "Comercio al por mayor de fertilizantes, plaguicidas y semillas para siembra"
)

aplicadas <- 0
no_encontradas <- c()
for (i in seq_len(nrow(correcciones))) {
  c <- correcciones[i,]
  idx <- which(df$`Actividad del SAT` == c$act)
  if (length(idx) == 0) {
    no_encontradas <- c(no_encontradas, c$act)
    next
  }
  df$`Codigo SCIAN de Actividad`[idx] <- c$cod_scian
  df$`Codigo Reducido`[idx] <- c$cod_red
  df$`Titulo Codigo Reducido`[idx] <- c$tit_red
  # Solo sobreescribir descripcion si esta vacia
  desc_vacia <- is.na(df$`Descripcion de Codigo SCIAN`[idx]) | df$`Descripcion de Codigo SCIAN`[idx] == ""
  df$`Descripcion de Codigo SCIAN`[idx[desc_vacia]] <- c$desc
  aplicadas <- aplicadas + length(idx)
  cat("OK:", c$act, "(", length(idx), "fila/s )\n")
}

if (length(no_encontradas) > 0) {
  cat("\nNO ENCONTRADAS:\n")
  for (n in no_encontradas) cat(" -", n, "\n")
}

# Deduplicar: quitar filas con punto final si existe la version sin punto
n_antes <- nrow(df)
filas_a_borrar <- c()
for (i in seq_len(nrow(df))) {
  nombre <- df$`Actividad del SAT`[i]
  if (is.na(nombre)) next
  if (endsWith(nombre, ".")) {
    sin_punto <- substr(nombre, 1, nchar(nombre) - 1)
    if (sin_punto %in% df$`Actividad del SAT`) {
      filas_a_borrar <- c(filas_a_borrar, i)
      cat("Dedup: borro fila '", nombre, "' (existe sin punto)\n", sep="")
    }
  }
}
if (length(filas_a_borrar) > 0) df <- df[-filas_a_borrar, ]
cat("Filas eliminadas por dedup:", n_antes - nrow(df), "\n")

cat("\nFilas finales:", nrow(df), "\n")
cat("Correcciones aplicadas:", aplicadas, "\n")

write.xlsx(df, path, overwrite = TRUE)
cat("Catalogo escrito en", path, "\n")
