## Función que hace el match entre la base y las grandes

resultados_match <- read_csv("resultados_match.csv")
clase <- read_excel("catalogos/scian_2023_categorias_y_productos.xlsx",
                                                sheet = "CLASE", skip=1)

grupos <- tibble::tibble(
  Codigo = c(
    11,
    21,
    22,
    23,
    31, 32, 33,
    43,
    46,
    48, 49,
    51,
    52,
    53,
    54,
    55,
    56,
    61,
    62,
    71,
    72,
    81,
    93
  ),
  Categoria = c(
    "Agricultura, cría y explotación de animales, aprovechamiento forestal, pesca y caza",
    "Minería",
    "Generación, transmisión y distribución de energía eléctrica, suministro de agua y de gas por ductos al consumidor final",
    "Construcción",
    rep("Industrias manufactureras", 3),
    "Comercio al por mayor",
    "Comercio al por menor",
    rep("Transportes, correos y almacenamiento", 2),
    "Información en medios masivos",
    "Servicios financieros y de seguros",
    "Servicios inmobiliarios y de alquiler de bienes muebles e intangibles",
    "Servicios profesionales, científicos y técnicos",
    "Corporativos",
    "Servicios de apoyo a los negocios y manejo de desechos y servicios de remediación",
    "Servicios educativos",
    "Servicios de salud y de asistencia social",
    "Servicios de esparcimiento culturales y deportivos, y otros servicios recreativos",
    "Servicios de alojamiento temporal y de preparación de alimentos y bebidas",
    "Otros servicios excepto actividades gubernamentales",
    "Actividades legislativas, gubernamentales, de impartición de justicia y de organismos internacionales y extraterritoriales"
  )
)

grupos <- grupos %>%
  mutate(Codigo=as.character(Codigo))



clase <- clase %>% filter(!is.na(Código)) %>%
  select(Código,Título)

resultados <- resultados_match %>%
  left_join(clase, by=c("razon_social_match"="Título"))

resultados <- resultados %>%
  mutate(Código=as.character(Código),
         codigo_categoria=substr(Código,1,2))

resultados <- resultados %>%
  left_join(grupos, by=c("codigo_categoria"="Codigo"))



resultados <- resultados %>%
  mutate(Categoria=ifelse(name=="Asalariado" , "Persona física", Categoria))

# Overrides manuales por nombre exacto de actividad SAT.
# Forzan el sector correcto cuando el fuzzy+GPT lo clasifica mal.
overrides_sector <- tibble::tribble(
  ~name, ~Categoria_override,
  "Presentación de espectáculos públicos deportivos profesionales y semiprofesionales",
    "Servicios de esparcimiento culturales y deportivos, y otros servicios recreativos",
  "Proveedores de acceso a Internet y servicios de búsqueda en la red",
    "Información en medios masivos",
  "Comercio de plaguicidas",
    "Comercio al por mayor",
  "Comercio de plaguicidas.",
    "Comercio al por mayor"
)

resultados <- resultados %>%
  left_join(overrides_sector, by = "name") %>%
  mutate(Categoria = ifelse(!is.na(Categoria_override), Categoria_override, Categoria)) %>%
  select(-Categoria_override)


resultados <- resultados %>%
  group_by(Rfc, Categoria) %>%
  summarise(percentage=sum(percentage))

resultados <- resultados_match %>%
  select(Rfc,companyId,startDate) %>%
  group_by(Rfc) %>%
  slice(1) %>%
  left_join(resultados)

df_json <- resultados %>%
  group_by(Rfc) %>%
  mutate(order = row_number()) %>%
  summarise(
    Rfc = first(Rfc),
    companyId=first(companyId),
    scianSector = list(
      purrr::pmap(
        list(name = Categoria, order = order, percentage = percentage),
        function(name, order, percentage) {
          list(
            name = name,
            order = order,
            startDate = first(startDate),
            endDate = NULL,
            percentage = percentage
          )
        }
      )
    ),
    .groups = "drop"
  )

# Convertir a JSON
json_output <- toJSON(df_json, auto_unbox = TRUE, pretty = TRUE, na = "null")
resultado_final <- json_output
# Guardar a archivo si lo deseas
#write(json_output, file = "output.json")
