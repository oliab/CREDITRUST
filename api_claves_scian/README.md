# API de asignación de claves SCIAN

Servicio en R + plumber que recibe las actividades económicas de un RFC (tal como
las entrega el SAT) y devuelve su clasificación al catálogo **SCIAN mexicano**,
anidada en sector (2 dígitos) → subsector (3 dígitos), con el porcentaje de cada
uno.

Este repositorio es **la versión que está corriendo en producción**, bajada del
servidor el 2026-11-30. No es una reescritura: salvo las tres sustituciones de
credenciales que se listan en [Qué se cambió al subirlo](#qué-se-cambió-al-subirlo),
los archivos son byte a byte los del servidor.

---

## Endpoint

```
POST http://<host>:8000/procesar_actividades
Content-Type: application/json
```

**Entrada** — arreglo de empresas:

```json
[
  {
    "Rfc": "XXX000000XX0",
    "CompanyId": 10028,
    "CompanyName": "Razón social",
    "EconomicActivities": [
      { "Name": "Otros servicios relacionados con la agricultura",
        "Order": 1, "StartDate": "2012-04-27T00:00:00+00:00", "Percentage": 85 }
    ]
  }
]
```

Las claves se leen **sin distinguir mayúsculas** (`Rfc`/`rfc`/`RFC`,
`EconomicActivities`/`economicActivities`, etc.) y los campos ausentes se toleran:
Mongo omite campos en vez de mandarlos en `null`, y eso reventaba el parser antes
de clasificar nada.

También se acepta el arreglo de **actividades pelón**, sin el envoltorio de
empresa; se trata como una sola empresa sin RFC y la respuesta sale con
`"Rfc": null`. Si en ese formato llegan actividades de más de una empresa se
mezclan en un solo resultado (los `Percentage` se suman y pasan de 100): el
código no puede separarlas sin RFC, así que **deja la alerta en el log** y sigue.

**Salida** — una entrada por RFC, con los sectores ordenados por porcentaje
descendente y sus subsectores anidados:

```json
[
  {
    "Rfc": "XXX000000XX0",
    "companyId": 10028,
    "scianSector": [
      {
        "codigoSectorSCIAN": "11",
        "name": "Agricultura, cría y explotación de animales, …",
        "order": 1,
        "startDate": "2012-04-27T00:00:00+00:00",
        "endDate": null,
        "percentage": 95,
        "subsectores": [
          { "codigoSubsectorSCIAN": "115",
            "nameSubsectorSCIAN": "Servicios relacionados con las actividades agropecuarias y forestales",
            "percentage": 95 }
        ]
      }
    ]
  }
]
```

Invariante del diseño: `suma(subsectores) == percentage` del sector y
`suma(sectores) == 100`, siempre que las actividades de entrada sumen 100. Se
sostiene porque **cada actividad aporta su porcentaje a exactamente un
subsector** (ver el `distinct()` del catálogo en `scripts/04_codigo_reducido.R`).

Los errores no se devuelven con código HTTP: el `tryCatch` de `plumber.R`
responde `200` con `{"error": "<mensaje>"}`.

### Centinelas

Nada sale en `null`. Lo que no cae en el SCIAN se marca, y los tres casos **no
son lo mismo**:

| Código | Significado |
|--------|-------------|
| `999` / `99` | Ingreso por sueldo, salario o pensión: sin actividad económica clasificable. **No** significa "el contribuyente es persona física" — una persona física con actividad empresarial sale con su sector real. |
| `980` / `98` | La empresa no trae actividades económicas (ausencia de insumo). |
| `000` / `00` | Sí traía actividad, pero ninguna fuente pudo mapearla (falla de clasificación). |

---

## Cómo clasifica

`plumber.R` corre dos procesos en cada petición:

**Proceso 1** (`scripts/02_funcion_match.R` + `03_merge_catalogos.R`) — el
original: match exacto, luego distancia de edición (`adist`) para quedarse con
las 20 clases más cercanas y un `gpt-4o-mini` que elige entre ellas; el resultado
se agrega a sector de 2 dígitos. **Su clasificación ya no se usa** (ver deuda #1);
lo único que sobrevive de él es la tabla `grupos` de `03_merge_catalogos.R`, que
es el diccionario de los 23 códigos de sector a su nombre.

**Proceso 2** (`scripts/04_codigo_reducido.R`) — el que arma la respuesta:

1. **Catálogo precalculado** `catalogos/final_datos_corregida.xlsx`
   (1,417 actividades del SAT → subsector) por nombre normalizado. Es el camino
   de la gran mayoría del tráfico y no cuesta nada.
2. **Centinela `980`** para las empresas sin actividades, y **`999`** por patrón
   (`^asalariad`, `^jubilad`, `^pension`, `^sueldos? y salarios?`, …) — por
   patrón y no por texto exacto, porque el SAT usa muchas variantes. Va *después*
   del catálogo a propósito, para que "Agencias de empleo temporal" resuelva
   antes como negocio real (561) y esta regla no se lo trague.
3. Lo que quede sin resolver va a la **Responses API de OpenAI** (`gpt-4.1-nano`)
   con `file_search` sobre el vector store del catálogo SCIAN.
4. Todo código que devuelva la IA **se valida** contra la hoja `SUBSECTOR` del
   SCIAN oficial (94 subsectores, más los 3 centinelas). La IA responde códigos NAICS de EE.UU. (423/441/511…) que no
   existen en el SCIAN mexicano; lo que no exista cae a `000` y **no se
   persiste**.
5. Lo validado se **agrega al catálogo**, para que la siguiente vez resuelva por
   el paso 1 sin llamar a la IA.

La lista autoritativa de actividades es **lo que mandó el caller**, no lo que
conteste la IA: la respuesta se le pega por nombre normalizado. Así la IA no
puede duplicar filas (devolvía la actividad con otra redacción y se contaba dos
veces: 100% + 100% = 200%) ni inventar actividades que nadie mandó.

Si la llamada a la IA falla (red, rate limit, cambio de API), degrada a centinela
`000` en vez de tumbar la petición.

> **Migración 2026-09-02**: OpenAI retiró la Assistants API y empezó a responder
> `404` con cuerpo vacío, lo que tumbaba la petición **completa** cada vez que una
> actividad no estaba en el catálogo. Se migró a `/v1/responses`, que lee el
> **mismo** vector store con `file_search` — no hubo que recrear ni recargar nada.

---

## El catálogo es estado, no código

`catalogos/final_datos_corregida.xlsx` **lo escribe el servicio en caliente**
(paso 5 de arriba) y también el tablero. La copia de este repositorio es un
**snapshot** del 2026-10-14, no la verdad viva: en producción va a divergir.
Antes de tocarlo, bájalo del servidor.

`catalogos/scian_2023_categorias_y_productos.xlsx` es el SCIAN 2023 oficial de
INEGI (hojas `SECTOR`, `SUBSECTOR`, `RAMA`, `SUBRAMA`, `CLASE`) y es inmutable.

Para dar de alta actividades hay tres caminos:

| Vía | Qué hace |
|-----|----------|
| `scripts/05_actualizar_catalogo.R` | Lote desde `catalogos/altas_nuevas.csv`: tú das actividad + clave de 6 dígitos, el script valida contra la hoja `CLASE` y **deriva** descripción, código reducido (3 dígitos) y título. Soporta `--dry-run`. |
| `tablero/` | Interfaz web (puerto 8050) con CRUD del catálogo: ver, validar, aplicar, modificar y borrar. Respalda el `.xlsx` antes de cada cambio. |
| `herramientas/apply_corrections.R` | Correcciones puntuales ya escritas en el propio script (se usó para arreglar clasificaciones mal cacheadas). |

---

## Despliegue

Corre en la EC2 `ec2-78-13-185-13.mx-central-1` bajo
`/home/ubuntu/Credito_sectores`, como `plumber-api.service`
(ver `despliegue/plumber-api.service`), escuchando en `0.0.0.0:8000`.

```bash
sudo systemctl status  plumber-api.service
sudo systemctl restart plumber-api.service
tail -f /var/log/plumber-api.log   # stdout: el print() de cada petición
tail -f /var/log/plumber-api.err   # stderr
```

La llave de OpenAI **no** está en la unidad de systemd: el Proceso 2 la busca
primero en `OPENAI_API_KEY` y, si no está, en el archivo `.openai_key` del
directorio de trabajo (que es lo que hay hoy en el servidor, con permisos `600`).

Dependencias de R: `plumber`, `dplyr`, `readr`, `readxl`, `openxlsx`, `httr2`,
`httr`, `jsonlite`, `stringr`, `purrr`.

El tablero se levanta aparte (`Rscript tablero/app.R`, puerto 8050). Define
`TABLERO_TOKEN` en su entorno antes de arrancarlo: el código ya no trae el token
real, sólo un placeholder que avisa al arrancar (ver [Credenciales](#credenciales)
y deuda #3).

---

## Deuda conocida

Esto es lo que se encontró al revisar la versión de producción. Nada de esto se
"arregló de paso": queda documentado para decidirlo.

1. **El Proceso 1 se ejecuta completo y su resultado se tira.** `plumber.R` lo
   corre, parsea su JSON en la variable `proceso1`… y nunca la usa: la respuesta
   se arma toda desde el Proceso 2. Lo único que se aprovecha es la tabla
   `grupos`, que son 23 pares código→nombre escritos a mano y no necesitan
   ninguna llamada a OpenAI. Tal como está, el Proceso 1 pretende gastar **una
   llamada de `gpt-4o-mini` por actividad de cada petición** para nada.
   Hoy no cuesta dinero sólo porque la llave que traía escrita en el código era
   inválida y cada llamada caía a la rama de error. **Al subirlo al repositorio
   se preservó ese comportamiento a propósito** (la llave se lee de
   `OPENAI_API_KEY_MATCH`, que nadie define) para no estrenar una factura por
   accidente. Lo correcto es extraer `grupos` a su propio archivo y borrar el
   Proceso 1; mientras no se haga, cada petición arrastra `adist()` contra las
   1,086 clases del SCIAN y una pasada de `read_excel`.

2. **El servicio usa su directorio de trabajo como memoria.** En cada petición
   escribe `datos_entrada.json`, `resultado_1.csv` y `resultados_match.csv`, y
   se comunica entre scripts por el ambiente global (`rfc <<-`). Dos peticiones
   simultáneas se pisarían los archivos. Hoy no pasa porque plumber es un solo
   proceso de un solo hilo y las serializa — pero eso también significa que
   **una petición con muchas actividades nuevas bloquea a las demás** mientras
   espera a OpenAI (timeout de 300 s). Escalar a más de un worker requiere
   quitar los archivos intermedios primero. Esos archivos quedan fuera del
   repositorio (`.gitignore`) porque contienen el payload real del caller.

3. **Las credenciales estaban en el código** (ver la sección siguiente). La del
   tablero es la más delicada: protegía endpoints que **escriben y borran** filas
   del catálogo, en un puerto abierto a `0.0.0.0`, y además venía repetida en el
   JavaScript de la página — donde cualquiera que la abriera podía leerla. En la
   práctica, esos endpoints estaban sin protección para quien alcanzara el
   `:8050`.

4. **Rutas absolutas** `/home/ubuntu/Credito_sectores` dentro de
   `scripts/05_actualizar_catalogo.R`, `tablero/api.R`, `tablero/app.R` y
   `herramientas/apply_corrections.R` (algunas con `setwd()`). Se dejaron tal
   cual para no alterar producción, pero impiden correr el código en otra
   máquina sin editarlo.

5. **La validación de la IA es de forma, no de acierto.** Se comprueba que el
   código exista en el SCIAN, no que sea el correcto, y lo validado se persiste
   en el catálogo. La API devuelve un `confidence` que hoy **no se usa como
   umbral**: queda abierto si conviene una cola de revisión o un gate por
   confianza antes de escribir.

6. **El `VS_ID` del vector store** (`scripts/04_codigo_reducido.R`) está escrito
   en el código. No es una credencial —sin la llave no sirve de nada— pero ata el
   repositorio a un recurso de la cuenta de OpenAI que nadie versiona: si se
   borra o se recrea, hay que editar el código.

---

## Credenciales

Ninguna credencial vive en este repositorio. Las tres que el servicio necesita
se configuran por entorno:

| Variable | Para qué | Si no está |
|----------|----------|-----------|
| `OPENAI_API_KEY` | Proceso 2: clasificar con la Responses API lo que no esté en el catálogo. | Se busca el archivo `.openai_key` en el directorio de trabajo (es lo que hay hoy en el servidor, con permisos `600`). Si tampoco está, el servicio aborta la petición con un mensaje explícito. |
| `OPENAI_API_KEY_MATCH` | Proceso 1, cuyo resultado hoy se descarta (ver deuda #1). | El Proceso 1 cae a su rama de error, que es exactamente lo que viene haciendo en producción. **No la definas** salvo que se decida revivirlo: cuesta una llamada de `gpt-4o-mini` por actividad de cada petición. |
| `TABLERO_TOKEN` | Autenticar los endpoints `/api/*` del tablero (puerto 8050), que escriben y **borran** filas del catálogo. | El código usa el placeholder `CAMBIAR_ESTE_TOKEN` y avisa al arrancar. Dejarlo así equivale a no tener token, en un puerto abierto a `0.0.0.0`. |

El token del tablero tiene que coincidir en dos lados: `TABLERO_TOKEN` del
servidor y el `TOKEN` de `tablero/www/index.html`. En la página puede pasarse por
la URL (`?token=…`) sin editar el archivo — que es lo preferible, porque
cualquiera que abra la página puede leer lo que quede escrito ahí.

---

## Qué se cambió al subirlo

Tres sustituciones, todas de credenciales que estaban escritas en el código, y
nada más. El resto de los archivos es byte a byte el del servidor.

| Archivo | Antes | Ahora |
|---------|-------|-------|
| `scripts/02_funcion_match.R` | llave de OpenAI literal | `Sys.getenv("OPENAI_API_KEY_MATCH", "")` — sin definir, el Proceso 1 se comporta igual que hoy (ver deuda #1) |
| `tablero/api.R` | `Sys.getenv("TABLERO_TOKEN", "crt-…")` con el token real como default | placeholder `CAMBIAR_ESTE_TOKEN` + aviso al arrancar si sigue puesto |
| `tablero/www/index.html` | el mismo token real en una constante de JavaScript | placeholder `CAMBIAR_ESTE_TOKEN`, con `?token=…` de la URL como override |

> **Pendiente de rotación.** Las tres credenciales que estaban en el código
> **siguen vigentes en el servidor**: sacarlas del repositorio no las invalida.
> La del tablero es la urgente — estuvo legible en el JavaScript de una página
> servida en un puerto abierto, protegiendo endpoints que borran catálogo.
> Al rotarla hay que poner `TABLERO_TOKEN` en el entorno del proceso del `:8050`,
> porque hoy el tablero depende del default que ya no existe en este código.

### Qué se dejó fuera, a propósito

- **`.openai_key`** y su copia `.openai_key.GUARDADO` — credenciales.
- **27 archivos de respaldo** (`*.bak_*`, `*.backup_*`, `*.ARREGLADO_*`) de
  `plumber.R`, `04_codigo_reducido.R`, `02_funcion_match.R` y del catálogo. Para
  eso está el historial de git; si hace falta auditar qué cambió el 5-ago o el
  2-sep, están todavía en el servidor.
- **Datos de clientes**: `datos.csv` y `prueba.csv` (indicadores financieros por
  RFC), `test_input.json` y `_entrada_real_20260724_1607.json` (payloads con RFCs
  reales), y los tres artefactos que la API escribe en cada petición. El único
  ejemplo que se conservó es `ejemplos/ejemplo_hipotetico_input.json`, con RFCs
  inventados.
- **`main.R` y `scripts/pipeline.R`** — el arnés de lote original. Leen un archivo
  (`Data_ActividadesEconomicas.json`) que no existe en el servidor y sólo invocan
  el Proceso 1, así que no corren. Siguen en el servidor.
- **`.RData` (1.3 MB), `.Rhistory`, `.Rproj.user/`, `.DS_Store`, `vuelos.Rproj`**
  — sesión de RStudio. El `.RData` además carga un ambiente viejo en cada arranque
  de R en ese directorio.
