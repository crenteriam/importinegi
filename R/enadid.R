#' Encuesta Nacional de la Dinámica Demográfica (ENADID)
#'
#' Descarga los microdatos de una edición de la Encuesta Nacional de la Dinámica Demográfica (ENADID), desde 1992, y devuelve sus tablas como data.frame.
#'
#' La ENADID mide la fecundidad, la mortalidad y la migración, interna e internacional, y temas relacionados con ellas, como el uso de anticonceptivos, la salud materno-infantil y las uniones conyugales. El INEGI la levantó por primera vez en 1992 y, desde 2014, debe levantarla cada cinco años. Todas las ediciones son representativas del país y de cada entidad federativa, y dan resultados por tamaño de localidad. Desde 2014, los de las mujeres solo distinguen dos tamaños: menos de 15,000 habitantes, y 15,000 o más.
#'
#' Cada edición se publica en varias tablas, que se eligen con el argumento \code{tabla}. Las que no indican edición están en todas:
#' \describe{
#'   \item{\code{"viviendas"}}{Características de las viviendas. Desde 2014.}
#'   \item{\code{"hogares"}}{Características de los hogares y, hasta 2009, de sus viviendas.}
#'   \item{\code{"residentes"}}{Características sociodemográficas: una fila por residente, de cualquier edad.}
#'   \item{\code{"mujeres"}}{Fecundidad, uso de anticonceptivos, uniones y, desde 1997, salud materno-infantil: una fila por mujer de 15 a 54 años.}
#'   \item{\code{"embarazos"}}{Historia de embarazos de esas mujeres: una fila por embarazo.}
#'   \item{\code{"migrantes"}}{Migración internacional: una fila por persona del hogar que se fue a vivir a otro país en los cinco años anteriores (en 2009, solo a Estados Unidos).}
#'   \item{\code{"defunciones"}}{Mortalidad: una fila por persona del hogar que murió en los cinco años anteriores. Ediciones de 1992 y 1997.}
#'   \item{\code{"penultimo_embarazo"}}{Salud materno-infantil en el penúltimo embarazo. Edición de 1997.}
#'   \item{\code{"anticonceptivos"}}{Uso de anticonceptivos en los cinco años anteriores: una fila por periodo de uso. Edición de 1997.}
#'   \item{\code{"uniones"}}{Uniones anteriores a la última de cada mujer: una fila por unión. Edición de 1997.}
#' }
#'
#' El INEGI publica la tabla de mujeres dividida en dos archivos, con las mismas mujeres. La función los une en una sola tabla y lo avisa con un mensaje. \code{bases_importinegi("enadid")} lista las ediciones y sus tablas sin descargar nada.
#'
#' La función toma la dirección del archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga el archivo nacional de la edición (de 9 a 43 MB) en una carpeta temporal y lee las tablas en formato DBF, hasta 2018, o CSV, desde 2023. Las tablas de una edición ocupan de 230 a 830 MB de memoria. Requiere conexión a internet.
#'
#' @section Entidades federativas:
#' El argumento \code{estado} conserva las filas de las entidades indicadas. La entidad es la variable \code{IENT} en 1992 y \code{ENT} en las demás ediciones, y está en todas las tablas.
#'
#' @section Cómo unir las tablas:
#' Las tablas de una edición se unen con las columnas que identifican a la vivienda, al hogar y a la persona:
#' \describe{
#'   \item{1992}{\code{IENT}, \code{CONTROL} e \code{IVIV} identifican a la vivienda; con \code{HOGAR}, al hogar, y con \code{P3_1}, a la persona. En \code{"mujeres"} y \code{"embarazos"}, \code{P3_1} se llama \code{REG_MUJER}.}
#'   \item{1997}{\code{ENT}, \code{UPM} y \code{F_VIV} identifican a la vivienda; con \code{HOGAR}, al hogar, y con \code{P3_1}, a la persona.}
#'   \item{2009 y 2014}{\code{CONTROL} y \code{VIV_SEL} identifican a la vivienda; con \code{HOGAR}, al hogar, y con \code{N_REN}, a la persona.}
#'   \item{Desde 2018}{\code{UPM} y \code{VIV_SEL} identifican a la vivienda; con \code{HOGAR}, al hogar, y con \code{N_REN}, a la persona.}
#' }
#'
#' La lista de \code{"migrantes"} tiene su propia numeración, que no es la de \code{"residentes"}. Desde 2018, los migrantes que ya regresaron al hogar se encuentran en las dos tablas con \code{LLAVE_PER}.
#'
#' El atributo \code{"llave"} del resultado indica las columnas que identifican cada fila. En \code{"migrantes"} de 1992 y 2009 y en \code{"defunciones"} de 1992, ninguna columna distingue a algunas personas del mismo hogar: el atributo da la llave del hogar.
#'
#' @section Ponderadores:
#' El factor de expansión indica cuántas viviendas, hogares o personas representa cada fila de la muestra, y las estimaciones deben usar el de la propia tabla:
#' \describe{
#'   \item{1992}{\code{FMUJ} en \code{"mujeres"} y \code{"embarazos"}; \code{FVIV} en las demás.}
#'   \item{1997}{\code{FAC_VIV} en \code{"hogares"}, \code{"residentes"}, \code{"migrantes"} y \code{"defunciones"}; \code{FAC_MUJ} en las demás.}
#'   \item{2009}{\code{FAC_MUJER} en \code{"mujeres"} y \code{"embarazos"}; \code{FAC_VIV} en las demás.}
#'   \item{2014 y 2018}{\code{FAC_PER} en \code{"mujeres"} y \code{"embarazos"}; \code{FAC_VIV} en las demás.}
#'   \item{Desde 2023}{\code{FAC_MOD} en \code{"mujeres"}; \code{FAC_PER} en \code{"embarazos"}; \code{FAC_HOG} en \code{"migrantes"}; \code{FAC_VIV} en las demás.}
#' }
#'
#' Las variables del diseño muestral, que sirven para calcular la precisión de las estimaciones, son el estrato (\code{EST_DIS}) y la unidad primaria de muestreo (\code{UPM_DIS}). Desde 2014 están en todas las tablas; en 2009, solo en \code{"hogares"}, donde el estrato es \code{ESTDIS}. La viñeta dice cuáles son en 1992 y 1997.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas. Los factores de expansión son números y casi todas las demás columnas son texto, con sus ceros a la izquierda. Los datos que el INEGI deja en blanco se devuelven como \code{NA}. Los códigos no se sustituyen por sus descripciones, y los de "no sabe" y "no especificado" se conservan. Las variables se describen en el descriptor de archivos del INEGI, cuya dirección está en el atributo \code{"descriptor"} del resultado.
#'
#' En 1992 y 1997, \code{"residentes"} incluye a los jefes del hogar que viven en otro lugar, que el INEGI no cuenta en la población. La función los conserva y lo avisa. Para calcular la población se quitan las filas en que \code{P3_5} (1992) o \code{P3_6} (1997) es \code{"1"} o \code{"2"}, como en los ejemplos.
#'
#' Hasta 2009, los datos de la vivienda están en \code{"hogares"}, solo en el primer hogar de cada una.
#'
#' @section Cómo se levantó:
#' Las preguntas, los nombres de las variables y sus códigos cambian de una edición a otra. En el tamaño de la localidad (\code{TAM_LOC}), por ejemplo, el 1 es el de las más pequeñas en 1997 y 2009, y el de las más grandes desde 2018.
#'
#' En 2013, el INEGI reemplazó los factores de expansión de la edición de 2009: las cifras publicadas antes no se reproducen con los archivos actuales.
#'
#' El INEGI no publica los microdatos de la edición de 2006, que levantó el Instituto Nacional de Salud Pública. La función tampoco descarga la prueba estadística 2014-2018, que es otra muestra.
#'
#' @param year Año del levantamiento de la encuesta en formato numérico. Es obligatorio. Los años disponibles, desde 1992, se consultan con \code{bases_importinegi("enadid")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. La función descarga el archivo nacional y conserva las filas de las entidades indicadas. Por omisión, todo el país.
#' @param tabla Tabla o tablas que se devuelven. Por omisión, todas las de la edición. Las opciones son las tablas de Detalles.
#'
#' @examples
#'
#' # Consulta las ediciones y sus tablas, sin descargar nada
#' ediciones = bases_importinegi("enadid")
#'
#' \dontrun{
#' # Descarga todas las tablas de la ENADID 2023, en una lista
#' tablas = enadid(year = 2023)
#'
#' # Descarga la tabla de migrantes
#' migrantes = enadid(2023, tabla = "migrantes")
#'
#' # Descarga dos tablas y extrae una
#' tablas = enadid(2023, tabla = c("hogares", "mujeres"))
#' hogares = tablas$hogares
#'
#' # Descarga las tablas de Jalisco
#' jalisco = enadid(2023, estado = "Jalisco")
#'
#' # Calcula la población de 1997, sin los jefes que viven en otro lugar
#' residentes = enadid(1997, tabla = "residentes")
#' residentes = residentes[!residentes$P3_6 %in% c("1", "2"), ]
#' sum(residentes$FAC_VIV)
#'
#' # Une a cada mujer la clase de su hogar
#' llave = attr(hogares, "llave")
#' mujeres = merge(tablas$mujeres, hogares[, c(llave, "CLS_HOG")], by = llave)
#'
#' # Consulta la dirección del descriptor de archivos
#' attr(migrantes, "descriptor")
#' }
#' @return Una lista con las tablas de la edición en formato data.frame, cada una con su nombre. Si en \code{tabla} se indica una sola tabla, un data.frame; si se indican varias, una lista con esas tablas, en el orden indicado. El resultado tiene los atributos \code{"fuente"}, \code{"descriptor"} y \code{"llave"} y, cuando el archivo incluye una nota del INEGI, \code{"nota"}.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las ediciones disponibles y cuánto pesan. \code{\link{catalogo_inegi}} para la documentación de la encuesta en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("enadid")} explica la función con ejemplos.
#' @export

enadid <- function(year, estado = NULL, tabla = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  enadid_obtener(year, estado, tabla)
}

# Encuesta Nacional de la Dinamica Demografica ---------------------------------
#
# El INEGI publica un zip nacional por edicion. Los 44 archivos de las seis primeras
# ediciones con microdatos se leyeron completos desde un navegador el 28 de diciembre
# de 2026. La de 2006 la levanto el Instituto Nacional de Salud Publica, y el INEGI no
# publica sus archivos.
#
#   1992  DBF. Los factores son texto. Siete archivos.
#   1997  DBF. Los factores son texto. Diez archivos: tres temas estan solo aqui.
#   2009  DBF. Los migrantes son solo los que se fueron a Estados Unidos.
#   2014  DBF. Desde esta edicion, las viviendas tienen su propio archivo.
#   2018  DBF. En la misma pagina estan los archivos de una prueba estadistica.
#   2023  CSV. El DBF corto a un digito una columna de dos (P8_1_14C) y dos nombres.
#
# Que ediciones y tablas hay, en que archivos vienen, su llave y la columna de la
# entidad lo dice el registro (enadid_bases y enadid_tablas). Las lee el motor comun de
# las encuestas (R/encuestas.R).
#
# El cuestionario de la mujer viene en dos archivos en todas las ediciones, con las
# mismas mujeres; en 2009, 2018 y 2023, en distinto orden.
#
# En tres tablas hay filas que ninguna columna distingue: varias personas de un hogar
# con el mismo numero (los migrantes de 1992 y 2009 y las defunciones de 1992). Se
# devuelven como vienen, y su llave es la del hogar (decision del autor, 28-dic-2026).

# Lo que el error de year agrega cuando se pide la edicion de 2006.
enadid_nota_year <- function(year) {
  if (year == 2006) {
    "El INEGI no publica los archivos de esa edici\u00f3n, que levant\u00f3 el Instituto Nacional de Salud P\u00fablica. "
  } else {
    ""
  }
}

# Lo que el error de tabla agrega cuando se piden las viviendas de una edicion que
# las publica con los hogares, y cuando se pide la anticoncepcion en 1997: asi se llama
# el archivo de 1992 que es parte de las mujeres, pero en 1997 hay ademas una tabla con
# la historia de uso.
enadid_pista_tabla <- function(escrita, tabla, year) {
  if (tabla == "viviendas") {
    paste0(" En ", year, ", el INEGI publica los datos de la vivienda en la tabla \"hogares\".")
  } else if (year == 1997 && encuesta_compacto(escrita) == "anticoncepcion") {
    " La historia de uso de anticonceptivos est\u00e1 en la tabla \"anticonceptivos\"."
  }
}

# Los factores de expansion son numeros en todas las ediciones. En los DBF de 1992 y
# 1997 son texto, y en los CSV el paquete lee todas las columnas como texto (decision
# del autor, 28-dic-2026).
enadid_factores <- function(datos) {
  encuesta_factores(datos, c("FVIV", "FMUJ", "FAC_VIV", "FAC_MUJ", "FAC_MUJER", "FAC_PER", "FAC_MOD", "FAC_HOG"))
}

# En 1992 y 1997, los residentes incluyen a los jefes del hogar que viven en otro lugar:
# los documentos del INEGI piden no contarlos en la poblacion. Las filas se conservan y
# un mensaje dice cuantas son (regla A-9, decision del autor, 28-dic-2026). Se cuentan en
# los datos que se devuelven: si el INEGI cambia el archivo, el mensaje deja de salir.
enadid_avisar_jefes <- function(resultado, pedidas, year) {
  columna <- c("1992" = "P3_5", "1997" = "P3_6")[as.character(year)]
  if (is.na(columna) || !"residentes" %in% pedidas) {
    return(invisible())
  }
  residentes <- if (is.data.frame(resultado)) resultado else resultado$residentes
  cuantos <- sum(residentes[[columna]] %in% c("1", "2"))
  if (cuantos > 0) {
    varios <- cuantos > 1
    cifra <- format(cuantos, big.mark = ",", decimal.mark = ".")
    message(
      "La tabla \"residentes\" de la ENADID de ", year, " incluye a ",
      if (varios) paste(cifra, "jefes del hogar que viven") else "un jefe del hogar que vive",
      " en otro lugar, y el INEGI no ", if (varios) "los" else "lo", " cuenta en la poblaci\u00f3n. Para calcularla, ",
      "quita las filas en que `", columna, "` es \"1\" o \"2\": ver ?enadid."
    )
  }
  invisible()
}

enadid_obtener <- function(year, estado, tabla) {
  ediciones <- encuesta_ediciones("enadid")
  if (nrow(ediciones) == 0) {
    detener("El registro de bases de datos no tiene los archivos de la ENADID.")
  }
  year <- validar_year(year, ediciones$year, "enadid", nota = enadid_nota_year)
  edicion <- as.list(ediciones[ediciones$year == year, , drop = FALSE])
  entidades <- encuesta_entidades(estado, "enadid")
  pedidas <- encuesta_validar_tabla(tabla, "enadid", year, pista = enadid_pista_tabla)
  entidades <- encuesta_elegir_entidades(entidades, "enadid", edicion, "la ENADID")
  resultado <- encuesta_leer("enadid", edicion, pedidas, entidades, ajustar = enadid_factores, unidad = "mujer")
  enadid_avisar_jefes(resultado, pedidas, year)
  resultado
}
