#' Encuesta Nacional de Inclusión Financiera (ENIF)
#'
#' Descarga los microdatos de una edición de la Encuesta Nacional de Inclusión Financiera (ENIF), desde 2012, y devuelve sus tablas como data.frame.
#'
#' La ENIF mide el acceso de la población adulta a los productos y servicios financieros, como las cuentas de ahorro, los créditos, los seguros y las cuentas para el retiro, y el uso que hace de ellos. El INEGI la levanta cada tres años desde 2012, con la Comisión Nacional Bancaria y de Valores. Todas las ediciones son representativas del país y de sus localidades urbanas (de 15,000 habitantes o más) y rurales y, desde 2018, de seis regiones. Ninguna es representativa de cada entidad federativa.
#'
#' Cada edición se publica en varias tablas, que se eligen con el argumento \code{tabla}:
#' \describe{
#'   \item{\code{"viviendas"}}{Número de residentes y de hogares de cada vivienda y, desde 2021, sus cuartos y baños y si tiene automóvil e internet.}
#'   \item{\code{"hogares"}}{Número de personas de cada hogar que tienen un trabajo remunerado. Desde 2021.}
#'   \item{\code{"residentes"}}{Características sociodemográficas: una fila por residente, de cualquier edad.}
#'   \item{\code{"modulo"}}{Cuestionario sobre los productos y servicios financieros: una fila por hogar, la de la persona elegida al azar para responder.}
#' }
#'
#' Hasta 2018, el INEGI publica ese cuestionario dividido en dos archivos (tres en 2015), con las mismas personas. La función los une en una sola tabla y lo avisa con un mensaje. \code{bases_importinegi("enif")} lista las ediciones y sus tablas sin descargar nada.
#'
#' La función toma la dirección del archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga el archivo nacional de la edición (de 0.5 a 3 MB) en una carpeta temporal y lee las tablas en formato DBF, hasta 2018, o CSV, desde 2021. Las tablas de una edición ocupan de 18 a 62 MB de memoria. Requiere conexión a internet.
#'
#' @section Entidades federativas:
#' El INEGI publica la entidad desde 2024, en la variable \code{ENT} de la tabla \code{"viviendas"}. Desde esa edición, \code{estado} conserva las filas de las entidades indicadas, y las demás tablas toman la entidad de su vivienda. En las anteriores, la función devuelve la base completa, con todo el país, y lo avisa.
#'
#' La muestra no está diseñada para dar resultados por entidad, tampoco la de 2024: las estimaciones de una sola entidad son poco precisas. Los resultados se pueden separar por región (\code{REGION}, desde 2018) y por tamaño de localidad (\code{TLOC}; \code{TL} en 2012), con variables que están en todas las tablas, menos en \code{"hogares"}.
#'
#' @section Cómo unir las tablas:
#' Las tablas de una edición se unen con las columnas que identifican a la vivienda, al hogar y a la persona. La vivienda se identifica con \code{VIV_SEL} y otra columna, que depende de la edición; el hogar, con las de la vivienda y \code{HOGAR}, y la persona, con las del hogar y \code{N_REN}, que en \code{"modulo"} de 2012 y 2015 se llama \code{R_SEL}. La otra columna de la vivienda es:
#' \describe{
#'   \item{2012}{\code{CONTROL}.}
#'   \item{2015 y 2018}{\code{UPM}.}
#'   \item{Desde 2021}{\code{FOLIO}.}
#' }
#'
#' El atributo \code{"llave"} del resultado indica las columnas que identifican cada fila.
#'
#' Algunos hogares no tienen una persona elegida, casi siempre porque ninguno de sus integrantes tiene la edad que pide la encuesta: son 203 en 2012 y 589 en 2018.
#'
#' @section Ponderadores:
#' El factor de expansión indica cuántas viviendas, hogares o personas representa cada fila de la muestra, y las estimaciones deben usar el de la propia tabla:
#' \describe{
#'   \item{\code{"viviendas"}}{\code{FAC_VIV}, y \code{FACTOR} en 2015.}
#'   \item{\code{"hogares"}}{\code{FAC_HOG}.}
#'   \item{\code{"residentes"}}{\code{FAC_VIV} en 2012, \code{FACTOR} en 2015 y \code{FAC_HOG} desde 2018.}
#'   \item{\code{"modulo"}}{\code{FAC_PER}, y \code{FAC_ELE} en 2021.}
#' }
#'
#' Hasta 2018 no hay tabla de hogares: se cuentan con una sola fila de cada uno en \code{"residentes"}, como muestra la viñeta.
#'
#' Las variables del diseño muestral, que sirven para calcular la precisión de las estimaciones, son el estrato (\code{EST_DIS}) y la unidad primaria de muestreo (\code{UPM_DIS}), y están en todas las tablas.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas. Los factores de expansión son números y casi todas las demás columnas son texto, con sus ceros a la izquierda. Los datos que el INEGI deja en blanco se devuelven como \code{NA}. Los códigos no se sustituyen por sus descripciones, y los de "no sabe" y "no especificado" se conservan. Las variables se describen en el descriptor de archivos del INEGI, cuya dirección está en el atributo \code{"descriptor"} del resultado.
#'
#' En 2012, el sexo y la edad de la persona elegida solo están en \code{"residentes"}. Desde 2021, la escolaridad de \code{"residentes"} (\code{NIV} y \code{GRA}) es solo la de la jefa o el jefe del hogar; la de la persona elegida está en \code{"modulo"}.
#'
#' @section Cómo se levantó:
#' Hasta 2018, la persona elegida tiene de 18 a 70 años; desde 2021, 18 años o más. Según el INEGI, las ediciones son comparables si se conserva solo a las personas de 18 a 70 años, con la variable \code{EDAD} en 2021 y \code{EDAD_V} en 2024, como en los ejemplos.
#'
#' Las preguntas cambian de número entre ediciones: la de la cuenta de ahorro, por ejemplo, es \code{P5_3} en 2012, \code{P5_4} en 2015, \code{P5_9_1} a \code{P5_9_8} en 2018 y \code{P5_4_1} a \code{P5_4_9} desde 2021. La viñeta dice con qué variables se calcula cada producto financiero.
#'
#' La Encuesta Nacional sobre Salud Financiera (ENSAFI) y la Encuesta Nacional sobre las Finanzas de los Hogares (ENFIH) son otros proyectos, y la función no los descarga.
#'
#' @param year Año del levantamiento de la encuesta en formato numérico. Es obligatorio. Los años disponibles, desde 2012, se consultan con \code{bases_importinegi("enif")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param estado Entidad federativa, en las ediciones que la publican, desde 2024 (ver la sección Entidades federativas). Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. La función descarga el archivo nacional y conserva las filas de las entidades indicadas. Por omisión, todo el país.
#' @param tabla Tabla o tablas que se devuelven. Por omisión, todas las de la edición. Las opciones son \code{"viviendas"}, \code{"hogares"} (desde 2021), \code{"residentes"} y \code{"modulo"}.
#'
#' @examples
#'
#' # Consulta las ediciones y sus tablas, sin descargar nada
#' ediciones = bases_importinegi("enif")
#'
#' \dontrun{
#' # Descarga todas las tablas de la ENIF 2024, en una lista
#' tablas = enif(year = 2024)
#'
#' # Descarga la tabla de la persona elegida
#' modulo = enif(2024, tabla = "modulo")
#'
#' # Descarga dos tablas y extrae una
#' tablas = enif(2024, tabla = c("viviendas", "modulo"))
#' viviendas = tablas$viviendas
#'
#' # Descarga las tablas de Jalisco
#' jalisco = enif(2024, estado = "Jalisco")
#'
#' # Calcula el porcentaje de personas de 18 a 70 años con una cuenta de ahorro
#' adultos = modulo[as.numeric(modulo$EDAD_V) <= 70, ]
#' cuenta = rowSums(adultos[, paste0("P5_4_", 1:9)] == "1", na.rm = TRUE) > 0
#' 100 * weighted.mean(cuenta, adultos$FAC_PER)
#'
#' # Une a cada persona elegida el acceso a internet de su vivienda
#' llave = attr(viviendas, "llave")
#' personas = merge(modulo, viviendas[, c(llave, "P0_4_2")], by = llave)
#'
#' # Consulta la dirección del descriptor de archivos
#' attr(modulo, "descriptor")
#' }
#' @return Una lista con las tablas de la edición en formato data.frame, cada una con su nombre. Si en \code{tabla} se indica una sola tabla, un data.frame; si se indican varias, una lista con esas tablas, en el orden indicado. El resultado tiene los atributos \code{"fuente"}, \code{"descriptor"} y \code{"llave"}.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las ediciones disponibles y cuánto pesan. \code{\link{catalogo_inegi}} para la documentación de la encuesta en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("enif")} explica la función con ejemplos.
#' @export

enif <- function(year, estado = NULL, tabla = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  enif_obtener(year, estado, tabla)
}

# Encuesta Nacional de Inclusion Financiera ------------------------------------
#
# La hacen la Comision Nacional Bancaria y de Valores y el INEGI, que publica un zip
# nacional por edicion. Las 21 tablas de las cinco primeras se leyeron completas desde un
# navegador el 28 de diciembre de 2026: la llave identifica cada fila en todas.
#
#   2012  DBF. El cuestionario de la persona elegida, en dos archivos y en distinto orden.
#   2015  DBF. En tres archivos. Los factores son texto y hay respuestas abiertas.
#   2018  DBF. En dos archivos.
#   2021  CSV. Desde esta edicion, en un archivo. Hay una tabla de hogares, y la encuesta
#         incluye a personas de 71 años y mas.
#   2024  CSV. La unica que publica la entidad, y solo en las viviendas.
#
# Que ediciones y tablas hay, en que archivos vienen, su llave y de donde sale la entidad
# lo dice el registro (enif_bases y enif_tablas). Las lee el motor comun de las encuestas
# (R/encuestas.R).
#
# Antes de 2024, ni las columnas ni los documentos del INEGI dan la entidad: `estado`
# devuelve todo el pais y lo avisa (regla E-7, decision del autor, 28-dic-2026).

# Lo que el error de tabla agrega cuando se piden los hogares de una edicion que no los
# publica aparte.
enif_pista_tabla <- function(escrita, tabla, year) {
  if (tabla == "hogares") {
    paste0(" En ", year, ", el INEGI no la publica: los hogares se cuentan con \"residentes\".")
  }
}

# Los factores de expansion son numeros en todas las ediciones. En los DBF de 2015 son
# texto, y en los CSV el paquete lee todas las columnas como texto.
enif_factores <- function(datos) {
  encuesta_factores(datos, c("FACTOR", "FAC_VIV", "FAC_HOG", "FAC_PER", "FAC_ELE"))
}

enif_obtener <- function(year, estado, tabla) {
  encuesta_obtener(
    "enif", year, estado, tabla, ajustar = enif_factores, tema = "la persona elegida", pista = enif_pista_tabla
  )
}
