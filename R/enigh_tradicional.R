#' Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH), serie tradicional
#'
#' Descarga las tablas de la Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH) en su serie tradicional, de 1984 a 2014, y las devuelve como data.frame.
#'
#' La ENIGH provee información estadística sobre los ingresos y los gastos de los hogares en cuanto a su monto, procedencia y distribución, y sobre las características sociodemográficas y ocupacionales de sus integrantes. El INEGI la publica en tres series. La serie tradicional conserva la construcción original de las variables de ingreso y de gasto y tiene 15 ediciones: 1984, 1989, 1992, 1994, 1996, 1998, 2000, 2002, 2004, 2005, 2006, 2008, 2010, 2012 y 2014. La Nueva construcción presenta los levantamientos de 2008 a 2014 con otra construcción de las variables y se descarga con \code{\link{enigh_nc}}. Desde 2016 la encuesta se publica como Nueva serie, que se descarga con \code{\link{enigh_ns}}.
#'
#' Cada edición se publica en varias tablas, que cambian con el tiempo. El argumento \code{tabla} elige cuáles se descargan:
#' \describe{
#'   \item{\code{"concentrado"}}{Principales variables por hogar: una fila por hogar, con su factor de expansión y los agregados de ingreso y de gasto. Todas las ediciones.}
#'   \item{\code{"hogares"}}{Características de los hogares y, hasta 2010, de las viviendas que habitan. Todas las ediciones.}
#'   \item{\code{"viviendas"}}{Características de las viviendas. Ediciones de 2012 y 2014.}
#'   \item{\code{"poblacion"}}{Características sociodemográficas de los integrantes del hogar; hasta 2006 incluye también sus características ocupacionales. Todas las ediciones.}
#'   \item{\code{"trabajos"}}{Condición de actividad y trabajos de los integrantes del hogar de 12 años o más. Ediciones de 2008 a 2014.}
#'   \item{\code{"ingresos"}}{Ingresos y percepciones de capital de cada integrante del hogar. Todas las ediciones.}
#'   \item{\code{"gastos"}}{Gastos realizados por el hogar. Ediciones de 1984 a 2010.}
#'   \item{\code{"gastohogar"} y \code{"gastopersona"}}{Gastos del hogar y gastos de cada uno de sus integrantes. Ediciones de 2012 y 2014.}
#'   \item{\code{"gastodiario"} y \code{"gastoeducacion"}}{Gasto diario en alimentos, bebidas, tabaco y transporte público, y gastos en educación de cada integrante del hogar. Ediciones de 2008 y 2010.}
#'   \item{\code{"gastorecibo"} y \code{"gastocosto"}}{Gasto del último recibo pagado por los servicios de la vivienda y costo de los artículos comprados en abonos. Edición de 2010.}
#'   \item{\code{"gastotarjetas"}}{Gastos del hogar que se cubrieron con tarjeta de crédito bancaria o comercial. Ediciones de 2008 a 2014.}
#'   \item{\code{"erogaciones"}}{Erogaciones de capital del hogar. Ediciones de 1994 a 2014.}
#'   \item{\code{"nomonetario"}}{Ingresos no monetarios. Ediciones de 1984 a 2010.}
#'   \item{\code{"agro"} y \code{"noagro"}}{Negocios agropecuarios y negocios no agropecuarios de los hogares. Ediciones de 2008 a 2014.}
#' }
#'
#' \code{\link{bases_importinegi}} lista las tablas de cada edición sin descargar nada: \code{bases_importinegi("enigh_tradicional")}.
#'
#' La función toma la dirección de cada archivo del registro de archivos del INEGI que se distribuye con el paquete, descarga los archivos en una carpeta temporal y lee las tablas en formato DBF, el único en el que el INEGI publica las 15 ediciones. Una edición completa pesa entre 3 y 25 MB. El INEGI no publica un archivo por tabla: varias tablas vienen juntas en un mismo archivo (por ejemplo, las erogaciones con los gastos), que la función descarga una sola vez aunque se pidan varias de sus tablas. Requiere conexión a internet.
#'
#' @section Entidades federativas:
#' El INEGI no publica esta serie por entidad, y su muestra da resultados nacionales, no de cada entidad. Hasta 2006, la entidad de cada hogar se toma de \code{UBICA_GEO} del concentrado, que la función también descarga; desde 2008, de los dos primeros dígitos de \code{FOLIOVIV}.
#'
#' @section Cómo unir las tablas:
#' Las tablas de una edición se unen con el identificador del hogar. De 1984 a 2006 es la variable \code{FOLIO}; desde 2008 son dos variables, \code{FOLIOVIV} (la vivienda) y \code{FOLIOHOG} (el hogar dentro de la vivienda). Las tablas con una fila por persona traen además el número de renglón de la persona: \code{NUM_REN} hasta 2006 (\code{NUMREN} en 1992) y \code{NUMREN} desde 2008.
#'
#' Los nombres de las variables y sus códigos cambian de una edición a otra, así que las tablas de dos ediciones no se pueden apilar sin revisarlas. El INEGI describe las tablas y las variables de cada edición en su descriptor de archivos, cuya dirección queda en el atributo \code{"descriptor"} del resultado.
#'
#' @section Ponderadores:
#' El factor de expansión indica cuántos hogares representa cada hogar de la muestra, y las estimaciones deben usarlo. No está en todas las tablas. Hasta 2006 se llama \code{FACTOR} en la tabla de hogares y \code{HOG} en el concentrado; en 2008 y 2010, \code{FACTOR} en las dos tablas; en 2012 y 2014, \code{FACTOR_HOG} en hogares y en el concentrado, y \code{FACTOR_VIV} en viviendas. Para ponderar las tablas de personas, de ingresos o de gastos hay que unirles el factor con el identificador del hogar. Las variables del diseño muestral (\code{EST_DIS} y \code{UPM}), que sirven para calcular la precisión de las estimaciones, están en el concentrado desde la edición de 1992; las ediciones de 1984 y 1989 no las tienen.
#'
#' En la edición de 2000, las tablas de ingresos y de erogaciones traen además una columna \code{FACTOR} que no es el factor de hogares: difiere en casi todos los hogares, hasta en 11 por ciento. Las estimaciones deben usar el factor de hogares o el del concentrado.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas: el INEGI mezcla mayúsculas y minúsculas, y la función los unifica para que las tablas se puedan unir.
#'
#' Las columnas conservan el tipo que les da el INEGI en cada edición: las que el INEGI declara como texto se devuelven como texto, con sus ceros a la izquierda (los folios, las claves y la mayoría de los códigos), y las que declara como número, como número. La función no convierte los códigos a número, porque algunas columnas guardan varios códigos seguidos en un solo texto. Una misma variable puede ser texto en una edición y número en otra.
#'
#' Los datos que el INEGI deja en blanco o llena con asteriscos se devuelven como \code{NA}. Los códigos no se sustituyen por sus descripciones. Desde 2008, en algunas variables el INEGI usa un código de "no especificado": \code{-1} en las columnas numéricas y, en 2012 y 2014, \code{&} en las de texto; la función los deja como están. La función omite los registros que los archivos del INEGI marcan como borrados, que la documentación del INEGI tampoco cuenta.
#'
#' @param year Año del levantamiento de la encuesta en formato numérico. Es obligatorio. Los años disponibles son 1984, 1989, 1992, 1994, 1996, 1998, 2000, 2002, 2004, 2005, 2006, 2008, 2010, 2012 y 2014.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. La función descarga los archivos nacionales y conserva las filas de las entidades indicadas. Por omisión, todo el país.
#' @param tabla Tabla o tablas que se devuelven. Por omisión, \code{"concentrado"}, con un aviso. Las opciones son las tablas de Detalles; no todas existen en todas las ediciones.
#'
#' @examples
#'
#' # Consulta las tablas de cada edición, sin descargar nada
#' ediciones = bases_importinegi("enigh_tradicional")
#'
#' \dontrun{
#' # Descarga el concentrado de la ENIGH 2006, la tabla por omisión; un mensaje lo avisa
#' concentrado = enigh_tradicional(year = 2006)
#'
#' # Descarga dos tablas de la ENIGH 1994 y extrae una
#' tablas = enigh_tradicional(1994, tabla = c("poblacion", "ingresos"))
#' ingresos = tablas$ingresos
#'
#' # Descarga los ingresos de Jalisco
#' jalisco = enigh_tradicional(2006, estado = "Jalisco", tabla = "ingresos")
#'
#' # Une el factor de expansión de cada hogar a las personas de la ENIGH 2006
#' tablas = enigh_tradicional(2006, tabla = c("hogares", "poblacion"))
#' personas = merge(tablas$poblacion, tablas$hogares[, c("FOLIO", "FACTOR")], by = "FOLIO")
#'
#' # Consulta la dirección del descriptor de archivos de la edición
#' attr(concentrado, "descriptor")
#' }
#'
#' @return Si se indica una sola tabla, un data.frame. Si se indican varias, una lista con un data.frame por tabla, cada uno con el nombre de su tabla. El atributo \code{"fuente"} contiene la dirección de los archivos descargados y el atributo \code{"descriptor"}, la dirección del descriptor de archivos de la edición.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las tablas de cada edición y cuánto pesan. \code{\link{enigh_nc}} para la Nueva construcción de la ENIGH, de 2008 a 2014, y \code{\link{enigh_ns}} para la Nueva serie, de 2016 a 2024. \code{\link{catalogo_inegi}} para la documentación de la encuesta en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta del paquete, \code{vignette("importinegi")}, explica la función con ejemplos.
#' @export
enigh_tradicional <- function(year, estado = NULL, tabla = "concentrado") {
  if (missing(year)) {
    year <- NULL
  }
  enigh_obtener("enigh_tradicional", year, tabla, omision = missing(tabla), estado = estado)
}
