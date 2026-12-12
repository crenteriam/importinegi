#' Encuesta Nacional de Ingresos y Gastos de los Hogares, Nueva construcción
#'
#' Descarga las tablas de la Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH) en su Nueva construcción, de 2008 a 2014, y las devuelve como data.frame.
#'
#' La ENIGH provee información estadística sobre los ingresos y los gastos de los hogares en cuanto a su monto, procedencia y distribución, y sobre las características sociodemográficas y ocupacionales de sus integrantes. El INEGI la publica en tres series. La Nueva construcción presenta los levantamientos de 2008, 2010, 2012 y 2014 con las variables de ingreso y de gasto construidas conforme a las recomendaciones de la ONU (la 17a Conferencia Internacional de Estadísticos del Trabajo y el Grupo de Canberra). Es la construcción que usa el Módulo de Condiciones Socioeconómicas de la ENIGH, fuente de la medición de la pobreza del CONEVAL. Son las mismas entrevistas que las de la serie tradicional de esos años, que se descarga con \code{\link{enigh_tradicional}}.
#'
#' Cinco tablas cambian respecto de la serie tradicional: el concentrado, los ingresos, las erogaciones y los negocios agropecuarios y no agropecuarios. Las demás tienen la misma estructura y el mismo número de filas en las dos series.
#'
#' Cada edición se publica en varias tablas, que cambian con el tiempo, y tiene las mismas tablas, con los mismos nombres, que la edición del mismo año de la serie tradicional. El argumento \code{tabla} elige cuáles se descargan; las que no indican edición están en las cuatro:
#' \describe{
#'   \item{\code{"concentrado"}}{Principales variables por hogar: una fila por hogar, con su factor de expansión y los agregados de ingreso y de gasto.}
#'   \item{\code{"hogares"}}{Características de los hogares y, en 2008 y 2010, de las viviendas que habitan.}
#'   \item{\code{"viviendas"}}{Características de las viviendas. Ediciones de 2012 y 2014.}
#'   \item{\code{"poblacion"}}{Características sociodemográficas de los integrantes del hogar.}
#'   \item{\code{"trabajos"}}{Condición de actividad y trabajos de los integrantes del hogar de 12 años o más.}
#'   \item{\code{"ingresos"}}{Ingresos y percepciones de capital de cada integrante del hogar.}
#'   \item{\code{"gastos"}}{Gastos realizados por el hogar. Ediciones de 2008 y 2010.}
#'   \item{\code{"gastohogar"} y \code{"gastopersona"}}{Gastos del hogar y gastos de cada uno de sus integrantes. Ediciones de 2012 y 2014.}
#'   \item{\code{"gastodiario"} y \code{"gastoeducacion"}}{Gasto diario en alimentos, bebidas, tabaco y transporte público, y gastos en educación de cada integrante del hogar. Ediciones de 2008 y 2010.}
#'   \item{\code{"gastorecibo"} y \code{"gastocosto"}}{Gasto del último recibo pagado por los servicios de la vivienda y costo de los artículos comprados en abonos. Edición de 2010.}
#'   \item{\code{"gastotarjetas"}}{Gastos del hogar que se cubrieron con tarjeta de crédito bancaria o comercial.}
#'   \item{\code{"erogaciones"}}{Erogaciones de capital del hogar.}
#'   \item{\code{"nomonetario"}}{Ingresos (o gastos) no monetarios del hogar y de sus integrantes. Ediciones de 2008 y 2010.}
#'   \item{\code{"agro"} y \code{"noagro"}}{Negocios agropecuarios y negocios no agropecuarios de los hogares.}
#' }
#'
#' \code{\link{bases_importinegi}} lista las tablas de cada edición sin descargar nada: \code{bases_importinegi("enigh_nc")}.
#'
#' La función toma la dirección de cada archivo del registro de archivos del INEGI que se distribuye con el paquete, descarga los archivos en una carpeta temporal y lee las tablas en formato DBF. Cada tabla viene en su propio archivo y una edición completa pesa entre 8 y 25 MB. La excepción es la tabla \code{"noagro"} de 2010: el archivo DBF del INEGI contiene una copia de la tabla \code{"agro"}, así que la función la lee del archivo CSV y le da a cada columna el tipo que el INEGI declara para ella. Requiere conexión a internet.
#'
#' @section Entidades federativas:
#' El INEGI no publica esta serie por entidad, y su muestra da resultados nacionales, no de cada entidad. La entidad de cada fila son los dos primeros dígitos de \code{FOLIOVIV}.
#'
#' @section Cómo unir las tablas:
#' Las tablas de una edición se unen con el identificador del hogar, que son dos variables: \code{FOLIOVIV} (la vivienda) y \code{FOLIOHOG} (el hogar dentro de la vivienda). La tabla de viviendas solo tiene \code{FOLIOVIV}. Las tablas con una fila por persona traen además el número de renglón de la persona, \code{NUMREN}, y las de trabajos y negocios, el número del trabajo: \code{NUMTRAB} en 2008 y 2010, e \code{ID_TRABAJO} en 2012 y 2014.
#'
#' Las tablas de dos ediciones no se pueden apilar sin revisarlas: en el concentrado, el INEGI cambió el nombre de unas 50 variables entre 2010 y 2012 (\code{INGCOR} pasó a ser \code{ING_COR}); las ediciones de 2012 y 2014 tienen las mismas columnas. El INEGI describe las variables de cada edición en su descriptor de archivos, cuya dirección queda en el atributo \code{"descriptor"} del resultado.
#'
#' @section Ponderadores:
#' El factor de expansión indica cuántos hogares representa cada hogar de la muestra, y las estimaciones deben usarlo. No está en todas las tablas. En 2008 y 2010 se llama \code{FACTOR} y está en la tabla de hogares y en el concentrado; en 2012 y 2014 se llama \code{FACTOR_HOG} en hogares y en el concentrado, y \code{FACTOR_VIV} en viviendas. Para ponderar las tablas de personas, de ingresos o de gastos hay que unirles el factor con el identificador del hogar. Las variables del diseño muestral (\code{EST_DIS} y \code{UPM}), que sirven para calcular la precisión de las estimaciones, están en hogares y en el concentrado en 2008 y 2010, y en viviendas y en el concentrado en 2012 y 2014.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas: el INEGI mezcla mayúsculas y minúsculas, y la función los unifica para que las tablas se puedan unir. Cuatro nombres llegan recortados a 10 caracteres, el límite del formato DBF: \code{ANIO_PICKU} y \code{ANIO_CARRE} en hogares, y \code{COMBUSTIBL} y \code{MEDIDOR_LU} en viviendas, en las ediciones de 2012 y 2014.
#'
#' Las columnas conservan el tipo que les da el INEGI en cada edición: las que el INEGI declara como texto se devuelven como texto, con sus ceros a la izquierda (los folios, las claves y, desde 2010, la mayoría de los códigos), y las que declara como número, como número. En la edición de 2008 casi todos los códigos son números. Una misma variable puede ser número en una edición y texto en otra.
#'
#' Los datos que el INEGI deja en blanco o llena con asteriscos se devuelven como \code{NA}. Los códigos no se sustituyen por sus descripciones. En algunas variables el INEGI usa un código de "no especificado": \code{-1} en las columnas numéricas y, en 2012 y 2014, \code{&} en las de texto. La función los deja como están.
#'
#' @param year Año del levantamiento de la encuesta en formato numérico. Es obligatorio. Los años disponibles son 2008, 2010, 2012 y 2014.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. La función descarga los archivos nacionales y conserva las filas de las entidades indicadas. Por omisión, todo el país.
#' @param tabla Tabla o tablas que se devuelven. Por omisión, \code{"concentrado"}, con un aviso. Las opciones son las tablas de Detalles; no todas existen en todas las ediciones.
#'
#' @examples
#'
#' # Consulta las tablas de cada edición, sin descargar nada
#' ediciones = bases_importinegi("enigh_nc")
#'
#' \dontrun{
#' # Descarga el concentrado de la ENIGH 2014, la tabla por omisión; un mensaje lo avisa
#' concentrado = enigh_nc(year = 2014)
#'
#' # Descarga dos tablas de la ENIGH 2010 y extrae una
#' tablas = enigh_nc(2010, tabla = c("poblacion", "ingresos"))
#' ingresos = tablas$ingresos
#'
#' # Descarga los hogares de Jalisco
#' jalisco = enigh_nc(2014, estado = "Jalisco", tabla = "hogares")
#'
#' # Une el factor de expansión de cada hogar a las personas
#' tablas = enigh_nc(2014, tabla = c("hogares", "poblacion"))
#' factores = tablas$hogares[, c("FOLIOVIV", "FOLIOHOG", "FACTOR_HOG")]
#' personas = merge(tablas$poblacion, factores, by = c("FOLIOVIV", "FOLIOHOG"))
#'
#' # Consulta la dirección del descriptor de archivos de la edición
#' attr(concentrado, "descriptor")
#' }
#'
#' @return Si se indica una sola tabla, un data.frame. Si se indican varias, una lista con un data.frame por tabla, cada uno con el nombre de su tabla. El atributo \code{"fuente"} contiene la dirección de los archivos descargados y el atributo \code{"descriptor"}, la dirección del descriptor de archivos de la edición.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las tablas de cada edición y cuánto pesan. \code{\link{enigh_tradicional}} para la serie tradicional de la ENIGH, de 1984 a 2014, y \code{\link{enigh_ns}} para la Nueva serie, de 2016 a 2024. \code{\link{catalogo_inegi}} para la documentación de la encuesta en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta del paquete, \code{vignette("importinegi")}, explica la función con ejemplos.
#' @export
enigh_nc <- function(year, estado = NULL, tabla = "concentrado") {
  if (missing(year)) {
    year <- NULL
  }
  enigh_obtener("enigh_nc", year, tabla, omision = missing(tabla), estado = estado)
}
