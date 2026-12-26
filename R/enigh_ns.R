#' Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH), Nueva serie
#'
#' Descarga los microdatos de la Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH) en su Nueva serie, desde 2016, de todo el país o de las entidades federativas que se indiquen, y los devuelve como data.frame.
#'
#' La ENIGH provee información estadística sobre los ingresos y los gastos de los hogares en cuanto a su monto, procedencia y distribución, y sobre las características sociodemográficas y ocupacionales de sus integrantes. El INEGI la publica en tres series. La Nueva serie comienza en 2016. Su diseño es distinto del de las ediciones anteriores: la muestra es mayor (de 70,000 a 91,000 hogares, según la edición) y su cobertura es nacional y por entidad federativa. El INEGI no la considera comparable con las ediciones de 2014 y anteriores.
#'
#' Las tablas continúan la estructura de la Nueva construcción de 2012 y 2014: las ediciones de 2016 y 2018 tienen las mismas doce tablas, con casi las mismas columnas, y desde 2020 hay cinco tablas más. El argumento \code{tabla} elige cuáles se descargan; las que no indican edición están en todas:
#' \describe{
#'   \item{\code{"concentrado"}}{Principales variables por hogar: una fila por hogar, con su factor de expansión y los agregados de ingreso y de gasto.}
#'   \item{\code{"viviendas"}}{Características de las viviendas.}
#'   \item{\code{"hogares"}}{Características de los hogares.}
#'   \item{\code{"poblacion"}}{Características sociodemográficas de los integrantes del hogar.}
#'   \item{\code{"trabajos"}}{Condición de actividad y trabajos de los integrantes del hogar de 12 años o más.}
#'   \item{\code{"ingresos"}}{Ingresos y percepciones financieras y de capital de cada integrante del hogar.}
#'   \item{\code{"ingresos_jcf"}}{Ingresos del programa Jóvenes Construyendo el Futuro. Desde 2020.}
#'   \item{\code{"gastohogar"} y \code{"gastopersona"}}{Gastos del hogar y gastos de cada uno de sus integrantes.}
#'   \item{\code{"gastotarjetas"}}{Gastos del hogar que se cubrieron con tarjeta de crédito bancaria o comercial.}
#'   \item{\code{"erogaciones"}}{Erogaciones de capital del hogar.}
#'   \item{\code{"agro"} y \code{"noagro"}}{Negocios agropecuarios y negocios no agropecuarios de los hogares.}
#'   \item{\code{"agroproductos"}, \code{"agroconsumo"} y \code{"agrogasto"}}{Productos de los negocios agrícolas del hogar; destino, cantidad y valor de los productos del negocio, y gastos del negocio. Desde 2020.}
#'   \item{\code{"noagroimportes"}}{Importe de los productos de los negocios no agrícolas del hogar. Desde 2020.}
#' }
#'
#' \code{\link{bases_importinegi}} lista las tablas de cada edición sin descargar nada: \code{bases_importinegi("enigh_ns")}.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga los archivos en una carpeta temporal y lee las tablas en formato DBF. Cada tabla viene en su propio archivo y todos los archivos son nacionales. La descarga del concentrado pesa de 11 a 16 MB y la de una edición completa, de 71 a 101 MB. La tabla \code{"gastohogar"} es mucho más grande que las demás (de 4.2 a 5.3 millones de filas; la de 2024 ocupa cerca de 1.2 GB de memoria): la función avisa antes de descargarla. Requiere conexión a internet.
#'
#' @section Entidades federativas:
#' El INEGI publica cada tabla en un solo archivo nacional, así que la función lo descarga completo aunque se indique una entidad. La entidad de cada fila se toma de los dos primeros dígitos de \code{FOLIOVIV}, que son la clave de la entidad en todas las tablas de la serie.
#'
#' @section Cómo unir las tablas:
#' Las tablas de una edición se unen con el identificador del hogar, que son dos variables: \code{FOLIOVIV} (la vivienda) y \code{FOLIOHOG} (el hogar dentro de la vivienda). La tabla de viviendas solo tiene \code{FOLIOVIV}. Las tablas de personas traen además el número de renglón de la persona, \code{NUMREN}; las de trabajos y negocios, el número del trabajo, \code{ID_TRABAJO}, y las tablas \code{"agroproductos"} y \code{"agroconsumo"}, el número del producto, \code{NUMPROD}. Estas variables se llaman igual en las cinco ediciones.
#'
#' Las tablas de dos ediciones no se pueden apilar sin revisarlas: por ejemplo, \code{UBICA_GEO} tiene 9 caracteres en 2016 y 5 desde 2018, y en 2024 \code{CLAVE} pasó de 4 a 6 caracteres. El INEGI describe las variables de cada edición en su descriptor de archivos, cuya dirección queda en el atributo \code{"descriptor"} del resultado.
#'
#' @section Ponderadores:
#' El factor de expansión indica cuántos hogares representa cada hogar de la muestra, y las estimaciones deben usarlo. Se llama \code{FACTOR} en toda la serie. De 2016 a 2020 está en la tabla de viviendas y en el concentrado; desde 2022 está también en las tablas de hogares, población, trabajos, ingresos, gastohogar y gastopersona. Para ponderar una tabla que no lo trae hay que unirle el factor del concentrado con el identificador del hogar. Las variables del diseño muestral (\code{EST_DIS} y \code{UPM}), que sirven para calcular la precisión de las estimaciones, están en las mismas tablas que el factor. En las ediciones de 2016 y 2018, el factor es el que el INEGI actualizó en noviembre de 2021 con la estimación de población de su Marco de Muestreo de Viviendas.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas, como en las otras dos series. El INEGI los publica en minúsculas en esta serie; \code{names(tabla) = tolower(names(tabla))} los devuelve a minúsculas. De 2016 a 2022, cuatro nombres llegan recortados a 10 caracteres, el límite del formato DBF: \code{ANIO_PICKU} y \code{ANIO_CARRE} en hogares, y \code{COMBUSTIBL} y \code{MEDIDOR_LU} en viviendas.
#'
#' Las columnas conservan el tipo que les da el INEGI: las que declara como texto se devuelven como texto, con sus ceros a la izquierda (los folios, las claves y la mayoría de los códigos), y las que declara como número, como número.
#'
#' Los datos que el INEGI deja en blanco se devuelven como \code{NA}. Los códigos no se sustituyen por sus descripciones. En algunas variables el INEGI usa un código de "no especificado": \code{&} en las columnas de texto y \code{-1} en las numéricas. La función los deja como están.
#'
#' @param year Año del levantamiento de la encuesta en formato numérico. Es obligatorio. Los años disponibles, desde 2016, se consultan con \code{bases_importinegi("enigh_ns")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. La función descarga el archivo nacional y conserva las filas de las entidades indicadas. Por omisión, todo el país.
#' @param tabla Tabla o tablas que se devuelven, en formato alfanumérico. Por omisión, \code{"concentrado"}; en ese caso la función avisa qué tabla descarga y cuáles son las demás tablas de la edición. Las opciones son: \code{"concentrado"}, \code{"viviendas"}, \code{"hogares"}, \code{"poblacion"}, \code{"trabajos"}, \code{"ingresos"}, \code{"ingresos_jcf"}, \code{"gastohogar"}, \code{"gastopersona"}, \code{"gastotarjetas"}, \code{"erogaciones"}, \code{"agro"}, \code{"agroproductos"}, \code{"agroconsumo"}, \code{"agrogasto"}, \code{"noagro"} y \code{"noagroimportes"}. Cinco de ellas existen solo desde 2020 (ver Detalles).
#'
#' @examples
#'
#' # Consulta las tablas de cada edición, sin descargar nada
#' ediciones = bases_importinegi("enigh_ns")
#'
#' \dontrun{
#' # Descarga el concentrado de la ENIGH 2024, la tabla por omisión; un mensaje lo avisa
#' concentrado = enigh_ns(year = 2024)
#'
#' # Descarga el concentrado de los hogares de Jalisco
#' jalisco = enigh_ns(year = 2024, estado = "Jalisco", tabla = "concentrado")
#'
#' # Descarga dos tablas de la ENIGH 2022 y extrae una
#' tablas = enigh_ns(year = 2022, tabla = c("poblacion", "ingresos"))
#' ingresos = tablas$ingresos
#'
#' # Une el factor de expansión de cada hogar a las personas de la ENIGH 2020,
#' # cuya tabla de población no lo trae
#' tablas = enigh_ns(year = 2020, tabla = c("concentrado", "poblacion"))
#' factores = tablas$concentrado[, c("FOLIOVIV", "FOLIOHOG", "FACTOR")]
#' personas = merge(tablas$poblacion, factores, by = c("FOLIOVIV", "FOLIOHOG"))
#'
#' # Consulta la dirección del descriptor de archivos de la edición
#' attr(concentrado, "descriptor")
#' }
#'
#' @return Si se indica una sola tabla, un data.frame. Si se indican varias, una lista con un data.frame por tabla, cada uno con el nombre de su tabla. El atributo \code{"fuente"} contiene la dirección de los archivos descargados y el atributo \code{"descriptor"}, la dirección del descriptor de archivos de la edición.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las tablas de cada edición y cuánto pesan. \code{\link{enigh_nc}} para la Nueva construcción de la ENIGH, de 2008 a 2014, y \code{\link{enigh_tradicional}} para la serie tradicional, de 1984 a 2014. \code{\link{catalogo_inegi}} para la documentación de la encuesta en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("enigh")} explica la función con ejemplos.
#' @export

enigh_ns <- function(year, estado = NULL, tabla = "concentrado") {
  if (missing(year)) {
    year <- NULL
  }
  enigh_obtener("enigh_ns", year, tabla, omision = missing(tabla), estado = estado)
}
