#' Censo de Población y Vivienda
#'
#' Descarga las bases de datos de los Censos de Población y Vivienda del INEGI, desde el de 1990, y las devuelve como data.frame.
#'
#' El Censo de Población y Vivienda se levanta cada diez años y enumera a toda la población del país y sus viviendas. Una sola función da acceso a todas las bases de datos de cada censo. El argumento \code{base} elige cuál:
#' \describe{
#'   \item{\code{"iter"}}{Principales resultados por localidad (ITER). Desde 1990. Tiene archivo nacional.}
#'   \item{\code{"ageb"}}{Principales resultados por AGEB y manzana urbana. Desde 2010. Se publica por entidad.}
#'   \item{\code{"muestra"}}{Microdatos de la muestra censal, desde 1990. A partir de 2000, la muestra está formada por las viviendas que respondieron el cuestionario ampliado. En 1990 no hubo cuestionario ampliado: la muestra es un extracto del 10 por ciento de las viviendas particulares, tomado del archivo completo del censo. Se publica por entidad (el archivo nacional de 2020 no se usa: R no puede descomprimirlo).}
#'   \item{\code{"localidades"}}{Resultados sobre las características de las localidades pequeñas (con menos de 5 mil habitantes en 2010 y de 2,500 en 2020). Desde 2010. Tiene archivo nacional.}
#'   \item{\code{"entorno"}}{Resultados sobre infraestructura y características del entorno urbano, por manzana. Desde 2010. Se publica por entidad; en 2020 también hay archivo nacional y una segunda tabla, por vialidad (ver el argumento \code{tabla}).}
#' }
#'
#' Los Conteos de Población y Vivienda (1995 y 2005) se descargan con \code{\link{cpv_conteo}} y las Encuestas Intercensales, con \code{\link{cpv_intercensal}}.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga los archivos en una carpeta temporal y los lee. Hasta 2010 lee los archivos en formato DBF; en 2020, en formato CSV. Requiere conexión a internet.
#'
#' Algunas descargas son grandes. Antes de descargar varios archivos, la función indica cuánto pesan en total. Por ejemplo, la muestra del Censo 2010 de las 32 entidades pesa cerca de 350 MB. El tamaño de cada base se puede consultar antes con \code{\link{bases_importinegi}}.
#'
#' @section Entidades federativas:
#' Con varias entidades, la función descarga el archivo de cada una y los combina en una sola tabla. Con \code{"nacional"}, descarga el archivo nacional o, si el INEGI publica la base solo por entidad, las 32 entidades. Si no se indica \code{estado} en la muestra, en el entorno urbano o en una base que se publica solo por entidad, descarga Aguascalientes y avisa cuánto pesaría la descarga de todo el país.
#'
#' @section Niveles de agregación:
#' Las bases \code{"iter"} y \code{"ageb"} mezclan filas de detalle con filas de totales. El INEGI identifica los totales con claves en ceros: municipio \code{"000"} para el total de la entidad, localidad \code{"0000"} para el total del municipio, AGEB \code{"0000"} para el total de la localidad urbana y manzana \code{"000"} para el total del AGEB. El argumento \code{nivel} elige qué filas se conservan; por omisión, solo las de mayor detalle (localidades en \code{"iter"}, manzanas en \code{"ageb"}).
#'
#' En el ITER, las filas con clave de localidad \code{"9998"} y \code{"9999"} son agregados de las localidades de una y de dos viviendas. No son localidades, así que solo se incluyen con \code{nivel = "todos"}.
#'
#' @section Cómo unir las tablas:
#' En la muestra de 2010 y de 2020, la columna \code{ID_VIV} identifica a cada vivienda en las tres tablas: con ella se unen las personas y los migrantes con su vivienda. En la de 2000 no hay un identificador único: la vivienda y el hogar se identifican con \code{ENT}, \code{MUN}, \code{LOC}, \code{NUMVIV} y \code{NUMHOG}. La muestra de 1990 se publica en una sola tabla, con una fila por persona y las características de su vivienda.
#'
#' @section Ponderadores:
#' En la muestra de 2000, 2010 y 2020, cada registro trae su factor de expansión (\code{FACTOR}), que indica cuántas personas o viviendas representa; las estimaciones deben usarlo. Las variables del diseño muestral (\code{ESTRATO} y \code{UPM}) sirven para calcular su precisión. La muestra de 1990 no trae factor de expansión: como se tomó 1 de cada 10 viviendas, cada vivienda de la muestra representa a 10 viviendas y cada persona, a 10 personas.
#'
#' @section Contenido de las tablas:
#' Las columnas conservan los nombres que les da el INEGI, en mayúsculas. Las claves geográficas (entidad, municipio, localidad, AGEB y manzana) son texto y conservan los ceros a la izquierda (\code{"09"}, \code{"001"}). Las columnas que solo contienen números se convierten a número, salvo las que tienen valores con ceros a la izquierda (\code{"0020"}), que se conservan como texto porque suelen ser códigos. En la muestra, esas columnas también se convierten a número (la edad \code{"008"} pasa a ser \code{8}), salvo los identificadores (de vivienda o persona) y las variables del diseño muestral. Una columna de códigos puede ser número con una entidad y texto con otra: conviene pedir en una sola llamada las entidades que se van a combinar.
#'
#' Las coordenadas (\code{LONGITUD} y \code{LATITUD}) se conservan como texto, porque el INEGI las escribe en grados, minutos y segundos: sin separadores hasta 2010 y con símbolos en 2020. La altitud (\code{ALTITUD}) siempre se devuelve como número: \code{"0020"} pasa a ser \code{20} y \code{"00-2"}, \code{-2}. El ITER de 1990 no trae altitud ni coordenadas.
#'
#' En las bases \code{"iter"}, \code{"ageb"} y \code{"localidades"}, los datos que el INEGI reserva por confidencialidad (\code{"*"}), marca como no disponibles (\code{"N/D"}) o no puede calcular (\code{"N/A"}, en 2020) se convierten en \code{NA}. En \code{"localidades"} se convierte además \code{"NA"} (no aplica); \code{"NE"} (no especificado) y \code{"NDAI"} (no disponible por ausencia de informante) se conservan como texto. La función también convierte en \code{NA} el texto \code{"NULL"}.
#'
#' @param year Año del censo en formato numérico. Es obligatorio. Los años disponibles, desde 1990, se consultan con \code{bases_importinegi("cpv_censo")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param base Base de datos que se descarga: \code{"iter"} (por omisión), \code{"ageb"}, \code{"muestra"}, \code{"localidades"} o \code{"entorno"}. No todas las bases existen para todos los censos (ver Detalles).
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. \code{"nacional"} devuelve la base de todo el país. Por omisión, \code{"nacional"} en las bases con archivo nacional y \code{"Aguascalientes"} en la muestra, en el entorno urbano y en las bases que se publican solo por entidad.
#' @param tabla Tabla o tablas que se devuelven, en las bases que tienen varias. Por omisión, la primera, con un aviso. Las opciones son: en \code{"muestra"}, salvo la de 1990, \code{"personas"}, \code{"viviendas"} y \code{"migrantes"}; en \code{"entorno"} de 2020, \code{"manzanas"} y \code{"vialidades"}.
#' @param nivel Solo para las bases \code{"iter"} y \code{"ageb"}: niveles de agregación que se conservan. En \code{"iter"}: \code{"nacional"}, \code{"entidad"}, \code{"municipio"} y \code{"localidad"}; en \code{"ageb"}: \code{"entidad"}, \code{"municipio"}, \code{"localidad"}, \code{"ageb"} y \code{"manzana"}. Acepta varios niveles, o \code{"todos"} para conservar todas las filas. Por omisión, el nivel de mayor detalle, con un aviso.
#'
#' @examples
#'
#' # Bases de datos disponibles, con sus años y su tamaño
#' bases_importinegi("cpv_censo")
#'
#' \dontrun{
#' # Principales resultados por localidad (ITER) del Censo 2010, todo el país
#' iter = cpv_censo(2010)
#'
#' # ITER de Colima: solo los totales de la entidad y de sus municipios
#' colima = cpv_censo(2010, estado = "Colima", nivel = c("entidad", "municipio"))
#'
#' # Resultados por manzana urbana de Jalisco
#' manzanas = cpv_censo(2010, base = "ageb", estado = "Jalisco")
#'
#' # Personas y viviendas de la muestra del Censo 2010 en dos entidades
#' muestra = cpv_censo(2010, base = "muestra", estado = c("Colima", "Nayarit"),
#' tabla = c("personas", "viviendas"))
#'
#' # Resultados sobre las localidades pequeñas del Censo 2020, todo el país
#' localidades = cpv_censo(2020, base = "localidades")
#'
#' # Estima la población de Colima con la muestra del Censo 2020
#' personas = cpv_censo(2020, base = "muestra", estado = "Colima")
#' sum(personas$FACTOR)
#'
#' # Dirección de los archivos que se descargaron
#' attr(iter, "fuente")
#' }
#'
#' @return Un data.frame o, con varias tablas, una lista con un data.frame por tabla. El atributo \code{"fuente"} contiene la dirección de los archivos descargados. Hasta 2010, cada tabla lleva además el atributo \code{"data_types"}, con el tipo de cada campo de su archivo DBF.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, qué bases existen para cada censo y cuánto pesan. \code{\link{cpv_conteo}} y \code{\link{cpv_intercensal}} para los Conteos y las Encuestas Intercensales. \code{\link{catalogo_inegi}} para consultar la documentación de cada censo en la Red Nacional de Metadatos (por ejemplo, \code{catalogo_inegi(buscar = "censo de poblacion")}). \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("censo-poblacion-vivienda")} explica la función con más ejemplos.
#' @export

cpv_censo <- function(year, base = "iter", estado = NULL, tabla = NULL, nivel = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  poblacion_obtener("censo", year, base, estado, tabla, nivel)
}
