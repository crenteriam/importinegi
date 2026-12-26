#' Encuesta Intercensal
#'
#' Descarga los microdatos de la muestra y los resultados de las Encuestas Intercensales del INEGI, desde la de 2015, y los devuelve como data.frame.
#'
#' La Encuesta Intercensal se levanta a la mitad del periodo entre dos censos. A diferencia de los censos y de los conteos, no entrevista a toda la población, sino a los residentes de una muestra de viviendas. Una sola función da acceso a sus bases de datos. El argumento \code{base} elige cuál:
#' \describe{
#'   \item{\code{"muestra"}}{Microdatos de la encuesta: personas, viviendas y, en 2025, migrantes internacionales. Se publica por entidad; en 2025 también hay archivo nacional.}
#'   \item{\code{"resultados"}}{Principales resultados por localidad de 50,000 y más habitantes: estimaciones de 341 indicadores, con su precisión, para el país, las entidades, los municipios y las localidades de 50,000 y más habitantes. Desde 2025. Solo tiene archivo nacional.}
#' }
#'
#' Los Censos de Población y Vivienda se descargan con \code{\link{cpv_censo}} y los Conteos de Población y Vivienda, con \code{\link{cpv_conteo}}.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga los archivos en una carpeta temporal y los lee: la muestra en formato CSV y los resultados en formato XLSX, que requiere el paquete \code{readxl}. Requiere conexión a internet.
#'
#' La muestra de todo el país pesa 814 MB en 2015 y 727 MB en 2025, y tiene más de 20 millones de registros de personas: leerla completa puede requerir más memoria de la que tiene la mayoría de las computadoras.
#'
#' @section Entidades federativas:
#' Con varias entidades, la función combina sus archivos en una sola tabla. El INEGI publica la muestra de 2015 solo por entidad y la de 2025 también en un archivo nacional: con \code{"nacional"}, la función descarga y combina las 32 entidades de 2015, o descarga el archivo nacional de 2025. Si no se indica \code{estado} en la muestra, descarga la de Aguascalientes y avisa cuánto pesaría la de todo el país. Para trabajar con todo el país, conviene descargar y procesar una entidad a la vez.
#'
#' En \code{"resultados"}, que solo tiene archivo nacional, la función conserva las filas de las entidades indicadas.
#'
#' @section Niveles de agregación:
#' La base \code{"resultados"} mezcla filas de localidades con filas de totales. El INEGI identifica los totales con claves en ceros: entidad \code{"00"} para el total nacional, municipio \code{"000"} para el total de la entidad y localidad \code{"0000"} para el total del municipio. El argumento \code{nivel} elige qué filas se conservan; por omisión, solo las localidades. Con \code{nivel = "municipio"} se obtienen los resultados de todos los municipios del país.
#'
#' Cada entidad tiene, además, una fila con el conjunto de sus localidades de menos de 50,000 habitantes (municipio \code{"997"} y localidad \code{"9997"}). No es una localidad, así que solo se incluye con \code{nivel = "todos"}.
#'
#' @section Cómo unir las tablas:
#' \code{ID_VIV} identifica a cada vivienda en las tablas de la muestra: con esa columna se unen las personas y los migrantes con su vivienda. \code{ID_PERSONA} identifica a cada persona.
#'
#' @section Ponderadores:
#' Como la encuesta se levanta en una muestra, sus resultados son estimaciones. Cada registro de la muestra trae su factor de expansión (\code{FACTOR}), que indica cuántas personas o viviendas representa; las estimaciones deben usarlo. Las variables del diseño muestral (\code{ESTRATO} y \code{UPM}) sirven para calcular la precisión de las estimaciones. En algunos municipios, sobre todo en los pequeños, el INEGI visitó todas las viviendas; en 2015, la variable \code{COBERTURA} indica si el municipio se censó o se muestreó.
#'
#' @section Contenido de las tablas:
#' Las columnas conservan los nombres que les da el INEGI, en mayúsculas. Las claves geográficas son texto y conservan los ceros a la izquierda (\code{"09"}, \code{"001"}). En la muestra de 2015 las claves se llaman \code{ENT} y \code{MUN} y vienen con sus nombres; en la de 2025 se llaman \code{CVE_ENT} y \code{CVE_MUN}, sin nombres, y hay además una clave conjunta de 5 dígitos (\code{CVEGEO}). \code{LOC50K} vale \code{"0000"} en las localidades de menos de 50,000 habitantes. En la muestra, las columnas que solo contienen números se convierten a número, incluso las que tienen ceros a la izquierda (la edad \code{"008"} pasa a ser \code{8}), salvo los identificadores de la vivienda y de la persona, la clave de la localidad (\code{LOC50K}) y las variables del diseño muestral (\code{ESTRATO} y \code{UPM}), que se conservan como texto.
#'
#' En la base \code{"resultados"}, el país, cada entidad, cada municipio y cada localidad ocupan cinco filas, una por cada tipo de estimación, que indica la columna \code{ESTIMADOR}: el valor puntual, el error estándar, los límites inferior y superior del intervalo de confianza al 90 por ciento y el coeficiente de variación. La etiqueta del valor puntual es \code{"Valor"}. La clave integrada \code{CVEGEO} es texto de 9 dígitos. Las marcas \code{"NA"} (no aplica) y \code{"NULL"} se convierten en \code{NA}; la de muestra insuficiente (\code{"MI"}) se conserva: el indicador que la trae se devuelve como texto. En \code{NOM_MUN}, un asterisco al final del nombre indica que en el municipio se visitaron todas las viviendas y dos asteriscos, que su muestra fue insuficiente; en estos últimos (siete municipios), 253 de los 341 indicadores traen \code{"MI"}.
#'
#' @section Cómo se levantó:
#' La Encuesta Intercensal 2015 se levantó del 2 al 27 de marzo de 2015 y sus cifras se refieren al 15 de marzo. Se diseñó para una muestra de alrededor de 6.1 millones de viviendas; se visitaron 7.9 millones, de las cuales 5.9 millones estaban habitadas. En 814 de los 2,457 municipios se visitaron todas las viviendas.
#'
#' La Encuesta Intercensal 2025 se levantó del 6 de octubre al 14 de noviembre de 2025 y sus cifras se refieren al 15 de octubre. Su muestra efectiva fue de 7.3 millones de viviendas, y se planeó visitar todas las viviendas de 753 municipios. Además de las personas y las viviendas, captó a los migrantes internacionales (tabla \code{"migrantes"}).
#'
#' Las dos encuestas producen estimaciones para el país, las entidades, los municipios y las localidades de 50,000 y más habitantes; los microdatos solo identifican estas localidades (\code{LOC50K}). Las dos captan solamente las viviendas particulares habitadas y a sus residentes: la población en viviendas colectivas, la del Servicio Exterior Mexicano y la que no tiene vivienda no está en los microdatos.
#'
#' @param year Año de la encuesta en formato numérico. Es obligatorio. Los años disponibles, desde 2015, se consultan con \code{bases_importinegi("cpv_intercensal")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param base Base de datos que se descarga: \code{"muestra"} (por omisión) o \code{"resultados"} (desde 2025).
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. \code{"nacional"} devuelve la base de todo el país. Por omisión, \code{"Aguascalientes"} en la muestra y \code{"nacional"} en \code{"resultados"}.
#' @param tabla Tabla o tablas de la muestra que se devuelven: \code{"personas"} (por omisión, con un aviso), \code{"viviendas"} y, en 2025, \code{"migrantes"}.
#' @param nivel Solo para \code{base = "resultados"}: \code{"nacional"}, \code{"entidad"}, \code{"municipio"} y \code{"localidad"}. Acepta varios niveles, o \code{"todos"} para conservar todas las filas. Por omisión, el nivel de mayor detalle (\code{"localidad"}).
#'
#' @examples
#'
#' # Bases de datos disponibles, con sus años y su tamaño
#' bases_importinegi("cpv_intercensal")
#'
#' \dontrun{
#' # Personas de la muestra de 2015 en Aguascalientes (entidad por omisión)
#' personas = cpv_intercensal(2015)
#'
#' # Personas y viviendas de la muestra de 2025 en Oaxaca, en una lista
#' oaxaca = cpv_intercensal(2025, estado = "Oaxaca", tabla = c("personas", "viviendas"))
#'
#' # Migrantes internacionales de la muestra de 2025 en Michoacán
#' migrantes = cpv_intercensal(2025, estado = "Michoacán", tabla = "migrantes")
#'
#' # Resultados de todos los municipios del país en 2025
#' municipios = cpv_intercensal(2025, base = "resultados", nivel = "municipio")
#'
#' # Resultados de las localidades de 50,000 y más habitantes de Jalisco
#' jalisco = cpv_intercensal(2025, base = "resultados", estado = "Jalisco")
#'
#' # Población estimada de Aguascalientes en 2015
#' sum(personas$FACTOR)
#'
#' # Dirección de los archivos que se descargaron
#' attr(personas, "fuente")
#' }
#'
#' @return Un data.frame o, con varias tablas, una lista con un data.frame por tabla. El atributo \code{"fuente"} contiene la dirección de los archivos descargados.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, qué bases existen para cada encuesta y cuánto pesan. \code{\link{cpv_censo}} y \code{\link{cpv_conteo}} para los Censos y los Conteos de Población y Vivienda. \code{\link{catalogo_inegi}} para consultar su documentación en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("censo-poblacion-vivienda")} explica la función y cómo se levantaron las encuestas.
#' @export

cpv_intercensal <- function(year, base = "muestra", estado = NULL, tabla = NULL, nivel = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  poblacion_obtener("intercensal", year, base, estado, tabla, nivel)
}
