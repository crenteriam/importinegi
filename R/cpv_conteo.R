#' Conteo de Población y Vivienda
#'
#' Descarga las bases de datos de los Conteos de Población y Vivienda del INEGI (1995 y 2005) y las devuelve como data.frame.
#'
#' Los Conteos de Población y Vivienda se levantaron a la mitad del periodo entre dos censos. Una sola función da acceso a todas sus bases de datos. El argumento \code{base} elige cuál:
#' \describe{
#'   \item{\code{"iter"}}{Principales resultados por localidad (ITER). Conteos de 1995 y 2005. Tiene archivo nacional.}
#'   \item{\code{"muestra"}}{Microdatos de una muestra de viviendas y de sus ocupantes. Conteos de 1995 y 2005. Se publica por entidad. Las muestras de 1995 y de 2005 se obtuvieron de forma distinta (ver la sección "Cómo se levantó").}
#'   \item{\code{"viviendas"}}{Viviendas habitadas y deshabitadas por localidad. Conteo de 2005. Tiene archivo nacional.}
#' }
#'
#' Los Censos de Población y Vivienda se descargan con \code{\link{cpv_censo}} y las Encuestas Intercensales, con \code{\link{cpv_intercensal}}.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga los archivos en una carpeta temporal y los lee en formato DBF. Requiere conexión a internet.
#'
#' La muestra de 2005 de todo el país pesa cerca de 120 MB y tiene unos 10 millones de registros de personas: la descarga puede tardar varios minutos y combinarla requiere varios GB de memoria.
#'
#' @section Entidades federativas:
#' Con varias entidades, la función descarga el archivo de cada una y los combina en una sola tabla. Con \code{"nacional"}, descarga el archivo nacional en \code{"iter"} y \code{"viviendas"}; en \code{"muestra"}, que el INEGI publica solo por entidad, descarga las 32 entidades y las combina. Si no se indica \code{estado} en la muestra, descarga la de Aguascalientes y avisa cuánto pesaría la de todo el país.
#'
#' @section Niveles de agregación:
#' Las bases \code{"iter"} y \code{"viviendas"} mezclan filas de detalle con filas de totales. El INEGI identifica los totales con claves en ceros: entidad \code{"00"} para el total nacional, municipio \code{"000"} para el total de la entidad y localidad \code{"0000"} para el total del municipio. El argumento \code{nivel} elige qué filas se conservan; por omisión, solo las localidades.
#'
#' En el ITER de 1995, las localidades de una y de dos viviendas no aparecen una por una: solo están sumadas en las filas con clave de localidad \code{"9998"} y \code{"9999"} de cada municipio, que se repiten en las de la entidad. Por eso, la suma de las localidades de 1995 es un poco menor que el total de la entidad. Con los agregados de los municipios, la suma coincide con el total en 29 entidades; en Chihuahua, Oaxaca y Querétaro difiere en menos de 0.3 por ciento. En el ITER de 2005, como en los censos, esas localidades sí aparecen una por una y las filas \code{"9998"} y \code{"9999"} repiten su población. En los dos conteos, esas filas solo se incluyen con \code{nivel = "todos"}.
#'
#' En el ITER de 1995, Chiapas tiene 3,065,100 habitantes, 519,686 menos que en los resultados definitivos del Conteo (3,584,786); por eso el total nacional del archivo es 90,638,604 y no 91,158,290.
#'
#' @section Cómo unir las tablas:
#' En la muestra de 2005, \code{ENT}, \code{MUN}, \code{CONS_MUN} y \code{CONS_VIV} identifican a cada vivienda en las tres tablas; las de hogares y de personas traen además \code{CONS_HOG}. En la de 1995, las personas y los migrantes se unen por hogar con \code{ENT}, \code{MUN}, \code{UPM}, \code{VIV} y \code{HOGAR}.
#'
#' @section Ponderadores:
#' La muestra de 1995 trae los factores de expansión de las personas (\code{FAC_POB}) y de las viviendas (\code{FAC_VIV}). La de 2005 no trae factor de expansión: como se tomó 1 de cada 10 viviendas, cada vivienda de la muestra representa a 10 viviendas y cada persona, a 10 personas.
#'
#' @section Contenido de las tablas:
#' Las columnas conservan los nombres que les da el INEGI, en mayúsculas. Las claves geográficas (entidad, municipio y localidad) son texto y conservan los ceros a la izquierda (\code{"09"}, \code{"001"}). Las columnas que solo contienen números se convierten a número, salvo las que tienen valores con ceros a la izquierda, que se conservan como texto porque suelen ser códigos. En la muestra, en cambio, esas columnas también se convierten a número (la edad \code{"008"} pasa a ser \code{8}), salvo las variables del diseño muestral de 1995 (\code{ESTRATO} y \code{UPM}). Una columna de códigos puede ser número con una entidad y texto con otra: conviene pedir en una sola llamada las entidades que se van a combinar.
#'
#' En el ITER, las coordenadas (\code{LONGITUD} y \code{LATITUD}) se conservan como texto y la altitud (\code{ALTITUD}) siempre se devuelve como número. En el de 1995, la altitud de una localidad de Baja California no es un número (\code{"54O"}): se devuelve como \code{NA}, con una advertencia.
#'
#' En las bases \code{"iter"} y \code{"viviendas"}, los datos que el INEGI reserva por confidencialidad (\code{"*"}) o marca como no disponibles (\code{"N/D"}) se convierten en \code{NA}. La función también convierte en \code{NA} el texto \code{"NULL"}.
#'
#' @section Cómo se levantó:
#' El Conteo de 1995 tuvo dos operativos: una enumeración de toda la población, con un cuestionario básico, y una encuesta por muestreo, con un cuestionario ampliado que se aplicó en una muestra de viviendas para obtener información más detallada. Se levantó del 23 de octubre al 18 de noviembre de 1995. La base \code{"muestra"} de 1995 contiene los microdatos de esa encuesta.
#'
#' El Conteo de 2005 se levantó del 4 al 29 de octubre de 2005, con dos semanas adicionales para recuperar las viviendas pendientes. Su muestra no proviene de una encuesta aparte: es un extracto del archivo completo del Conteo, del que el INEGI tomó de forma sistemática el 10 por ciento de las viviendas particulares de cada entidad, con todos sus ocupantes (las viviendas colectivas quedaron fuera). Por eso tiene las mismas preguntas que el resto del Conteo de 2005. Se obtuvo de la misma forma que la muestra del Censo de 1990, y no como la muestra de 1995 ni las muestras censales de 2000 en adelante, que provienen de un cuestionario ampliado.
#'
#' @param year Año del conteo en formato numérico. Es obligatorio. Los años disponibles son 1995 y 2005.
#' @param base Base de datos que se descarga: \code{"iter"} (por omisión), \code{"muestra"} o \code{"viviendas"} (solo 2005).
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Distrito Federal"}), la abreviatura (\code{"jal"}, \code{"df"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. \code{"nacional"} devuelve la base de todo el país. Por omisión, \code{"nacional"} en \code{"iter"} y \code{"viviendas"}, y \code{"Aguascalientes"} en \code{"muestra"}.
#' @param tabla Tabla o tablas de \code{base = "muestra"} que se devuelven. Por omisión, \code{"personas"}, con un aviso. Las opciones son: en 1995, \code{"personas"} y \code{"migrantes"}; en 2005, \code{"personas"}, \code{"viviendas"} y \code{"hogares"}.
#' @param nivel Solo para las bases \code{"iter"} y \code{"viviendas"}: \code{"nacional"}, \code{"entidad"}, \code{"municipio"} y \code{"localidad"}. Acepta varios niveles, o \code{"todos"} para conservar todas las filas. Por omisión, el nivel de mayor detalle, con un aviso.
#'
#' @examples
#'
#' # Bases de datos disponibles, con sus años y su tamaño
#' bases_importinegi("cpv_conteo")
#'
#' \dontrun{
#' # ITER del Conteo 2005, todo el país
#' iter = cpv_conteo(2005)
#'
#' # Personas de la muestra del Conteo 1995 en Aguascalientes (entidad por omisión)
#' personas = cpv_conteo(1995, base = "muestra")
#'
#' # Hogares de la muestra del Conteo 2005 en Yucatán
#' hogares = cpv_conteo(2005, base = "muestra", estado = "Yucatán", tabla = "hogares")
#'
#' # Personas y hogares de la muestra del Conteo 2005 en Yucatán, en una lista
#' muestra = cpv_conteo(2005, base = "muestra", estado = "Yucatán",
#' tabla = c("personas", "hogares"))
#'
#' # Muestra del Conteo 2005 de todo el país: descarga y combina las 32 entidades
#' nacional = cpv_conteo(2005, base = "muestra", estado = "nacional")
#'
#' # Dirección de los archivos que se descargaron
#' attr(iter, "fuente")
#' }
#'
#' @return Un data.frame o, con varias tablas, una lista con un data.frame por tabla. El atributo \code{"fuente"} contiene la dirección de los archivos descargados. Cada tabla lleva además el atributo \code{"data_types"}, con el tipo de cada campo de su archivo DBF.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, qué bases existen para cada conteo y cuánto pesan. \code{\link{cpv_censo}} y \code{\link{cpv_intercensal}} para los Censos de Población y Vivienda y las Encuestas Intercensales. \code{\link{catalogo_inegi}} para consultar su documentación en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("censo-poblacion-vivienda")} explica la función y cómo se levantaron los conteos.
#' @export

cpv_conteo <- function(year, base = "iter", estado = NULL, tabla = NULL, nivel = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  poblacion_obtener("conteo", year, base, estado, tabla, nivel)
}
