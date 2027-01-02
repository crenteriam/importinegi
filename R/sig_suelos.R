#' Suelos (SUE)
#'
#' Descarga las capas de Suelos (SUE) del INEGI a escala 1:250 000 (los polígonos de suelo, los perfiles y la erosión), desde la serie I (1980), y devuelve cada una como un objeto de clase \code{sf}.
#'
#' El programa de Suelos muestra qué tipos de suelo hay en el país, cómo son y cuánto se han erosionado. El INEGI lo publica por series, sin un calendario fijo. Cada serie reúne trabajos de varios años y se pide con el primero (\code{year}), que no es el de su edición: la serie III, de 2013 a 2020, es una edición de 2024.
#'
#' La información se divide en cuatro capas de todo el país (\code{capa}):
#' \describe{
#'   \item{\code{"suelos"}}{Unidades de suelo (polígonos): 2002 y 2013. Cada una tiene hasta tres grupos de suelo, con sus calificadores, la textura y la limitante superficial; en 2013, también las fases física y química.}
#'   \item{\code{"perfiles"}}{Perfiles de suelo (puntos): 1980, 2002 y 2013. Sitio, horizontes y análisis de laboratorio. Hay una fila por horizonte, así que el punto de cada perfil se repite.}
#'   \item{\code{"erosion"}}{Unidades de erosión (polígonos): 2008. Tipo, forma y grado de la erosión dominante y de la secundaria.}
#'   \item{\code{"sitios_erosion"}}{Sitios donde se verificó la erosión en campo (puntos): 2008.}
#' }
#' \code{capa} se escribe sin distinguir mayúsculas, acentos ni espacios. \code{\link{bases_importinegi}} lista las series y sus capas sin descargar nada: \code{bases_importinegi("sig_suelos")}.
#'
#' Las series no miden un cambio del suelo, porque cada una lo clasifica de otra manera: la I, con la leyenda de la FAO de 1968; la II, con una adaptación de la Base Referencial Mundial (WRB), y la III, con la WRB de 2014. Tampoco se deben apilar: 4,345 de los 5,318 perfiles de la serie III ya estaban en la II, y 18 % de ellos cambió de grupo de suelo, casi siempre con la misma fecha de muestreo.
#'
#' La función no descarga los polígonos de la serie I a escala 1:250 000, que el INEGI publica solo por carta; los de escala 1:1 000 000 (clave 702825267636), que son los únicos de esa serie para todo el país; las cartas en imagen, ni el ráster de formas del terreno. Todo se puede obtener en el sitio del INEGI.
#'
#' La función toma la dirección de cada capa del registro de bases de datos del paquete, que se actualiza en línea, descarga en una carpeta temporal solo los archivos de la capa que se pide y la lee. Requiere conexión a internet y el paquete \code{sf}, que no se instala junto con \code{importinegi}: se instala con \code{install.packages("sf")}. Las capas de puntos pesan menos de 3 MB. Las de polígonos pesan de 162 a 188 MB; ocupan hasta 281 MB en el disco mientras se leen y, ya leídas, cerca de 320 MB de memoria. Al leerlas, R usa 1.2 GB. La función avisa antes de las descargas de más de 50 MB.
#'
#' @section Contenido de las tablas:
#' La función devuelve cada capa como la publica el INEGI: conserva sus columnas, con los nombres en mayúsculas, y la geometría. Convierte en \code{NA} el texto \code{"NULL"} y las marcas \code{"N/A"}, \code{"No aplica"} y \code{"No aplicable"}, con mayúsculas o minúsculas. Conserva como texto \code{"N/D"}, \code{"No disponible"}, \code{"Ninguno"} y \code{"N"}, que también significa ninguno. Las columnas y los códigos cambian entre series, y la función no los equipara: en 2002, la capa de suelos trae el nombre de cada grupo; en 2013, solo su clave. En los perfiles de 2002 y 2013, la columna \code{NA} es el sodio y se pide entre comillas: \code{perfiles[["NA"]]}.
#'
#' En los perfiles de 2002 y 2013 y en los sitios de erosión, el INEGI escribe \code{0} donde no hizo la medición. La función lo conserva y lo avisa: hay que quitar esas filas antes de calcular promedios. En los perfiles son las que tienen el pH (\code{PH}) en \code{0}, la mayoría de roca, capas cementadas o agua: en 2013, el pH medio es 6.2 con ellas y 7.5 sin ellas. En los sitios son las que suman 0 de arcilla, limo y arena (\code{R}, \code{L} y \code{A}), la mitad. En 2013, el fósforo (\code{P2O5}) y la densidad aparente (\code{DA}) tienen además muchos ceros en horizontes que sí se analizaron. En los perfiles de 2002, \code{999} tampoco es una medición.
#'
#' En la capa de erosión, las columnas con el tipo, la forma y el grado vienen vacías en 8,914 polígonos: todos los de erosión en surcos y la mayoría de los de grado fuerte y extremo. La clave de la unidad (\code{C_UNI_ERO}) sí está completa: su primera letra es el tipo (\code{H}, hídrica; \code{E}, eólica; \code{A}, antrópica); la segunda, la forma (\code{L}, laminar; \code{S}, surcos; \code{C}, cárcavas), y el número, el grado, de 1 (leve) a 4 (extremo). La erosión secundaria va después de un signo de más. Las claves \code{SE}, \code{AH}, \code{ZU}, \code{H2O}, \code{ZA}, \code{PE} y \code{N/D} no son de erosión.
#'
#' Ninguna capa trae la clave de la entidad ni la del municipio; por eso la función no tiene el argumento \code{estado}. Para limitar una capa a una entidad se usa el Marco Geoestadístico (\code{\link{sig_mg}}), como en los ejemplos. Los suelos de 2002 y la erosión incluyen también el mar y parte de los países vecinos. Puede haber polígonos que \code{sf} considera no válidos (cerca de 100 en la capa de erosión y menos de 50 en las de suelos); se corrigen con \code{sf::st_make_valid()}.
#'
#' @section Proyección cartográfica:
#' La función no transforma las coordenadas, que están en metros, y al terminar describe la proyección en un mensaje. Todas las capas usan la Cónica Conforme de Lambert, con datum ITRF92 (equivale a EPSG:6362), salvo los perfiles de 1980, que tienen datum NAD27. Sus coordenadas no son intercambiables con las demás: sin transformarlas, los puntos quedan corridos más de 100 metros. Antes de combinar dos capas conviene igualar su proyección con \code{sf::st_transform()}, aunque sea la misma: el INEGI la escribe de varias maneras, y \code{sf} las toma por distintas.
#'
#' Los archivos de los perfiles de 1980 y de los suelos de 2002 no declaran su proyección: la función asigna la que indican los metadatos del INEGI y lo avisa.
#'
#' @param year Primer año del periodo de la serie, en formato numérico. Es obligatorio. Los años disponibles son 1980 (serie I, de 1980 a 1998), 2002 (serie II, de 2002 a 2007), 2008 (erosión, de 2008 a 2012), 2013 (serie III, de 2013 a 2020) y los de las series posteriores, que se consultan con \code{bases_importinegi("sig_suelos")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param capa Capa en formato alfanumérico: \code{"suelos"}, \code{"perfiles"}, \code{"erosion"} o \code{"sitios_erosion"}. Es obligatorio. En Detalles se dice qué trae cada una y en qué años está.
#'
#' @examples
#'
#' # Consulta las series de Suelos y las capas de cada una
#' series = bases_importinegi("sig_suelos")
#'
#' \dontrun{
#' # Descarga los perfiles de suelo de la serie III, una capa de puntos
#' perfiles = sig_suelos(year = 2013, capa = "perfiles")
#'
#' # Quita los horizontes sin medición y calcula el pH medio de cada perfil
#' medidos = perfiles[perfiles$PH > 0, ]
#' tapply(medidos$PH, medidos$ID_SITIO, mean)
#'
#' # Descarga los polígonos de suelo de la serie III (162 MB)
#' suelos = sig_suelos(2013, "suelos")
#'
#' # Conserva los polígonos que tocan el estado de Aguascalientes
#' ags = sig_mg(2020, "entidades", estado = "Aguascalientes")
#' ags = sf::st_transform(ags, sf::st_crs(suelos))
#' suelos.ags = suelos[ags, ]
#' plot(suelos.ags["GRUPO1"])
#'
#' # Descarga la erosión y conserva la hídrica de grado fuerte y extremo (188 MB)
#' erosion = sig_suelos(2008, "erosion")
#' fuerte = erosion[grepl("^H[LSC][34]", erosion$C_UNI_ERO), ]
#'
#' # Consulta la dirección del archivo descargado
#' attr(suelos, "fuente")
#' }
#'
#' @return Un objeto de clase \code{sf}: un data.frame con una fila por elemento (en los perfiles, una por horizonte), las columnas que publica el INEGI y la columna \code{GEOMETRY}, con la geometría. El atributo \code{"fuente"} contiene la dirección del archivo descargado.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las series y las capas disponibles. \code{\link{sig_usyv}} para el uso del suelo y la vegetación, que en 2002 tiene otra capa de erosión, \code{\link{sig_cem}} para el relieve, \code{\link{sig_dcah}} para las colonias, \code{\link{sig_geol}} para la geología, \code{\link{sig_mg}} para las capas del Marco Geoestadístico, \code{\link{sig_rnc}} para la Red Nacional de Caminos y \code{\link{sig_topo}} para la topografía. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("capas-geograficas")} explica la función con ejemplos.
#' @export
sig_suelos <- function(year, capa) {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(capa)) {
    capa <- NULL
  }
  suelos_obtener(year, capa)
}
