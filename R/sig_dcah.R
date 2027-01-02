#' Delimitación de Colonias y otros Asentamientos Humanos (DCAH)
#'
#' Descarga los polígonos de las colonias y otros asentamientos humanos de México que publica el INEGI, desde 2023, y los devuelve como un objeto de clase \code{sf}.
#'
#' La Delimitación de Colonias y otros Asentamientos Humanos reúne los límites, los nombres y los tipos de las colonias, fraccionamientos, barrios, pueblos, ejidos y otros asentamientos del país. Los municipios los entregan o los validan, y el INEGI los integra cada año sobre la cartografía del Marco Geoestadístico. El INEGI aclara que no tiene la atribución de determinar esos límites: ante una duda, hay que consultar al ayuntamiento.
#'
#' Cada edición (\code{year}) es una sola capa, con un polígono por asentamiento, y reúne los que se han delimitado hasta ese año. \code{\link{bases_importinegi}} lista las ediciones sin descargar nada: \code{bases_importinegi("sig_dcah")}.
#'
#' La delimitación no cubre todo el país. La edición de 2026 tiene 85,485 asentamientos de 16,354 localidades, en 1,278 de los 2,478 municipios. Catorce entidades tienen datos de todos sus municipios, y en otras faltan muchos: en el Estado de México hay datos de 17 de los 125, y en Veracruz, de 12 de los 212. Donde no hay un polígono puede haber una colonia que todavía no está delimitada. Al terminar, la función dice en un mensaje cuántos municipios trae la capa.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga en una carpeta temporal solo los archivos de la capa y la lee. Requiere conexión a internet y el paquete \code{sf}, que no se instala junto con \code{importinegi}: se instala con \code{install.packages("sf")}. La capa de todo el país pesa unos 40 MB y, ya leída, ocupa unos 140 MB de memoria; la de una entidad pesa menos de 5 MB.
#'
#' @section Contenido de las tablas:
#' La función devuelve la capa como la publica el INEGI: conserva sus columnas, con los nombres en mayúsculas, y la geometría. \code{CVEGEO} es la clave del asentamiento, de 13 dígitos, y une las de la entidad (\code{CVE_ENT}), el municipio (\code{CVE_MUN}), la localidad (\code{CVE_LOC}) y el asentamiento (\code{CVE_ASEN}); los primeros nueve son la clave de la localidad en el Marco Geoestadístico. \code{NOM_ASEN} es el nombre; \code{TIPO}, el tipo de asentamiento (\code{"Colonia"}, \code{"Fraccionamiento"}); \code{CP}, el código postal; \code{INSTITUCIO}, la institución municipal que dio el visto bueno, y \code{FECHA_ACT}, el mes y el año de actualización del polígono, que corresponden al Marco Geoestadístico que se usó como base. Todas son texto. La capa de todo el país de 2024 trae además \code{SHAPE_LENG} y \code{SHAPE_AREA}, el perímetro y la superficie del polígono. Ninguna trae los nombres de la entidad, del municipio ni de la localidad.
#'
#' El INEGI escribe el código postal \code{"00000"} en los asentamientos de los que no tiene el dato (48 de cada 100 en 2023 y 28 en 2026) y aclara que los códigos no están validados con Correos de México. La función conserva ese valor: hay que descartarlo antes de contar los códigos o de unir la capa con otra tabla. También conserva la palabra \code{"Ninguno"}, que el INEGI escribe en algunos nombres y, en \code{TIPO}, cuando la institución no identificó otro. El nombre puede repetirse dentro de una misma localidad: lo que identifica a cada asentamiento es la clave. Los textos vienen en mayúsculas en 2023 y 2024 y, desde 2026, en mayúsculas y minúsculas; en 2025, de las dos formas.
#'
#' En la edición de 2026, nueve asentamientos tienen una \code{CVEGEO} que no coincide con las otras cuatro claves, y una de ellas está repetida. La función no las corrige y lo avisa; las cuatro claves juntas sí son únicas. Puede haber polígonos que \code{sf} considera no válidos (cerca de 100 en la edición de 2026); se corrigen con \code{sf::st_make_valid()}.
#'
#' @section Proyección cartográfica:
#' La función no transforma las coordenadas y al terminar describe la proyección en un mensaje. Todas las ediciones usan la Cónica Conforme de Lambert, en metros, con datum ITRF2008 (equivale a EPSG:6372), la misma del Marco Geoestadístico desde 2016. El INEGI la declara con otros nombres en la edición de 2025 y en algunas capas del Marco Geoestadístico, y \code{sf} las trata como distintas: para combinar dos ediciones, o una edición con una capa de \code{\link{sig_mg}}, una de las dos se transforma con \code{sf::st_transform()}, que en este caso no cambia las coordenadas.
#'
#' @param year Año de la edición en formato numérico. Es obligatorio. Los años disponibles, desde 2023, se consultan con \code{bases_importinegi("sig_dcah")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez, que se combinan en un solo objeto. \code{"nacional"} devuelve la capa de todo el país. Por omisión, \code{"nacional"}.
#'
#' @examples
#'
#' # Consulta las ediciones disponibles
#' ediciones = bases_importinegi("sig_dcah")
#'
#' \dontrun{
#' # Descarga los asentamientos de todo el país de la edición 2026
#' colonias = sig_dcah(year = 2026)
#'
#' # Descarga los de Jalisco y conserva los de Guadalajara, por la clave del municipio
#' jalisco = sig_dcah(2026, estado = "Jalisco")
#' guadalajara = jalisco[jalisco$CVE_MUN == "039", ]
#' plot(sf::st_geometry(guadalajara))
#'
#' # Cuenta los asentamientos por tipo
#' table(guadalajara$TIPO)
#'
#' # Conserva los que tienen código postal
#' con.codigo = jalisco[jalisco$CP != "00000", ]
#'
#' # Encuentra en qué asentamiento está un punto, dado en longitud y latitud
#' punto = sf::st_sfc(sf::st_point(c(-103.347, 20.677)), crs = 4326)
#' punto = sf::st_transform(punto, sf::st_crs(guadalajara))
#' guadalajara[punto, ]
#'
#' # Agrega el nombre del municipio, que la capa no trae
#' municipios = sf::st_drop_geometry(sig_mg(2025, "municipios", estado = "Jalisco"))
#' jalisco = merge(jalisco, municipios[, c("CVE_ENT", "CVE_MUN", "NOMGEO")])
#'
#' # Consulta la dirección del archivo descargado
#' attr(colonias, "fuente")
#' }
#'
#' @return Un objeto de clase \code{sf}: un data.frame con una fila por asentamiento, las columnas que publica el INEGI y la columna \code{GEOMETRY}, con la geometría. El atributo \code{"fuente"} contiene la dirección de los archivos descargados.
#' @seealso \code{\link{bases_importinegi}} para consultar las ediciones disponibles sin descargar nada. \code{\link{sig_cem}} para el relieve, \code{\link{sig_geol}} para la geología, \code{\link{sig_mg}} para las capas del Marco Geoestadístico, \code{\link{sig_rnc}} para la Red Nacional de Caminos, \code{\link{sig_suelos}} para los suelos, \code{\link{sig_topo}} para la topografía y \code{\link{sig_usyv}} para el uso del suelo. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("capas-geograficas")} explica la función con ejemplos.
#' @export
sig_dcah <- function(year, estado = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  dcah_obtener(year, estado)
}
