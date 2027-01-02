#' Continuo de Elevaciones Mexicano (CEM)
#'
#' Descarga la altitud del terreno del Continuo de Elevaciones Mexicano (CEM) del INEGI, desde la versión 3.0 (2013), y la devuelve como un ráster del paquete \code{terra}.
#'
#' El Continuo de Elevaciones Mexicano es un modelo digital de elevación: una cuadrícula que cubre el país y que da, en cada celda, la altitud del terreno en metros. Sirve, por ejemplo, para obtener la altitud y la pendiente de un municipio o de una localidad.
#'
#' El INEGI lo publica por versiones, sin un calendario fijo. Cada versión se pide con el año en que se publicó (\code{year}) y es la vigente hasta que sale la siguiente:
#' \describe{
#'   \item{Versión 3.0}{Se usa a partir de 2013 y se pide con \code{year = 2013}. Tiene cinco resoluciones, de 15 a 120 metros, y se elaboró con varias fuentes del INEGI.}
#'   \item{Versión 4.0}{Se usa a partir de 2025 y se pide con \code{year = 2025}. Tiene una sola resolución, de 15 metros, y, según el INEGI, se elaboró con un modelo de 12.5 metros obtenido de imágenes de radar de 2006 a 2011.}
#' }
#' Los años intermedios no son ediciones: en 2020, por ejemplo, la versión vigente era la 3.0 (\code{year = 2013}). \code{year} tampoco es la fecha en que se midió el relieve. \code{\link{bases_importinegi}} lista las versiones y sus resoluciones sin descargar nada: \code{bases_importinegi("sig_cem")}.
#'
#' Las dos versiones no son comparables, porque salen de fuentes distintas. En las cuatro entidades que se revisaron para esta función, la altitud de una misma celda difiere en promedio de 4 a 9 metros: esa diferencia no mide un cambio del terreno. El INEGI reporta para la 3.0 un error medio cuadrático de 4.9 metros, y una evaluación independiente, hecha en la cuenca del Papaloapan, no recomienda usarla en hidrología (Uribe-Alcántara y otros, 2018). De la 4.0, el INEGI no reporta la exactitud.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, y descarga en una carpeta temporal solo los archivos de la capa. Requiere conexión a internet y el paquete \code{terra}, que no se instala junto con \code{importinegi}: se instala con \code{install.packages("terra")}. En la versión 4.0, una entidad pesa de 8 MB (Ciudad de México) a 924 MB (Chihuahua), y la mitad, menos de 220 MB; en la 3.0, de 4 a 775 MB a 15 metros y menos de 20 MB a 120. La capa de todo el país pesa 160 MB a 120 metros, 269 MB a 90 y 740 MB a 60, y ocupa en el disco 0.9, 1.5 y 3.3 GB; a 30 metros (1.7 GB) y a 15 (6.0 GB en la versión 3.0 y 7.4 GB en la 4.0) se arma con las de las 32 entidades. La función dice el peso antes de cada descarga.
#'
#' @section Contenido de la capa:
#' La función devuelve la capa como la publica el INEGI: una altitud por celda, en metros sobre el nivel del mar y sin decimales, con \code{NA} donde no hay datos. Solo le pone nombre, \code{ALTITUD}. El objeto no guarda los datos en la memoria, sino que los lee de un archivo temporal que se borra al cerrar R: para conservar la capa se usa \code{terra::writeRaster()}.
#'
#' En la versión 4.0, el archivo de cada entidad trae además una franja a su alrededor, de 5 kilómetros, o de 10 en las entidades con costa. Esa franja cambia cualquier estadística: el punto más alto de la capa de Colima, por ejemplo, está en Jalisco. La función la conserva y lo avisa; se quita con el límite de la entidad, como en los ejemplos. La versión 3.0 no trae esa franja, pero tampoco las islas, salvo algunas pegadas a la costa: no hay datos de Cozumel, Isla Mujeres, Cedros ni Tiburón, entre otras. La 4.0 sí las incluye, salvo algunas, como Clarión, San Benedicto e Isabel.
#'
#' Si se piden varias entidades, la función las une en una sola capa sin cambiar ninguna altitud. En la versión 4.0, todas comparten la misma cuadrícula. En la 3.0, cada entidad tiene la suya: la función mueve cada una menos de media celda para que coincidan, y lo avisa. En el límite entre dos entidades pueden quedar celdas sin dato, que la capa de todo el país a 60, 90 y 120 metros sí tiene.
#'
#' @section Proyección cartográfica:
#' La capa no tiene proyección cartográfica: sus coordenadas son geográficas, en grados, y la función no las transforma. El datum es ITRF2008 en la versión 4.0 y en la 3.0 a 15 metros (equivale a EPSG:6365), e ITRF92 en la 3.0 a 30, 60, 90 y 120 metros (EPSG:4483). Para combinarla con una capa de \code{\link{sig_mg}} conviene transformar esa capa y no el ráster, como en los ejemplos: al proyectar un ráster se calculan altitudes nuevas.
#'
#' @param year Año de la versión en formato numérico. Es obligatorio. La versión 3.0 se usa a partir de 2013 (\code{year = 2013}) y la 4.0, a partir de 2025 (\code{year = 2025}). Las versiones posteriores se consultan con \code{bases_importinegi("sig_cem")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez, que se unen en un solo objeto. \code{"nacional"} devuelve la capa de todo el país. Por omisión, Aguascalientes.
#' @param resolucion Lado de cada celda, en metros. En la versión 3.0 puede ser 15, 30, 60, 90 o 120; en la 4.0, solo 15. A mayor número, menos detalle y menos peso: de 30 en adelante, cada celda repite la altitud de una de las de 15 metros, no su promedio. Por omisión, \code{15}.
#'
#' @examples
#'
#' # Consulta las versiones del CEM y las resoluciones de cada una
#' versiones = bases_importinegi("sig_cem")
#'
#' \dontrun{
#' # Descarga la versión 4.0 de Morelos, a 15 metros
#' relieve = sig_cem(year = 2025, estado = "Morelos")
#'
#' # Quita la franja que rodea a la entidad, con el límite del Marco Geoestadístico
#' limite = sig_mg(2025, "entidades", estado = "Morelos")
#' limite = terra::vect(sf::st_transform(limite, terra::crs(relieve)))
#' relieve = terra::mask(terra::crop(relieve, limite), limite)
#' terra::plot(relieve)
#'
#' # Calcula la altitud media de cada municipio
#' municipios = sig_mg(2025, "municipios", estado = "Morelos")
#' zonas = terra::vect(sf::st_transform(municipios, terra::crs(relieve)))
#' municipios$ALTITUD = terra::zonal(relieve, zonas, "mean", na.rm = TRUE)$ALTITUD
#'
#' # Calcula la pendiente, en grados
#' pendiente = terra::terrain(relieve, "slope")
#'
#' # Descarga la versión 3.0 de todo el país, a 120 metros
#' pais = sig_cem(2013, estado = "nacional", resolucion = 120)
#'
#' # Guarda la capa para usarla en otra sesión
#' terra::writeRaster(relieve, "relieve_morelos.tif")
#'
#' # Consulta la dirección del archivo descargado
#' attr(pais, "fuente")
#' }
#'
#' @return Un objeto de clase \code{SpatRaster} del paquete \code{terra}, con una sola capa, \code{ALTITUD}. El atributo \code{"fuente"} contiene la dirección de los archivos descargados.
#' @references
#' Uribe-Alcántara, E. M., y otros (2018). Evaluación del Modelo de Elevación Digital oficial mexicano (CEM 3.0) de INEGI. \emph{Tecnología y ciencias del agua}, 9(5), 153-172.
#' @seealso \code{\link{bases_importinegi}} para consultar las versiones disponibles sin descargar nada. \code{\link{sig_dcah}} para las colonias, \code{\link{sig_geol}} para la geología, \code{\link{sig_mg}} para las capas del Marco Geoestadístico, \code{\link{sig_rnc}} para la Red Nacional de Caminos, \code{\link{sig_suelos}} para los suelos, \code{\link{sig_topo}} para las curvas de nivel y \code{\link{sig_usyv}} para el uso del suelo. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("capas-geograficas")} explica la función con ejemplos.
#' @export
sig_cem <- function(year, estado = NULL, resolucion = 15) {
  if (missing(year)) {
    year <- NULL
  }
  cem_obtener(year, estado, resolucion)
}
