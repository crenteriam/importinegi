#' Información de la Carta de Uso del Suelo y Vegetación a escala 1:250 000 (USYV)
#'
#' Descarga las capas de la Información de la Carta de Uso del Suelo y Vegetación a escala 1:250 000 (USYV) del INEGI, desde la serie I (1985), y devuelve cada una como un objeto de clase \code{sf}.
#'
#' La Carta de Uso del Suelo y Vegetación muestra cómo se distribuyen en el país la vegetación natural e inducida y los usos agrícola, pecuario y forestal del suelo. El INEGI la publica por series. Cada serie describe la situación de un año base (\code{year}), que no es el de su publicación: la serie VIII, con año base 2023, se publicó en 2026. La serie I se elaboró en la década de 1980; esta función la identifica con 1985, el año que usa el INEGI en sus estadísticas.
#'
#' Cada serie se compone de una o varias capas de todo el país (\code{capa}):
#' \describe{
#'   \item{\code{"union"}}{Vegetación y uso del suelo en una sola capa (polígonos): series VI a VIII. En la VI y la VII trae la clave y la descripción de cada clase; en la VIII, además, el tipo de vegetación, los cultivos, el estrato y la cobertura arbórea, entre otras columnas. Es la única capa de las series VII y VIII; el INEGI titula "Conjunto Nacional" la de la VII.}
#'   \item{\code{"vegetacion"}}{Tipos de vegetación (polígonos): series I a VI. En la I y la II distingue también los tipos de agricultura; desde la III, las áreas agrícolas, pecuarias y forestales son una sola clase (clave \code{IAPF}), que se detalla en \code{"agricultura"}.}
#'   \item{\code{"agricultura"} y \code{"nomadismo"}}{Usos agrícola, pecuario, forestal y acuícola, con el tipo de agricultura (series III a VI), y agricultura nómada (series II a VI). Polígonos.}
#'   \item{\code{"altura_vegetacion"}, \code{"cobertura_arborea"} y \code{"aspecto_matorral"}}{Altura y cobertura del arbolado y aspecto de los matorrales (polígonos): series III a VI.}
#'   \item{\code{"erosion"}}{Erosión (polígonos): serie III.}
#'   \item{\code{"especies"} y \code{"cultivos"}}{Especies vegetales y cultivos (puntos): series II a VI.}
#'   \item{\code{"actividades_pecuarias"}, \code{"actividades_forestales"} y \code{"otras_actividades"}}{Actividades pecuarias, forestales y de otro tipo (puntos): series III a VI. En la serie II, las pecuarias y las forestales están juntas, en \code{"actividades"}.}
#'   \item{\code{"sitios_importancia_ecologica"} y \code{"lineas_importancia_ecologica"}}{Sitios (puntos) y líneas de importancia ecológica: series III a VI.}
#' }
#' \code{capa} se escribe sin distinguir mayúsculas, acentos ni espacios. \code{\link{bases_importinegi}} lista las series y sus capas sin descargar nada: \code{bases_importinegi("sig_usyv")}.
#'
#' De la serie VI existen dos versiones de la capa unión. La función descarga la del Conjunto Nacional, que el INEGI publicó en 2017 con las otras trece capas de la serie y tiene 148,294 polígonos. La anterior, de 2016, es un producto aparte (clave 889463173359), con 142,760 polígonos: la función no la descarga, pero se puede obtener en el sitio del INEGI. Tampoco descarga la vegetación primaria a escala 1:1 000 000 (clave 702825293246), que no pertenece a ninguna serie, ni los mapas municipales, que son imágenes.
#'
#' La función toma la dirección de cada serie del registro de bases de datos del paquete, que se actualiza en línea, descarga en una carpeta temporal solo los archivos de la capa que se pide y la lee. Requiere conexión a internet y el paquete \code{sf}, que no se instala junto con \code{importinegi}: se instala con \code{install.packages("sf")}. El archivo de cada serie pesa de 206 MB a 1.2 GB. Las capas más grandes son la unión de 2023 (583 MB), la vegetación de 1993 (309 MB) y la unión de 2018 (278 MB); las demás pesan menos de 260 MB, y las de puntos, menos de 1 MB. La unión de 2023 ocupa 2.8 GB en el disco mientras se lee y, ya leída, cerca de 1.3 GB de memoria; al leerla, R usa unos 4 GB. La función avisa antes de las descargas de más de 50 MB.
#'
#' @section Contenido de las tablas:
#' La función devuelve cada capa como la publica el INEGI: conserva sus columnas, con los nombres en mayúsculas, y la geometría. Convierte en \code{NA} el texto \code{"NULL"} y las marcas \code{"No aplicable"}, \code{"No aplica"} y \code{"N/A"}, con mayúsculas o minúsculas. Conserva como texto \code{"No disponible"}, \code{"Ninguno"} y \code{"Ninguna"}. En las especies de 2002, dos puntos no tienen coordenadas válidas en el archivo del INEGI: la función los conserva con sus datos y con la geometría vacía, y lo avisa. En las capas de polígonos puede haber geometrías que \code{sf} considera no válidas (menos de 1,000 por capa); se corrigen con \code{sf::st_make_valid()}.
#'
#' Las columnas y las clases cambian entre series, y la función no las equipara. La clave de la clase, por ejemplo, tiene 155 valores distintos en la vegetación de 2007, 183 en la unión de 2018 y 199 en la de 2023. En 1985 y 1993, la columna \code{ENTIDAD} es la clase del polígono (\code{"BOSQUE"}, \code{"AREA AGRICOLA"}), no la entidad federativa.
#'
#' Ninguna capa trae la clave de la entidad ni la del municipio; por eso la función no tiene el argumento \code{estado}. Para limitar una capa a una entidad se usa el Marco Geoestadístico (\code{\link{sig_mg}}), como en los ejemplos.
#'
#' @section Proyección cartográfica:
#' La función no transforma las coordenadas, que están en metros, y al terminar describe la proyección en un mensaje. De 1985 a 2014 es la Cónica Conforme de Lambert; en 2018 y 2023, la Cónica Equivalente de Albers. Aunque las dos usan los mismos parámetros (paralelos estándar a 17.5 y 29.5 grados norte y meridiano central a 102 grados oeste), sus coordenadas no son intercambiables: para comparar una capa de 2014 con una de 2018 o de 2023, o para sobreponerlas a las de \code{\link{sig_mg}}, se transforman con \code{sf::st_transform()}.
#'
#' El datum es ITRF92 de 2002 a 2014 (equivale a EPSG:6362) y en 2023. El archivo de 2018 no lo declara; el INEGI indica ITRF92 en la ficha del producto. Los de 1985 y 1993 tampoco lo declaran, y su proyección está escrita en un formato que \code{sf} no reconoce: la función asigna la que declara el archivo y lo avisa.
#'
#' @param year Año base de la serie en formato numérico. Es obligatorio. Los años disponibles son 1985 (serie I), 1993 (II), 2002 (III), 2007 (IV), 2011 (V), 2014 (VI), 2018 (VII), 2023 (VIII) y los de las series posteriores, que se consultan con \code{bases_importinegi("sig_usyv")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param capa Capa en formato alfanumérico. Es obligatorio. Las opciones se describen en Detalles.
#'
#' @examples
#'
#' # Consulta las series del USYV y las capas de cada una
#' series = bases_importinegi("sig_usyv")
#'
#' \dontrun{
#' # Descarga los cultivos de la serie VI, una capa de puntos
#' cultivos = sig_usyv(year = 2014, capa = "cultivos")
#'
#' # Descarga la capa unión de la serie VII (278 MB)
#' usos = sig_usyv(2018, "union")
#'
#' # Conserva los polígonos que tocan el estado de Aguascalientes
#' ags = sig_mg(2020, "entidades", estado = "Aguascalientes")
#' ags = sf::st_transform(ags, sf::st_crs(usos))
#' usos.ags = usos[ags, ]
#' plot(sf::st_geometry(usos.ags))
#'
#' # Lleva la capa unión de 2014 a la proyección de la de 2018 para compararlas
#' usos14 = sig_usyv(2014, "union")
#' usos14 = sf::st_transform(usos14, sf::st_crs(usos))
#'
#' # Consulta la dirección del archivo descargado
#' attr(usos, "fuente")
#' }
#'
#' @return Un objeto de clase \code{sf}: un data.frame con una fila por elemento, las columnas que publica el INEGI y la columna \code{GEOMETRY}, con la geometría. El atributo \code{"fuente"} contiene la dirección del archivo descargado.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las series y las capas disponibles. \code{\link{sig_cem}} para el relieve, \code{\link{sig_dcah}} para las colonias, \code{\link{sig_geol}} para la geología, \code{\link{sig_mg}} para las capas del Marco Geoestadístico, \code{\link{sig_rnc}} para la Red Nacional de Caminos, \code{\link{sig_suelos}} para los suelos y su erosión y \code{\link{sig_topo}} para la topografía. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("capas-geograficas")} explica la función con ejemplos.
#' @export
sig_usyv <- function(year, capa) {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(capa)) {
    capa <- NULL
  }
  usyv_obtener(year, capa)
}
