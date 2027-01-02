#' Red Nacional de Caminos (RNC)
#'
#' Descarga las capas de la Red Nacional de Caminos (RNC) del INEGI, desde 2014, y devuelve cada una como un objeto de clase \code{sf} o, si no tiene geometría, como un data.frame.
#'
#' La Red Nacional de Caminos (RNC) provee información georreferenciada sobre las vías de comunicación inter-urbana e intra-urbana. Adicionalmente, contiene información sobre la infraestructura pública urbana (p. ej. túneles, puentes, plazas de cobro, marcas de kilometraje, etc.), y la infraestructura de otros medios de transporte (p. ej. transbordadores, aeropuertos, puertos y estaciones de ferrocarril).
#'
#' El INEGI publica la RNC cada año desde 2014, para todo el país, con la Secretaría de Infraestructura, Comunicaciones y Transportes (SICT) y el Instituto Mexicano del Transporte (IMT). La red está modelada para calcular rutas: cada segmento de la red vial empieza y termina en una unión. Cada edición se compone de 13 capas (\code{capa}; 12 en 2014): diez con geometría y tres tablas sin ella.
#' \describe{
#'   \item{\code{"red_vial"}}{Carreteras, calles, caminos, brechas y veredas (líneas).}
#'   \item{\code{"union"}}{Puntos que delimitan los segmentos de la red vial y los conectan con los transbordadores. Desde 2025, el INEGI la publica con el nombre \code{union_p}; en esta función se llama \code{"union"} en todas las ediciones.}
#'   \item{\code{"transbordador"}}{Cruces por agua: transbordadores, pangas y chalanas (líneas).}
#'   \item{\code{"maniobra_prohibida"}}{Pasos de un segmento de la red vial a otro, a través de una unión, que no están permitidos (líneas).}
#'   \item{\code{"estructura"}}{Puentes y túneles de la red vial (puntos).}
#'   \item{\code{"puente"}}{Puentes del inventario de la SICT (puntos).}
#'   \item{\code{"plaza_cobro"}}{Plazas de cobro (puntos).}
#'   \item{\code{"poste_de_referencia"}}{Marcas de kilometraje de las carreteras (puntos).}
#'   \item{\code{"localidad"}}{Localidades urbanas y rurales que son origen o destino de las rutas (puntos).}
#'   \item{\code{"sitio_de_interes"}}{Servicios y atractivos, clasificados por clase y subclase (puntos).}
#'   \item{\code{"tarifas"}}{Tarifas de peaje entre plazas de cobro, por tipo de vehículo. Tabla sin geometría.}
#'   \item{\code{"tred_localidad"} y \code{"tred_sitio_de_interes"}}{Relación de los segmentos de la red vial con las localidades (de 2015 en adelante) y con los sitios de interés. Tablas sin geometría.}
#' }
#' \code{capa} se escribe sin distinguir mayúsculas, acentos ni espacios. \code{\link{bases_importinegi}} lista las ediciones y sus capas sin descargar nada: \code{bases_importinegi("sig_rnc")}.
#'
#' La función toma la dirección de cada edición del registro de bases de datos del paquete, que se actualiza en línea, descarga en una carpeta temporal solo los archivos de la capa que se pide y la lee. Requiere conexión a internet y el paquete \code{sf}, que no se instala junto con \code{importinegi}: se instala con \code{install.packages("sf")}. De 2014 a 2024, cada edición es un solo archivo, de 152 a 687 MB, con un shapefile por capa. La red vial es la capa más grande: de 132 a 591 MB. La de 2024 tiene 3.4 millones de segmentos y, ya leída, ocupa 3.2 GB de memoria (4 GB la de 2025 y 5 GB la de 2026, que tiene 5.6 millones); al leerla, R usa de 8 a 13 GB. Las demás capas pesan menos de 54 MB. Desde 2025, todas las capas están en un archivo GeoPackage (de 910 MB en 2025 y de 1.1 GB en 2026; 2.2 y 2.7 GB sin comprimir), que se descarga completo y se conserva durante la sesión de R. La función avisa antes de las descargas de más de 50 MB.
#'
#' @section Cómo unir las tablas:
#' Las capas se relacionan con sus identificadores. Cada segmento de \code{"red_vial"} (\code{ID_RED}) empieza y termina en una unión: \code{UNION_INI} y \code{UNION_FIN} son valores de \code{ID_UNION} en \code{"union"}. \code{"tred_localidad"} relaciona los segmentos (\code{ID_RED}) con las localidades (\code{ID_LOC}), y \code{"tred_sitio_de_interes"}, con los sitios de interés (\code{ID_PI}). En \code{"tarifas"}, \code{ID_PLAZA} e \code{ID_PLAZA_E} son valores de \code{ID_PLAZA} en \code{"plaza_cobro"}. En \code{"maniobra_prohibida"}, \code{ID_UNION} es la unión y las columnas \code{ID_RED1} a \code{ID_RED6}, los segmentos de la maniobra; estas son texto, aunque \code{ID_RED} es numérica en \code{"red_vial"}.
#'
#' La clave de la localidad, de 9 dígitos (entidad, municipio y localidad), es la del Marco Geoestadístico (\code{\link{sig_mg}}). Se llama \code{CVE_GEO} de 2014 a 2024 y \code{CVEGEO} desde 2025.
#'
#' @section Contenido de las tablas:
#' La función devuelve cada capa como la publica el INEGI: conserva los nombres de las columnas y la geometría. Convierte en \code{NA} el texto \code{"NULL"} y la marca \code{"N/A"} (no aplicable), escrita así o con palabras (\code{"No Aplica"}), que el INEGI usa en varias columnas; por ejemplo, en la administración y la jurisdicción de las calles (\code{ADMINISTRA} y \code{JURISDI} de \code{"red_vial"}). La marca \code{"N/D"} (no disponible), que aparece en esas columnas y en los nombres de varias capas, se conserva como texto.
#'
#' Los nombres de las columnas casi no cambian entre ediciones. En 2014, \code{"red_vial"} tiene además la columna \code{DESC_SUP}, y \code{"puente"} y \code{"poste_de_referencia"} traen también la coordenada Z. La columna con la geometría se llama \code{GEOMETRY} en todas las ediciones. La columna \code{LONGITUD} de \code{"red_vial"} y de \code{"transbordador"} está en metros. De 2014 a 2024, las tres tablas sin geometría llevan el atributo \code{"data_types"}, con el tipo de cada campo de su archivo DBF: lo agrega la función de R que lee esos archivos, no está en la documentación del INEGI y desde 2025 no existe.
#'
#' @section Proyección cartográfica:
#' La RNC no tiene proyección cartográfica: en todas las ediciones, sus coordenadas son geográficas (longitud y latitud, en grados), con datum ITRF2008 (equivale a EPSG:6365). La función no las transforma, y al terminar las describe en un mensaje.
#'
#' De 2014 a 2019, el INEGI declara esas coordenadas con un nombre propio: en esas ediciones, \code{sf::st_crs(x)$epsg} es \code{NA} y \code{sf} las trata como distintas de las de 2020 en adelante, que reconoce como EPSG:6365. Para combinar capas de ediciones distintas, o para sobreponerlas a las de \code{\link{sig_mg}}, que usan la proyección Cónica Conforme de Lambert, se transforman con \code{sf::st_transform()}; por ejemplo, \code{sf::st_transform(puentes, sf::st_crs(municipios))}.
#'
#' @param year Año de la edición en formato numérico. Es obligatorio. Los años disponibles, desde 2014, se consultan con \code{bases_importinegi("sig_rnc")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param capa Capa en formato alfanumérico. Es obligatorio. Las opciones se describen en Detalles.
#'
#' @examples
#'
#' # Consulta las ediciones de la RNC y las capas de cada una
#' ediciones = bases_importinegi("sig_rnc")
#'
#' \dontrun{
#' # Descarga los puentes de la edición 2024
#' puentes = sig_rnc(year = 2024, capa = "puente")
#'
#' # Descarga las tarifas de las plazas de cobro de 2024: una tabla sin geometría
#' tarifas = sig_rnc(2024, "tarifas")
#'
#' # Descarga la red vial de 2019, la capa más grande de esa edición (417 MB)
#' red = sig_rnc(2019, "red_vial")
#'
#' # Sobrepone los puentes a los municipios del Marco Geoestadístico
#' municipios = sig_mg(2024, "municipios")
#' puentes.ccl = sf::st_transform(puentes, sf::st_crs(municipios))
#' plot(sf::st_geometry(municipios))
#' plot(sf::st_geometry(puentes.ccl), add = TRUE, pch = 20)
#'
#' # Consulta la dirección del archivo descargado
#' attr(puentes, "fuente")
#' }
#'
#' @return Un objeto de clase \code{sf} en las diez capas con geometría: un data.frame con una fila por elemento, las columnas que publica el INEGI y una columna con la geometría. Un data.frame en las tres tablas sin geometría. El atributo \code{"fuente"} contiene la dirección del archivo descargado.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las ediciones y las capas disponibles. \code{\link{sig_cem}} para el relieve, \code{\link{sig_dcah}} para las colonias, \code{\link{sig_geol}} para la geología, \code{\link{sig_mg}} para las capas del Marco Geoestadístico, \code{\link{sig_suelos}} para las de Suelos, \code{\link{sig_topo}} para las de Topografía y \code{\link{sig_usyv}} para las de Uso del Suelo y Vegetación. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("capas-geograficas")} explica la función con ejemplos.
#' @export
sig_rnc <- function(year, capa) {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(capa)) {
    capa <- NULL
  }
  rnc_obtener(year, capa)
}
