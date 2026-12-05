#' Red Nacional de Caminos
#'
#' Descarga las capas de la Red Nacional de Caminos (RNC) del INEGI, de 2014 a 2025, y devuelve cada una como un objeto de clase \code{sf} o, si no tiene geometria, como un data.frame.
#'
#' La Red Nacional de Caminos (RNC) provee informacion georreferenciada sobre las vias de comunicacion inter-urbana e intra-urbana. Adicionalmente, contiene informacion sobre la infraestructura publica urbana (p. ej. tuneles, puentes, plazas de cobro, marcas de kilometraje, etc.), y la infraestructura de otros medios de transporte (p. ej. transbordadores, aeropuertos, puertos y estaciones de ferrocarril).
#'
#' El INEGI publica la RNC cada año desde 2014, para todo el pais, con la Secretaria de Infraestructura, Comunicaciones y Transportes (SICT) y el Instituto Mexicano del Transporte (IMT). La red esta modelada para calcular rutas: cada segmento de la red vial empieza y termina en una union. Cada edicion se compone de 13 capas (\code{capa}; 12 en 2014): diez con geometria y tres tablas sin ella.
#' \describe{
#'   \item{\code{"red_vial"}}{Carreteras, calles, caminos, brechas y veredas (lineas).}
#'   \item{\code{"union"}}{Puntos que delimitan los segmentos de la red vial y los conectan con los transbordadores. En 2025, el INEGI la publica con el nombre \code{union_p}; en esta funcion se llama \code{"union"} en todas las ediciones.}
#'   \item{\code{"transbordador"}}{Cruces por agua: transbordadores, pangas y chalanas (lineas).}
#'   \item{\code{"maniobra_prohibida"}}{Pasos de un segmento de la red vial a otro, a traves de una union, que no estan permitidos (lineas).}
#'   \item{\code{"estructura"}}{Puentes y tuneles de la red vial (puntos).}
#'   \item{\code{"puente"}}{Puentes del inventario de la SICT (puntos).}
#'   \item{\code{"plaza_cobro"}}{Plazas de cobro (puntos).}
#'   \item{\code{"poste_de_referencia"}}{Marcas de kilometraje de las carreteras (puntos).}
#'   \item{\code{"localidad"}}{Localidades urbanas y rurales que son origen o destino de las rutas (puntos).}
#'   \item{\code{"sitio_de_interes"}}{Servicios y atractivos, clasificados por clase y subclase (puntos).}
#'   \item{\code{"tarifas"}}{Tarifas de peaje entre plazas de cobro, por tipo de vehiculo. Tabla sin geometria.}
#'   \item{\code{"tred_localidad"} y \code{"tred_sitio_de_interes"}}{Relacion de los segmentos de la red vial con las localidades (de 2015 en adelante) y con los sitios de interes. Tablas sin geometria.}
#' }
#' \code{capa} se escribe sin distinguir mayusculas, acentos ni espacios. \code{\link{bases_importinegi}} lista las ediciones y sus capas sin descargar nada: \code{bases_importinegi("sig_rnc")}.
#'
#' La funcion toma la direccion de cada edicion del registro de archivos del INEGI que se distribuye con el paquete, descarga en una carpeta temporal solo los archivos de la capa que se pide y la lee. Requiere conexion a internet y el paquete \code{sf}, que no se instala junto con \code{importinegi}: se instala con \code{install.packages("sf")}. De 2014 a 2024, cada edicion es un solo archivo, de 152 a 687 MB, con un shapefile por capa. La red vial es la capa mas grande: de 132 a 591 MB. La de 2024 tiene 3.4 millones de segmentos y, ya leida, ocupa 3.2 GB de memoria (4 GB la de 2025); al leerla, R usa de 8 a 11 GB. Las demas capas pesan menos de 54 MB. En 2025, todas las capas estan en un archivo GeoPackage de 910 MB (2.2 GB sin comprimir), que se descarga completo y se conserva durante la sesion de R. La funcion avisa antes de las descargas de mas de 50 MB.
#'
#' @section Como unir las tablas:
#' Las capas se relacionan con sus identificadores. Cada segmento de \code{"red_vial"} (\code{ID_RED}) empieza y termina en una union: \code{UNION_INI} y \code{UNION_FIN} son valores de \code{ID_UNION} en \code{"union"}. \code{"tred_localidad"} relaciona los segmentos (\code{ID_RED}) con las localidades (\code{ID_LOC}), y \code{"tred_sitio_de_interes"}, con los sitios de interes (\code{ID_PI}). En \code{"tarifas"}, \code{ID_PLAZA} e \code{ID_PLAZA_E} son valores de \code{ID_PLAZA} en \code{"plaza_cobro"}. En \code{"maniobra_prohibida"}, \code{ID_UNION} es la union y las columnas \code{ID_RED1} a \code{ID_RED6}, los segmentos de la maniobra; estas son texto, aunque \code{ID_RED} es numerica en \code{"red_vial"}.
#'
#' La clave de la localidad, de 9 digitos (entidad, municipio y localidad), es la del Marco Geoestadistico (\code{\link{sig_mg}}). Se llama \code{CVE_GEO} de 2014 a 2024 y \code{CVEGEO} en 2025.
#'
#' @section Contenido de las tablas:
#' La funcion devuelve cada capa como la publica el INEGI: conserva los nombres de las columnas y la geometria. Convierte en \code{NA} el texto \code{"NULL"} y las marcas \code{"N/A"} (no aplicable) y \code{"N/D"} (no disponible), escritas asi o con palabras (\code{"No Aplica"}, \code{"No Disponible"}), que el INEGI usa en varias columnas; por ejemplo, \code{"N/A"} en la administracion y la jurisdiccion de las calles (\code{ADMINISTRA} y \code{JURISDI} de \code{"red_vial"}). Por eso, en esas columnas, \code{NA} puede significar que el dato no aplica o que no esta disponible.
#'
#' Los nombres de las columnas casi no cambian entre ediciones. En 2014, \code{"red_vial"} tiene ademas la columna \code{DESC_SUP}, y \code{"puente"} y \code{"poste_de_referencia"} traen tambien la coordenada Z. La columna con la geometria se llama \code{geometry} de 2014 a 2024 y \code{geom} en 2025. La columna \code{LONGITUD} de \code{"red_vial"} y de \code{"transbordador"} esta en metros. De 2014 a 2024, las tres tablas sin geometria llevan el atributo \code{"data_types"}, con el tipo de cada campo de su archivo DBF: lo agrega la funcion de R que lee esos archivos, no esta en la documentacion del INEGI y en 2025 no existe.
#'
#' @section Proyeccion cartografica:
#' La RNC no tiene proyeccion cartografica: en todas las ediciones, sus coordenadas son geograficas (longitud y latitud, en grados), con datum ITRF2008 (equivale a EPSG:6365). La funcion no las transforma, y al terminar las describe en un mensaje.
#'
#' De 2014 a 2019, el INEGI declara esas coordenadas con un nombre propio: en esas ediciones, \code{sf::st_crs(x)$epsg} es \code{NA} y \code{sf} las trata como distintas de las de 2020 en adelante, que reconoce como EPSG:6365. Para combinar capas de ediciones distintas, o para sobreponerlas a las de \code{\link{sig_mg}}, que usan la proyeccion Conica Conforme de Lambert, se transforman con \code{sf::st_transform()}; por ejemplo, \code{sf::st_transform(puentes, sf::st_crs(municipios))}.
#'
#' @param year Año de la edicion en formato numerico. Es obligatorio. Los años disponibles son de 2014 a 2025.
#' @param capa Capa en formato alfanumerico. Es obligatorio. Las opciones se describen en Detalles.
#'
#' @examples
#'
#' # Consulta las ediciones de la RNC y las capas de cada una
#' ediciones <- bases_importinegi("sig_rnc")
#'
#' # Descarga los puentes de la edicion 2024
#' \dontrun{puentes <- sig_rnc(year = 2024, capa = "puente")}
#'
#' # Descarga las tarifas de las plazas de cobro de 2024: una tabla sin geometria
#' \dontrun{tarifas <- sig_rnc(2024, "tarifas")}
#'
#' # Descarga la red vial de 2019, la capa mas grande de esa edicion (417 MB)
#' \dontrun{red <- sig_rnc(2019, "red_vial")}
#'
#' # Sobrepone los puentes a los municipios del Marco Geoestadistico
#' \dontrun{municipios <- sig_mg(2024, "municipios")}
#' \dontrun{puentes.ccl <- sf::st_transform(puentes, sf::st_crs(municipios))}
#' \dontrun{plot(sf::st_geometry(municipios))}
#' \dontrun{plot(sf::st_geometry(puentes.ccl), add = TRUE, pch = 20)}
#'
#' # Consulta la direccion del archivo descargado
#' \dontrun{attr(puentes, "fuente")}
#'
#' @return Un objeto de clase \code{sf} en las diez capas con geometria: un data.frame con una fila por elemento, las columnas que publica el INEGI y una columna con la geometria. Un data.frame en las tres tablas sin geometria. El atributo \code{"fuente"} contiene la direccion del archivo descargado.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las ediciones y las capas disponibles. \code{\link{sig_mg}} para las capas del Marco Geoestadistico. La viñeta del paquete, \code{vignette("importinegi")}, explica la funcion con ejemplos.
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
