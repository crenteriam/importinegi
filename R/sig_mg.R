#' Marco Geoestadístico (MG)
#'
#' Descarga las capas del Marco Geoestadístico (MG) del INEGI, desde 1995, y devuelve cada una como un objeto de clase \code{sf}.
#'
#' El Marco Geoestadístico es un proyecto geoestadístico que presenta información sobre la división política del territorio mexicano en sus diferentes niveles de gobierno (nacional, estatal y municipal), así como otras formas de clasificación del territorio nacional.
#'
#' Cada edición se identifica con su año (\code{year}) y, en los años que tienen varias, con su versión (\code{version}). El año es el que el INEGI asigna a cada producto: el Marco Geoestadístico de la Encuesta Intercensal 2025 es \code{year = 2026}. Cada edición se compone de varias capas (\code{capa}):
#' \describe{
#'   \item{\code{"entidades"} y \code{"municipios"}}{Áreas geoestadísticas estatales y municipales (polígonos). Todas las ediciones.}
#'   \item{\code{"ageb_urbana"} y \code{"ageb_rural"}}{Áreas geoestadísticas básicas (polígonos): urbanas (2000, 2005, 2009, 2010, 2013 y desde diciembre de 2017) y rurales (2007, 2010, 2014 y de 2016 en adelante).}
#'   \item{\code{"localidades_urbanas"}, \code{"localidades_amanzanadas"} y \code{"localidades_rurales"}}{Polígonos de las localidades urbanas (de 2007 a 2013) y de las amanzanadas (de 2016 en adelante), y puntos de las rurales (de 2007 a 2013 y de 2017 en adelante).}
#'   \item{\code{"integracion_territorial"} y \code{"territorio_insular"}}{Puntos de localidades (2014 y 2016) e islas (polígonos; 2010 y de 2014 en adelante).}
#'   \item{\code{"manzanas"}, \code{"frentes"} y \code{"vialidades"}}{Manzanas (polígonos), frentes de manzana y ejes de vialidad (líneas). Desde diciembre de 2017.}
#'   \item{\code{"servicios_area"}, \code{"servicios_linea"} y \code{"servicios_punto"}}{Servicios e información complementaria: áreas verdes y camellones (polígonos); ríos y vías de ferrocarril (líneas); palacios municipales, parques y otros sitios (puntos). Desde diciembre de 2017.}
#'   \item{\code{"caserio_disperso"}, \code{"poligono_externo"} y \code{"poligono_externo_manzana"}}{Caserío disperso (puntos; desde diciembre de 2017) y polígonos que lo delimitan (desde diciembre de 2018).}
#' }
#' Dos ediciones de 2010 publican aparte las zonas en disputa entre entidades (\code{"zonas_entidades"}, \code{"zonas_municipios"} y otras tres). No todas las capas existen en todas las ediciones: \code{bases_importinegi("sig_mg")} lista las de cada una.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, lo descarga en una carpeta temporal y lo lee. Requiere conexión a internet y el paquete \code{sf}, que no se instala junto con \code{importinegi}: se instala con \code{install.packages("sf")}. De diciembre de 2017 en adelante, descarga solo el archivo de la capa y de la entidad que se piden. De 1995 a junio de 2017, cada edición es un solo archivo de todo el país, de 35 a 202 MB, que se descarga completo y se conserva durante la sesión de R. Las capas de manzanas, frentes de manzana y vialidades de todo el país son muy grandes. En 2025, las manzanas tienen 2.5 millones de elementos y, ya leídas, ocupan 2.5 GB de memoria; las vialidades, 7.2 millones y 6 GB, y los frentes de manzana, 13.2 millones y cerca de 12 GB. Al leerlas, R usa más del doble de esa memoria.
#'
#' @section Entidades federativas:
#' Sin \code{estado}, la función devuelve la capa de todo el país. Hay dos excepciones, en las que descarga Aguascalientes y avisa cuánto pesaría todo el país: las capas \code{"manzanas"}, \code{"frentes"} y \code{"vialidades"}, y las cuatro ediciones que el INEGI publica por entidad (febrero y junio de 2018, Censo Agropecuario 2022 y 2026; en las dos últimas, \code{"entidades"}, \code{"municipios"} y las dos capas de localidades sí tienen archivo de todo el país). En las ediciones de 1995 a junio de 2017, que solo existen para todo el país, \code{estado} conserva las filas de las entidades indicadas. Varias entidades se combinan en un solo objeto, sin transformar sus coordenadas. Las zonas en disputa no pertenecen a una entidad y se devuelven completas, y el territorio insular solo existe en 13 entidades.
#'
#' @section Contenido de las tablas:
#' La función devuelve cada capa como la publica el INEGI: conserva los nombres de las columnas y la geometría. Convierte en \code{NA} el texto \code{"NULL"} y las marcas \code{"N/A"} y \code{"No Aplica"}, con mayúsculas o minúsculas; las celdas vacías también son \code{NA}. Se conservan como texto \code{"N/D"}, \code{"No Disponible"} y la palabra \code{"Ninguno"}, que el INEGI escribe en algunos nombres. De diciembre de 2017 en adelante, cada capa trae la clave geoestadística en \code{CVEGEO} y sus partes en \code{CVE_ENT}, \code{CVE_MUN}, \code{CVE_LOC}, \code{CVE_AGEB} y \code{CVE_MZA}, como texto con ceros a la izquierda; entidades, municipios y localidades traen el nombre en \code{NOMGEO}. \code{CVEGEO} identifica cada elemento en las capas de entidades, municipios, AGEB, localidades y manzanas; en las demás puede repetirse. En las ediciones anteriores, y en varias capas de las de febrero y junio de 2018, los nombres de las columnas son otros: la clave de la entidad es \code{CVE_EDO} en 2005; el nombre del municipio, \code{NOM_MUN} (\code{NOMBRE_MUN} en 2005), y en 2000 la clave del municipio viene completa en \code{CVEMUNI}.
#'
#' El texto se devuelve en UTF-8, con los acentos dañados corregidos cuando el daño se puede deshacer. En las capas de polígonos puede haber unas cuantas geometrías que \code{sf} considera no válidas (menos de 30 por capa); se corrigen con \code{sf::st_make_valid()}.
#'
#' @section Proyección cartográfica:
#' La función devuelve cada capa con la proyección cartográfica que declara su archivo, sin transformarla, y al terminar la describe en un mensaje. Casi todas las capas usan la proyección Cónica Conforme de Lambert, en metros: con datum ITRF92 de 1995 a 2013 (equivale a EPSG:6362) y con datum ITRF2008 de 2016 en adelante (EPSG:6372).
#'
#' Hay cuatro excepciones. En 2014, \code{"entidades"}, \code{"municipios"}, \code{"ageb_rural"} e \code{"integracion_territorial"} no tienen proyección cartográfica: sus coordenadas son geográficas (longitud y latitud, en grados), con datum ITRF92 (EPSG:4483); \code{"territorio_insular"} conserva la proyección de Lambert con ITRF92. En 2005, \code{"entidades"} y \code{"municipios"} no traen archivo de proyección: se devuelven sin ella, con un aviso, y se les asigna con \code{sf::st_set_crs(x, 6362)}. En 2000, \code{"ageb_urbana"} declara el datum ITRF2008. En 2024, \code{"frentes"} viene en coordenadas geográficas con datum WGS 84 (EPSG:4326).
#'
#' El INEGI escribe el nombre de una misma proyección de varias maneras, por lo que \code{sf::st_crs(x)$epsg} suele ser \code{NA} y \code{sf} puede tratar como distintas dos capas que tienen la misma. Para sobreponer capas de ediciones distintas, o para pasarlas a longitud y latitud, se transforman con \code{sf::st_transform()}; por ejemplo, \code{sf::st_transform(x, 4326)}.
#'
#' @param year Año de edición en formato numérico. Es obligatorio. Los años disponibles, desde 1995, se consultan con \code{bases_importinegi("sig_mg")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param capa Capa en formato alfanumérico. Es obligatorio. Las opciones se describen en Detalles; de diciembre de 2017 en adelante se acepta también el código que el INEGI le da a cada capa (\code{"MUN"}, \code{"FM"}).
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. \code{"nacional"} devuelve la capa de todo el país. Por omisión, \code{"nacional"}, con las excepciones de la sección Entidades federativas.
#' @param version Versión de la edición, para los años que tienen varias. Las opciones son: en 2010, \code{"4.3"}, \code{"5.0"}, \code{"5.0.A"} y \code{"5.0.A 1:20 000"}; en 2017, \code{"junio"} y \code{"diciembre"}; en 2018, \code{"febrero"}, \code{"junio"} y \code{"diciembre"}; en 2023, \code{"censo agropecuario 2022"} y \code{"diciembre"}; en 2026, \code{"encuesta intercensal 2025"} y \code{"2026"}. Si falta en uno de esos años, la función se detiene y lista sus versiones. En un año que tenía una sola edición y recibe otra, sin \code{version} se descarga la primera, con un aviso.
#'
#' @examples
#'
#' # Consulta las ediciones del Marco Geoestadístico y las capas de cada una
#' ediciones = bases_importinegi("sig_mg")
#'
#' \dontrun{
#' # Descarga los municipios de la edición 2025
#' municipios = sig_mg(year = 2025, capa = "municipios")
#'
#' # Descarga las manzanas de Colima del Marco Geoestadístico del Censo 2020
#' manzanas = sig_mg(2020, "manzanas", estado = "Colima")
#'
#' # En los años con varias ediciones, indica la versión
#' mun18 = sig_mg(2018, "municipios", version = "diciembre")
#'
#' # Consulta la proyección cartográfica y pasa la capa a longitud y latitud
#' sf::st_crs(municipios)
#' municipios.geo = sf::st_transform(municipios, 4326)
#'
#' # Dibuja la capa
#' plot(sf::st_geometry(municipios))
#'
#' # Consulta la dirección del archivo descargado
#' attr(municipios, "fuente")
#' }
#'
#' @return Un objeto de clase \code{sf}: un data.frame con una fila por elemento, las columnas que publica el INEGI y la columna \code{GEOMETRY}, con la geometría. El atributo \code{"fuente"} contiene la dirección de los archivos descargados.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las ediciones y las capas. Otras capas: \code{\link{sig_cem}} (relieve), \code{\link{sig_dcah}} (colonias), \code{\link{sig_geol}} (geología), \code{\link{sig_rnc}} (caminos), \code{\link{sig_sue}} (suelos), \code{\link{sig_topo}} (topografía) y \code{\link{sig_usyv}} (uso del suelo). \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("capas-geograficas")} explica la función con ejemplos.
#' @export
sig_mg <- function(year, capa, estado = NULL, version = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(capa)) {
    capa <- NULL
  }
  marcogeo_obtener(year, capa, estado, version)
}
