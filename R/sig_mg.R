#' Marco Geoestadistico
#'
#' Descarga los mapas del Marco Geoestadistico del INEGI, de 1995 a 2026.
#'
#' El Marco Geoestadistico Nacional (MGN) es un proyecto geoestadistico que presenta informacion sobre la division política del territorio mexicano en sus diferentes niveles de gobierno (nacional, estatal y municipal), asi como otras formas de clasificacion del territorio nacional.
#'
#' El INEGI ha publicado 26 ediciones del Marco Geoestadistico. Cada edicion se identifica con su año (\code{year}) y, en los años que tienen mas de una, con la version, el mes o el nombre que le da el INEGI (\code{version}). Cada edicion se compone de varios mapas (\code{mapa}): entidades, municipios, areas geoestadisticas basicas (AGEB), localidades y, desde diciembre de 2017, manzanas, vialidades y servicios. \code{\link{bases_importinegi}} lista las ediciones y sus mapas sin descargar nada: \code{bases_importinegi("sig_mg")}.
#'
#' La funcion devuelve cada mapa como lo publica el INEGI: conserva los nombres y el contenido de las columnas y la proyeccion que declara cada archivo. Los nombres de las columnas cambian entre ediciones: la clave de la entidad se llama \code{CVE_EDO} en 2005 y \code{CVE_ENT} en 2010; el nombre del municipio, \code{NOM_MUN} en 2010 y \code{NOMGEO} en 2020. La funcion solo convierte en \code{NA} el texto \code{"NULL"}. El texto se lee con la codificacion que declara cada archivo; en los archivos que no declaran ninguna (la mayoria de 1995 a 2013), como Latin-1. Al terminar, la funcion describe en un mensaje breve el sistema de coordenadas del mapa (seccion Proyeccion).
#'
#' La funcion toma la direccion de cada archivo del registro de archivos del INEGI que se distribuye con el paquete, lo descarga en una carpeta temporal y lo lee. Requiere conexion a internet. Esta funcion requiere el paquete \code{sf}, que no se instala junto con \code{importinegi}. Se instala con \code{install.packages("sf")}.
#'
#' @section Ediciones:
#' El año es el año de edicion que el INEGI asigna a cada producto. Por eso el Marco Geoestadistico de la Encuesta Intercensal 2025 es \code{year = 2026}, y el del Censo Agropecuario 2022 es una de las dos ediciones de \code{year = 2023}.
#' \describe{
#'   \item{1995, 2000, 2005, 2007, 2009, 2013, 2014 y 2016}{Una edicion por año.}
#'   \item{2010}{Cuatro ediciones: \code{version = "4.3"}, \code{"5.0"}, \code{"5.0.A"} y \code{"5.0.A 1:20 000"}. La ultima es la version 5.0.A que el INEGI publica con escala 1:20 000; agrega las islas y las zonas pendientes de asignar.}
#'   \item{2017}{Dos ediciones: \code{"junio"} y \code{"diciembre"}.}
#'   \item{2018}{Tres ediciones: \code{"febrero"}, \code{"junio"} y \code{"diciembre"}.}
#'   \item{2019, 2020, 2021, 2022, 2024, 2025 y 2026}{Una edicion por año: septiembre de 2019, Censo de Poblacion y Vivienda 2020, diciembre de 2021, diciembre de 2022, 2024, 2025 y Encuesta Intercensal 2025.}
#'   \item{2023}{Dos ediciones: \code{"censo agropecuario 2022"} y \code{"diciembre"}.}
#' }
#' Cuando el año tiene mas de una edicion y no se indica \code{version}, la funcion se detiene y muestra las versiones de ese año.
#'
#' @section Mapas:
#' \describe{
#'   \item{\code{"entidades"}}{Areas geoestadisticas estatales (poligonos). Todas las ediciones.}
#'   \item{\code{"municipios"}}{Areas geoestadisticas municipales (poligonos). Todas las ediciones.}
#'   \item{\code{"ageb_rural"}}{Areas geoestadisticas basicas rurales (poligonos). 2007, 2010 (version 4.3), 2014, 2016 y de 2017 en adelante.}
#'   \item{\code{"ageb_urbana"}}{Areas geoestadisticas basicas urbanas (poligonos). 2000, 2005, 2009, 2010 (version 5.0), 2013 y desde diciembre de 2017.}
#'   \item{\code{"localidades_urbanas"}}{Poligonos de las localidades urbanas. 2007, 2009, 2010 y 2013.}
#'   \item{\code{"localidades_amanzanadas"}}{Poligonos de las localidades urbanas y rurales amanzanadas. De 2016 en adelante.}
#'   \item{\code{"localidades_rurales"}}{Puntos de las localidades rurales. 2007, 2009, 2010, 2013 y de 2017 en adelante.}
#'   \item{\code{"integracion_territorial"}}{Puntos de localidades que el INEGI publica con ese nombre. 2014 y 2016.}
#'   \item{\code{"territorio_insular"}}{Islas (poligonos). 2010 (version 5.0.A 1:20 000) y de 2014 en adelante.}
#'   \item{\code{"manzanas"}, \code{"frentes"} y \code{"vialidades"}}{Manzanas (poligonos), frentes de manzana (lineas) y ejes de vialidad (lineas). Desde diciembre de 2017.}
#'   \item{\code{"servicios_area"}, \code{"servicios_linea"} y \code{"servicios_punto"}}{Servicios e informacion complementaria: areas verdes, camellones y glorietas (poligonos); rios, vias de ferrocarril y corrientes de agua (lineas); palacios municipales, parques y otros sitios (puntos). Desde diciembre de 2017.}
#'   \item{\code{"caserio_disperso"}}{Caserio disperso (puntos). Desde diciembre de 2017.}
#'   \item{\code{"poligono_externo"} y \code{"poligono_externo_manzana"}}{Poligonos que delimitan las localidades rurales con caserio disperso, y el caserio disperso en la periferia de las localidades urbanas. Desde diciembre de 2018.}
#' }
#' Las versiones 4.3 y 5.0.A 1:20 000 de 2010 publican aparte las zonas en disputa entre entidades. Se piden con \code{"zonas_entidades"}, \code{"zonas_municipios"}, \code{"zonas_ageb_rural"} (solo en la version 4.3), \code{"zonas_localidades_urbanas"} y \code{"zonas_localidades_rurales"}.
#'
#' De diciembre de 2017 en adelante, \code{mapa} acepta tambien el codigo que el INEGI le da a cada capa: \code{"ENT"}, \code{"MUN"}, \code{"AR"}, \code{"A"}, \code{"LPR"}, \code{"L"}, \code{"M"}, \code{"FM"}, \code{"E"}, \code{"TI"}, \code{"SIA"}, \code{"SIL"}, \code{"SIP"}, \code{"PE"}, \code{"PEM"} y \code{"CD"}.
#'
#' @section Proyeccion:
#' La funcion devuelve cada mapa con la proyeccion que declara su archivo: no la transforma ni la sustituye. \code{sf::st_crs(mapa)} la muestra.
#'
#' Casi todos los mapas usan la proyeccion Conica Conforme de Lambert (CCL) con los mismos parametros: meridiano central a 102 grados oeste, latitud de origen a 12 grados norte, paralelos estandar a 17.5 y 29.5 grados norte, falso este de 2 500 000 metros, falso norte de 0 y elipsoide GRS80. Las coordenadas estan en metros. El datum cambia con la edicion:
#' \describe{
#'   \item{De 1995 a 2013}{ITRF92. Los parametros son los de la proyeccion EPSG:6362.}
#'   \item{2014}{Los mapas \code{"entidades"}, \code{"municipios"}, \code{"ageb_rural"} e \code{"integracion_territorial"} no estan proyectados: vienen en coordenadas geograficas (longitud y latitud, en grados), con datum ITRF92; equivalen al sistema EPSG:4483. \code{"territorio_insular"} viene en CCL con datum ITRF92.}
#'   \item{De 2016 en adelante}{ITRF2008. Los parametros son los de la proyeccion EPSG:6372.}
#' }
#' Hay tres excepciones:
#' \itemize{
#'   \item En 2005, el INEGI no publica el archivo de proyeccion de \code{"entidades"} ni de \code{"municipios"}. La funcion devuelve esos mapas sin proyeccion y lo avisa. Sus coordenadas tienen la misma extension que las de 1995, que usa CCL con datum ITRF92; la proyeccion se asigna con \code{sf::st_set_crs(mapa, 6362)}.
#'   \item En 2000, \code{"ageb_urbana"} declara el datum ITRF2008, y no el ITRF92 de los otros mapas de esa edicion.
#'   \item En 2024, \code{"frentes"} viene en coordenadas geograficas con datum WGS 84 (EPSG:4326).
#' }
#' El INEGI escribe el nombre de la proyeccion de varias maneras, que cambian entre ediciones, entre los mapas de una misma edicion y entre el archivo de todo el pais y el de una entidad. Por eso \code{sf::st_crs(mapa)$epsg} suele ser \code{NA} (\code{sf} reconoce el codigo EPSG solo en algunos mapas), y \code{sf} puede tratar como distintas las proyecciones de dos mapas que usan los mismos parametros. Para sobreponer mapas de ediciones o de proyecciones distintas, o para pasarlos a longitud y latitud, hay que transformarlos a una proyeccion comun con \code{sf::st_transform()}; por ejemplo, \code{sf::st_transform(mapa, 4326)}. La transformacion desde la proyeccion que declara el INEGI da el mismo resultado que desde el codigo EPSG correspondiente.
#'
#' Cuando se piden varias entidades, sus archivos se combinan sin transformar las coordenadas. Si esos archivos escriben la misma proyeccion de distinta manera, el mapa combinado conserva la declaracion del primer archivo y la funcion lo avisa. Si declaran proyecciones distintas, la funcion se detiene.
#'
#' Al terminar, la funcion describe en un mensaje el sistema de coordenadas del mapa: si esta proyectado y con que proyeccion, o si esta en coordenadas geograficas; el datum, y el codigo EPSG equivalente. Por ejemplo, para un mapa de 2025: Conica Conforme de Lambert, en metros, con datum ITRF2008, equivalente a EPSG:6372. El codigo se indica aunque \code{sf::st_crs(mapa)$epsg} sea \code{NA} o indique otro sistema con los mismos parametros (en algunos mapas, \code{sf} identifica la version global del datum ITRF, y no la que usa el INEGI). Si el mapa no trae proyeccion, el mensaje lo dice. El mensaje se omite con \code{suppressMessages()}.
#'
#' @section Descargas:
#' De diciembre de 2017 en adelante, el INEGI publica un archivo por edicion, mapa y entidad, y otro con todo el pais; la funcion descarga solo el que se pide. De 1995 a junio de 2017, cada edicion es un solo archivo con todo el pais y todos sus mapas, de 35 a 202 MB; la funcion lo descarga completo y lee el mapa indicado. Las ediciones de febrero y junio de 2018 y la del Censo Agropecuario 2022 pesan de 2.4 a 2.9 GB y se publican por entidad; la funcion descarga solo la parte de la entidad indicada, de 29 a 203 MB. En esas tres ediciones, \code{estado = "nacional"} descarga las partes de las 32 entidades y las combina, salvo en los cuatro mapas de la edicion del Censo Agropecuario 2022 que el INEGI publica tambien para todo el pais (\code{"entidades"}, \code{"municipios"}, \code{"localidades_amanzanadas"} y \code{"localidades_rurales"}).
#'
#' Los archivos de las ediciones de 1995 a junio de 2017 y las partes por entidad de las tres ediciones anteriores se conservan en una carpeta temporal durante la sesion de R: pedir otro mapa de la misma edicion, o de la misma entidad, no repite la descarga.
#'
#' Los mapas de manzanas, frentes de manzana y vialidades de todo el pais son muy grandes: de 2.3 a 13 millones de elementos. La funcion avisa antes de descargarlos. El de frentes de manzana de todo el pais se arma con los archivos de las 32 entidades.
#'
#' @param year Año de edicion del Marco Geoestadistico en formato numerico. Es obligatorio. Los años disponibles son 1995, 2000, 2005, 2007, 2009, 2010, 2013, 2014 y de 2016 a 2026.
#' @param mapa Mapa en formato alfanumerico. Es obligatorio. Las opciones se describen en la seccion Mapas; no todos los mapas existen en todas las ediciones.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de Mexico"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayusculas ni acentos. Acepta varias entidades a la vez, que se combinan en un solo mapa. \code{"nacional"} devuelve el mapa de todo el pais. Por omision, \code{"nacional"}; en los mapas \code{"manzanas"}, \code{"frentes"} y \code{"vialidades"}, y en las ediciones que el INEGI publica solo por entidad, \code{"Aguascalientes"}, con un aviso de cuanto pesaria la descarga de todo el pais. En las ediciones de 1995 a junio de 2017, que el INEGI publica solo para todo el pais, la funcion conserva las filas de las entidades indicadas. Las zonas en disputa no pertenecen a una entidad y se devuelven completas.
#' @param version Solo para los años con mas de una edicion (2010, 2017, 2018 y 2023): version, mes o nombre que el INEGI le da a la edicion, en formato alfanumerico y sin distinguir mayusculas ni acentos. Las opciones se describen en la seccion Ediciones.
#'
#' @examples
#'
#' # Ediciones del Marco Geoestadistico y mapas de cada una
#' ediciones <- bases_importinegi("sig_mg")
#'
#' # Municipios de todo el pais en la edicion 2025
#' \dontrun{municipios <- sig_mg(year = 2025, mapa = "municipios")}
#'
#' # Consulta la proyeccion del mapa y lo pasa a longitud y latitud
#' \dontrun{sf::st_crs(municipios)}
#' \dontrun{municipios.geo <- sf::st_transform(municipios, 4326)}
#'
#' # Manzanas de Colima en el Marco Geoestadistico del Censo 2020
#' \dontrun{manzanas <- sig_mg(2020, "manzanas", estado = "Colima")}
#'
#' # En los años con varias ediciones, la version se escribe como la escribe el INEGI
#' \dontrun{mun10 <- sig_mg(2010, "municipios", version = "5.0")}
#' \dontrun{mun18 <- sig_mg(2018, "municipios", version = "diciembre")}
#'
#' # Descarga el mapa de entidades de 1995 y lo visualiza
#' \dontrun{estados95 <- sig_mg(year = 1995, mapa = "entidades")}
#' \dontrun{plot(sf::st_geometry(estados95))}
#'
#' @return Siempre un solo mapa: un objeto de clase \code{sf}, que es un data.frame con una fila por elemento del mapa, las columnas que publica el INEGI y una columna con la geometria. Cuando se piden varias entidades, sus mapas se combinan en ese mismo objeto. El atributo \code{"fuente"} contiene la direccion de los archivos descargados.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las ediciones y los mapas disponibles. La viñeta del paquete, \code{vignette("importinegi")}, explica la funcion con ejemplos. \code{\link{sig_rnc}} para la Red Nacional de Caminos.
#' @export
sig_mg <- function(year, mapa, estado = NULL, version = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(mapa)) {
    mapa <- NULL
  }
  marcogeo_obtener(year, mapa, estado, version)
}
