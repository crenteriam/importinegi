#' Red Nacional de Caminos
#'
#' Descarga las capas de la Red Nacional de Caminos (RNC) del INEGI, de 2014 a 2025.
#'
#' La Red Nacional de Caminos (RNC) provee informacion georreferenciada sobre las vias de comunicacion inter-urbana e intra-urbana. Adicionalmente, contiene informacion sobre la infraestructura publica urbana (p. ej. tuneles, puentes, plazas de cobro, marcas de kilometraje, etc.), y la infraestructura de otros medios de transporte (p. ej. transbordadores, aeropuertos, puertos y estaciones de ferrocarril).
#'
#' El INEGI publica la RNC cada año desde 2014, para todo el pais, con la Secretaria de Infraestructura, Comunicaciones y Transportes (SICT) y el Instituto Mexicano del Transporte (IMT). La red esta modelada para calcular rutas: cada segmento de la red vial empieza y termina en una union. Cada edicion se compone de 13 capas (\code{mapa}; 12 en 2014): diez mapas y tres tablas sin geometria. \code{\link{bases_importinegi}} lista las ediciones y sus capas sin descargar nada: \code{bases_importinegi("sig_rnc")}.
#'
#' La funcion devuelve cada capa como la publica el INEGI: conserva los nombres de las columnas, la geometria y el sistema de coordenadas que declara cada archivo. Convierte en \code{NA} el texto \code{"NULL"} y los valores \code{"N/A"} (no aplicable) y \code{"N/D"} (no disponible), que el INEGI usa en varias columnas; por ejemplo, \code{"N/A"} en la administracion y la jurisdiccion de las calles (columnas \code{ADMINISTRA} y \code{JURISDI} de \code{"red_vial"}) y \code{"N/D"} en el nombre de algunos transbordadores. Por eso, en esas columnas, \code{NA} puede significar que el dato no aplica o que no esta disponible. Al terminar, la funcion describe en un mensaje breve el sistema de coordenadas del mapa (seccion Sistema de coordenadas).
#'
#' La funcion toma la direccion de cada edicion del registro de archivos del INEGI que se distribuye con el paquete, descarga en una carpeta temporal solo los archivos de la capa que se pide y la lee. Requiere conexion a internet. Esta funcion requiere el paquete \code{sf}, que no se instala junto con \code{importinegi}. Se instala con \code{install.packages("sf")}.
#'
#' @section Capas:
#' \describe{
#'   \item{\code{"red_vial"}}{Carreteras, calles, caminos, brechas y veredas (lineas).}
#'   \item{\code{"union"}}{Puntos que delimitan los segmentos de la red vial y los conectan con los transbordadores. En 2025, el INEGI la publica con el nombre \code{union_p}; en esta funcion se llama \code{"union"} en todas las ediciones.}
#'   \item{\code{"transbordador"}}{Cruces por agua: transbordadores, pangas y chalanas (lineas).}
#'   \item{\code{"maniobra_prohibida"}}{Maniobras prohibidas: pasos de un segmento de la red vial a otro, a traves de una union, que no estan permitidos (lineas).}
#'   \item{\code{"estructura"}}{Puentes y tuneles de la red vial (puntos).}
#'   \item{\code{"puente"}}{Puentes del inventario de la SICT (puntos).}
#'   \item{\code{"plaza_cobro"}}{Plazas de cobro (puntos).}
#'   \item{\code{"poste_de_referencia"}}{Marcas de kilometraje de las carreteras (puntos).}
#'   \item{\code{"localidad"}}{Localidades urbanas y rurales que son origen o destino de las rutas (puntos).}
#'   \item{\code{"sitio_de_interes"}}{Servicios y atractivos, clasificados por clase y subclase (puntos).}
#'   \item{\code{"tarifas"}}{Tarifas de peaje entre plazas de cobro, por tipo de vehiculo. Tabla sin geometria.}
#'   \item{\code{"tred_localidad"}}{Relacion entre los segmentos de la red vial (\code{ID_RED}) y las localidades (\code{ID_LOC}). Tabla sin geometria. De 2015 en adelante.}
#'   \item{\code{"tred_sitio_de_interes"}}{Relacion entre los segmentos de la red vial (\code{ID_RED}) y los sitios de interes (\code{ID_PI}). Tabla sin geometria.}
#' }
#' \code{mapa} se escribe sin distinguir mayusculas, acentos ni espacios: \code{"Sitio de interes"} equivale a \code{"sitio_de_interes"}.
#'
#' @section Ediciones:
#' Hay una edicion por año, de 2014 a 2025. El INEGI publica una nueva cada diciembre; el paquete la incluye cuando se actualiza su registro.
#'
#' De 2014 a 2024, cada capa es un shapefile; en 2025, todas las capas estan en un solo archivo GeoPackage. Los nombres de las columnas casi no cambian entre ediciones. Las diferencias:
#' \itemize{
#'   \item La clave de la localidad, de 9 digitos (entidad, municipio y localidad), se llama \code{CVE_GEO} de 2014 a 2024 y \code{CVEGEO} en 2025. Es la misma clave de las localidades del Marco Geoestadistico (\code{\link{sig_mg}}).
#'   \item En 2014, \code{"red_vial"} tiene ademas la columna \code{DESC_SUP}.
#'   \item En \code{"maniobra_prohibida"}, las columnas \code{ID_RED1} a \code{ID_RED6} son texto, aunque \code{ID_RED} es numerica en \code{"red_vial"}.
#'   \item La columna con la geometria se llama \code{geometry} de 2014 a 2024 y \code{geom} en 2025.
#'   \item En 2014, \code{"puente"} y \code{"poste_de_referencia"} traen tambien la coordenada Z.
#' }
#'
#' @section Sistema de coordenadas:
#' Todas las ediciones usan coordenadas geograficas: longitud y latitud, en grados, con datum ITRF2008 y elipsoide GRS80. Equivalen al sistema EPSG:6365. La RNC no esta proyectada, a diferencia de los mapas de \code{\link{sig_mg}}, que usan la proyeccion Conica Conforme de Lambert, en metros. La funcion no transforma las coordenadas.
#'
#' El INEGI declara ese sistema de tres maneras: con un nombre propio de 2014 a 2019, con el nombre del sistema EPSG:6365 de 2020 a 2024 y con su codigo en 2025. Las tres describen las mismas coordenadas, pero \code{sf} puede tratarlas como sistemas distintos, y \code{sf::st_crs(mapa)$epsg} puede ser \code{NA} o indicar otro sistema con los mismos parametros. Para combinar capas de ediciones distintas, o para sobreponer la RNC a los mapas del Marco Geoestadistico, hay que llevarlas a un mismo sistema con \code{sf::st_transform()}; por ejemplo, \code{sf::st_transform(puentes, sf::st_crs(municipios))}.
#'
#' Sobre coordenadas geograficas, las distancias y las areas se calculan con \code{sf::st_length()} y \code{sf::st_area()}. La columna \code{LONGITUD} de \code{"red_vial"} y de \code{"transbordador"} esta en metros.
#'
#' Al terminar, la funcion describe en un mensaje el sistema de coordenadas del mapa: el tipo de coordenadas, el datum y el codigo EPSG equivalente. El mensaje se omite con \code{suppressMessages()}. Las tablas sin geometria no tienen sistema de coordenadas.
#'
#' @section Descargas:
#' De 2014 a 2024, el INEGI publica cada edicion como un solo archivo, de 152 a 687 MB, con todas sus capas; la funcion descarga solo los archivos de la capa que se pide. La red vial es la capa mas grande: de 132 a 591 MB, y 3.4 millones de segmentos en 2024. Las demas capas pesan menos de 54 MB y la mayoria, menos de 2 MB.
#'
#' En 2025, todas las capas estan en un solo archivo comprimido de 910 MB. La funcion lo descarga completo, lo descomprime (2.2 GB) y lo conserva durante la sesion de R, para que pedir otra capa de 2025 no repita la descarga.
#'
#' La funcion avisa antes de las descargas de mas de 50 MB. Si el servidor del INEGI no permite descargar solo una parte de un archivo, la funcion descarga el archivo completo de la edicion, con un aviso.
#'
#' @param year Año de la edicion en formato numerico. Es obligatorio. Los años disponibles son de 2014 a 2025.
#' @param mapa Capa en formato alfanumerico. Es obligatorio. Las opciones se describen en la seccion Capas.
#'
#' @examples
#'
#' # Ediciones de la RNC y capas de cada una
#' ediciones <- bases_importinegi("sig_rnc")
#'
#' # Puentes de la edicion 2024
#' \dontrun{puentes <- sig_rnc(year = 2024, mapa = "puente")}
#'
#' # Tarifas de las plazas de cobro de 2024: una tabla sin geometria
#' \dontrun{tarifas <- sig_rnc(2024, "tarifas")}
#'
#' # Red vial de 2019: la descarga mas grande de esa edicion (417 MB)
#' \dontrun{red <- sig_rnc(2019, "red_vial")}
#'
#' # Consulta el sistema de coordenadas y sobrepone los puentes a los municipios
#' \dontrun{sf::st_crs(puentes)}
#' \dontrun{municipios <- sig_mg(2024, "municipios")}
#' \dontrun{puentes.lcc <- sf::st_transform(puentes, sf::st_crs(municipios))}
#' \dontrun{plot(sf::st_geometry(municipios))}
#' \dontrun{plot(sf::st_geometry(puentes.lcc), add = TRUE, pch = 20)}
#'
#' @return Un objeto de clase \code{sf} en los diez mapas: un data.frame con una fila por elemento, las columnas que publica el INEGI y una columna con la geometria. Un data.frame en las tres tablas sin geometria. El atributo \code{"fuente"} contiene la direccion del archivo del INEGI.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las ediciones y las capas disponibles. \code{\link{sig_mg}} para los mapas del Marco Geoestadistico. La viñeta del paquete, \code{vignette("importinegi")}, explica la funcion con ejemplos.
#' @export
sig_rnc <- function(year, mapa) {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(mapa)) {
    mapa <- NULL
  }
  rnc_obtener(year, mapa)
}
