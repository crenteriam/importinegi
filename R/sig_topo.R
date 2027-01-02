#' Topografía Base (TOPO)
#'
#' Descarga las capas de Topografía Base (TOPO) del INEGI (el relieve, el agua, las vías, las localidades, los servicios y los nombres geográficos, entre otras), a escala 1:50 000 y 1:250 000, y devuelve cada una como un objeto de clase \code{sf}.
#'
#' Desde 2023, el INEGI publica cada año un conjunto de todo el país a escala 1:50 000, con 95 capas. También tiene uno a escala 1:250 000, de 2023, con 66 capas y menos detalle, que se pide con \code{escala}.
#'
#' Las capas se llaman como en el INEGI, y la terminación dice su geometría: \code{_p}, puntos; \code{_l}, líneas, y \code{_a}, polígonos. Un mismo objeto puede estar en dos capas, según su tamaño: \code{"escuela_a"} tiene los polígonos de las escuelas, y \code{"escuela_p"}, los puntos de las más pequeñas. Para contarlas hacen falta las dos. Si solo hay una con ese nombre, la terminación se puede omitir (\code{"presa"}). \code{\link{bases_importinegi}} lista las capas sin descargar nada: \code{bases_importinegi("sig_topo")}. La viñeta \code{vignette("capas-geograficas")} las describe.
#'
#' Casi todas las capas pesan menos de 60 MB, y la de los caminos, cerca de 600. Dos son mucho más grandes:
#' \describe{
#'   \item{\code{"corriente_ag_l"}, los ríos y arroyos}{La de todo el país pesa 2.7 GB, y solo se descarga con \code{estado = "nacional"}.}
#'   \item{\code{"curva_nivel_l"}, las curvas de nivel}{La de todo el país pesa más de 8 GB y no se descarga: se pide por entidad.}
#' }
#' A escala 1:250 000, las dos se descargan de todo el país (390 y 814 MB). De la edición de 2023 a escala 1:50 000 no se descarga ninguna, porque el INEGI las publica en otra forma.
#'
#' Los archivos por entidad, que se piden con \code{estado}, son de una sola edición, porque el INEGI sustituye los anteriores: es la que tiene \code{"nacional y por entidad"} en la columna \code{cobertura} de \code{bases_importinegi("sig_topo")}. En ellos, lo que cruza un límite estatal viene cortado, y hay algunos objetos de las entidades vecinas.
#'
#' Para las carreteras y las calles suele convenir \code{\link{sig_rnc}}, que sirve para calcular rutas, y para las localidades y las manzanas, \code{\link{sig_mg}}, que es la fuente oficial. La función no descarga las cartas sueltas, el conjunto 1968-2018 ni la escala 1:1 000 000, que se pueden obtener en el sitio del INEGI.
#'
#' La función toma la dirección de cada capa del registro de bases de datos del paquete, que se actualiza en línea, descarga en una carpeta temporal solo los archivos de la capa que se pide y la lee. Requiere conexión a internet y el paquete \code{sf}, que no se instala junto con \code{importinegi}: se instala con \code{install.packages("sf")}. La función avisa antes de las descargas de más de 50 MB. Ya leídas, las capas más grandes ocupan de 1 a 1.5 GB de memoria, y las corrientes de agua de todo el país, cerca de 4.5 GB.
#'
#' @section Contenido de las tablas:
#' La función devuelve cada capa como la publica el INEGI: conserva sus columnas, con los nombres en mayúsculas, y la geometría. Convierte en \code{NA} el texto \code{"NULL"} y las marcas \code{"N/A"}, \code{"No aplica"} y \code{"No aplicable"}, con mayúsculas o minúsculas, y conserva como texto \code{"N/D"}, no disponible, y \code{"Ninguno"}. \code{ID} identifica cada objeto (\code{IDENTIFICA}, a escala 1:250 000), y \code{NOM_GEO}, su nombre (\code{NOMBRE}), que falta en la mayoría de los arroyos y de los cuerpos de agua. La clave de la entidad solo está en las localidades y en las manzanas: se llama \code{CVE_EDO} hasta 2024 y en los archivos por entidad de 2025, y \code{CVE_ENT} en los demás. Los ejemplos muestran cómo limitar las demás capas a una entidad.
#'
#' En las localidades, \code{NUM_HAB} trae la población del Censo de 2020, pero no se debe sumar: cada polígono repite la de toda su localidad. En 2026, la suma da 293 millones de habitantes. Además, el \code{0} no siempre significa que no viva nadie: Monterrey lo trae desde 2024. La función lo avisa.
#'
#' La diferencia entre dos ediciones no es un cambio en el terreno, sino un avance del mapa: de 2023 a 2026, los pozos pasan de 19,030 a 56,405. Ningún objeto dice de qué fecha es. Entre escalas, una misma palabra puede significar otra cosa: a 1:50 000, las terracerías son caminos, y a 1:250 000, carreteras. Puede haber polígonos que \code{sf} considera no válidos; se corrigen con \code{sf::st_make_valid()}.
#'
#' @section Proyección cartográfica:
#' Las capas no tienen proyección cartográfica: sus coordenadas son geográficas (longitud y latitud, en grados), con datum ITRF2008 (equivale a EPSG:6365), como las de la Red Nacional de Caminos. La función lo indica en un mensaje. Para medir superficies, o para combinar una capa con las de \code{\link{sig_mg}}, primero se transforma con \code{sf::st_transform()}.
#'
#' @param year Año de la edición en formato numérico. Es obligatorio. Los años disponibles, desde 2023, se consultan con \code{bases_importinegi("sig_topo")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param capa Capa en formato alfanumérico: por ejemplo, \code{"presa_l"} o \code{"pozo_p"}. Es obligatorio. Se escribe sin distinguir mayúsculas, acentos ni espacios. Si se escribe otra palabra (\code{"hospitales"}), el error sugiere las capas que la describen.
#' @param estado Entidad federativa, solo en la edición que tiene archivos por entidad. Acepta el nombre (\code{"Jalisco"}), la abreviatura (\code{"jal"}) o la clave del INEGI (\code{14}), y varias entidades a la vez, que se combinan en una sola capa. \code{"nacional"} es todo el país. Por omisión, todo el país; en las dos capas grandes, Aguascalientes si la edición tiene archivos por entidad y, si no, un error que explica las opciones.
#' @param escala Escala, con el denominador en formato numérico: \code{50000} o \code{250000}. También acepta \code{"1:250 000"}. Por omisión, \code{50000}.
#'
#' @examples
#'
#' # Consulta las ediciones y las capas de cada una
#' ediciones = bases_importinegi("sig_topo")
#' ediciones[, c("year", "base", "cobertura")]
#'
#' \dontrun{
#' # Descarga las presas de todo el país de la edición 2026
#' presas = sig_topo(year = 2026, capa = "presa_l")
#' plot(sf::st_geometry(presas))
#'
#' # Descarga las curvas de nivel de Aguascalientes
#' curvas = sig_topo(2025, "curva_nivel_l", estado = "Aguascalientes")
#'
#' # Descarga los ríos y arroyos de todo el país a escala 1:250 000
#' rios = sig_topo(2023, "corriente_ag_l", escala = 250000)
#'
#' # Cuenta las escuelas, que están en dos capas
#' nrow(sig_topo(2026, "escuela_a")) + nrow(sig_topo(2026, "escuela_p"))
#'
#' # Conserva las presas de Jalisco, con el Marco Geoestadístico
#' jalisco = sig_mg(2025, "entidades", estado = "Jalisco")
#' jalisco = sf::st_transform(jalisco, sf::st_crs(presas))
#' presas.jalisco = presas[jalisco, ]
#'
#' # Obtiene la población de cada localidad una sola vez
#' localidades = sig_topo(2026, "localidad_a")
#' poblacion = aggregate(NUM_HAB ~ CVEGEO, data = localidades, FUN = max)
#'
#' # Consulta la dirección del archivo descargado
#' attr(presas, "fuente")
#' }
#'
#' @return Un objeto de clase \code{sf}: un data.frame con una fila por objeto, las columnas que publica el INEGI y la columna \code{GEOMETRY}, con la geometría. El atributo \code{"fuente"} contiene la dirección de los archivos descargados.
#' @seealso \code{\link{bases_importinegi}} para consultar las ediciones y las capas sin descargar nada. \code{\link{sig_cem}} para la altitud en una cuadrícula, \code{\link{sig_geol}} para la geología, \code{\link{sig_mg}} para el Marco Geoestadístico y \code{\link{sig_rnc}} para la Red Nacional de Caminos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("capas-geograficas")} explica la función con ejemplos.
#' @export
sig_topo <- function(year, capa, estado = NULL, escala = 50000) {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(capa)) {
    capa <- NULL
  }
  topo_obtener(year, capa, estado, escala)
}
