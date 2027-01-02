#' Geología y Fisiografía (GEOL)
#'
#' Descarga las capas de Geología y Fisiografía (GEOL) del INEGI (la fisiografía, las rocas, las fallas, las minas, los fenómenos geológicos, la costa y la petrografía) y devuelve cada una como un objeto de clase \code{sf}.
#'
#' El programa describe el relieve, las rocas y los fenómenos geológicos del país. No se publica por años ni por series: cada capa tiene una sola edición, y la función dice cuál es al descargarla. Por eso no tiene el argumento \code{year}.
#'
#' Hay 26 capas, que se eligen con \code{capa}:
#' \describe{
#'   \item{Fisiografía, escala 1:1 000 000 (edición de 2001)}{\code{"provincias"}, \code{"subprovincias"} y \code{"topoformas"} (sierras, llanuras, lomeríos, valles).}
#'   \item{Geología, escala 1:1 000 000 (edición de 2002)}{\code{"fallas"}, con las fracturas y los ejes estructurales; \code{"minas"}, con los volcanes y las zonas geotérmicas, y \code{"rocas_nacional"}, las rocas de todo el país, con menos detalle que en la carta geológica.}
#'   \item{Inventario Nacional de Fenómenos Geológicos (edición de 2024)}{\code{"sismos"}, de 1696 a enero de 2020; \code{"volcanes"}; \code{"movimientos"}, los movimientos en masa, como deslizamientos y caídos; \code{"inundaciones"}; \code{"erosion_costera"}; \code{"subsidencia"}, las fallas y grietas por hundimiento, y \code{"sitios_subsidencia"}. De la primera edición (2011), \code{"colapsos"} y \code{"zonas_inundacion"}, que no están en las siguientes.}
#'   \item{Erosión costera, de 2012 a 2022 (edición de 2024)}{\code{"playas"}, su avance o retroceso; \code{"tipo_costa"}; \code{"infraestructura_costera"}, y \code{"transectos"}.}
#'   \item{Petrografía (edición de 2019)}{Muestras analizadas en laboratorio: \code{"muestras_igneas"}, \code{"muestras_sedimentarias"}, \code{"muestras_metamorficas"} y \code{"muestras_fosiles"}.}
#'   \item{Carta geológica, escala 1:250 000, serie I (de 1977 a 1989)}{\code{"rocas"}, con su clase, su tipo y su edad; \code{"estructuras"}, las fallas, las fracturas y los ejes, y \code{"sitios_geologicos"}, con estratos, minas y bancos de material.}
#' }
#' \code{capa} se escribe sin distinguir mayúsculas, acentos ni espacios. \code{\link{bases_importinegi}} lista las capas sin descargar nada: \code{bases_importinegi("sig_geol")}.
#'
#' El INEGI no publica la carta geológica en un archivo de todo el país, sino en 142 cartas, que se eligen con \code{carta}. La viñeta \code{vignette("capas-geograficas")} dice qué entidades cubre cada una; si se escribe una entidad en \code{carta}, el error dice cuáles la cubren. No hay carta de la isla Guadalupe, de las islas Revillagigedo ni del arrecife Alacranes. Si no hace falta ese detalle, \code{"rocas_nacional"} tiene las rocas de todo el país en una sola capa. \code{sf} considera no válidos tres de sus polígonos; se corrigen con \code{sf::st_make_valid()}.
#'
#' La función no descarga las demás capas de las ediciones de 2011 y 2020 del inventario, porque la de 2024 las contiene casi por completo; los puntos y las líneas de susceptibilidad que repiten el inventario, ni las cartas en PDF. Todo se puede obtener en el sitio del INEGI.
#'
#' La función toma la dirección de cada capa del registro de bases de datos del paquete, que se actualiza en línea, descarga en una carpeta temporal solo los archivos de la capa que se pide y la lee. Requiere conexión a internet y el paquete \code{sf}, que no se instala junto con \code{importinegi}: se instala con \code{install.packages("sf")}. Las capas de todo el país pesan 28 MB o menos. Las rocas de las 142 cartas pesan 129 MB y, ya leídas, ocupan cerca de 250 MB de memoria. La función avisa antes de las descargas de más de 50 MB.
#'
#' @section Contenido de las tablas:
#' La función devuelve cada capa como la publica el INEGI: conserva sus columnas, con los nombres en mayúsculas, y la geometría. Convierte en \code{NA} el texto \code{"NULL"} y las marcas \code{"N/A"}, \code{"No aplica"} y \code{"No aplicable"}, con mayúsculas o minúsculas. Conserva como texto \code{"N/D"}, no disponible, y \code{"N"}, ninguno, que en la entidad de los sismos es el mar. \code{ENTIDAD} es la entidad federativa en el inventario y en la costa; en la fisiografía, la geología y la carta geológica es el tipo de objeto, y separa, por ejemplo, las provincias o las rocas de los cuerpos de agua y de los países vecinos. Por eso la función no tiene el argumento \code{estado}: los ejemplos muestran cómo limitar una capa.
#'
#' En dos de cada tres sismos, el INEGI no escribió la magnitud en \code{MAGNITUD}, sino en la tercera coordenada del punto: la función la pasa a la columna, que sigue siendo texto. Los movimientos en masa, la subsidencia, los colapsos y las inundaciones no tienen el mismo detalle en todo el país, y no sirven para comparar entidades: Chiapas y Oaxaca reúnen 62 % de los movimientos en masa, y nueve entidades no tienen ninguno. En las playas, \code{TASA} (metros cuadrados por año) trae \code{0} donde hay acreción o no hay dato, y \code{1} en casi todas las estables. En las minas, 182 filas repiten a otra. La función avisa de todo esto.
#'
#' En las muestras sedimentarias y en los fósiles, el archivo del INEGI trae un signo cualquiera en lugar de cada letra con acento, o el texto se corta ahí. La función repone la letra en las palabras que solo tienen una lectura posible, que son casi todas, y en los nombres de las entidades; lo demás queda como viene. Lo que seguía en las celdas cortadas no se puede recuperar. Cuando une varias cartas geológicas, la función agrega \code{CARTA}, con la clave de la carta, en lugar de dos columnas con el número de renglón, que en cada una se llaman distinto.
#'
#' @section Proyección cartográfica:
#' Al terminar, la función describe la proyección cartográfica en un mensaje. La fisiografía, la geología y las dos capas de 2011 usan la Cónica Conforme de Lambert, con datum ITRF92 (equivale a EPSG:6362); el resto del inventario y la costa, la misma, con datum ITRF2008 (EPSG:6372). La petrografía tiene coordenadas geográficas. Antes de combinar dos capas conviene igualar su proyección con \code{sf::st_transform()}.
#'
#' Cada carta geológica está en su zona de la proyección UTM, con datum NAD27, y su archivo no lo declara: la función asigna la que indican los metadatos del INEGI. Cuando se piden varias, transforma las coordenadas a la Cónica Conforme de Lambert con datum ITRF2008, para unirlas. Usa los parámetros del registro EPSG para México, con una precisión de unos 12 metros, que a esa escala no se distinguen. \code{AREA}, \code{PERIMETER}, \code{LENGTH} y las columnas de coordenadas conservan los valores del INEGI, en la proyección original.
#'
#' @param capa Capa en formato alfanumérico: por ejemplo, \code{"provincias"} o \code{"sismos"}. Es obligatorio. En Detalles están las 26, y \code{bases_importinegi("sig_geol")} las muestra con su edición: la lista se actualiza sin instalar otra versión del paquete.
#' @param carta Clave de la carta en formato alfanumérico, como \code{"E14-2"}. Es obligatorio en \code{"rocas"}, \code{"estructuras"} y \code{"sitios_geologicos"}, y no se usa en las demás capas. Acepta varias cartas, que se unen en una sola capa, o \code{"nacional"}, que son todas.
#'
#' @examples
#'
#' # Consulta las capas de Geología y Fisiografía y su edición
#' capas = bases_importinegi("sig_geol")
#'
#' \dontrun{
#' # Descarga las provincias fisiográficas y quita el mar y los países vecinos
#' provincias = sig_geol("provincias")
#' provincias = provincias[provincias$ENTIDAD == "PROVINCIA", ]
#' plot(provincias["NOMBRE"])
#'
#' # Descarga los sismos y conserva los de magnitud 7 o más
#' sismos = sig_geol("sismos")
#' fuertes = sismos[as.numeric(sismos$MAGNITUD) >= 7, ]
#'
#' # Descarga las minas y quita las filas repetidas
#' minas = sig_geol("minas")
#' datos = c("X_COORD", "Y_COORD", "ENTIDAD", "TIPO", "P_MINERAL", "S_MINERAL", "T_MINERAL")
#' minas = minas[!duplicated(sf::st_drop_geometry(minas)[datos]), ]
#'
#' # Descarga las rocas de la carta de la Ciudad de México
#' rocas = sig_geol("rocas", carta = "E14-2")
#' plot(rocas["CLASE"])
#'
#' # Une las dos cartas de Morelos y conserva las rocas que tocan el estado
#' rocas = sig_geol("rocas", carta = c("E14-2", "E14-5"))
#' morelos = sig_mg(2020, "entidades", estado = "Morelos")
#' morelos = sf::st_transform(morelos, sf::st_crs(rocas))
#' rocas.morelos = rocas[morelos, ]
#'
#' # Consulta la dirección de los archivos descargados
#' attr(rocas, "fuente")
#' }
#'
#' @return Un objeto de clase \code{sf}: un data.frame con una fila por elemento, las columnas que publica el INEGI y la columna \code{GEOMETRY}, con la geometría. El atributo \code{"fuente"} contiene la dirección de los archivos descargados.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las capas disponibles. \code{\link{sig_cem}} para el relieve, \code{\link{sig_mg}} para las capas del Marco Geoestadístico, \code{\link{sig_suelos}} para los suelos, \code{\link{sig_topo}} para la topografía y \code{\link{sig_usyv}} para el uso del suelo y la vegetación. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("capas-geograficas")} explica la función con ejemplos.
#' @export
sig_geol <- function(capa, carta = NULL) {
  if (missing(capa)) {
    capa <- NULL
  }
  geol_obtener(capa, carta)
}
