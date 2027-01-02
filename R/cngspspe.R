#' Censo Nacional de Gobierno, Seguridad Pública y Sistema Penitenciario Estatales (CNGSPSPE)
#'
#' Descarga las bases de datos del Censo Nacional de Gobierno, Seguridad Pública y Sistema Penitenciario Estatales (CNGSPSPE), de 2011 a 2020, y devuelve las tablas del tema que se indique.
#'
#' El CNGSPSPE es un proyecto estadístico sobre la gestión y desempeño de las instituciones de la administración pública de las 32 entidades federativas. Se levantó cada año y pregunta por el anterior: la edición 2020 informa de 2019. Desde 2021, el INEGI levanta en su lugar tres censos: el de Gobiernos Estatales, que se descarga con \code{\link{cnge}}, y los de Seguridad Pública Estatal y de Sistema Penitenciario Estatal, que el paquete todavía no descarga.
#'
#' El censo se organiza en módulos y cada módulo, en temas. El INEGI publica un archivo por tema, con varias tablas. Los argumentos \code{modulo} y \code{tema} eligen el archivo, y \code{tabla}, las tablas que se devuelven. Tiene siete módulos:
#' \describe{
#'   \item{\code{"administracion"}}{Administración pública estatal: estructura organizacional, recursos, trámites, control interno, protección civil, defensoría pública y servicios periciales, entre otros temas.}
#'   \item{\code{"seguridad"}}{Seguridad pública: recursos, intervenciones de la policía y presuntos delitos.}
#'   \item{\code{"penitenciario"}}{Sistema penitenciario: centros, personal, población privada de la libertad y adolescentes en tratamiento.}
#'   \item{\code{"justicia"}}{Justicia cívica, solo de la Ciudad de México.}
#'   \item{\code{"medio_ambiente"}}{Medio ambiente. Desde 2016.}
#'   \item{\code{"catastro"}}{Catastro estatal. Desde 2016.}
#'   \item{\code{"territorio"}}{Planeación y gestión territorial. Desde 2018.}
#' }
#'
#' El censo pasó de 17 temas en 2011 a 107 en 2020. \code{bases_importinegi("cngspspe", 2020)} los lista. Si el texto de \code{tema} coincide con varios temas del módulo o con ninguno, la función se detiene y los muestra.
#'
#' Los nombres de las tablas cambian entre ediciones: el personal según su régimen de contratación es \code{"percontr"} en 2019 y \code{"m1s1p4"} en 2020. Para comparar ediciones hay que buscar la pregunta en el índice de cada una, con \code{tabla = "indice"}; hasta 2019, su texto es el del diccionario de datos, que no describe todas las tablas.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga el archivo en una carpeta temporal y lo lee. Usa los datos abiertos del INEGI, en formato CSV. Requiere conexión a internet.
#'
#' @section Entidades federativas:
#' La clave de la entidad que informa es \code{ENTIDAD} hasta 2019 (\code{UBIC_GEO} en algunas tablas de 2011) y \code{ENTIDAD_A} o \code{ENTIDAD_B} en 2020. La función la devuelve siempre como texto de 2 dígitos (\code{"01"}), y el argumento \code{estado} elige las filas por esa columna.
#'
#' La clave del municipio tiene 5 dígitos: \code{UBIC_GEO} desde 2012 y una columna que empieza con \code{UBICAGEO} en 2020. Las que terminan en \code{000}, \code{997}, \code{998} o \code{999} no son de un municipio, y su significado cambia: \code{999} es "no especificado" hasta 2014, el resto de los municipios de 2015 a 2019 y "no identificado" en 2020.
#'
#' En \code{"seguridad"}, de 2017 a 2020, el INEGI publica en dos tablas las listas de municipios más largas. La función las une, con el nombre de la primera, y lo avisa. Casi todas las demás listas del módulo solo traen los municipios más grandes.
#'
#' @section Cómo unir las tablas:
#' Las listas de instituciones o de centros penitenciarios se unen por la clave de la entidad y \code{NUMERAL}, el número de cada elemento, en 2020; por su nombre (\code{NOMBRE}), en 2018 y 2019. Los catálogos se unen por el código de la variable, que casi siempre lleva el nombre de su columna.
#'
#' @section Tablas que repiten sus totales:
#' Desde 2017, las tablas por delito, por narcótico o por falta cívica traen algunas claves con su total y con su desglose: \code{20600} es el secuestro, y de \code{20601} a \code{20699}, sus tipos. Para sumar hay que usar solo las que terminan en \code{00} o en \code{999}. La función lo avisa.
#'
#' Hasta 2016, muchas tablas reúnen varias preguntas y repiten las mismas cantidades en cada una. Antes de sumar hay que elegir una, con la columna \code{ESTRUCTU} (en 2011, otra en cada tabla) y su catálogo. La función lo avisa.
#'
#' De 2017 a 2019, algunas tablas traen, entre las categorías, una fila con su total (en \code{perinsti}, \code{CLASADMI} igual a \code{3}).
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas. La mayoría de las variables de clasificación están codificadas: la función devuelve los códigos, no su descripción, que está en \code{tabla = "catalogos"}.
#'
#' El INEGI escribe siglas en lugar de un dato: \code{"NA"} (no aplica), \code{"NSS"} (el informante no cuenta con elementos para responder), \code{"ND"} (información no disponible) y \code{"NS"}. La función convierte en \code{NA} las marcas que significan "no aplica" y conserva las demás. Por eso, las columnas de cantidades que contienen \code{"NSS"} se devuelven como texto; las que solo contienen números, como número. Las coordenadas de 2018 son texto.
#'
#' Donde los datos abiertos tienen un error, la función usa los microdatos de la misma edición. Lo avisa cuando cambia una tabla: las de \code{"territorio"} de 2018 y \code{spinfrae} de 2014, que repiten cada fila, y \code{ejer_fnc} de 2012, con dos nombres de columna intercambiados. También lee de ahí cinco tablas de 2018 y 2019 que faltan o vienen vacías, y 15 catálogos.
#'
#' @param year Año del levantamiento del censo en formato numérico. Es obligatorio. Los años disponibles son 2011, 2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019 y 2020.
#' @param modulo Módulo del censo en formato alfanumérico. Es obligatorio. Las opciones son: \code{"administracion"}, \code{"seguridad"}, \code{"penitenciario"}, \code{"justicia"}, \code{"medio_ambiente"}, \code{"catastro"} y \code{"territorio"}. No todos los módulos existen en todas las ediciones.
#' @param tema Tema del módulo en formato alfanumérico: una parte del título que le da el INEGI (\code{"recursos humanos"}, \code{"presuntos delitos"}) o del nombre de su archivo (\code{"presunto_delito"}), sin distinguir mayúsculas ni acentos. Solo se puede omitir cuando el módulo tiene un solo tema, como \code{"medio_ambiente"} hasta 2019.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. La función descarga el archivo nacional y conserva las filas de las entidades indicadas. Por omisión, todo el país.
#' @param tabla Tabla o tablas del tema que se devuelven, con el nombre que les da el INEGI (\code{"percontr"}, \code{"m1s1p4"}). Por omisión, todas. Tres valores devuelven la documentación del tema en lugar de sus datos: \code{"indice"}, \code{"catalogos"} y, solo en 2020, \code{"diccionario"}.
#'
#' @examples
#'
#' # Consulta los temas del CNGSPSPE 2020, con su módulo y el tamaño de cada descarga
#' temas = bases_importinegi("cngspspe", 2020)
#'
#' \dontrun{
#' # Descarga las tablas de los recursos humanos en 2020 y extrae una con su nombre
#' recursos = cngspspe(year = 2020, modulo = "administracion", tema = "recursos humanos")
#' personal = recursos$m1s1p4
#'
#' # Descarga una sola tabla (presuntos delitos por municipio) o dos, en una lista
#' delitos = cngspspe(2020, "seguridad", "presuntos delitos", tabla = "m2p68")
#' tablas = cngspspe(2020, "administracion", "recursos humanos", tabla = c("m1s1p4", "m1s1p9"))
#'
#' # Descarga todas las tablas del tema, solo con las filas de dos entidades
#' dos = cngspspe(2020, "administracion", "recursos humanos", estado = c("Jalisco", "Yucatán"))
#'
#' # Suma los presuntos delitos sin contar dos veces los que vienen con su desglose
#' totales = delitos[grepl("(00|999)$", delitos$TIPDELIT_B), ]
#' sum(suppressWarnings(as.numeric(totales$TOTALCA1)), na.rm = TRUE)
#'
#' # Agrega el nombre de cada entidad con el catálogo del tema
#' catalogos = cngspspe(2020, "administracion", "recursos humanos", tabla = "catalogos")
#' personal = merge(personal, catalogos$entidad_a, by = "ENTIDAD_A")
#'
#' # Dirección del archivo del que salió la tabla
#' attr(recursos, "fuente")
#' }
#'
#' @return Si no se indica \code{tabla}, o si se indican varias tablas, una lista con un data.frame por tabla, cada uno con el nombre de su tabla. Si se indica una sola tabla, un data.frame. Con \code{tabla = "indice"}, un data.frame con el nombre de cada tabla y su contenido. Con \code{tabla = "catalogos"}, una lista con los catálogos del tema. Con \code{tabla = "diccionario"}, un data.frame con la descripción de las variables de cada tabla. El atributo \code{"fuente"} contiene la dirección del archivo descargado y, en las listas de tablas, el atributo \code{"indice"}, el índice del tema.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, los temas de cada módulo y edición y cuánto pesan. \code{\link{cndhe}}, \code{\link{cndhf}}, \code{\link{cnge}}, \code{\link{cngf}}, \code{\link{cngmd}}, \code{\link{cnije}}, \code{\link{cntaippdpe}} y \code{\link{cntaippdpf}} para los otros censos nacionales de gobierno, que se usan igual. \code{\link{catalogo_inegi}} para la documentación del censo en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("censos-gobierno")} explica la función con ejemplos.
#' @export
cngspspe <- function(year, modulo, tema = NULL, estado = NULL, tabla = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(modulo)) {
    modulo <- NULL
  }
  gobierno_obtener("cngspspe", year, modulo, tema, tabla, estado)
}
