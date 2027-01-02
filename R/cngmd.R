#' Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de México (CNGMD)
#'
#' Descarga las bases de datos del Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de México (CNGMD), desde 2011, y devuelve las tablas del tema que se indique.
#'
#' El CNGMD es un proyecto estadístico sobre la gestión y desempeño de las entidades gubernamentales mexicanas a nivel municipal. Antes se llamaba Censo Nacional de Gobiernos Municipales y Delegacionales. Se levanta cada dos años y pregunta, sobre todo, por el año anterior: la edición 2025 informa de 2024.
#'
#' El censo se organiza en módulos y cada módulo, en temas. El INEGI publica un archivo por tema, con varias tablas. Los argumentos \code{modulo} y \code{tema} eligen el archivo, y \code{tabla}, las tablas que se devuelven. El CNGMD tiene nueve módulos:
#' \describe{
#'   \item{\code{"ayuntamiento"}}{Ayuntamientos y, desde 2021, alcaldías de la Ciudad de México. Todas las ediciones.}
#'   \item{\code{"administracion"}}{Administración pública municipal. Todas las ediciones.}
#'   \item{\code{"catastro"}}{Catastro municipal. Desde 2015.}
#'   \item{\code{"territorio"}}{Planeación y gestión territorial. Desde 2017.}
#'   \item{\code{"seguridad"}}{Seguridad pública. Todas las ediciones.}
#'   \item{\code{"proteccion_civil"}}{Protección civil. Desde 2023; de 2015 a 2021 es un tema del módulo \code{"administracion"}.}
#'   \item{\code{"justicia"}}{Justicia municipal y, desde 2021, justicia cívica. Todas las ediciones.}
#'   \item{\code{"agua"}}{Agua potable y saneamiento. Todas las ediciones.}
#'   \item{\code{"residuos"}}{Residuos sólidos urbanos. Todas las ediciones.}
#' }
#'
#' Los temas cambian de una edición a otra: el censo pasó de 17 temas en 2011 a 130 en 2025. \code{bases_importinegi("cngmd", 2025)} los lista. Si el texto de \code{tema} coincide con varios temas del módulo o con ninguno, la función se detiene y los muestra.
#'
#' Cada tema tiene entre 1 y 38 tablas. Hasta la edición 2019 tienen nombres cortos (\code{"act_ayun"}, \code{"com_ayun"}). Desde la edición 2021 hay una tabla por cada pregunta del cuestionario, y su nombre indica el módulo, la sección y la pregunta: \code{"m1s1p3"} es la pregunta 3 de la sección 1 del módulo 1. \code{tabla = "indice"} dice qué contiene cada tabla; hasta la edición 2019, con el texto del diccionario de datos, que no describe todas.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga el archivo en una carpeta temporal y lo lee. Usa los archivos de datos abiertos del INEGI, en formato CSV; los módulos \code{"agua"} y \code{"residuos"} de 2011, que el INEGI publica solo en formato DBF, se leen de ese formato. Todos los archivos son nacionales. Requiere conexión a internet.
#'
#' @section Cómo unir las tablas:
#' Las tablas de un tema se unen por la clave del municipio, que la función devuelve como texto de 5 dígitos, con ceros a la izquierda (\code{"01001"}). La columna conserva el nombre que le da el INEGI, que cambia con la edición y con el módulo: por ejemplo, \code{UBIC_GEO} en 2011 y \code{CVEGEO} en 2025; en \code{"agua"} y \code{"residuos"} se llama \code{FOLIO} (o un nombre que lo contiene) hasta 2021 y, en casi todas las tablas de 2023, \code{MNPIO}.
#'
#' Algunas tablas tienen una fila por municipio y otras, varias (una por comisión, por fuente de captación o por vehículo). Los catálogos se unen por el código de la variable, que lleva el nombre de su columna.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas. La mayoría de las variables están codificadas: la función devuelve los códigos, no su descripción, que está en \code{tabla = "catalogos"}. Ahí están también los nombres de los municipios.
#'
#' El INEGI escribe siglas en lugar de un dato: \code{"NA"} (no aplica), \code{"NS"}, \code{"ND"} (información no disponible) y, desde la edición 2017, \code{"NSS"} (el informante no cuenta con elementos para responder). La función convierte en \code{NA} las que significan "no aplica" (\code{"NA"}, \code{"N/A"} y \code{"NO APLICA"}) y el texto \code{"NULL"}, y conserva las demás. Por eso, las columnas de cantidades que contienen \code{"NSS"}, \code{"ND"} o \code{"NS"} se devuelven como texto; las que solo contienen números, como número. Los teléfonos siempre son texto.
#'
#' En 2015, el INEGI repite cada fila de la tabla \code{esta_geo}: la función la devuelve una sola vez y lo avisa. En 2019, la tabla \code{fallpoed} termina con un registro incompleto: la función lo advierte y conserva esa fila.
#'
#' @section Tablas que repiten sus totales:
#' Desde 2017, las tablas por delito o por falta cívica traen algunas claves con su total y con su desglose: \code{20600} es el secuestro, y de \code{20601} a \code{20699}, sus tipos. Para sumar hay que usar solo las que terminan en \code{00} o en \code{999} (en \code{m3s1p100} de 2021, en \code{0000}). La función lo avisa.
#'
#' En 2013 y 2015, muchas tablas reúnen varias preguntas del cuestionario y repiten las mismas cantidades en cada una. Antes de sumar hay que elegir una pregunta, con la columna \code{ESTRUCTU} y su catálogo. La función lo avisa. En 2011, algunas tablas también reúnen varias preguntas, pero ninguna columna las distingue.
#'
#' De 2017 a 2023, algunas tablas traen, entre las categorías, una fila con su total (en \code{persinst}, \code{ADM_CEPM} igual a \code{3}).
#'
#' @param year Año del levantamiento del censo en formato numérico. Es obligatorio. Los años disponibles, desde 2011, se consultan con \code{bases_importinegi("cngmd")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param modulo Módulo del censo en formato alfanumérico. Es obligatorio. Las opciones son: \code{"ayuntamiento"}, \code{"administracion"}, \code{"catastro"}, \code{"territorio"}, \code{"seguridad"}, \code{"proteccion_civil"}, \code{"justicia"}, \code{"agua"} y \code{"residuos"}. No todos los módulos existen en todas las ediciones.
#' @param tema Tema del módulo en formato alfanumérico: una parte del título que le da el INEGI (\code{"comisiones"}, \code{"recursos humanos"}) o del nombre de su archivo (\code{"ayu_comisiones"}), sin distinguir mayúsculas ni acentos. Solo se puede omitir cuando el módulo tiene un solo tema.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. La función descarga el archivo nacional y conserva las filas de las entidades indicadas; las tablas sin clave geográfica se devuelven completas, con un aviso. Por omisión, todo el país.
#' @param tabla Tabla o tablas del tema que se devuelven, con el nombre que les da el INEGI (\code{"act_ayun"}, \code{"m1s1p3"}). Por omisión, todas. Tres valores devuelven la documentación del tema en lugar de sus datos: \code{"indice"}, \code{"catalogos"} y \code{"diccionario"}.
#'
#' @examples
#'
#' # Consulta los temas del CNGMD 2025, con su módulo y el tamaño de cada descarga
#' temas = bases_importinegi("cngmd", 2025)
#'
#' \dontrun{
#' # Descarga los microdatos de la estructura de los ayuntamientos en 2011
#' estruct = cngmd(year = 2011, modulo = "ayuntamiento", tema = "estructura")
#'
#' # Descarga las comisiones e iniciativas de los ayuntamientos en 2011 y extrae una tabla
#' comisiones = cngmd(year = 2011, modulo = "ayuntamiento", tema = "comisiones")
#' actas = comisiones$act_ayun
#'
#' # Descarga una sola tabla (personas síndicas de los ayuntamientos en 2025) o dos, en una lista
#' sindicas = cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = "m1s1p3")
#' tablas = cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = c("m1s1p1", "m1s1p3"))
#'
#' # Descarga todas las tablas del tema, solo con los municipios de Jalisco
#' jalisco = cngmd(2025, "ayuntamiento", "ayuntamientos", estado = "Jalisco")
#'
#' # Índice de las tablas del tema y catálogos para interpretar los códigos
#' indice = cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = "indice")
#' catalogos = cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = "catalogos")
#'
#' # El tema también se puede indicar con el nombre de su archivo
#' integrantes = cngmd(2017, "ayuntamiento", "integrantes_ayuntami")
#'
#' # Dirección del archivo del que salió la tabla
#' attr(estruct, "fuente")
#' }
#'
#' @return Si no se indica \code{tabla}, o si se indican varias tablas, una lista con un data.frame por tabla, cada uno con el nombre de su tabla. Si se indica una sola tabla, un data.frame. Con \code{tabla = "indice"}, un data.frame con el nombre de cada tabla y su contenido. Con \code{tabla = "catalogos"}, una lista con los catálogos del tema. Con \code{tabla = "diccionario"}, un data.frame con la descripción de las variables de cada tabla (ediciones de 2021 en adelante). El atributo \code{"fuente"} contiene la dirección del archivo descargado y, en las listas de tablas, el atributo \code{"indice"} contiene el índice del tema.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, los temas de cada módulo y edición y cuánto pesan. \code{\link{cndhe}}, \code{\link{cndhf}}, \code{\link{cnge}}, \code{\link{cngf}}, \code{\link{cngspspe}}, \code{\link{cnije}}, \code{\link{cntaippdpe}} y \code{\link{cntaippdpf}} para los otros censos nacionales de gobierno, que se usan igual. \code{\link{catalogo_inegi}} para la documentación del censo en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("censos-gobierno")} explica la función con ejemplos.
#' @export
cngmd <- function(year, modulo, tema = NULL, estado = NULL, tabla = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(modulo)) {
    modulo <- NULL
  }
  gobierno_obtener("cngmd", year, modulo, tema, tabla, estado)
}
