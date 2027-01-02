#' Censo Nacional de Derechos Humanos Federal (CNDHF)
#'
#' Descarga las bases de datos del Censo Nacional de Derechos Humanos Federal (CNDHF), desde 2017, y devuelve las tablas del tema que se indique.
#'
#' El CNDHF es un proyecto estadístico sobre la gestión y desempeño de la Comisión Nacional de los Derechos Humanos (CNDH). Se levanta cada año y pregunta por el año anterior: la edición 2025 informa de 2024.
#'
#' El censo se organiza en módulos y cada módulo, en temas. El INEGI publica un archivo por tema, con varias tablas. Los argumentos \code{modulo} y \code{tema} eligen el archivo, y \code{tabla}, las tablas que se devuelven. El CNDHF tiene dos módulos:
#' \describe{
#'   \item{\code{"estructura"}}{Estructura organizacional y recursos de la CNDH: consejo consultivo, estructura organizacional, recursos humanos y presupuestales, transparencia, control interno y anticorrupción, entre otros temas.}
#'   \item{\code{"proteccion"}}{Capacitación, difusión, defensa y protección de los derechos humanos: solicitudes de queja, expedientes atendidos, calificados, concluidos y pendientes, seguimiento y hechos violatorios, entre otros temas. De 2017 a 2019 el INEGI lo titula "Ejercicio de la función en materia de protección de derechos humanos".}
#' }
#'
#' Los temas cambian de una edición a otra: cada edición tiene entre 17 y 22, y el INEGI los reorganizó en 2020 y en 2024. \code{\link{bases_importinegi}} los lista sin descargar nada, por ejemplo con \code{bases_importinegi("cndhf", 2025)}. Si el texto de \code{tema} coincide con varios temas del módulo o con ninguno, la función se detiene y los muestra.
#'
#' Cada tema tiene entre 1 y 35 tablas. Hasta la edición 2019 tienen nombres cortos (\code{"partciud"}). Desde la edición 2020 hay una tabla por cada pregunta del cuestionario: en 2020 su nombre indica el módulo y la pregunta (\code{"m1p2"}) y, desde 2021, el módulo, la sección y la pregunta (\code{"m1s1p4"} es la pregunta 4 de la sección 1 del módulo 1). \code{tabla = "indice"} dice qué contiene cada tabla; hasta la edición 2019, con el texto del diccionario de datos, que no describe todas. La mayoría de las tablas son pequeñas: un total, las categorías de una clasificación (por ejemplo, el tipo de hecho violatorio) con sus cantidades en columnas, o una lista de personas u órganos.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga el archivo en una carpeta temporal y lo lee. Usa los archivos de datos abiertos del INEGI, en formato CSV. Requiere conexión a internet.
#'
#' @section Cómo unir las tablas:
#' El censo tiene un solo informante, la CNDH. Por eso las tablas no tienen una clave que identifique al informante y la función no tiene el argumento \code{estado}: cada tabla es un cuadro completo, y el índice del tema dice a qué pregunta corresponde. Los catálogos se unen por el código de la variable, que lleva el nombre de su columna.
#'
#' Desde la edición 2020, algunas tablas desglosan la información por entidad federativa o por municipio. En las ediciones de 2020 a 2022, la clave del municipio viene en una sola columna (\code{UBICAGEO_B} en 2020, \code{UBICAGEO_C} en 2021 y \code{UBICAGEO_E} en 2022), que se devuelve como texto de 5 dígitos, con ceros a la izquierda (\code{"01001"}). Desde la edición 2022, la clave de la entidad viene en la columna \code{ENTICVE1}, que se devuelve como texto de 2 dígitos (\code{"01"}), y desde la edición 2023, la clave del municipio viene en la columna \code{MUNICVE1}, que se devuelve como texto de 3 dígitos (\code{"001"}); al unir estas dos columnas se obtiene la clave de 5 dígitos del municipio. Algunas claves no son de una entidad ni de un municipio (\code{34}, \code{99}, \code{99997} a \code{99999}): son códigos especiales del censo. Las columnas de entidad que tienen catálogo (por ejemplo, \code{ENTFEDE_C}) se devuelven como número, igual que en su catálogo.
#'
#' En 2021, el INEGI publica las listas de municipios en varias tablas: una suma casi todos los municipios en la fila "Resto de los municipios" y otra los desglosa. La función las une en una sola tabla, sustituye esa fila por los municipios que suma y lo avisa. La tabla unida se llama como la primera (\code{"m2s9p1"} reúne \code{m2s9p1} y \code{m2s9p1a}); \code{"m2s9p2"} reúne cuatro (de \code{m2s9p2a} a \code{m2s9p2d}). Las listas de 2020 no se unen, porque su segunda tabla (\code{m2p7a}, \code{m2p91a} o \code{m2p92a}) no trae datos por municipio.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas (el INEGI publica la mayoría en minúsculas). La mayoría de las variables de clasificación están codificadas. La función devuelve los códigos y no los sustituye por su descripción. Casi todos los archivos incluyen un catálogo por cada variable codificada, con el nombre de su columna, en minúsculas; \code{tabla = "catalogos"} los devuelve. De 2017 a 2019, algunas tablas traen, entre las categorías, una fila con su total (en \code{expeconc}, \code{EXPCONCL} igual a \code{3}).
#'
#' El INEGI escribe siglas en lugar de un dato: \code{"NA"} (no aplica) y \code{"NSS"} (el informante no cuenta con elementos para responder). Algunas tablas las escriben con palabras (\code{"NO APLICA"}). La función convierte en \code{NA} las que significan "no aplica" (\code{"NA"}, \code{"N/A"} y \code{"NO APLICA"}) y conserva las demás. También convierte en \code{NA} el texto \code{"NULL"}, escrito con mayúsculas o con minúsculas, que los diccionarios de datos del INEGI listan entre los valores válidos sin definirlo. Por eso, las columnas de cantidades que contienen \code{"NSS"} se devuelven como texto; las columnas que solo contienen números, como número. Los teléfonos siempre son texto.
#'
#' @param year Año del levantamiento del censo en formato numérico. Es obligatorio. Los años disponibles, desde 2017, se consultan con \code{bases_importinegi("cndhf")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param modulo Módulo del censo en formato alfanumérico. Es obligatorio. Las opciones son: \code{"estructura"} y \code{"proteccion"}.
#' @param tema Tema del módulo en formato alfanumérico: una parte del título que le da el INEGI (\code{"consejo consultivo"}, \code{"expedientes calificados"}) o del nombre de su archivo (\code{"exped_calificado"}), sin distinguir mayúsculas ni acentos. Si se omite, la función se detiene y muestra los temas del módulo.
#' @param tabla Tabla o tablas del tema que se devuelven, con el nombre que les da el INEGI (\code{"partciud"}, \code{"m1s1p4"}). Por omisión, todas. Tres valores devuelven la documentación del tema en lugar de sus datos: \code{"indice"}, \code{"catalogos"} y \code{"diccionario"}.
#'
#' @examples
#'
#' # Consulta los temas del CNDHF 2025, con su módulo y el tamaño de cada descarga
#' temas = bases_importinegi("cndhf", 2025)
#'
#' \dontrun{
#' # Descarga las tablas del Consejo Consultivo de la CNDH en 2025 y extrae una tabla
#' consejo = cndhf(year = 2025, modulo = "estructura", tema = "consejo consultivo")
#' consejeras = consejo$m1s1p2
#'
#' # Descarga una sola tabla: hechos presuntamente violatorios, por tipo de hecho
#' hechos = cndhf(2025, "proteccion", "expedientes calificados", tabla = "m2s5p24")
#'
#' # Descarga dos tablas del Consejo Consultivo, en una lista
#' tablas = cndhf(2025, "estructura", "consejo consultivo", tabla = c("m1s1p2", "m1s1p3"))
#'
#' # Índice de las tablas del tema y catálogos para interpretar los códigos
#' indice = cndhf(2025, "proteccion", "expedientes calificados", tabla = "indice")
#' catalogos = cndhf(2025, "proteccion", "expedientes calificados", tabla = "catalogos")
#'
#' # El tema también se puede indicar con el nombre de su archivo
#' participacion = cndhf(2017, "estructura", "participacion_ciudada")
#'
#' # Dirección del archivo del que salió la tabla
#' attr(consejo, "fuente")
#' }
#'
#' @return Si no se indica \code{tabla}, o si se indican varias tablas, una lista con un data.frame por tabla, cada uno con el nombre de su tabla. Si se indica una sola tabla, un data.frame. Con \code{tabla = "indice"}, un data.frame con el nombre de cada tabla y su contenido. Con \code{tabla = "catalogos"}, una lista con los catálogos del tema. Con \code{tabla = "diccionario"}, un data.frame con la descripción de las variables de cada tabla (ediciones de 2020 en adelante; en las anteriores, el diccionario es un documento que viene dentro del archivo del tema). El atributo \code{"fuente"} contiene la dirección del archivo descargado y, en las listas de tablas, el atributo \code{"indice"} contiene el índice del tema.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, los temas de cada módulo y edición y cuánto pesan. \code{\link{cndhe}} para el censo de los organismos de las entidades federativas, que tiene los mismos módulos. \code{\link{cnge}}, \code{\link{cngf}}, \code{\link{cngmd}}, \code{\link{cngspspe}}, \code{\link{cnije}}, \code{\link{cntaippdpe}} y \code{\link{cntaippdpf}} para los otros censos nacionales de gobierno, que se usan igual. \code{\link{catalogo_inegi}} para la documentación del censo en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("censos-gobierno")} explica la función con ejemplos.
#' @export
cndhf <- function(year, modulo, tema = NULL, tabla = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(modulo)) {
    modulo <- NULL
  }
  gobierno_obtener("cndhf", year, modulo, tema, tabla)
}
