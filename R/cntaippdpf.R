#' Censo Nacional de Transparencia, Acceso a la Información Pública y Protección de Datos Personales Federal (CNTAIPPDPF)
#'
#' Descarga las bases de datos del Censo Nacional de Transparencia, Acceso a la Información Pública y Protección de Datos Personales Federal (CNTAIPPDPF), de 2016 a 2023, y devuelve las tablas del tema que se indique.
#'
#' El CNTAIPPDPF es un proyecto estadístico sobre la gestión y desempeño del Instituto Nacional de Transparencia, Acceso a la Información y Protección de Datos Personales (INAI). Tiene seis ediciones, y cada una pregunta por el año anterior: la edición 2023 informa de 2022. El INAI se extinguió en marzo de 2025, y la edición de 2023 es la última que ha publicado el INEGI.
#'
#' El censo se organiza en módulos y cada módulo, en temas. El INEGI publica un archivo por tema, con varias tablas. Los argumentos \code{modulo} y \code{tema} eligen el archivo, y \code{tabla}, las tablas que se devuelven. Tiene cuatro módulos:
#' \describe{
#'   \item{\code{"estructura"}}{Estructura organizacional y recursos del INAI: pleno, consejo consultivo, estructura organizacional y recursos, control interno y anticorrupción, y administración de archivos, entre otros temas.}
#'   \item{\code{"garantia"}}{Garantía del acceso a la información y protección de datos personales: medios de impugnación, capacitación y difusión, transparencia proactiva y gobierno abierto, entre otros temas.}
#'   \item{\code{"sujetos"}}{Información de los sujetos obligados del ámbito federal: unidades y comités de transparencia, solicitudes de acceso a la información y de protección de datos personales, y portales de obligaciones de transparencia, entre otros temas.}
#'   \item{\code{"registro"}}{Registro de datos estadísticos de los sujetos obligados del ámbito federal. Solo existe en la edición 2023 y tiene un solo tema, por lo que \code{tema} se omite.}
#' }
#'
#' Los temas cambian de una edición a otra: cada edición tiene entre 23 y 46. \code{bases_importinegi("cntaippdpf", 2023)} los lista. Algunos títulos se repiten en dos módulos de una edición ("Protección de datos personales"); el tema se busca solo en el módulo indicado. Si el texto de \code{tema} coincide con varios temas del módulo o con ninguno, la función se detiene y los muestra.
#'
#' Cada tema tiene entre 1 y 37 tablas. Hasta la edición 2019 tienen nombres cortos (\code{"denu_act"}). Desde la edición 2020 hay una tabla por cada pregunta del cuestionario: en 2020 su nombre indica el módulo y la pregunta (\code{"m2p40"}) y, desde 2021, el módulo, la sección y la pregunta (\code{"m3s4p1"}). \code{tabla = "indice"} dice qué contiene cada tabla; hasta la edición 2019, con el texto del diccionario de datos. En 2023, casi todas las tablas de los tres primeros módulos tienen 40 filas o menos.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga el archivo en una carpeta temporal y lo lee. Usa los datos abiertos del INEGI, en formato CSV. Requiere conexión a internet.
#'
#' @section Cómo unir las tablas:
#' El censo tiene un solo informante, el INAI. Por eso las tablas de los tres primeros módulos no tienen una clave que identifique al informante y la función no tiene el argumento \code{estado}: cada tabla es un cuadro completo, y el índice del tema dice a qué pregunta corresponde. Los catálogos se unen por el código de la variable, que lleva el nombre de su columna.
#'
#' El módulo \code{"registro"} tiene nueve tablas con datos desagregados. Siete tienen una fila por sujeto obligado; entre ellas, \code{"eds1_so"} lista los 854 que reportaron información durante el año, con su nombre y su tipo. \code{"eds1_3"} tiene una fila por recurso de revisión (24,925), y \code{"eds1_8"}, una fila por solicitud de acceso a la información o de protección de datos personales (305,550). Las nueve se unen por la columna \code{ID_SUJETO_OBLIGADO}; los recursos de revisión se unen además con las solicitudes por el folio (\code{FOLIO_SOLICITUD_IMPUGNADA} con \code{FOLIO_SOLICITUD}), aunque no todos impugnan una solicitud de ese año. Esas columnas, \code{RAMO} y \code{UNIDAD_RESPONSABLE} se devuelven siempre como texto, con sus ceros a la izquierda (\code{"00004"}).
#'
#' Tres tablas de la edición 2023 dan la ubicación del Instituto y de sus archivos: la clave de la entidad viene en la columna \code{ENTICVE1}, que se devuelve como texto de 2 dígitos (\code{"09"}), y la del municipio, en \code{MUNICVE1}, como texto de 3 dígitos (\code{"003"}). Las coordenadas (\code{LATITUD1} y \code{LONGITU1}; ediciones 2020, 2021 y 2023) y los teléfonos se devuelven como texto, tal como los publica el INEGI.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas. La mayoría de las variables de clasificación están codificadas: la función devuelve los códigos, no su descripción. Casi todos los archivos incluyen un catálogo por cada variable codificada, con el nombre de su columna, en minúsculas; \code{tabla = "catalogos"} los devuelve.
#'
#' En lugar de un dato, las tablas traen \code{"NA"} o \code{"NO APLICA"} (no aplica), o \code{"NSS"} (el informante no cuenta con elementos para responder). La función convierte en \code{NA} las dos primeras, igual que \code{"N/A"} y \code{"No aplicable"}, y conserva \code{"NSS"}: las columnas de cantidades que la contienen se devuelven como texto, y las que solo contienen números, como número. También convierte en \code{NA} el texto \code{"NULL"}.
#'
#' @section Tablas que repiten sus totales:
#' En 2016, la mayoría de las tablas reúne varias preguntas del cuestionario y repite las mismas cantidades en cada una: en \code{rec_hum}, las 681 personas del INAI están siete veces. Antes de sumar hay que elegir una pregunta, con la columna \code{ESTRUCTU} y su catálogo. La función lo avisa.
#'
#' En 2017 y 2019, algunas tablas traen, entre las categorías, una fila con su total (en \code{perso_og}, \code{SEXO} igual a \code{3}).
#'
#' @param year Año del levantamiento del censo en formato numérico. Es obligatorio. Los años disponibles son 2016, 2017, 2019, 2020, 2021 y 2023.
#' @param modulo Módulo del censo en formato alfanumérico. Es obligatorio. Las opciones son: \code{"estructura"}, \code{"garantia"}, \code{"sujetos"} y, solo en 2023, \code{"registro"}.
#' @param tema Tema del módulo en formato alfanumérico: una parte del título que le da el INEGI (\code{"consejo consultivo"}, \code{"unidad de transparencia"}) o del nombre de su archivo, sin distinguir mayúsculas ni acentos. Si se omite, la función se detiene y muestra los temas del módulo, salvo en \code{"registro"}, que tiene un solo tema.
#' @param tabla Tabla o tablas del tema que se devuelven, con el nombre que les da el INEGI (\code{"denu_act"}, \code{"m3s4p1"}, \code{"eds1_8"}). Por omisión, todas. Tres valores devuelven la documentación del tema en lugar de sus datos: \code{"indice"}, \code{"catalogos"} y \code{"diccionario"}.
#'
#' @examples
#'
#' # Consulta los temas del CNTAIPPDPF 2023, con su módulo y el tamaño de cada descarga
#' temas = bases_importinegi("cntaippdpf", 2023)
#'
#' \dontrun{
#' # Descarga las tablas del Consejo Consultivo del INAI en 2023 y extrae una tabla
#' consejo = cntaippdpf(year = 2023, modulo = "estructura", tema = "consejo consultivo")
#' consejeras = consejo$m1s1p2
#'
#' # Descarga una sola tabla: personal de la unidad de transparencia de cada sujeto obligado
#' personal = cntaippdpf(2023, "sujetos", "unidad de transparencia", tabla = "m3s4p1cp")
#'
#' # Descarga dos tablas del registro de 2023, en una lista: sujetos obligados y solicitudes
#' registro = cntaippdpf(2023, "registro", tabla = c("eds1_so", "eds1_8"))
#'
#' # Agrega a cada solicitud el nombre del tipo de sujeto obligado que la recibió
#' tipos = registro$eds1_so[, c("ID_SUJETO_OBLIGADO", "NOMBRE_TIPO_SUJETO_OBLIGADO")]
#' solicitudes = merge(registro$eds1_8, tipos, by = "ID_SUJETO_OBLIGADO")
#'
#' # Índice de las tablas del registro y catálogos para interpretar los códigos
#' indice = cntaippdpf(2023, "registro", tabla = "indice")
#' catalogos = cntaippdpf(2023, "registro", tabla = "catalogos")
#'
#' # Dirección del archivo del que salió la tabla
#' attr(consejo, "fuente")
#' }
#'
#' @return Si no se indica \code{tabla}, o si se indican varias tablas, una lista con un data.frame por tabla, cada uno con el nombre de su tabla. Si se indica una sola tabla, un data.frame. Con \code{tabla = "indice"}, un data.frame con el nombre de cada tabla y su contenido. Con \code{tabla = "catalogos"}, una lista con los catálogos del tema. Con \code{tabla = "diccionario"}, un data.frame con la descripción de las variables de cada tabla (desde la edición 2020; antes es un documento dentro del archivo del tema). El atributo \code{"fuente"} contiene la dirección del archivo descargado y, en las listas de tablas, el atributo \code{"indice"}, el índice del tema.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, los temas de cada módulo y edición y cuánto pesan. \code{\link{cndhe}}, \code{\link{cndhf}}, \code{\link{cnge}}, \code{\link{cngf}}, \code{\link{cngmd}}, \code{\link{cngspspe}}, \code{\link{cnije}} y \code{\link{cntaippdpe}} para los otros censos de gobierno, que se usan igual. \code{\link{catalogo_inegi}} para la documentación del censo en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("censos-gobierno")} explica la función con ejemplos.
#' @export
cntaippdpf <- function(year, modulo, tema = NULL, tabla = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(modulo)) {
    modulo <- NULL
  }
  gobierno_obtener("cntaippdpf", year, modulo, tema, tabla)
}
