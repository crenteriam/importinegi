#' Censo Nacional de Derechos Humanos Estatal (CNDHE)
#'
#' Descarga las bases de datos del Censo Nacional de Derechos Humanos Estatal (CNDHE), desde 2017, y devuelve las tablas del tema que se indique.
#'
#' El CNDHE es un proyecto estadístico sobre la gestión y desempeño de los organismos públicos de derechos humanos de las 32 entidades federativas. Se levanta cada año y pregunta por el anterior: la edición 2025 informa de 2024.
#'
#' El censo se organiza en módulos y cada módulo, en temas. El INEGI publica un archivo por tema, con varias tablas. Los argumentos \code{modulo} y \code{tema} eligen el archivo, y \code{tabla}, las tablas que se devuelven. Tiene los mismos dos módulos que el censo federal (\code{\link{cndhf}}):
#' \describe{
#'   \item{\code{"estructura"}}{Estructura organizacional y recursos de los organismos: consejo consultivo, estructura organizacional, recursos humanos y presupuestales, transparencia, control interno y anticorrupción, entre otros temas.}
#'   \item{\code{"proteccion"}}{Capacitación, difusión, defensa y protección de los derechos humanos: solicitudes de queja, expedientes atendidos, calificados, concluidos y pendientes, seguimiento y hechos violatorios, entre otros temas.}
#' }
#'
#' Los temas cambian de una edición a otra: cada edición tiene entre 17 y 22. \code{bases_importinegi("cndhe", 2025)} los lista. Si el texto de \code{tema} coincide con varios temas del módulo o con ninguno, la función se detiene y los muestra.
#'
#' Cada tema tiene entre 1 y 35 tablas. Hasta 2019 tienen nombres cortos (\code{"soliquej"}). Desde la edición 2020 hay una tabla por cada pregunta del cuestionario: en 2020 su nombre indica el módulo y la pregunta (\code{"m2p7"}) y, desde 2021, el módulo, la sección y la pregunta (\code{"m2s3p1"}). \code{tabla = "indice"} dice qué contiene cada tabla; hasta la edición 2019, con el texto del diccionario de datos, que no describe todas.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga el archivo en una carpeta temporal y lo lee. Usa los datos abiertos, en formato CSV; tres tablas de 2017 que faltan en ellos (\code{desccons}, \code{infoesta} y \code{presfunc}) se leen de los microdatos, en formato DBF. Requiere conexión a internet.
#'
#' @section Entidades federativas:
#' La primera columna de todas las tablas es la clave de la entidad del organismo que informa: \code{ENTIDAD} de 2017 a 2019, \code{ENTIDAD_A} de 2020 a 2024 y \code{CVEGEO} desde 2025. La función la devuelve siempre como texto de 2 dígitos (\code{"01"}), también en el catálogo de entidades.
#'
#' El argumento \code{estado} elige las filas por esa columna, y no por la clave de la entidad del lugar que muchas tablas traen desde 2022 (\code{ENTICVE1}; \code{CVE_ENT} desde 2025). Casi siempre es la misma; en 2025, un archivo del organismo de la Ciudad de México está en el Estado de México.
#'
#' En 2024 no hay información de Baja California Sur: sus filas traen \code{"ND"}, \code{"NO DISPONIBLE"} o los códigos \code{98} y \code{998}.
#'
#' @section Cómo unir las tablas:
#' Las tablas se unen por la clave de la entidad. Algunas tienen una fila por entidad y otras, varias: una por categoría, por persona, por unidad o por municipio. Los catálogos se unen por el código de la variable.
#'
#' Desde la edición 2020, algunas tablas desglosan la información por municipio. De 2020 a 2022, la clave del municipio viene en una sola columna (\code{UBICAGEO_B}, \code{UBICAGEO_C} y \code{UBICAGEO_E}), que se devuelve como texto de 5 dígitos (\code{"01001"}); desde 2023, en \code{MUNICVE1}, como texto de 3 dígitos (\code{"001"}). Las que terminan en \code{997} o \code{999} no son de un municipio, ni \code{"099"} en las entidades que tienen menos de 99.
#'
#' En 2020 y 2021, el INEGI publica las listas de municipios en varias tablas: una suma parte de los municipios en la fila "Resto de los municipios" y otra los desglosa. La función las une en una sola tabla, sustituye esa fila por los municipios que suma y lo avisa. La tabla unida se llama como la primera (\code{"m2p7"} reúne \code{m2p7} y \code{m2p7a}); en 2021, \code{"m2s9p2"} reúne cuatro (de \code{m2s9p2a} a \code{m2s9p2d}).
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas. La mayoría de las variables de clasificación están codificadas: la función devuelve los códigos, no su descripción. Cada archivo incluye un catálogo por variable codificada, con el nombre de su columna, en minúsculas; \code{tabla = "catalogos"} los devuelve. De 2017 a 2019, algunas tablas traen, entre las categorías, una fila con su total (en \code{expeconc}, \code{EXPCONCL} igual a \code{3}).
#'
#' El INEGI escribe siglas en lugar de un dato: \code{"NA"} (no aplica), \code{"NSS"} (el informante no cuenta con elementos para responder), \code{"ND"} (información no disponible) y, en 2017, \code{"NS"}. La función convierte en \code{NA} las marcas que significan "no aplica" (\code{"NA"}, \code{"N/A"}, \code{"NO APLICA"} y \code{"No aplicable"}) y el texto \code{"NULL"}, y conserva las demás. Por eso, las columnas de cantidades que contienen \code{"NSS"} o \code{"ND"} se devuelven como texto; las que solo contienen números, como número. Las coordenadas y teléfonos son texto.
#'
#' La función corrige las letras con acento dañadas de 2018 y 2019, y la clave del municipio de la tabla \code{m2s9p3} de 2023, que en nueve entidades trae pegada la de la entidad.
#'
#' @param year Año del levantamiento del censo en formato numérico. Es obligatorio. Los años disponibles, desde 2017, se consultan con \code{bases_importinegi("cndhe")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param modulo Módulo del censo en formato alfanumérico. Es obligatorio. Las opciones son: \code{"estructura"} y \code{"proteccion"}.
#' @param tema Tema del módulo en formato alfanumérico: una parte del título que le da el INEGI (\code{"solicitudes de queja"}, \code{"recursos humanos"}) o del nombre de su archivo (\code{"solicitud_queja"}), sin distinguir mayúsculas ni acentos. Si se omite, la función se detiene y muestra los temas del módulo.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. La función descarga el archivo nacional y conserva las filas de los organismos de las entidades indicadas. Por omisión, todo el país.
#' @param tabla Tabla o tablas del tema que se devuelven, con el nombre que les da el INEGI (\code{"soliquej"}, \code{"m2s3p1"}). Por omisión, todas. Tres valores devuelven la documentación del tema en lugar de sus datos: \code{"indice"}, \code{"catalogos"} y \code{"diccionario"}.
#'
#' @examples
#'
#' # Consulta los temas del CNDHE 2025, con su módulo y el tamaño de cada descarga
#' temas = bases_importinegi("cndhe", 2025)
#'
#' \dontrun{
#' # Descarga las tablas de las solicitudes de queja en 2025 y extrae una tabla
#' quejas = cndhe(year = 2025, modulo = "proteccion", tema = "solicitudes de queja")
#' por_forma = quejas$m2s3p1
#'
#' # Descarga una sola tabla (el presupuesto) o dos, en una lista
#' presupuesto = cndhe(2025, "estructura", "recursos presupuestales", tabla = "m1s5p1")
#' consejos = cndhe(2025, "estructura", "consejo consultivo", tabla = c("m1s1p1", "m1s1p2"))
#'
#' # Descarga todas las tablas del tema, solo con los organismos de dos entidades
#' dos = cndhe(2025, "proteccion", "solicitudes de queja", estado = c("Jalisco", "Nuevo León"))
#'
#' # Agrega el nombre de cada entidad con el catálogo del tema
#' catalogos = cndhe(2025, "estructura", "recursos presupuestales", tabla = "catalogos")
#' presupuesto = merge(presupuesto, catalogos$cve_ent, by = c("CVEGEO", "CVE_ENT"))
#'
#' # Convierte en número una columna que trae la sigla "NSS"
#' remitidas = suppressWarnings(as.numeric(por_forma$FRECEP2))
#'
#' # Descarga los eventos de capacitación por municipio en 2020, en una sola tabla
#' eventos = cndhe(2020, "proteccion", "capacitación y difusión", tabla = "m2p7")
#'
#' # Dirección del archivo del que salió la tabla
#' attr(quejas, "fuente")
#' }
#'
#' @return Si no se indica \code{tabla}, o si se indican varias tablas, una lista con un data.frame por tabla, cada uno con el nombre de su tabla. Si se indica una sola tabla, un data.frame. Con \code{tabla = "indice"}, un data.frame con el nombre de cada tabla y su contenido. Con \code{tabla = "catalogos"}, una lista con los catálogos del tema. Con \code{tabla = "diccionario"}, un data.frame con la descripción de las variables de cada tabla (desde la edición 2020; antes es un documento dentro del archivo del tema). El atributo \code{"fuente"} contiene la dirección de los archivos descargados y, en las listas de tablas, el atributo \code{"indice"}, el índice del tema.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, los temas de cada módulo y edición y cuánto pesan. \code{\link{cndhf}}, \code{\link{cnge}}, \code{\link{cngf}}, \code{\link{cngmd}}, \code{\link{cngspspe}}, \code{\link{cnije}}, \code{\link{cntaippdpe}} y \code{\link{cntaippdpf}} para los otros censos de gobierno, que se usan igual. \code{\link{catalogo_inegi}} para la documentación del censo en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("censos-gobierno")} explica la función con ejemplos.
#' @export
cndhe <- function(year, modulo, tema = NULL, estado = NULL, tabla = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(modulo)) {
    modulo <- NULL
  }
  gobierno_obtener("cndhe", year, modulo, tema, tabla, estado)
}
