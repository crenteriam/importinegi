#' Censo Nacional de Gobiernos Estatales (CNGE)
#'
#' Descarga las bases de datos del Censo Nacional de Gobiernos Estatales (CNGE), desde 2021, y devuelve las tablas del tema que se indique.
#'
#' El CNGE es un proyecto estadístico sobre la gestión y desempeño de las instituciones de la administración pública de las 32 entidades federativas. Se levanta cada año y pregunta por el año anterior: la edición 2025 informa de 2024. De 2011 a 2020, el INEGI levantó en su lugar el Censo Nacional de Gobierno, Seguridad Pública y Sistema Penitenciario Estatales (CNGSPSPE), que se descarga con \code{\link{cngspspe}}.
#'
#' El censo se organiza en módulos y cada módulo, en temas. El INEGI publica un archivo por tema, con varias tablas. Los argumentos \code{modulo} y \code{tema} eligen el archivo, y \code{tabla}, las tablas que se devuelven. Tiene nueve módulos:
#' \describe{
#'   \item{\code{"administracion"}}{Administración pública estatal: estructura organizacional, recursos humanos y presupuestales, trámites y servicios, contrataciones públicas y control interno, entre otros temas.}
#'   \item{\code{"proteccion_civil"}}{Protección civil. Desde 2022; antes es un tema de \code{"administracion"}.}
#'   \item{\code{"periciales"}}{Servicios periciales y servicio médico forense. Desde 2022; antes son temas de \code{"administracion"}.}
#'   \item{\code{"defensoria"}}{Defensoría pública. Desde 2023; antes son temas de \code{"administracion"}.}
#'   \item{\code{"justicia"}}{Justicia cívica, solo de la Ciudad de México. Desde 2021, cada dos años.}
#'   \item{\code{"medio_ambiente"}}{Medio ambiente.}
#'   \item{\code{"catastro"}}{Catastro estatal.}
#'   \item{\code{"registro_publico"}}{Registro público de la propiedad.}
#'   \item{\code{"territorio"}}{Planeación y gestión territorial.}
#' }
#'
#' Los temas cambian de una edición a otra: el censo pasó de 66 temas en 2021 a 95 en 2025. \code{bases_importinegi("cnge", 2025)} los lista. Si el texto de \code{tema} coincide con varios temas del módulo o con ninguno, la función se detiene y los muestra.
#'
#' Cada tema tiene entre 1 y 46 tablas, una por cada pregunta del cuestionario. Su nombre indica el módulo, la sección y la pregunta, que cambian entre ediciones: \code{"m1s1p8"} es el personal según su edad en 2024 y según su sexo en 2025. Para comparar ediciones hay que buscar la pregunta en el índice de cada una, con \code{tabla = "indice"}. Solo las tablas de medio ambiente tienen nombres cortos que se conservan (\code{"climatic"}).
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga el archivo en una carpeta temporal y lo lee. Usa los datos abiertos del INEGI, en formato CSV. Requiere conexión a internet.
#'
#' @section Entidades federativas:
#' La clave de la entidad que informa es \code{ENTIDAD_A} de 2021 a 2024 (\code{ENTIDAD_B} en la justicia cívica de 2021) y \code{CVEGEO} desde 2025. La función la devuelve siempre como texto de 2 dígitos (\code{"01"}), también en el catálogo de entidades. El argumento \code{estado} elige las filas por esa columna. Desde 2022, muchas tablas la repiten en \code{ENTICVE1} (\code{CVE_ENT} desde 2025).
#'
#' En las listas de municipios, su clave tiene 5 dígitos en las columnas que empiezan con \code{UBICAGEO} (\code{"01001"}) y 3 en las demás (\code{"001"}): \code{MUNICVE1}, \code{AG_CVE_MPI}, \code{RE_CVE_MPI}, \code{IDMUNICI} y \code{CVE_MUN}. Las que terminan en \code{000}, \code{997}, \code{998} o \code{999} no son de un municipio.
#'
#' @section Cómo unir las tablas:
#' Muchas tablas son listas: de instituciones (en \code{"administracion"}), de oficinas o de inmuebles. Las de una misma lista se unen por la clave de la entidad y \code{NUMERAL}, el número de cada elemento, que puede cambiar entre ediciones. Las demás tienen una fila por entidad, o una por categoría. Los catálogos se unen por el código de la variable, que lleva el nombre de su columna.
#'
#' @section Tablas que repiten sus totales:
#' Las tablas por falta cívica traen algunas claves con su total y con su desglose: \code{10300} es la suma de \code{10301} a \code{10399}. Para sumar hay que usar solo las que terminan en \code{00} o en \code{999}; en la de trámites del registro público (2021 y 2022), en \code{0000}. La función lo avisa.
#'
#' @section Preguntas de opción múltiple:
#' Cuando una pregunta admite varias respuestas, la tabla tiene una fila por cada opción posible. Aplican las filas en que la columna \code{SIAPLICA} es un número distinto de \code{0}, casi siempre \code{1}; en las demás es \code{NA}, \code{0} o una sigla. Antes de contar hay que quitar estas últimas: en \code{m7s1p89} de 2025, sobre quién cobra el impuesto predial, aplican 42 de 96 filas. En 2021, casi todas esas tablas traen solo las opciones que aplican, sin la columna.
#'
#' La tabla más grande, la de los inmuebles de 2025 (\code{m1s1p2cp1}), tiene 736,887 filas y ocupa unos 75 MB de memoria.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas. La mayoría de las variables de clasificación están codificadas: la función devuelve los códigos, no su descripción, que está en \code{tabla = "catalogos"}.
#'
#' El INEGI escribe siglas en lugar de un dato: \code{"NA"} (no aplica), \code{"NSS"} (el informante no cuenta con elementos para responder), \code{"ND"} (información no disponible) y \code{"NS"}. La función convierte en \code{NA} las marcas que significan "no aplica" y el texto \code{"NULL"}, y conserva las demás. Por eso, las columnas de cantidades que contienen \code{"NSS"} se devuelven como texto; las que solo contienen números, como número. Las coordenadas (\code{LATITUD1} y \code{LONGITU1}) y los teléfonos (\code{TELEFO1}) son texto.
#'
#' @param year Año del levantamiento del censo en formato numérico. Es obligatorio. Los años disponibles, desde 2021, se consultan con \code{bases_importinegi("cnge")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param modulo Módulo del censo en formato alfanumérico. Es obligatorio. Las opciones son: \code{"administracion"}, \code{"proteccion_civil"}, \code{"periciales"}, \code{"defensoria"}, \code{"justicia"}, \code{"medio_ambiente"}, \code{"catastro"}, \code{"registro_publico"} y \code{"territorio"}. No todos los módulos existen en todas las ediciones.
#' @param tema Tema del módulo en formato alfanumérico: una parte del título que le da el INEGI (\code{"recursos humanos"}, \code{"impuesto predial"}) o del nombre de su archivo (\code{"rec_huma"}), sin distinguir mayúsculas ni acentos. Si se omite, la función se detiene y muestra los temas del módulo.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. La función descarga el archivo nacional y conserva las filas de las entidades indicadas. Por omisión, todo el país.
#' @param tabla Tabla o tablas del tema que se devuelven, con el nombre que les da el INEGI (\code{"m1s1p8"}, \code{"climatic"}). Por omisión, todas. Tres valores devuelven la documentación del tema en lugar de sus datos: \code{"indice"}, \code{"catalogos"} y \code{"diccionario"}.
#'
#' @examples
#'
#' # Consulta los temas del CNGE 2025, con su módulo y el tamaño de cada descarga
#' temas = bases_importinegi("cnge", 2025)
#'
#' \dontrun{
#' # Descarga las tablas de los recursos humanos en 2025 y extrae el personal según su sexo
#' recursos = cnge(year = 2025, modulo = "administracion", tema = "recursos humanos")
#' personal = recursos$m1s1p8
#'
#' # Descarga una sola tabla (quién cobra el impuesto predial) o dos, en una lista
#' predial = cnge(2025, "catastro", "impuesto predial", tabla = "m7s1p89")
#' tablas = cnge(2025, "administracion", "recursos humanos", tabla = c("m1s1p7", "m1s1p8"))
#'
#' # Descarga todas las tablas del tema, solo con las instituciones de dos entidades
#' dos = cnge(2025, "administracion", "recursos humanos", estado = c("Jalisco", "Yucatán"))
#'
#' # Conserva solo las opciones que aplican en una pregunta de opción múltiple
#' predial = predial[predial$SIAPLICA %in% 1, ]
#'
#' # Agrega el nombre de cada entidad con el catálogo del tema
#' catalogos = cnge(2025, "administracion", "recursos humanos", tabla = "catalogos")
#' personal = merge(personal, catalogos$cve_ent, by = c("CVEGEO", "CVE_ENT"))
#'
#' # Convierte en número una columna que trae la sigla "NSS"
#' mujeres = suppressWarnings(as.numeric(personal$SEXOS2))
#'
#' # Dirección del archivo del que salió la tabla
#' attr(recursos, "fuente")
#' }
#'
#' @return Si no se indica \code{tabla}, o si se indican varias tablas, una lista con un data.frame por tabla, cada uno con el nombre de su tabla. Si se indica una sola tabla, un data.frame. Con \code{tabla = "indice"}, un data.frame con el nombre de cada tabla y su contenido. Con \code{tabla = "catalogos"}, una lista con los catálogos del tema. Con \code{tabla = "diccionario"}, un data.frame con la descripción de las variables de cada tabla. El atributo \code{"fuente"} contiene la dirección del archivo descargado y, en las listas de tablas, el atributo \code{"indice"}, el índice del tema.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, los temas de cada módulo y edición y cuánto pesan. \code{\link{cndhe}}, \code{\link{cndhf}}, \code{\link{cngf}}, \code{\link{cngmd}}, \code{\link{cngspspe}}, \code{\link{cnije}}, \code{\link{cntaippdpe}} y \code{\link{cntaippdpf}} para los otros censos nacionales de gobierno, que se usan igual. \code{\link{catalogo_inegi}} para la documentación del censo en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("censos-gobierno")} explica la función con ejemplos.
#' @export
cnge <- function(year, modulo, tema = NULL, estado = NULL, tabla = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(modulo)) {
    modulo <- NULL
  }
  gobierno_obtener("cnge", year, modulo, tema, tabla, estado)
}
