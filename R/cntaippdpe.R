#' Censo Nacional de Transparencia, Acceso a la Información Pública y Protección de Datos Personales Estatal (CNTAIPPDPE)
#'
#' Descarga las bases de datos del Censo Nacional de Transparencia, Acceso a la Información Pública y Protección de Datos Personales Estatal (CNTAIPPDPE), desde 2016, y devuelve las tablas del tema que se indique.
#'
#' El CNTAIPPDPE es un proyecto estadístico sobre la gestión y desempeño de los organismos garantes del acceso a la información y la protección de datos personales de las 32 entidades federativas. No se levanta todos los años. Cada edición pregunta por el año anterior: la de 2023 informa de 2022.
#'
#' El censo se organiza en módulos y cada módulo, en temas. El INEGI publica un archivo por tema, con varias tablas. Los argumentos \code{modulo} y \code{tema} eligen el archivo, y \code{tabla}, las tablas que se devuelven. Tiene tres módulos, que son los del censo federal (\code{\link{cntaippdpf}}) menos \code{"registro"}:
#' \describe{
#'   \item{\code{"estructura"}}{Estructura organizacional y recursos de los organismos: pleno, consejo consultivo, recursos humanos y presupuestales, control interno y anticorrupción, y administración de archivos, entre otros temas.}
#'   \item{\code{"garantia"}}{Garantía del acceso a la información y protección de datos personales: medios de impugnación, capacitación y difusión, medidas de apremio y sanciones, y denuncias, entre otros temas.}
#'   \item{\code{"sujetos"}}{Información de los sujetos obligados: unidades y comités de transparencia, solicitudes de acceso a la información y de protección de datos personales, y portales de obligaciones de transparencia, entre otros temas.}
#' }
#'
#' Los temas cambian de una edición a otra: cada edición tiene entre 25 y 45. \code{bases_importinegi("cntaippdpe", 2023)} los lista. Algunos títulos se repiten en dos módulos ("Protección de datos personales"); el tema se busca solo en el módulo indicado. Si el texto de \code{tema} coincide con varios temas del módulo o con ninguno, la función se detiene y los muestra.
#'
#' Cada tema tiene entre 1 y 30 tablas. Hasta la edición 2019 tienen nombres cortos (\code{"perso_og"}). Desde la edición 2020 hay una tabla por cada pregunta del cuestionario: en 2020 su nombre indica el módulo y la pregunta (\code{"m2p16"}) y, desde 2021, el módulo, la sección y la pregunta (\code{"m2s3p1"}). \code{tabla = "indice"} dice qué contiene cada tabla; hasta la edición 2019, con el texto del diccionario de datos.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga el archivo en una carpeta temporal y lo lee. Usa los datos abiertos del INEGI, en formato CSV. Requiere conexión a internet.
#'
#' @section Entidades federativas:
#' La primera columna de todas las tablas es la clave de la entidad del organismo que informa: \code{ENTIDAD} hasta la edición 2019 y \code{ENTIDAD_A} desde 2020. La función la devuelve siempre como texto de 2 dígitos (\code{"01"}), también en el catálogo de entidades. El argumento \code{estado} elige las filas por esa columna.
#'
#' En 2023, la clave viene además en \code{ENTICVE1}, y cuatro tablas traen la del municipio en \code{MUNICVE1}, que se devuelve como texto de 3 dígitos (\code{"001"}).
#'
#' @section Cómo unir las tablas:
#' Las tablas se unen por la clave de la entidad. Algunas tienen una fila por entidad y otras, varias: una por categoría, por persona, por unidad o por sujeto obligado. Los catálogos se unen por el código de la variable, que lleva el nombre de su columna.
#'
#' Las listas de sujetos obligados dan el nombre y el tipo de cada uno; en 2023, \code{"m3s1p1a"} tiene 7,128. \code{NUMERAL} es un consecutivo de cada lista y no sirve para unirlas. En 2023 se unen por la entidad y la columna \code{INTEGRA1}, la clave que da cada organismo, que se repite en unos pocos casos.
#'
#' Una tabla puede llamarse igual en el censo federal y corresponder a otra pregunta: antes de combinar los dos censos conviene comparar sus índices.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas. La mayoría de las variables de clasificación están codificadas: la función devuelve los códigos, no su descripción. Cada archivo incluye un catálogo por variable codificada, con el nombre de su columna, en minúsculas; \code{tabla = "catalogos"} los devuelve.
#'
#' En lugar de un dato, las tablas traen \code{"NA"} o \code{"NO APLICA"} (no aplica), o \code{"NSS"} (el informante no cuenta con elementos para responder). La función convierte en \code{NA} las dos primeras, igual que \code{"N/A"}, \code{"No aplicable"} y \code{"NULL"}, y conserva \code{"NSS"}: las columnas de cantidades que la contienen se devuelven como texto, y las que solo contienen números, como número. Las coordenadas (\code{LATITUD1} y \code{LONGITU1}) y los teléfonos se devuelven como texto.
#'
#' En 2016 no hay siglas: la cantidad que falta viene vacía, y una columna cuyo nombre empieza con \code{EST_} dice por qué, con los códigos del catálogo \code{estatus}.
#'
#' @section Tablas que repiten sus totales:
#' En 2016, la mayoría de las tablas reúne varias preguntas del cuestionario y repite las mismas cantidades en cada una: en \code{rec_hum}, las 1,435 personas de los organismos están siete veces. Antes de sumar hay que elegir una pregunta, con la columna \code{ESTRUCTU} y su catálogo. La función lo avisa.
#'
#' En 2017 y 2019, algunas tablas traen, entre las categorías, una fila con su total (en \code{perso_og}, \code{SEXO} igual a \code{3}).
#'
#' @param year Año del levantamiento del censo en formato numérico. Es obligatorio. Los años disponibles, desde 2016, se consultan con \code{bases_importinegi("cntaippdpe")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param modulo Módulo del censo en formato alfanumérico. Es obligatorio. Las opciones son: \code{"estructura"}, \code{"garantia"} y \code{"sujetos"}.
#' @param tema Tema del módulo en formato alfanumérico: una parte del título que le da el INEGI (\code{"medios de impugnación"}, \code{"recursos humanos"}) o del nombre de su archivo (\code{"medio_impugna"}), sin distinguir mayúsculas ni acentos. Si se omite, la función se detiene y muestra los temas del módulo.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. La función descarga el archivo nacional y conserva las filas de los organismos de las entidades indicadas. Por omisión, todo el país.
#' @param tabla Tabla o tablas del tema que se devuelven, con el nombre que les da el INEGI (\code{"perso_og"}, \code{"m2s3p1"}). Por omisión, todas. Tres valores devuelven la documentación del tema en lugar de sus datos: \code{"indice"}, \code{"catalogos"} y \code{"diccionario"}.
#'
#' @examples
#'
#' # Consulta los temas del CNTAIPPDPE 2023, con su módulo y el tamaño de cada descarga
#' temas = bases_importinegi("cntaippdpe", 2023)
#'
#' \dontrun{
#' # Descarga las tablas de los medios de impugnación en 2023 y extrae una tabla
#' medios = cntaippdpe(year = 2023, modulo = "garantia", tema = "medios de impugnación")
#' recibidos = medios$m2s3p1
#'
#' # Descarga una sola tabla (la lista de sujetos obligados) o dos, en una lista
#' sujetos = cntaippdpe(2023, "sujetos", "sujetos obligados", tabla = "m3s1p1a")
#' recursos = cntaippdpe(2023, "estructura", "estructura organizacional",
#'                       tabla = c("m1s3p3", "m1s3p16"))
#'
#' # Descarga todas las tablas del tema, solo con los organismos de dos entidades
#' dos = cntaippdpe(2023, "garantia", "medios de impugnación", estado = c("Jalisco", "Nuevo León"))
#'
#' # Suma los recursos de revisión que recibió cada organismo
#' aggregate(TINGRETT ~ ENTIDAD_A, data = recibidos, FUN = sum)
#'
#' # Elige una de las preguntas que reúne una tabla de 2016: el personal por sexo
#' personal = cntaippdpe(2016, "estructura", "recursos humanos", tabla = "rec_hum")
#' por_sexo = personal[personal$ESTRUCTU == 10200800, ]
#'
#' # Dirección del archivo del que salió la tabla
#' attr(medios, "fuente")
#' }
#'
#' @return Si no se indica \code{tabla}, o si se indican varias tablas, una lista con un data.frame por tabla, cada uno con el nombre de su tabla. Si se indica una sola tabla, un data.frame. Con \code{tabla = "indice"}, un data.frame con el nombre de cada tabla y su contenido. Con \code{tabla = "catalogos"}, una lista con los catálogos del tema. Con \code{tabla = "diccionario"}, un data.frame con la descripción de las variables de cada tabla (desde la edición 2020; antes es un documento dentro del archivo del tema). El atributo \code{"fuente"} contiene la dirección del archivo descargado y, en las listas de tablas, el atributo \code{"indice"}, el índice del tema.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, los temas de cada módulo y edición y cuánto pesan. \code{\link{cndhe}}, \code{\link{cndhf}}, \code{\link{cnge}}, \code{\link{cngf}}, \code{\link{cngmd}}, \code{\link{cngspspe}}, \code{\link{cnije}} y \code{\link{cntaippdpf}} para los otros censos nacionales de gobierno, que se usan igual. \code{\link{catalogo_inegi}} para la documentación del censo en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("censos-gobierno")} explica la función con ejemplos.
#' @export
cntaippdpe <- function(year, modulo, tema = NULL, estado = NULL, tabla = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(modulo)) {
    modulo <- NULL
  }
  gobierno_obtener("cntaippdpe", year, modulo, tema, tabla, estado)
}
