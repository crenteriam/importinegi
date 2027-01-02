#' Censo Nacional de Impartición de Justicia Estatal (CNIJE)
#'
#' Descarga las bases de datos del Censo Nacional de Impartición de Justicia Estatal (CNIJE), desde 2011, y devuelve las tablas del tema que se indique.
#'
#' El CNIJE es un proyecto estadístico sobre la gestión y desempeño de los poderes judiciales de las 32 entidades federativas. Se levanta cada año y pregunta por el anterior: la edición 2025 informa de 2024.
#'
#' El censo se organiza en módulos y cada módulo, en temas. El INEGI publica un archivo por tema, con varias tablas. Los argumentos \code{modulo} y \code{tema} eligen el archivo, y \code{tabla}, las tablas que se devuelven. Tiene siete módulos:
#' \describe{
#'   \item{\code{"estructura"}}{Estructura organizacional y recursos del Poder Judicial: órganos, personal, presupuesto y trámites, entre otros temas.}
#'   \item{\code{"penal"}}{Impartición de justicia en materia penal: causas penales, delitos, personas imputadas, víctimas y sentencias.}
#'   \item{\code{"adolescentes"}}{Justicia para adolescentes.}
#'   \item{\code{"civil"}}{Impartición de justicia en las demás materias: civil, familiar y mercantil, entre otras. Desde 2012.}
#'   \item{\code{"alternativa"}}{Justicia alternativa: mediación, conciliación y otros mecanismos.}
#'   \item{\code{"periciales"}}{Servicios periciales. Desde 2022; antes son un tema de \code{"estructura"}.}
#'   \item{\code{"defensoria"}}{Defensoría pública. Desde 2023; antes es un tema de \code{"estructura"}.}
#' }
#'
#' Los dos últimos solo informan de los servicios del Poder Judicial, que existen en pocas entidades; los del Poder Ejecutivo se descargan con \code{\link{cnge}}.
#'
#' El censo pasó de 9 temas en 2011 a 92 en 2025. \code{bases_importinegi("cnije", 2025)} los lista. Si el texto de \code{tema} coincide con varios temas del módulo o con ninguno, la función se detiene y los muestra.
#'
#' Los nombres de las tablas cambian entre ediciones. Desde 2021 indican el módulo, la sección y la pregunta, y el mismo nombre puede ser otra pregunta: \code{"m1s2p10"} es el personal de todo el Poder Judicial en 2022 y solo el de los órganos jurisdiccionales en 2023. Para comparar ediciones hay que buscar la pregunta en el índice de cada una, con \code{tabla = "indice"}.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga el archivo en una carpeta temporal y lo lee. Usa los datos abiertos del INEGI, en formato CSV. Requiere conexión a internet.
#'
#' @section Entidades federativas:
#' La clave de la entidad que informa es \code{ENTIDAD} hasta 2019 (\code{UBIC_GEO} en 2011), \code{ENTIDAD_A} hasta 2024 y \code{CVEGEO} desde 2025. La función la devuelve siempre como texto de 2 dígitos (\code{"01"}), y el argumento \code{estado} elige las filas por esa columna.
#'
#' La clave del municipio tiene 5 dígitos en \code{UBIC_GEO}, desde 2012, y en las columnas que empiezan con \code{UBICAGEO}, y 3 en \code{MUNICVE1}, desde 2023. Las que terminan en \code{000}, \code{997}, \code{998} o \code{999} no son de un municipio; su significado cambia entre ediciones.
#'
#' De 2017 a 2021, el INEGI publica en dos tablas las listas de delitos por municipio. La función las une, con el nombre de la primera, y lo avisa. Hasta 2021, las demás listas solo traen los municipios más grandes.
#'
#' @section Tablas que repiten sus totales:
#' Desde 2017, las tablas por delito traen algunas claves con su total y con su desglose: \code{20600} es el secuestro, y de \code{20601} a \code{20699}, sus tipos. Para sumar hay que usar solo las que terminan en \code{00} o en \code{999}. En otras tablas, de 2019 a 2021, esas claves tienen dos o tres cifras, y en las listas por municipio de 2022 a 2024 son columnas (\code{DELIT12} es la suma de \code{DELIT13} a \code{DELIT18}). La función lo avisa.
#'
#' Hasta 2016, la mayoría de las tablas reúne varias preguntas y repite las mismas cantidades en cada una. Antes de sumar hay que elegir una, con la columna \code{ESTRUCTU} (en 2012, otra en cada tabla) y su catálogo. La función lo avisa, salvo en 2011: ninguna columna las distingue.
#'
#' De 2017 a 2019, algunas tablas traen, entre las categorías, una fila con su total (en \code{autovinc}, \code{AUTOPROC} igual a \code{300}).
#'
#' @section Errores de los archivos:
#' Donde los datos abiertos tienen un error, la función usa los microdatos de la misma edición. Lo avisa cuando cambia una tabla: \code{ejfn_esp} (2011) y \code{comi_cj} (2012), con nombres de columna equivocados, y \code{rec_horg} (2012), sin las claves de sus categorías. También lee de ahí \code{rec_porg} (2012), que falta, el presupuesto de \code{"alternativa"} de 2014 y cuatro catálogos.
#'
#' Cuatro tablas tienen el error en los dos formatos. La función las devuelve como las publica el INEGI, con un mensaje que dice qué hacer: \code{caup_pen} y \code{re_hu_dp} (2016) repiten algunas filas, y \code{preorjur} y \code{presuorg} (2017) tienen el contenido cambiado.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas. La mayoría de las variables de clasificación están codificadas: la función devuelve los códigos, no su descripción, que está en \code{tabla = "catalogos"} y se une por el código.
#'
#' El INEGI escribe siglas en lugar de un dato: \code{"NA"} (no aplica) y \code{"NSS"} (el informante no cuenta con elementos para responder). La función convierte en \code{NA} las marcas que significan "no aplica" y conserva \code{"NSS"}. Por eso, las columnas de cantidades que contienen \code{"NSS"} se devuelven como texto; las que solo contienen números, como número. Las coordenadas y los teléfonos son texto.
#'
#' @param year Año del levantamiento del censo en formato numérico. Es obligatorio. Los años disponibles, desde 2011, se consultan con \code{bases_importinegi("cnije")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param modulo Módulo del censo en formato alfanumérico. Es obligatorio. Las opciones son: \code{"estructura"}, \code{"penal"}, \code{"adolescentes"}, \code{"civil"}, \code{"alternativa"}, \code{"periciales"} y \code{"defensoria"}. No todos los módulos existen en todas las ediciones.
#' @param tema Tema del módulo en formato alfanumérico: una parte del título que le da el INEGI (\code{"recursos humanos"}, \code{"características geográficas"}) o del nombre de su archivo (\code{"rec_huma"}), sin distinguir mayúsculas ni acentos. Solo se puede omitir cuando el módulo tiene un solo tema, como \code{"penal"} en 2011.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. La función descarga el archivo nacional y conserva las filas de las entidades indicadas. Por omisión, todo el país.
#' @param tabla Tabla o tablas del tema que se devuelven, con el nombre que les da el INEGI (\code{"m1s3p2"}, \code{"autovinc"}). Por omisión, todas. Tres valores devuelven la documentación del tema en lugar de sus datos: \code{"indice"}, \code{"catalogos"} y, desde 2020, \code{"diccionario"}.
#'
#' @examples
#'
#' # Consulta los temas del CNIJE 2025, con su módulo y el tamaño de cada descarga
#' temas = bases_importinegi("cnije", 2025)
#'
#' \dontrun{
#' # Descarga las tablas de los recursos humanos en 2025 y extrae una con su nombre
#' recursos = cnije(year = 2025, modulo = "estructura", tema = "recursos humanos")
#' personal = recursos$m1s3p2
#'
#' # Descarga una sola tabla (delitos por municipio) o dos, en una lista
#' delitos = cnije(2025, "penal", "características geográficas", tabla = "m2pcp")
#' tablas = cnije(2025, "estructura", "recursos humanos", tabla = c("m1s3p1", "m1s3p2"))
#'
#' # Descarga todas las tablas del tema, solo con las filas de dos entidades
#' dos = cnije(2025, "estructura", "recursos humanos", estado = c("Jalisco", "Yucatán"))
#'
#' # Suma los delitos sin contar dos veces los que vienen con su desglose
#' totales = delitos[grepl("(00|999)$", delitos$TIPDELIT_D), ]
#' sum(suppressWarnings(as.numeric(totales$TOTALCA1)), na.rm = TRUE)
#'
#' # Agrega el nombre de cada entidad con el catálogo del tema
#' catalogos = cnije(2025, "estructura", "recursos humanos", tabla = "catalogos")
#' personal = merge(personal, catalogos$cve_ent, by = c("CVEGEO", "CVE_ENT"))
#'
#' # Dirección del archivo del que salió la tabla
#' attr(recursos, "fuente")
#' }
#'
#' @return Si no se indica \code{tabla}, o si se indican varias tablas, una lista con un data.frame por tabla, cada uno con el nombre de su tabla. Si se indica una sola tabla, un data.frame. Con \code{tabla = "indice"}, un data.frame con el nombre de cada tabla y su contenido. Con \code{tabla = "catalogos"}, una lista con los catálogos del tema. Con \code{tabla = "diccionario"}, un data.frame con la descripción de las variables de cada tabla. El atributo \code{"fuente"} contiene la dirección del archivo descargado y, en las listas de tablas, el atributo \code{"indice"}, el índice del tema.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, los temas de cada módulo y edición y cuánto pesan. \code{\link{cndhe}}, \code{\link{cndhf}}, \code{\link{cnge}}, \code{\link{cngf}}, \code{\link{cngmd}}, \code{\link{cngspspe}}, \code{\link{cntaippdpe}} y \code{\link{cntaippdpf}} para los otros censos nacionales de gobierno, que se usan igual. \code{\link{catalogo_inegi}} para la documentación del censo en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("censos-gobierno")} explica la función con ejemplos.
#' @export
cnije <- function(year, modulo, tema = NULL, estado = NULL, tabla = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(modulo)) {
    modulo <- NULL
  }
  gobierno_obtener("cnije", year, modulo, tema, tabla, estado)
}
