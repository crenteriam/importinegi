#' Censo Nacional de Gobierno Federal (CNGF)
#'
#' Descarga las bases de datos del Censo Nacional de Gobierno Federal (CNGF), desde 2017, y devuelve las tablas del tema que se indique.
#'
#' El CNGF es un proyecto estadístico sobre la gestión y desempeño de las instituciones de la Administración Pública Federal, incluidos Petróleos Mexicanos y la Comisión Federal de Electricidad. Se levanta cada año y pregunta por el año anterior: la edición 2025 informa de 2024. De las secretarías de la Defensa Nacional y de Marina, solo cuenta al personal con funciones administrativas.
#'
#' El censo se organiza en módulos y cada módulo, en temas. El INEGI publica un archivo por tema, con varias tablas. Los argumentos \code{modulo} y \code{tema} eligen el archivo, y \code{tabla}, las tablas que se devuelven. La función tiene cuatro módulos:
#' \describe{
#'   \item{\code{"administracion"}}{Administración Pública Federal: estructura organizacional, recursos humanos, materiales y presupuestales, control interno y anticorrupción, y trámites y servicios, entre otros. Hasta 2024, el INEGI los publica en tres o cuatro módulos.}
#'   \item{\code{"empresas"}}{Petróleos Mexicanos y la Comisión Federal de Electricidad. Desde 2020; antes están en las tablas de \code{"administracion"}.}
#'   \item{\code{"programas_sociales"}}{Registro de los programas sociales, con su presupuesto y la población que atienden. Desde 2023; en 2025 no se publicó.}
#'   \item{\code{"contrataciones"}}{Registro de los contratos públicos, uno por fila. Desde 2023.}
#' }
#'
#' Los temas cambian de una edición a otra: el censo pasó de 10 temas en 2017 a 28 en 2025. \code{bases_importinegi("cngf", 2025)} los lista. Si el texto de \code{tema} coincide con varios temas del módulo o con ninguno, la función se detiene y los muestra.
#'
#' Cada tema tiene entre 1 y 46 tablas. Hasta la edición 2019 tienen nombres cortos (\code{"persinst"}). Desde 2020 hay una por cada pregunta del cuestionario, y su nombre indica el módulo, la sección, si la hay, y la pregunta, que cambian entre ediciones: \code{"m1s2p2"} es el personal según su sexo en 2023 y el que ingresó durante el año en 2024. \code{tabla = "indice"} dice qué contiene cada tabla; hasta 2019, con el texto del diccionario de datos.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga el archivo en una carpeta temporal y lo lee. Usa los datos abiertos del INEGI, en formato CSV. La tabla más grande, la de los contratos, ocupa unos 60 MB de memoria. Requiere conexión a internet.
#'
#' @section Cómo unir las tablas:
#' Muchas tablas tienen una fila por institución. La columna con su clave tiene varios nombres (\code{INST_APF}, \code{INSTADMI_J}, \code{INSPEMEX_D}) y se interpreta con el catálogo que se llama como ella: el mismo número puede ser otra institución en otra columna o edición. Para seguir a una institución en el tiempo se usa su nombre.
#'
#' Desde 2020, el personal de la Administración Pública Federal es la suma de tres tablas: la de las instituciones, la de Petróleos Mexicanos y la de la Comisión Federal de Electricidad.
#'
#' Las dos tablas del registro de programas sociales se unen por \code{ID_PROGRAMA_SOCIAL}.
#'
#' @section Tablas que repiten sus totales:
#' Petróleos Mexicanos y la Comisión Federal de Electricidad suelen tener una clave con la suma de sus empresas, que están en la misma tabla: quien suma la columna las cuenta dos veces. En \code{m2s1p7} de 2025, la clave \code{278} tiene a las 137,004 personas de Petróleos Mexicanos, y la columna suma el doble. El catálogo la llama "consolidado". Su número cambia entre ediciones, y la función avisa cuál hay que quitar antes de sumar.
#'
#' De 2017 a 2019, algunas tablas traen, entre las categorías, una fila con su total (en \code{pers_apf}, \code{INST_EMP} igual a \code{4}).
#'
#' @section Registros de programas sociales y de contratos:
#' Pocos programas tienen la población que atienden en cada municipio. Casi todos los demás la tienen en las claves que terminan en \code{999} (no identificado), y sus municipios vienen vacíos en 2023 y con \code{0} en 2024. La función conserva el \code{0} y lo avisa.
#'
#' El monto de un contrato (\code{MONTO_CONTRATO}) está en la moneda que indica \code{MONEDA_CONTRATO}: casi siempre pesos (\code{1}), pero también dólares y otras. En 2023 es texto, porque en algunos contratos dice \code{"No identificado"}.
#'
#' El INEGI escribe algunas cantidades con signo de pesos o con comas (\code{"$36,570.00"}), y la función las devuelve como número.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas. La mayoría de las variables de clasificación están codificadas: la función devuelve los códigos, no su descripción, que está en \code{tabla = "catalogos"}. Las preguntas de opción múltiple tienen una fila por cada opción posible, y solo aplican aquellas en que la columna \code{SIAPLICA} es \code{1}.
#'
#' El INEGI escribe siglas en lugar de un dato: \code{"NA"} (no aplica), \code{"NSS"} (el informante no cuenta con elementos para responder) y \code{"ND"} (información no disponible). La función convierte en \code{NA} las marcas que significan "no aplica" y el texto \code{"NULL"}, y conserva las demás. Por eso, las columnas de cantidades que contienen \code{"NSS"} se devuelven como texto; las que solo contienen números, como número.
#'
#' La clave de la entidad (\code{ENTICVE1}, \code{ENTIDAD_FEDERATIVA}) es texto de 2 dígitos, y la del municipio, texto de 3 (\code{MUNICVE1}) o de 5 (\code{ID_MUNICIPIO}). También son texto las coordenadas, los teléfonos y los identificadores de los contratos. Las listas de bienes inmuebles tienen solo los propios en 2020 y 2023, y todos en 2021 y 2025; hasta 2023, la función pone la Ñ que perdieron 184 colonias (\code{"PE?ASCO"}).
#'
#' @param year Año del levantamiento del censo en formato numérico. Es obligatorio. Los años disponibles, desde 2017, se consultan con \code{bases_importinegi("cngf")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param modulo Módulo del censo en formato alfanumérico. Es obligatorio. Las opciones son: \code{"administracion"}, \code{"empresas"}, \code{"programas_sociales"} y \code{"contrataciones"}. No todos los módulos existen en todas las ediciones.
#' @param tema Tema del módulo en formato alfanumérico: una parte del título que le da el INEGI (\code{"recursos humanos de petróleos"}) o del nombre de su archivo (\code{"rec_huma_petromex"}), sin distinguir mayúsculas ni acentos. Si se omite, la función se detiene y muestra los temas del módulo, salvo en los dos registros, que tienen un solo tema.
#' @param tabla Tabla o tablas del tema que se devuelven, con el nombre que les da el INEGI (\code{"persinst"}, \code{"m1s2p3"}). Por omisión, todas. Tres valores devuelven la documentación del tema en lugar de sus datos: \code{"indice"}, \code{"catalogos"} y \code{"diccionario"}.
#'
#' @examples
#'
#' # Consulta los temas del CNGF 2025, con su módulo y el tamaño de cada descarga
#' temas = bases_importinegi("cngf", 2025)
#'
#' \dontrun{
#' # Descarga las tablas de los recursos humanos en 2025 y extrae el personal según su sexo
#' recursos = cngf(year = 2025, modulo = "administracion", tema = "recursos humanos")
#' personal = recursos$m1s2p3
#'
#' # Descarga una sola tabla (el personal de Petróleos Mexicanos) y suma sin el consolidado
#' pemex = cngf(2025, "empresas", "recursos humanos de petróleos", tabla = "m2s1p7")
#' sum(pemex$SEXOSTT[pemex$INSPEMEX_D != 278], na.rm = TRUE)
#'
#' # Descarga dos tablas, en una lista
#' tablas = cngf(2025, "administracion", "recursos humanos", tabla = c("m1s2p2", "m1s2p3"))
#'
#' # Agrega el nombre de cada institución con el catálogo del tema
#' catalogos = cngf(2025, "administracion", "recursos humanos", tabla = "catalogos")
#' personal = merge(personal, catalogos$instadmi_j, by = "INSTADMI_J")
#'
#' # Descarga los contratos de 2024 y suma los que están en pesos
#' contratos = cngf(2025, "contrataciones", tabla = "contrataciones_publicas")
#' sum(contratos$MONTO_CONTRATO[contratos$MONEDA_CONTRATO == 1])
#'
#' # Dirección del archivo del que salió la tabla
#' attr(recursos, "fuente")
#' }
#'
#' @return Si no se indica \code{tabla}, o si se indican varias tablas, una lista con un data.frame por tabla, cada uno con el nombre de su tabla. Si se indica una sola tabla, un data.frame. Con \code{tabla = "indice"}, un data.frame con el nombre de cada tabla y su contenido. Con \code{tabla = "catalogos"}, una lista con los catálogos del tema. Con \code{tabla = "diccionario"}, un data.frame con la descripción de las variables de cada tabla (desde la edición 2020; antes es un documento dentro del archivo del tema). El atributo \code{"fuente"} contiene la dirección del archivo descargado y, en las listas de tablas, el atributo \code{"indice"}, el índice del tema.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, los temas de cada módulo y edición y cuánto pesan. \code{\link{cndhe}}, \code{\link{cndhf}}, \code{\link{cnge}}, \code{\link{cngmd}}, \code{\link{cngspspe}}, \code{\link{cnije}}, \code{\link{cntaippdpe}} y \code{\link{cntaippdpf}} para los otros censos nacionales de gobierno, que se usan igual. \code{\link{catalogo_inegi}} para la documentación del censo en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("censos-gobierno")} explica la función con ejemplos.
#' @export
cngf <- function(year, modulo, tema = NULL, tabla = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  if (missing(modulo)) {
    modulo <- NULL
  }
  gobierno_obtener("cngf", year, modulo, tema, tabla)
}
