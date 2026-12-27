#' Encuesta Nacional sobre Disponibilidad y Uso de Tecnologías de la Información en los Hogares (ENDUTIH)
#'
#' Descarga los microdatos de una edición de la Encuesta Nacional sobre Disponibilidad y Uso de Tecnologías de la Información en los Hogares (ENDUTIH), desde 2015, y devuelve sus tablas como data.frame.
#'
#' La ENDUTIH mide el equipo y los servicios de tecnologías de la información que tienen los hogares, como televisor, computadora, internet y televisión de paga, y el uso que las personas de 6 años o más hacen de la computadora, internet y el teléfono celular. El INEGI la levanta cada año desde 2015. Todas las ediciones son representativas del país y, salvo la de 2019, de cada entidad federativa.
#'
#' Cada edición tiene cuatro tablas, que se eligen con el argumento \code{tabla}:
#' \describe{
#'   \item{\code{"viviendas"}}{Características de las viviendas.}
#'   \item{\code{"hogares"}}{Equipo y servicios de cada hogar, y lo que paga por ellos.}
#'   \item{\code{"residentes"}}{Características sociodemográficas: una fila por residente, de cualquier edad.}
#'   \item{\code{"usuarios"}}{Uso de las tecnologías: una fila por hogar, la de la persona de 6 años o más elegida al azar para responder. A pesar de su nombre, incluye a quienes no usan ninguna.}
#' }
#'
#' Desde 2020, el INEGI publica la tabla de usuarios dividida en dos archivos, con las mismas personas. La función los une en una sola tabla y lo avisa con un mensaje. \code{bases_importinegi("endutih")} lista las ediciones y sus tablas sin descargar nada.
#'
#' La función toma la dirección del archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga el archivo nacional de la edición (de 3 a 17 MB) en una carpeta temporal y lee las tablas en formato DBF. Las cuatro tablas de una edición ocupan de 70 a 425 MB de memoria. Para leer la tabla \code{"usuarios"} de 2017 se necesitan, además, unos 800 MB libres en la carpeta temporal. Requiere conexión a internet.
#'
#' @section Entidades federativas:
#' El argumento \code{estado} conserva las filas de las entidades indicadas. La entidad es la variable \code{ENT} hasta 2023 y \code{CVE_ENT} desde 2024. En 2015 y 2016, la tabla \code{"residentes"} no la trae, y la función toma la de su vivienda.
#'
#' En 2019, el INEGI no publica la entidad: la función devuelve la base completa y lo avisa.
#'
#' @section Cómo unir las tablas:
#' Las tablas de una edición se unen con las columnas que identifican a la vivienda, al hogar y a la persona. La vivienda se identifica con \code{UPM} y \code{VIV_SEL} (en 2016, con \code{UPM_DIS} y \code{VIV_SEL}); el hogar, con las de la vivienda y \code{HOGAR}, y la persona, con las del hogar y su número de renglón:
#' \describe{
#'   \item{2015}{\code{NREN} en \code{"residentes"} y \code{NRENELEGI} en \code{"usuarios"}.}
#'   \item{2016}{\code{NREN}.}
#'   \item{2017}{\code{N_REN}.}
#'   \item{2019}{\code{NUMREN}.}
#'   \item{2018 y desde 2020}{\code{NUM_REN}.}
#' }
#'
#' El atributo \code{"llave"} del resultado indica las columnas que identifican cada fila. En 2016, 170 residentes de 49 hogares no tienen registro en \code{"hogares"} ni en \code{"usuarios"}.
#'
#' @section Ponderadores:
#' El factor de expansión indica cuántas viviendas, hogares o personas representa cada fila de la muestra, y las estimaciones deben usarlo. En \code{"usuarios"} es \code{FAC_PER}. En las demás tablas, su nombre depende de la edición:
#' \describe{
#'   \item{2015 y 2016}{\code{FACTOR}.}
#'   \item{2017}{\code{FACTOR} en \code{"viviendas"}; \code{FAC_HOG} en \code{"hogares"} y \code{"residentes"}.}
#'   \item{2018 y 2019}{\code{FAC_VIV} en \code{"viviendas"}; \code{FAC_HOG} en \code{"hogares"} y \code{"residentes"}.}
#'   \item{Desde 2020}{\code{FAC_VIV} en \code{"viviendas"}; \code{FAC_HOG} en \code{"hogares"}; \code{FAC_HOGAR} en \code{"residentes"}.}
#' }
#'
#' Las variables del diseño muestral, que sirven para calcular la precisión de las estimaciones, son el estrato (\code{EST_DIS}) y la unidad primaria de muestreo (\code{UPM_DIS}). Están en todas las tablas, salvo en \code{"usuarios"} de 2017.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas. Las columnas conservan el tipo que tienen en el archivo: los factores de expansión son números y casi todas las demás son texto, con sus ceros a la izquierda. La edad (\code{EDAD}) es texto hasta 2019 y número desde 2020.
#'
#' Los datos que el INEGI deja en blanco se devuelven como \code{NA}. Los códigos no se sustituyen por sus descripciones, y los de "no sabe", "no responde" y "no especificado" se conservan. La función solo quita \code{_NullFlags}, una columna de control que tienen algunos archivos y que no contiene datos de la encuesta. Las variables se describen en el descriptor de archivos del INEGI, cuya dirección está en el atributo \code{"descriptor"} del resultado.
#'
#' @section Cómo se levantó:
#' En 2022, el INEGI reemplazó los factores de expansión de las ediciones de 2015 a 2020: las cifras publicadas antes no se reproducen con los archivos actuales.
#'
#' Según el INEGI, las ediciones son comparables entre sí desde 2015. Las preguntas cambian, sin embargo, y una columna puede ser otra pregunta en otra edición: la conexión a internet del hogar es \code{P4_5} en 2015 y 2016 y \code{P4_4} desde 2017.
#'
#' El Módulo sobre Disponibilidad y Uso de Tecnologías de la Información en los Hogares (MODUTIH), de 2001 a 2014, es otro proyecto, y la función no lo descarga.
#'
#' @param year Año del levantamiento de la encuesta en formato numérico. Es obligatorio. Los años disponibles, desde 2015, se consultan con \code{bases_importinegi("endutih")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. La función descarga el archivo nacional y conserva las filas de las entidades indicadas, salvo en 2019 (ver la sección Entidades federativas). Por omisión, todo el país.
#' @param tabla Tabla o tablas que se devuelven. Por omisión, las cuatro. Las opciones son \code{"viviendas"}, \code{"hogares"}, \code{"residentes"} y \code{"usuarios"}.
#'
#' @examples
#'
#' # Consulta las ediciones y sus tablas, sin descargar nada
#' ediciones = bases_importinegi("endutih")
#'
#' \dontrun{
#' # Descarga todas las tablas de la ENDUTIH 2025, en una lista
#' tablas = endutih(year = 2025)
#'
#' # Descarga la tabla de usuarios
#' usuarios = endutih(2025, tabla = "usuarios")
#'
#' # Descarga dos tablas y extrae una
#' tablas = endutih(2025, tabla = c("hogares", "usuarios"))
#' hogares = tablas$hogares
#'
#' # Descarga las tablas de Jalisco
#' jalisco = endutih(2025, estado = "Jalisco")
#'
#' # Calcula el porcentaje de personas de 6 años o más que usan internet
#' 100 * weighted.mean(usuarios$P7_1 == "1", usuarios$FAC_PER)
#'
#' # Une a cada persona la conexión a internet de su hogar
#' llave = attr(hogares, "llave")
#' personas = merge(usuarios, hogares[, c(llave, "P4_4")], by = llave)
#'
#' # Consulta la dirección del descriptor de archivos
#' attr(usuarios, "descriptor")
#' }
#' @return Una lista con las tablas de la edición en formato data.frame, cada una con su nombre. Si en \code{tabla} se indica una sola tabla, un data.frame; si se indican varias, una lista con esas tablas, en el orden indicado. El resultado tiene los atributos \code{"fuente"}, \code{"descriptor"} y \code{"llave"}.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las ediciones disponibles y cuánto pesan. \code{\link{catalogo_inegi}} para la documentación de la encuesta en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("endutih")} explica la función con ejemplos.
#' @export

endutih <- function(year, estado = NULL, tabla = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  endutih_obtener(year, estado, tabla)
}

# Encuesta Nacional sobre Disponibilidad y Uso de TIC en los Hogares -----------
#
# El INEGI publica un zip nacional por edicion, con DBF. Los 50 archivos de las 11
# primeras ediciones se leyeron completos desde un navegador el 26 de diciembre de
# 2026: la llave de cada tabla identifica cada fila en todos. Cambian los nombres
# de los archivos y los de las columnas del renglon, del factor y de la entidad.
#
# Que ediciones y tablas hay, en que archivos vienen, su llave y de donde sale la
# entidad lo dice el registro (endutih_bases y endutih_tablas). Las lee el motor
# comun de las encuestas (R/encuestas.R).
#
# Desde 2020, los usuarios vienen en dos archivos con las mismas personas: el
# segundo es la continuacion del cuestionario, desde la seccion del celular. En
# 2024 vienen en distinto orden.

# Tablas pedidas, con su nombre del paquete. Sin `tabla`, todas las de la edicion.
endutih_validar_tabla <- function(tabla, year) {
  tablas <- encuesta_tablas("endutih")
  de_la_edicion <- tablas[tablas$year == year, , drop = FALSE]
  propias <- de_la_edicion$tabla
  if (is.null(tabla)) {
    return(propias)
  }
  disponibles <- paste0(" Tablas de endutih(", year, "): ", enumerar(propias), ".")
  if (!is.character(tabla) || length(tabla) == 0 || anyNA(tabla)) {
    detener("`tabla` debe ser el nombre de una o varias tablas.", disponibles)
  }
  pedidas <- propias[match(encuesta_compacto(tabla), encuesta_compacto(propias))]
  if (anyNA(pedidas)) {
    detalle <- vapply(which(is.na(pedidas)), function(i) {
      escrita <- paste0("`tabla = ", comillas(tabla[i]), "`")
      # El nombre que el INEGI da a un archivo, en cualquier edicion
      del_inegi <- encuesta_es_tabla(tabla[i], "endutih")
      partes <- if (!is.null(del_inegi)) encuesta_partes(de_la_edicion$archivos[propias == del_inegi])
      if (length(partes) > 1) {
        paste0(
          escrita, " no se pide aparte: el INEGI publica la tabla de ", del_inegi, " en ", enumerar_y(partes),
          ", y endutih() los une. Usa `tabla = ", comillas(del_inegi), "`."
        )
      } else if (is.null(encuesta_es_tabla(tabla[i], "endutih", year))) {
        paste0(escrita, " no es una tabla de la ENDUTIH.")
      } else {
        paste0(
          escrita, " es el nombre que el INEGI da al archivo de esa tabla. En el paquete, esa tabla se llama ",
          comillas(del_inegi), "."
        )
      }
    }, character(1))
    detener(paste(unique(detalle), collapse = " "), disponibles)
  }
  unique(pedidas)
}

endutih_obtener <- function(year, estado, tabla) {
  ediciones <- encuesta_ediciones("endutih")
  if (nrow(ediciones) == 0) {
    detener("El registro de bases de datos no tiene los archivos de la ENDUTIH.")
  }
  year <- validar_year(year, ediciones$year, "endutih")
  edicion <- as.list(ediciones[ediciones$year == year, , drop = FALSE])
  entidades <- encuesta_entidades(estado, "endutih")
  pedidas <- endutih_validar_tabla(tabla, year)
  entidades <- encuesta_elegir_entidades(entidades, "endutih", edicion, "la ENDUTIH")
  encuesta_leer("endutih", edicion, pedidas, entidades)
}
