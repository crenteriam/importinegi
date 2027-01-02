#' Encuesta Nacional sobre Salud y Envejecimiento en México (ENASEM)
#'
#' Descarga los microdatos de una edición de la Encuesta Nacional sobre Salud y Envejecimiento en México (ENASEM), desde 2018, y devuelve sus tablas como data.frame.
#'
#' La ENASEM estudia el envejecimiento de la población de 50 años o más: su salud, sus limitaciones en la vida diaria, su trabajo, sus ingresos, la ayuda que da a sus hijos y recibe de ellos, y la mortalidad. Es un estudio longitudinal, que entrevista a las mismas personas desde 2001. El INEGI la levanta con la Universidad de Texas y, desde 2012, cada tres años. Sus resultados representan al país y a dos tamaños de localidad: menos de 100,000 habitantes, y 100,000 o más. No representan a cada entidad federativa, y el INEGI no publica la de cada persona.
#'
#' Cada edición se publica en varias tablas, que se eligen con el argumento \code{tabla}. Las que no indican otra cosa están en todas las ediciones:
#' \describe{
#'   \item{\code{"personas"}}{Cuestionario sobre salud, servicios médicos, memoria, vida diaria y trabajo: una fila por persona entrevistada, que es una persona del estudio o su pareja.}
#'   \item{\code{"hogares"}}{Vivienda, ingresos, pensiones, bienes y ayuda entre padres e hijos: una fila por hogar.}
#'   \item{\code{"residentes"}}{Las demás personas del hogar, en los hogares de seguimiento (los que ya estaban en el estudio): una fila por persona.}
#'   \item{\code{"residentes_nueva_muestra"}}{Las demás personas del hogar, en los hogares nuevos. Ediciones que agregan muestra, como 2018 y 2024.}
#'   \item{\code{"hijos"}}{Hijas e hijos que no viven en el hogar, en los hogares de seguimiento: una fila por hija o hijo.}
#'   \item{\code{"hijos_nueva_muestra"}}{Hijas e hijos que no viven en el hogar, en los hogares nuevos. Las mismas ediciones.}
#'   \item{\code{"hijos_fallecidos"}}{Hijas e hijos que murieron, en los hogares nuevos. Las mismas ediciones.}
#'   \item{\code{"fallecidas"}}{Personas del estudio que murieron desde la ronda anterior, con lo que otra persona responde sobre su salud y sus bienes: una fila por persona.}
#'   \item{\code{"variables_creadas"}}{Las personas de \code{"personas"}, con variables que el proyecto calcula con sus respuestas, como las enfermedades diagnosticadas.}
#'   \item{\code{"maestro"}}{Qué pasó en cada ronda con las personas que han estado en el estudio desde 2001, con su edad y sus factores de expansión: una fila por persona.}
#' }
#'
#' En 2018 y 2021, el INEGI publica la tabla de personas fallecidas dividida en dos archivos, con las mismas personas. La función los une en una sola tabla y lo avisa con un mensaje. \code{bases_importinegi("enasem")} lista las ediciones y sus tablas sin descargar nada.
#'
#' La función toma la dirección del archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga el archivo nacional de la edición (de 7 a 11 MB) en una carpeta temporal y lee las tablas en formato CSV. Las tablas de una edición ocupan de 250 a 350 MB de memoria; solo \code{"personas"}, que tiene cerca de mil columnas, de 120 a 185 MB. Requiere conexión a internet.
#'
#' @section Cómo unir las tablas:
#' Casi todos los nombres de las variables terminan con la edición: \code{_18}, \code{_21} o \code{_24}. Esta ayuda usa los de 2024.
#'
#' La persona se identifica con \code{CUNICAH} y \code{NP}, y el hogar, con \code{CUNICAH} y \code{SUBHOG_24}, que están en todas las tablas. En las de residentes y de hijos, cada fila se identifica con la llave del hogar y un número de registro (\code{TRH3_24}, \code{NTRH3_24}, \code{B3_24}, \code{NB3_24} o \code{NB25_24}). El atributo \code{"llave"} del resultado indica las columnas que identifican cada fila.
#'
#' \code{CUNICAH} y \code{NP} no cambian de una edición a otra, y sirven también para seguir a la misma persona, como en los ejemplos. En 2021, el INEGI publicó \code{"variables_creadas"} y \code{"maestro"} sin los ceros a la izquierda de sus llaves; la función los repone, para que se unan con las demás tablas. En \code{"maestro"} de 2024, dos personas aparecen dos veces.
#'
#' @section Ponderadores:
#' El factor de expansión indica cuántas personas o cuántos hogares representa cada fila de la muestra:
#' \describe{
#'   \item{\code{"personas"}, \code{"fallecidas"} y \code{"variables_creadas"}}{\code{FACTORI_24}, el de la persona. También tienen el del hogar, que en \code{"fallecidas"} de 2024 vale 0.}
#'   \item{\code{"hogares"} y las tablas de residentes y de hijos}{\code{FACTORH_24}, el del hogar.}
#' }
#'
#' Los resultados que publica el INEGI son de las personas de 50 años o más y, en 2021, de 53 o más, porque esa edición no agregó muestra. Las tablas incluyen también a las parejas más jóvenes, que hay que quitar para obtener las mismas cifras. La edad es \code{EDAD_24} en \code{"variables_creadas"} y \code{AGE_24} en \code{"personas"}, donde 888 y 999 quieren decir que no se conoce.
#'
#' Las variables del diseño muestral, que sirven para calcular la precisión de las estimaciones, son el estrato (\code{EST_DIS_24}) y la unidad primaria de muestreo (\code{UPM_DIS_24}). En 2018 se llaman \code{EST_DIS} y \code{UPM_DIS} y están en todas las tablas, menos en \code{"maestro"}; desde 2021, en todas, menos en \code{"hogares"}.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas. Los factores de expansión son números y todas las demás columnas son texto, con sus ceros a la izquierda. Los datos que el INEGI deja en blanco se devuelven como \code{NA}. Los códigos no se sustituyen por sus descripciones, y los de "no sabe" y "no responde" se conservan. Las variables se describen en el descriptor de archivos del INEGI, cuya dirección está en el atributo \code{"descriptor"} del resultado.
#'
#' Las listas de los hogares de seguimiento parten de la ronda anterior: \code{"residentes"} incluye a quienes ya no viven en el hogar o murieron, e \code{"hijos"}, a quienes murieron o viven ahora en el hogar. La situación de cada persona está en \code{TRH5_24} y en \code{B7_24}.
#'
#' En las tablas de residentes y de hijos, las filas sin número de registro son de hogares que no tienen a nadie en esa lista. Hay que quitarlas para contar personas, sobre todo en \code{"hijos_fallecidos"} de 2024, donde son la mayoría: la función lo avisa.
#'
#' @section Cómo se levantó:
#' Cuando la persona no puede responder, otra responde en su lugar: \code{TIPENT_24} vale 1 o 2 en las entrevistas directas y 3 o 4 en las demás.
#'
#' El INEGI no publica las rondas de 2001, 2003, 2012 y 2015. Están en el sitio del proyecto, \url{https://enasem.org}, que pide una cuenta y tiene sus propios términos de uso.
#'
#' La función no descarga la Encuesta de Evaluación Cognitiva para la ENASEM 2021. Aunque entrevista a personas de la ENASEM y usa la misma llave, el INEGI la publica como otro programa: tiene sus propios cuestionarios, solo cubre a una submuestra de personas de 58 años o más y tiene su propio factor de expansión. Cada función del paquete descarga un solo proyecto. Sus archivos están en la página del INEGI: \url{https://www.inegi.org.mx/programas/ecenasem/2021/}.
#'
#' @param year Año del levantamiento de la encuesta en formato numérico. Es obligatorio. Los años disponibles, desde 2018, se consultan con \code{bases_importinegi("enasem")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param tabla Tabla o tablas que se devuelven. Por omisión, todas las de la edición. Las opciones son las tablas de Detalles.
#'
#' @examples
#'
#' # Consulta las ediciones y sus tablas, sin descargar nada
#' ediciones = bases_importinegi("enasem")
#'
#' \dontrun{
#' # Descarga todas las tablas de la ENASEM 2024, en una lista
#' tablas = enasem(year = 2024)
#'
#' # Descarga la tabla de las personas
#' personas = enasem(2024, tabla = "personas")
#'
#' # Descarga dos tablas y extrae una
#' tablas = enasem(2024, tabla = c("hogares", "variables_creadas"))
#' creadas24 = tablas$variables_creadas
#'
#' # Calcula el porcentaje de personas de 50 años o más con diabetes diagnosticada
#' mayores = subset(creadas24, as.numeric(EDAD_24) >= 50)
#' 100 * weighted.mean(mayores$DIABETES_24 == "1", mayores$FACTORI_24, na.rm = TRUE)
#'
#' # Une a cada persona sus datos de 2018 y de 2024
#' creadas18 = enasem(2018, tabla = "variables_creadas")
#' seguidas = merge(creadas18, creadas24, by = attr(creadas24, "llave"))
#'
#' # Consulta la dirección del descriptor de archivos
#' attr(personas, "descriptor")
#' }
#' @return Una lista con las tablas de la edición en formato data.frame, cada una con su nombre. Si en \code{tabla} se indica una sola tabla, un data.frame; si se indican varias, una lista con esas tablas, en el orden indicado. El resultado tiene los atributos \code{"fuente"}, \code{"descriptor"} y \code{"llave"}.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las ediciones disponibles y cuánto pesan. \code{\link{catalogo_inegi}} para la documentación de la encuesta en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("enasem")} explica la función con ejemplos.
#' @export
enasem <- function(year, tabla = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  enasem_obtener(year, tabla)
}

# Encuesta Nacional sobre Salud y Envejecimiento en Mexico ---------------------
#
# La hacen el INEGI y la Universidad de Texas. Es un estudio longitudinal: entrevista a
# las mismas personas en cada ronda, y su clave (CUNICAH y NP) no cambia. El INEGI publica
# un zip nacional por edicion, en CSV, desde 2018; las rondas de 2001 a 2015 solo estan en
# el sitio del proyecto.
#
#   2018  Once archivos. Las personas fallecidas, en dos.
#   2021  Ocho archivos. No se agrego muestra, asi que no hay tablas de la nueva. Las
#         personas fallecidas, en dos y en distinto orden. Las variables creadas y el
#         archivo maestro perdieron los ceros de la llave.
#   2024  Diez archivos. En los hijos fallecidos hay una fila tambien por cada hogar que no
#         tiene ninguno.
#
# Que ediciones y tablas hay, en que archivos vienen y su llave lo dice el registro
# (enasem_bases y enasem_tablas). Las lee el motor comun de las encuestas (R/encuestas.R).
#
# No tiene `estado`: ninguna edicion publica la entidad (regla E-7). La Encuesta de
# Evaluacion Cognitiva de 2021 es otro programa del INEGI (regla I-13). Decisiones del
# autor, 29-dic-2026.

# Lo que el error de year agrega cuando se pide una ronda que el INEGI no publica.
enasem_nota_year <- function(year) {
  if (year %in% c(2001, 2003, 2012, 2015)) {
    paste0(
      "El INEGI no publica los archivos de esa ronda: est\u00e1n en el sitio del proyecto, https://enasem.org, que pide ",
      "una cuenta. "
    )
  } else {
    ""
  }
}

# Lo que el error de tabla agrega cuando se pide en 2021 una de las tablas que solo hay
# en las ediciones con muestra nueva.
enasem_pista_tabla <- function(escrita, tabla, year) {
  if (year == 2021) {
    " En 2021 no se agreg\u00f3 muestra."
  }
}

# Una entidad en el lugar de la tabla: el error dice que la encuesta no la publica (regla
# A-10).
enasem_revisar_entidad <- function(tabla) {
  for (valor in if (is.character(tabla)) tabla[!is.na(tabla)]) {
    es_entidad <- is.null(encuesta_es_tabla(valor, "enasem")) &&
      !is.null(tryCatch(gobierno_entidades(valor), error = function(e) NULL))
    if (es_entidad) {
      detener(
        "`tabla = ", comillas(valor), "` es una entidad federativa, y no se puede elegir: el INEGI no publica la entidad ",
        "en la ENASEM."
      )
    }
  }
  invisible()
}

# Repone los ceros a la izquierda de la llave, que perdieron dos tablas de 2021: sin ellos
# no se unen con las demas (regla C-3). Los factores de expansion son numeros.
enasem_ajustar <- function(datos) {
  subhogares <- grep("^SUBHOG_[0-9]{2}$", names(datos), value = TRUE)
  anchos <- c(CUNICAH = 5L, NP = 3L, stats::setNames(rep(2L, length(subhogares)), subhogares))
  for (columna in intersect(names(anchos), names(datos))) {
    valores <- datos[[columna]]
    faltan <- anchos[[columna]] - nchar(valores)
    cortos <- which(faltan > 0 & grepl("^[0-9]+$", valores))
    if (length(cortos) > 0) {
      valores[cortos] <- paste0(strrep("0", faltan[cortos]), valores[cortos])
      datos[[columna]] <- valores
    }
  }
  encuesta_factores(datos, grep("^FACTOR", names(datos), value = TRUE))
}

# En los hijos fallecidos de 2024 hay una fila tambien por cada hogar que no tiene ninguno.
# Se conservan, y un mensaje dice cuantas son de un hijo (regla A-9). Se cuentan en los
# datos que se devuelven: si el INEGI corrige el archivo, el mensaje deja de salir.
enasem_avisar_hijos <- function(resultado, pedidas, year) {
  if (!"hijos_fallecidos" %in% pedidas) {
    return(invisible())
  }
  hijos <- if (is.data.frame(resultado)) resultado else resultado$hijos_fallecidos
  registro <- grep("^NB25_", names(hijos), value = TRUE)
  if (length(registro) == 1 && anyNA(hijos[[registro]])) {
    cifra <- function(numero) format(numero, big.mark = ",", decimal.mark = ".")
    message(
      "En la tabla \"hijos_fallecidos\" de la ENASEM de ", year, ", solo ", cifra(sum(!is.na(hijos[[registro]]))), " de las ",
      cifra(nrow(hijos)), " filas son de una hija o un hijo que muri\u00f3. Para contarlos, conserva las que tienen n\u00famero ",
      "de registro (`", registro, "`): ver ?enasem."
    )
  }
  invisible()
}

enasem_obtener <- function(year, tabla) {
  enasem_revisar_entidad(tabla)
  encuesta_obtener(
    "enasem", year, NULL, tabla, ajustar = enasem_ajustar, tema = "personas fallecidas", pista = enasem_pista_tabla,
    nota = enasem_nota_year, avisar = enasem_avisar_hijos
  )
}
