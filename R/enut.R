#' Encuesta Nacional sobre Uso del Tiempo (ENUT)
#'
#' Descarga los microdatos de una edición de la Encuesta Nacional sobre Uso del Tiempo (ENUT), desde 2002, y devuelve sus tablas como data.frame.
#'
#' La ENUT mide el tiempo que las personas de 12 años o más dedican en una semana al trabajo para el mercado, al trabajo no remunerado de los hogares y a sus demás actividades. El INEGI la levanta cada cinco años desde 2009; la edición de 2002 fue un módulo de la Encuesta Nacional de Ingresos y Gastos de los Hogares (ver \code{\link{enigh_tradicional}}). Todas las ediciones son representativas del país y, desde 2019, de cada entidad federativa.
#'
#' Cada edición se publica en varias tablas, que se eligen con el argumento \code{tabla}. Las que no indican edición están en todas:
#' \describe{
#'   \item{\code{"vivienda"}}{Características de las viviendas. Desde 2009.}
#'   \item{\code{"hogar"}}{Características de los hogares y, en 2002, de sus viviendas.}
#'   \item{\code{"sdem"}}{Características sociodemográficas: una fila por residente, de cualquier edad.}
#'   \item{\code{"modulo"}}{Cuestionario de uso del tiempo: una fila por persona de 12 años o más que respondió (en 2002, una por residente). En 2009 y 2014, el INEGI lo divide en varios archivos: la función los une y lo avisa.}
#'   \item{\code{"cuidados"}}{Tiempo de cuidado: una fila por persona que cuida y persona cuidada. Edición de 2009.}
#'   \item{\code{"noresidentes"}}{Personas que no residen en el hogar y ayudaron en él. Ediciones de 2002, 2009 y 2014.}
#'   \item{\code{"var_crea"}}{Tiempos que el INEGI calcula para cada persona de 12 años o más, como el trabajo total. Desde 2024.}
#' }
#'
#' En 2014 y 2019, el INEGI publica además una base de población indígena, que se elige con el argumento \code{base} (ver la sección Cómo se levantó). \code{bases_importinegi("enut")} lista las ediciones, sus bases y sus tablas sin descargar nada.
#'
#' La función toma la dirección del archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga el archivo nacional de la edición (de 2.5 a 17 MB) en una carpeta temporal y lee las tablas en formato DBF, hasta 2014, o CSV, desde 2019. La tabla \code{"modulo"} de 2024 ocupa unos 400 MB de memoria, y R usa cerca de 1 GB al leerla. Requiere conexión a internet.
#'
#' @section Entidades federativas:
#' En las ediciones en que el INEGI publica la entidad de cada observación, \code{estado} conserva las filas de las entidades indicadas. La entidad es la variable \code{CVE_ENT} desde 2024 y en la base general de 2019 (en las tablas de 2019 que no la traen, la de su vivienda); en 2009 y 2002, los dos primeros dígitos de \code{CONTROL} y de \code{FOLIO}, según la documentación del INEGI.
#'
#' En las dos bases de 2014 y en la base indígena de 2019, el INEGI no publica la entidad: la función devuelve la base completa y lo avisa.
#'
#' @section Cómo unir las tablas:
#' Las tablas de una edición se unen con las columnas que identifican a la vivienda, al hogar y a la persona:
#' \describe{
#'   \item{2002}{\code{FOLIO} identifica al hogar y, junto con \code{NR}, a la persona.}
#'   \item{2009 y 2014}{\code{CONTROL} y \code{VIV_SEL} identifican a la vivienda; con \code{HOGAR}, al hogar, y con \code{N_REN}, a la persona.}
#'   \item{2019}{\code{UPM} y \code{VIV_SEL} identifican a la vivienda; con \code{HOGAR}, al hogar, y con \code{N_REN}, a la persona.}
#'   \item{Desde 2024}{\code{LLAVEVIV} identifica a la vivienda y \code{LLAVEHOG}, al hogar. La persona es \code{LLAVESDE} en \code{"sdem"} y \code{LLAVEMOD}, con los mismos valores, en \code{"modulo"} y \code{"var_crea"}.}
#' }
#'
#' En \code{"cuidados"}, cada fila se identifica además con \code{N_REF}, la persona cuidada. En \code{"noresidentes"}, el número de renglón es \code{PERSONA} (2002) o \code{N_REN_NR} (2009 y 2014). El atributo \code{"llave"} del resultado indica las columnas que identifican cada fila.
#'
#' @section Ponderadores:
#' El factor de expansión indica cuántas viviendas, hogares o personas representa cada fila de la muestra, y las estimaciones deben usarlo:
#' \describe{
#'   \item{2002}{\code{FACTOR}, en todas las tablas.}
#'   \item{2009 y 2014}{\code{FAC_VIV} en \code{"vivienda"}, \code{"hogar"} y \code{"sdem"}; \code{FAC_PER} en \code{"sdem"}, \code{"modulo"} y \code{"cuidados"} y, solo en 2009, en \code{"noresidentes"}.}
#'   \item{Desde 2019}{\code{FAC_VIV} en \code{"vivienda"}; \code{FAC_HOG} en \code{"hogar"} y \code{"sdem"}; \code{FAC_PER} en \code{"modulo"} y \code{"var_crea"} y, solo en 2019, en \code{"sdem"}.}
#' }
#'
#' En 2014 y 2019, \code{FAC_PER} de \code{"sdem"} solo tiene valor en las personas que están en \code{"modulo"}.
#'
#' Las variables del diseño muestral, que sirven para calcular la precisión de las estimaciones, están en las mismas tablas que los factores: el estrato (\code{EST_DIS}; \code{EDIS} en la base general de 2014) y la unidad primaria de muestreo (\code{UPM_DIS}). La edición de 2002 no las tiene.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas. Las columnas conservan el tipo que declara el INEGI: los factores de expansión son números y casi todas las demás son texto, con sus ceros a la izquierda.
#'
#' Desde 2009, el tiempo de cada actividad ocupa cuatro columnas: horas y minutos de lunes a viernes, y horas y minutos de sábado y domingo. Para calcular con ellas hay que convertirlas en números con \code{as.numeric()}. En 2002, cada actividad es una sola columna numérica, con las horas a la semana.
#'
#' Los datos que el INEGI deja en blanco se devuelven como \code{NA}. Los códigos no se sustituyen por sus descripciones, y los de "no sabe" y "no especificado" se conservan. Las variables se describen en el descriptor de archivos del INEGI, cuya dirección está en el atributo \code{"descriptor"} del resultado.
#'
#' @section Cómo se levantó:
#' La base indígena de 2014 y 2019 reúne las viviendas con hablantes de lengua indígena de la muestra nacional y de una muestra adicional, con sus propios factores de expansión. Su tabla \code{"modulo"} solo incluye a los hablantes. Repite viviendas de la base general: no se debe unir ni apilar con ella. En 2024, la muestra adicional forma parte de la base general.
#'
#' El 28 de agosto de 2025, el INEGI reemplazó las bases generales de 2014 y 2019 para actualizar sus factores de expansión: las cifras publicadas antes de esa fecha no se reproducen con los archivos actuales. El atributo \code{"nota"} contiene la explicación del INEGI.
#'
#' Según el INEGI, las ediciones de 2009, 2014 y 2019 son las más comparables entre sí, y la de 2024 mantiene la metodología de las dos anteriores.
#'
#' @param year Año del levantamiento de la encuesta en formato numérico. Es obligatorio. Los años disponibles, desde 2002, se consultan con \code{bases_importinegi("enut")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param base Base de datos que se descarga: \code{"general"} (por omisión) o \code{"indigena"} (población indígena, solo de 2014 y 2019).
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. La función descarga el archivo nacional y conserva las filas de las entidades indicadas, salvo donde el INEGI no publica la entidad (ver la sección Entidades federativas). Por omisión, todo el país.
#' @param tabla Tabla o tablas que se devuelven. Por omisión, todas las de la edición. Las opciones son las tablas de Detalles.
#'
#' @examples
#'
#' # Consulta las ediciones, sus bases y sus tablas, sin descargar nada
#' ediciones = bases_importinegi("enut")
#'
#' \dontrun{
#' # Descarga todas las tablas de la ENUT 2024, en una lista
#' tablas = enut(year = 2024)
#'
#' # Descarga la tabla de uso del tiempo de la ENUT 2019
#' modulo = enut(2019, tabla = "modulo")
#'
#' # Descarga dos tablas de la ENUT 2019 y extrae una
#' tablas = enut(2019, tabla = c("sdem", "modulo"))
#' sdem = tablas$sdem
#'
#' # Descarga las tablas de Jalisco de la ENUT 2024
#' jalisco = enut(2024, estado = "Jalisco")
#'
#' # Descarga la base de población indígena de 2019
#' indigena = enut(2019, base = "indigena")
#'
#' # Calcula las horas que cada persona durmió de lunes a viernes
#' horas = as.numeric(modulo$P6_1_1_1) + as.numeric(modulo$P6_1_1_2) / 60
#'
#' # Consulta la dirección del descriptor de archivos
#' attr(modulo, "descriptor")
#' }
#' @return Una lista con las tablas de la edición en formato data.frame, cada una con su nombre. Si en \code{tabla} se indica una sola tabla, un data.frame; si se indican varias, una lista con esas tablas, en el orden indicado. El resultado tiene los atributos \code{"fuente"}, \code{"descriptor"} y \code{"llave"} y, cuando el archivo incluye una nota del INEGI, \code{"nota"}.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las ediciones disponibles y cuánto pesan. \code{\link{catalogo_inegi}} para la documentación de la encuesta en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("enut")} explica la función con ejemplos.
#' @export

enut <- function(year, base = "general", estado = NULL, tabla = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  enut_obtener(year, base, estado, tabla)
}

# Encuesta Nacional sobre Uso del Tiempo ---------------------------------------
#
# El INEGI publica un zip nacional por edicion. Los 38 archivos de datos de las
# cinco primeras ediciones se leyeron completos desde un navegador el 22 de
# noviembre de 2026 y otra vez el 24 de diciembre: la llave de cada tabla
# identifica cada fila en todos, y no tienen mas valores que numeros y blancos.
# Cada zip tiene otra forma:
#
#   2002  DBF. Un zip por tabla dentro del zip.
#   2009  DBF. El modulo viene dividido en dos archivos.
#   2014  DBF. Un zip por base dentro del zip, con los mismos nombres de archivo
#         en los dos. El modulo viene dividido en tres archivos.
#   2019  CSV. Una carpeta por base, con los mismos nombres de archivo.
#   2024  CSV.
#
# Que ediciones, bases y tablas hay, y en que archivos vienen, lo dice el registro
# (enut_bases y enut_tablas). Las lee el motor comun de las encuestas, que explica
# sus columnas (R/encuestas.R). El INEGI publica en la misma pagina otros zip (el
# diagrama de 2019 y el de 2024).
#
# `estado` solo elige filas donde el INEGI publica la entidad, en una variable o en
# su documentacion (decision del autor, 20 de diciembre de 2026): la de 2009 esta en
# el descriptor de archivos y la de 2002, en el documento de clasificacion que viene
# en el zip. En 2014 no la dan ni el descriptor ni los manuales de la encuesta.

# Edicion y base pedidas: una fila de encuesta_ediciones(), como lista.
enut_elegir <- function(year, base = "general") {
  ediciones <- encuesta_ediciones("enut")
  if (nrow(ediciones) == 0) {
    detener("El registro de bases de datos no tiene los archivos de la ENUT.")
  }
  year <- validar_year(year, ediciones$year, "enut")
  base <- enut_validar_base(base, year)
  as.list(ediciones[ediciones$year == year & ediciones$base == base, , drop = FALSE])
}

# Validacion de los argumentos -------------------------------------------------

# Nombre de una base para los mensajes.
enut_nombre_base <- function(base) {
  nombres <- c(general = "la base general", indigena = "la base de poblaci\u00f3n ind\u00edgena")
  # Una base que el registro agregue despues no tiene nombre propio aqui
  if (base %in% names(nombres)) nombres[[base]] else paste("la base", comillas(base))
}

# `base` es el segundo argumento: una tabla o una entidad escritas sin el nombre
# de su argumento caen en el, y el error dice como escribirlas (regla A-10).
enut_validar_base <- function(base, year) {
  ediciones <- encuesta_ediciones("enut")
  propias <- ediciones$base[ediciones$year == year]
  disponibles <- paste0(
    "Bases de enut(", year, "): ", enumerar(propias), ". Consulta todas con bases_importinegi(\"enut\")."
  )
  if (!is.character(base) || length(base) != 1 || is.na(base)) {
    detener("`base` debe ser el nombre de una base de datos (un solo valor). ", disponibles)
  }
  elegida <- ediciones$base[match(encuesta_compacto(base), encuesta_compacto(ediciones$base))]
  if (elegida %in% propias) {
    return(elegida)
  }
  registro_exigir_version("enut", year, encuesta_compacto(base))
  if (!is.na(elegida)) {
    detener(
      "La base ", comillas(elegida), " no existe en la edici\u00f3n ", year, ": el INEGI la publica en ",
      enumerar_y(ediciones$year[ediciones$base == elegida]), ".",
      if (year == 2024 && elegida == "indigena") {
        " En 2024, la muestra de poblaci\u00f3n ind\u00edgena forma parte de la base \"general\"."
      }
    )
  }
  inicio <- paste0("`base = ", comillas(base), "` no es una base de datos. ")
  tabla <- encuesta_es_tabla(base, "enut")
  if (!is.null(tabla)) {
    detener(inicio, comillas(tabla), " es una tabla: enut(", year, ", tabla = ", comillas(tabla), ").")
  }
  entidad <- if (grepl("[[:alpha:]]", base)) tryCatch(estado_clave(base), error = function(e) NULL)
  if (!is.null(entidad)) {
    detener(
      inicio, comillas(base), if (entidad == "00") " es un valor de `estado`" else " es una entidad",
      ": enut(", year, ", estado = ", comillas(base), ")."
    )
  }
  detener(inicio, disponibles)
}

# Tablas pedidas, con su nombre del paquete. Sin `tabla`, todas las de la
# edicion y la base.
enut_validar_tabla <- function(tabla, year, base) {
  tablas <- encuesta_tablas("enut")
  propias <- tablas$tabla[tablas$year == year & tablas$base == base]
  if (is.null(tabla)) {
    return(propias)
  }
  disponibles <- paste0(" Tablas de enut(", year, "): ", enumerar(propias), ".")
  if (!is.character(tabla) || length(tabla) == 0 || anyNA(tabla)) {
    detener("`tabla` debe ser el nombre de una o varias tablas.", disponibles)
  }
  nombres <- unique(tablas$tabla)
  pedidas <- nombres[match(encuesta_compacto(tabla), encuesta_compacto(nombres))]
  ajenas <- which(!pedidas %in% propias)
  if (length(ajenas) > 0) {
    detalle <- vapply(ajenas, function(i) {
      escrita <- paste0("`tabla = ", comillas(tabla[i]), "`")
      buscada <- encuesta_compacto(tabla[i])
      del_inegi <- encuesta_es_tabla(tabla[i], "enut")
      if (!is.na(pedidas[i])) {
        years <- unique(tablas$year[tablas$tabla == pedidas[i]])
        paste0(
          "La tabla ", comillas(pedidas[i]), " no existe en la edici\u00f3n ", year, ": existe en ", enumerar_y(years), "."
        )
      } else if (!is.null(del_inegi)) {
        paste0(
          escrita, " es el nombre que el INEGI da al archivo de esa tabla. En el paquete, esa tabla se llama ",
          comillas(del_inegi), "."
        )
      } else if (buscada %in% tablas$base) {
        paste0(escrita, " no es una tabla. Es una base de datos: escr\u00edbela con `base = ", comillas(buscada), "`.")
      } else {
        paste0(escrita, " no es una tabla de la ENUT.")
      }
    }, character(1))
    detener(paste(unique(detalle), collapse = " "), disponibles)
  }
  unique(pedidas)
}

# Los factores de expansion son numeros en todas las ediciones. En los CSV son
# las unicas columnas que el descriptor del INEGI declara como numero. En la base
# general de 2014 el DBF los guarda como texto ("0470"), aunque el descriptor los
# declara como numero (decision del autor, 19 de diciembre de 2026).
enut_factores <- function(datos) {
  for (factor in intersect(c("FACTOR", "FAC_VIV", "FAC_HOG", "FAC_PER"), names(datos))) {
    datos[factor] <- convertir_numericas(datos[factor], ceros = TRUE)
  }
  datos
}

# Flujo de la funcion ----------------------------------------------------------

enut_obtener <- function(year, base, estado, tabla) {
  edicion <- enut_elegir(year, base)
  entidades <- encuesta_entidades(estado, "enut")
  pedidas <- enut_validar_tabla(tabla, edicion$year, edicion$base)
  de_la_base <- paste(enut_nombre_base(edicion$base), "de la ENUT")
  entidades <- encuesta_elegir_entidades(entidades, "enut", edicion, de_la_base)
  if (edicion$base == "indigena") {
    message(
      "La base de poblaci\u00f3n ind\u00edgena de ", edicion$year, " tiene sus propios factores de expansi\u00f3n y ",
      "repite viviendas de la base general: no se debe apilar ni unir con ella."
    )
  }
  encuesta_leer("enut", edicion, pedidas, entidades, ajustar = enut_factores, tema = "uso del tiempo")
}
