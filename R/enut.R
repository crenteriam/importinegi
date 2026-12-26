#' Encuesta Nacional sobre Uso del Tiempo (ENUT)
#'
#' Descarga los microdatos de una edición de la Encuesta Nacional sobre Uso del Tiempo (ENUT), desde 2002, y devuelve sus tablas como data.frame.
#'
#' La ENUT mide el tiempo que las personas de 12 años o más dedican en una semana al trabajo para el mercado, al trabajo no remunerado de los hogares y a sus demás actividades. El INEGI la levanta cada cinco años desde 2009; la edición de 2002 fue un módulo de la Encuesta Nacional de Ingresos y Gastos de los Hogares (ver \code{\link{enigh_tradicional}}). Todas las ediciones son representativas del país y, desde 2019, también de cada entidad federativa.
#'
#' Cada edición se publica en varias tablas, que se eligen con el argumento \code{tabla}. Las que no indican edición están en todas:
#' \describe{
#'   \item{\code{"vivienda"}}{Características de las viviendas. Desde 2009.}
#'   \item{\code{"hogar"}}{Características de los hogares y, en 2002, de sus viviendas.}
#'   \item{\code{"sdem"}}{Características sociodemográficas: una fila por residente, de cualquier edad.}
#'   \item{\code{"modulo"}}{Cuestionario de uso del tiempo: una fila por persona de 12 años o más que respondió (en 2002, una por residente). En 2009 y 2014, la función une los archivos en que el INEGI lo divide.}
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
# Que ediciones, bases y tablas hay, y en que archivos vienen, lo dice el
# registro (reglas D-1 y D-11), en dos tablas que se editan en data-raw:
#
#   enut_bases    Una fila por edicion y base.
#     titulo      Nombre de la base en bases_importinegi().
#     archivo     Expresion regular que reconoce, por su nombre, el zip de la
#                 edicion en que viene la base: el INEGI publica en la misma
#                 pagina otros zip (el diagrama de 2019 y el de 2024).
#     formato     "dbf" o "csv": el de los archivos de datos.
#   enut_tablas   Una fila por tabla de cada base, en el orden en que las
#                 devuelve enut().
#     archivos    Archivos de la tabla, sin la extension y separados con
#                 espacios. Son varios en el modulo de 2009 y en el de 2014
#                 (ver enut_unir()).
#     lugar       Zip interno o carpeta donde estan. Vacio, en la raiz del zip.
#     llave       Columnas que identifican cada fila, separadas con espacios.
#     entidad     De donde sale la entidad federativa de cada fila: la columna
#                 que empieza con su clave o "vivienda", si es la de su vivienda.
#                 Vacia si el INEGI no la publica, ni en una variable ni en su
#                 documentacion: ahi `estado` no elige filas (decision del autor,
#                 20 de diciembre de 2026). La de 2009 esta en el descriptor de
#                 archivos y la de 2002, en el documento de clasificacion que
#                 viene en el zip. En 2014 no la dan ni el descriptor ni los
#                 manuales de la encuesta.
#
# Los nombres de los archivos mezclan mayusculas y minusculas (TVivienda.DBF,
# THOGAR.dbf, tsdem.csv): en las dos tablas van en minusculas y asi se comparan.

# Ediciones del registro -------------------------------------------------------

# Tablas de cada edicion y base que lee esta version. La entidad que el INEGI no
# publica es NA.
enut_tablas <- function() {
  tablas <- registro_tabla("enut_tablas")
  tablas$entidad[tablas$entidad == ""] <- NA_character_
  tablas <- tablas[registro_se_lee("enut", tablas$year, tablas$base), , drop = FALSE]
  rownames(tablas) <- NULL
  tablas
}

# Partes de un texto de enut_tablas() separadas con espacios.
enut_partes <- function(texto) {
  strsplit(texto, " ", fixed = TRUE)[[1]]
}

# Bases que se pueden descargar, una fila por edicion y base, con la direccion y
# el tamano del zip en que viene cada una y la direccion del descriptor de
# archivos de la edicion. Solo incluye las que tienen sus tablas y su zip en el
# registro.
enut_ediciones <- function() {
  bases <- registro_tabla("enut_bases")
  tablas <- enut_tablas()
  bases <- bases[paste(bases$year, bases$base) %in% paste(tablas$year, tablas$base), , drop = FALSE]
  registro <- registro_inegi()
  registro <- registro[registro$proyecto == "enut", , drop = FALSE]
  direccion <- registro_url(registro)
  posicion <- vapply(seq_len(nrow(bases)), function(i) {
    propios <- which(registro$edicion == bases$year[i] & grepl(bases$archivo[i], tolower(basename(direccion))))
    if (length(propios) == 1) propios else NA_integer_
  }, integer(1))
  es_descriptor <- grepl("descriptor de archivos", normalizar_texto(registro$titulo), fixed = TRUE)
  ediciones <- data.frame(
    bases[c("year", "base", "titulo", "formato")],
    url = direccion[posicion],
    tamano = registro$tamano[posicion],
    bytes = registro$bytes[posicion],
    descriptor = direccion[es_descriptor][match(bases$year, registro$edicion[es_descriptor])],
    stringsAsFactors = FALSE
  )
  ediciones <- ediciones[!is.na(posicion), , drop = FALSE]
  rownames(ediciones) <- NULL
  ediciones
}

# Edicion y base pedidas: una fila de enut_ediciones(), como lista.
enut_elegir <- function(year, base = "general") {
  ediciones <- enut_ediciones()
  if (nrow(ediciones) == 0) {
    detener("El registro de bases de datos no tiene los archivos de la ENUT.")
  }
  year <- validar_year(year, ediciones$year, "enut")
  base <- enut_validar_base(base, year)
  as.list(ediciones[ediciones$year == year & ediciones$base == base, , drop = FALSE])
}

# Filas de la ENUT en bases_importinegi(): una por edicion y base. `tamano_mb`
# es el del zip de la edicion, que en 2014 y 2019 contiene las dos bases.
enut_bases <- function() {
  ediciones <- enut_ediciones()
  tablas <- enut_tablas()
  data.frame(
    proyecto = rep("enut", nrow(ediciones)),
    year = ediciones$year,
    modulo = rep(NA_character_, nrow(ediciones)),
    base = ediciones$base,
    descripcion = ediciones$titulo,
    tablas = vapply(seq_len(nrow(ediciones)), function(i) {
      paste(tablas$tabla[tablas$year == ediciones$year[i] & tablas$base == ediciones$base[i]], collapse = ", ")
    }, character(1)),
    cobertura = rep("nacional", nrow(ediciones)),
    formato = ediciones$formato,
    tamano_mb = round(round(ediciones$bytes) / 1024^2, 1),
    stringsAsFactors = FALSE
  )
}

# Validacion de los argumentos -------------------------------------------------

# Tabla del paquete que nombra un texto, o NULL si no nombra ninguna. Reconoce
# el nombre del paquete ("sdem") y el del archivo del INEGI ("TSDEM", o
# "poblacion" en 2002). La funcion solo acepta el primero (regla I-6): el segundo
# sirve para que los errores digan como se llama la tabla en el paquete.
enut_es_tabla <- function(texto) {
  if (!is.character(texto) || length(texto) != 1 || is.na(texto)) {
    return(NULL)
  }
  tablas <- enut_tablas()
  archivos <- lapply(tablas$archivos, enut_partes)
  nombres <- c(tablas$tabla, unlist(archivos))
  posicion <- match(enut_compacto(texto), enut_compacto(nombres))
  if (is.na(posicion)) NULL else c(tablas$tabla, rep(tablas$tabla, lengths(archivos)))[posicion]
}

# Los nombres se comparan sin mayusculas, acentos, espacios ni guiones: "VAR
# CREA" y "var_crea" son la misma tabla.
enut_compacto <- function(texto) {
  gsub(" ", "", normalizar_texto(texto), fixed = TRUE)
}

# Nombre de una base para los mensajes.
enut_nombre_base <- function(base) {
  nombres <- c(general = "la base general", indigena = "la base de poblaci\u00f3n ind\u00edgena")
  # Una base que el registro agregue despues no tiene nombre propio aqui
  if (base %in% names(nombres)) nombres[[base]] else paste("la base", comillas(base))
}

# `base` es el segundo argumento: una tabla o una entidad escritas sin el nombre
# de su argumento caen en el, y el error dice como escribirlas (regla A-10).
enut_validar_base <- function(base, year) {
  ediciones <- enut_ediciones()
  propias <- ediciones$base[ediciones$year == year]
  disponibles <- paste0(
    "Bases de enut(", year, "): ", enumerar(propias), ". Consulta todas con bases_importinegi(\"enut\")."
  )
  if (!is.character(base) || length(base) != 1 || is.na(base)) {
    detener("`base` debe ser el nombre de una base de datos (un solo valor). ", disponibles)
  }
  elegida <- ediciones$base[match(enut_compacto(base), enut_compacto(ediciones$base))]
  if (elegida %in% propias) {
    return(elegida)
  }
  registro_exigir_version("enut", year, enut_compacto(base))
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
  tabla <- enut_es_tabla(base)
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

# Claves de las entidades de `estado`, o NULL si es todo el pais. Si el valor es
# una tabla, el error lo dice (regla A-10).
enut_entidades <- function(estado) {
  tryCatch(gobierno_entidades(estado), error = function(e) {
    for (valor in as.list(estado)) {
      tabla <- enut_es_tabla(valor)
      if (!is.null(tabla)) {
        detener(
          "`estado = ", comillas(valor), "` no es una entidad. ", comillas(tabla), " es una tabla: ",
          "escr\u00edbela con `tabla = ", comillas(tabla), "`."
        )
      }
    }
    stop(e)
  })
}

# Tablas pedidas, con su nombre del paquete. Sin `tabla`, todas las de la
# edicion y la base.
enut_validar_tabla <- function(tabla, year, base) {
  tablas <- enut_tablas()
  propias <- tablas$tabla[tablas$year == year & tablas$base == base]
  if (is.null(tabla)) {
    return(propias)
  }
  disponibles <- paste0(" Tablas de enut(", year, "): ", enumerar(propias), ".")
  if (!is.character(tabla) || length(tabla) == 0 || anyNA(tabla)) {
    detener("`tabla` debe ser el nombre de una o varias tablas.", disponibles)
  }
  nombres <- unique(tablas$tabla)
  pedidas <- nombres[match(enut_compacto(tabla), enut_compacto(nombres))]
  ajenas <- which(!pedidas %in% propias)
  if (length(ajenas) > 0) {
    detalle <- vapply(ajenas, function(i) {
      escrita <- paste0("`tabla = ", comillas(tabla[i]), "`")
      buscada <- enut_compacto(tabla[i])
      del_inegi <- enut_es_tabla(tabla[i])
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

# Contenido del zip ------------------------------------------------------------

# Nombre con que el zip guarda uno de sus archivos, que se busca en minusculas.
# Con `carpeta`, solo en la carpeta de ese nombre.
enut_buscar <- function(zip, archivo, carpeta = "") {
  contenido <- enut_contenido(zip, carpeta)
  hallado <- contenido$original[basename(contenido$ruta) == archivo]
  if (length(hallado) != 1) {
    detener(
      "El archivo ", nombre_inegi(zip), " no contiene ", comillas(archivo),
      if (nzchar(carpeta)) paste0(" en la carpeta ", comillas(carpeta)), ". Contiene: ",
      if (nrow(contenido) > 0) enumerar(basename(contenido$original), maximo = 15) else "nada",
      ". Es posible que el INEGI haya cambiado el archivo; puedes reportarlo en ",
      "https://github.com/crenteriam/importinegi/issues"
    )
  }
  hallado
}

# Archivos de un zip, o de una de sus carpetas: el nombre con que los guarda y su
# ruta en minusculas.
enut_contenido <- function(zip, carpeta = "") {
  lista <- tryCatch(utils::unzip(zip, list = TRUE), error = function(e) NULL)
  if (is.null(lista) || nrow(lista) == 0) {
    detener("No se pudo leer el contenido de ", nombre_inegi(zip), ".")
  }
  ruta <- tolower(gobierno_ruta(lista$Name))
  propio <- !endsWith(ruta, "/") & (!nzchar(carpeta) | basename(dirname(ruta)) == carpeta)
  data.frame(original = lista$Name[propio], ruta = ruta[propio], stringsAsFactors = FALSE)
}

# Lectura de las tablas --------------------------------------------------------

# Lee una tabla, que es una fila de enut_tablas() con la columna `zip`: el zip
# donde estan sus archivos. Los tipos de las columnas son los que declara el
# INEGI (regla C-5). En los DBF, los del archivo: casi todo es texto, tambien las
# horas y los minutos. Los CSV no declaran tipos; el descriptor dice que todo es
# texto, salvo los factores (enut_factores()). Las celdas en blanco y el texto
# "NULL" se leen como NA.
enut_leer_tabla <- function(fila, formato) {
  carpeta <- if (endsWith(fila$lugar, ".zip")) "" else fila$lugar
  partes <- lapply(paste0(enut_partes(fila$archivos), ".", formato), function(archivo) {
    enut_leer_archivo(fila$zip, enut_buscar(fila$zip, archivo, carpeta))
  })
  enut_factores(if (length(partes) > 1) enut_unir(partes, enut_partes(fila$llave)) else partes[[1]])
}

# Lee un archivo del zip; solo descomprime ese archivo.
enut_leer_archivo <- function(zip, ruta) {
  carpeta <- inegi_descomprimir(zip, anidados = FALSE, archivos = ruta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  datos <- leer_tabla(buscar_archivos(carpeta)[1])
  names(datos) <- toupper(names(datos))
  # Lo agrega foreign::read.dbf() y se pierde al elegir filas: se quita para que
  # las tablas tengan la misma forma con y sin `estado`
  attr(datos, "data_types") <- NULL
  datos
}

# Une los archivos en que el INEGI divide el modulo de 2009 y el de 2014. Tienen
# las mismas personas, pero en la base general de 2014 vienen en distinto orden:
# se unen por la llave. Las columnas que se repiten (la llave, las geograficas,
# las del diseño muestral y el factor) tienen los mismos valores en todos y
# quedan una sola vez.
enut_unir <- function(partes, llave) {
  unida <- partes[[1]]
  personas <- enoe_clave(unida, enut_exigir(unida, llave))
  for (parte in partes[-1]) {
    fila <- match(personas, enoe_clave(parte, enut_exigir(parte, llave)))
    if (length(personas) != nrow(parte) || anyNA(fila) || anyDuplicated(fila) > 0) {
      detener(
        "Los archivos en que el INEGI divide la tabla \"modulo\" no tienen las mismas personas, as\u00ed que no se ",
        "pueden unir. Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
      )
    }
    repetidas <- intersect(names(unida), names(parte))
    iguales <- vapply(repetidas, function(columna) identical(unida[[columna]], parte[[columna]][fila]), logical(1))
    if (!all(iguales)) {
      warning(
        "Tabla \"modulo\": los valores de ", enumerar(repetidas[!iguales]), " no son los mismos en todos los ",
        "archivos en que el INEGI la divide. Se conservan los del primero.",
        call. = FALSE
      )
    }
    nuevas <- setdiff(names(parte), names(unida))
    unida[nuevas] <- lapply(parte[nuevas], function(valores) valores[fila])
  }
  unida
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

# Devuelve `columnas` despues de comprobar que la tabla las tiene.
enut_exigir <- function(datos, columnas) {
  faltan <- setdiff(columnas, names(datos))
  if (length(faltan) > 0) {
    detener(
      "Una tabla de la ENUT no tiene ", if (length(faltan) == 1) "la columna " else "las columnas ", enumerar(faltan),
      ", que hacen falta para elegir o unir sus filas. Columnas: ", enumerar(names(datos), maximo = 12), ". Puedes ",
      "reportarlo en https://github.com/crenteriam/importinegi/issues"
    )
  }
  columnas
}

# Conserva las filas de las entidades pedidas (claves de dos digitos). `origen`
# es la columna `entidad` de enut_tablas(). Donde es "vivienda", las filas toman
# la entidad de su vivienda: `viviendas` es una lista con esa tabla (`datos`), su
# llave y la columna de su entidad.
enut_filtrar <- function(datos, entidades, origen, viviendas = NULL) {
  if (origen == "vivienda") {
    llave <- enut_exigir(datos, viviendas$llave)
    enut_exigir(viviendas$datos, c(llave, viviendas$entidad))
    fila <- match(enoe_clave(datos, llave), enoe_clave(viviendas$datos, llave))
    clave <- viviendas$datos[[viviendas$entidad]][fila]
  } else {
    clave <- datos[[enut_exigir(datos, origen)]]
  }
  datos <- datos[substr(clave, 1, 2) %in% entidades, , drop = FALSE]
  rownames(datos) <- NULL
  datos
}

# Flujo de la funcion ----------------------------------------------------------

enut_obtener <- function(year, base, estado, tabla) {
  edicion <- enut_elegir(year, base)
  year <- edicion$year
  base <- edicion$base
  entidades <- enut_entidades(estado)
  pedidas <- enut_validar_tabla(tabla, year, base)
  tablas <- enut_tablas()
  tablas <- tablas[tablas$year == year & tablas$base == base, , drop = FALSE]
  if (!is.null(entidades)) {
    if (anyNA(tablas$entidad)) {
      message(
        "El INEGI no publica la entidad federativa en ", enut_nombre_base(base), " de la ENUT de ", year,
        ": se devuelve completa, con todo el pa\u00eds. `estado` no puede elegir sus filas."
      )
      entidades <- NULL
    } else {
      avisar_archivo_nacional(paste("la ENUT de", year), entidades, edicion$tamano)
    }
  }
  if (base == "indigena") {
    message(
      "La base de poblaci\u00f3n ind\u00edgena de ", year, " tiene sus propios factores de expansi\u00f3n y repite viviendas ",
      "de la base general: no se debe apilar ni unir con ella."
    )
  }

  zip <- inegi_descargar(edicion$url, tamano = edicion$tamano)
  if (!isTRUE(getOption("importinegi.cache", FALSE))) {
    on.exit(unlink(zip), add = TRUE)
  }
  enut_leer(zip, edicion, tablas, pedidas, entidades)
}

# Lee las tablas pedidas del zip de una edicion y arma el resultado. `edicion` es
# la fila de enut_ediciones(); `tablas`, las de enut_tablas() de esa edicion y
# esa base.
enut_leer <- function(zip, edicion, tablas, pedidas, entidades) {
  # En 2019, la entidad de los hogares y de los residentes es la de su vivienda:
  # si se piden, la tabla de viviendas se lee aunque no se haya pedido
  de_vivienda <- !is.null(entidades) && "vivienda" %in% tablas$entidad[tablas$tabla %in% pedidas]
  plan <- tablas[tablas$tabla %in% c(pedidas, if (de_vivienda) "vivienda"), , drop = FALSE]
  plan$zip <- zip
  internos <- unique(plan$lugar[endsWith(plan$lugar, ".zip")])
  if (length(internos) > 0) {
    rutas <- vapply(internos, function(interno) enut_buscar(zip, interno), character(1), USE.NAMES = FALSE)
    carpeta <- inegi_descomprimir(zip, anidados = FALSE, archivos = rutas)
    on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
    extraidos <- buscar_archivos(carpeta)
    plan$zip <- extraidos[match(plan$lugar, tolower(basename(extraidos)))]
  }

  nota <- enut_nota(plan[1, , drop = FALSE])
  if (!is.null(nota)) {
    message("Nota del INEGI sobre los archivos de la ENUT de ", edicion$year, ":\n", nota)
  }

  con_atributos <- function(resultado, llave) {
    attr(resultado, "fuente") <- edicion$url
    attr(resultado, "descriptor") <- edicion$descriptor
    attr(resultado, "llave") <- llave
    resultado
  }
  viviendas <- if (de_vivienda) {
    fila <- plan[plan$tabla == "vivienda", , drop = FALSE]
    list(datos = enut_leer_tabla(fila, edicion$formato), llave = enut_partes(fila$llave), entidad = fila$entidad)
  }
  leidas <- lapply(stats::setNames(pedidas, pedidas), function(nombre) {
    fila <- plan[plan$tabla == nombre, , drop = FALSE]
    datos <- if (nombre == "vivienda" && de_vivienda) viviendas$datos else enut_leer_tabla(fila, edicion$formato)
    if (!is.null(entidades)) {
      datos <- enut_filtrar(datos, entidades, fila$entidad, viviendas)
    }
    con_atributos(datos, intersect(enut_partes(fila$llave), names(datos)))
  })
  resultado <- if (length(leidas) == 1) leidas[[1]] else con_atributos(leidas, lapply(leidas, attr, "llave"))
  if (!is.null(nota)) {
    attr(resultado, "nota") <- nota
  }
  resultado
}

# Nota del INEGI que acompaña a los archivos de una base, o NULL si no hay: la
# traen las bases generales de 2014 y de 2019, cuyos factores se reemplazaron en
# 2025. `fila` es una tabla de esa base, con la columna `zip`.
enut_nota <- function(fila) {
  contenido <- enut_contenido(fila$zip, if (endsWith(fila$lugar, ".zip")) "" else fila$lugar)
  enoe_nota(fila$zip, contenido$original[endsWith(contenido$ruta, ".txt")])
}
