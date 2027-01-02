#' Encuesta Nacional sobre Productividad y Competitividad de las Micro, Pequeñas y Medianas Empresas (ENAPROCE)
#'
#' Descarga los resultados de la Encuesta Nacional sobre Productividad y Competitividad de las Micro, Pequeñas y Medianas Empresas (ENAPROCE), desde la de 2015, de todo el país y por entidad federativa, y los devuelve como data.frame.
#'
#' La ENAPROCE estima, con una muestra de empresas de manufacturas, comercio y servicios privados no financieros, cuántas capacitan a su personal, cómo se administran, de dónde obtienen financiamiento, qué apoyos del gobierno conocen y qué tecnología usan, entre otros temas. La unidad es la empresa, que puede tener varios establecimientos y se ubica en la entidad de su matriz. El INEGI no publica sus microdatos, porque son confidenciales: publica tablas de resultados en Excel, que son las que descarga la función.
#'
#' El argumento \code{base} elige de qué empresas son las cifras:
#' \describe{
#'   \item{\code{"micro"}}{Microempresas. En 2015, también por región.}
#'   \item{\code{"tamano"}}{Micro, pequeñas y medianas empresas, por tamaño. En 2018, el INEGI reúne las pequeñas y las medianas (PyMES).}
#'   \item{\code{"sector"}}{Las mismas, por sector: manufacturas, comercio y servicios.}
#'   \item{\code{"grandes"}}{Empresas grandes, que no están en las demás bases. El INEGI advierte que su muestra es solo indicativa (2015) o que no es representativa (2018).}
#'   \item{\code{"entidad"}}{Pequeñas y medianas empresas, por entidad federativa y sector estratégico.}
#' }
#'
#' El argumento \code{tabla} es el número que tiene la tabla en los archivos del INEGI, como \code{"17"} o \code{"54.1"}. Con \code{tabla = "indice"}, la función devuelve la clave, el contenido, el tema y los años de las tablas de una base, sin descargar nada. Los números cambian de una edición a otra, y las microempresas tienen los suyos.
#'
#' \code{bases_importinegi("enaproce")} lista las ediciones y las bases disponibles, con el número de tablas de cada una.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea. Descarga un archivo de Excel por base (de 628 KB el mayor) o, en \code{"entidad"}, uno por cada entidad (de menos de 1 MB), y lo conserva durante la sesión de R. Requiere conexión a internet y el paquete \code{readxl}.
#'
#' @section Entidades federativas:
#' Solo la base \code{"entidad"} trae entidades. El argumento \code{estado} elige cuáles, y la función descarga solo sus archivos. Las demás bases solo tienen datos de todo el país: se devuelven completas, con un aviso.
#'
#' Cada entidad trae sus propios sectores estratégicos, de tres a diez. No se deben sumar, porque una empresa puede estar en varios. El INEGI no publica el total de cada entidad ni las microempresas por entidad.
#'
#' @section Precisión de las cifras:
#' Las cifras son estimaciones. Cada una lleva sus límites de confianza, de 95 %, y su coeficiente de variación, en porcentaje, en las columnas \code{LIMITE_DE_CONFIANZA_INFERIOR}, \code{LIMITE_DE_CONFIANZA_SUPERIOR} y \code{COEFICIENTE_DE_VARIACION}. El INEGI no los publica cuando la cifra es 0.
#'
#' El INEGI pide usar con cautela las cifras con un coeficiente de variación de 30 % o más. La función avisa cuántas hay en cada tabla. En la base \code{"entidad"} son 14 % de las cifras con coeficiente en 2015 y 39 % en 2018.
#'
#' @section Diferencias con los archivos del INEGI:
#' La función avisa con un mensaje cuando una tabla no sale como la publica el INEGI:
#' \describe{
#'   \item{Una fila por cifra}{En los archivos, cada variable ocupa varias columnas: la cifra y los indicadores de su precisión. La función devuelve una fila por cifra, con sus indicadores al lado. No incluye el error estándar, que solo está en 2018.}
#'   \item{Claves de 2015}{\code{VARIABLE} es la clave que usa el INEGI en 2018: la columna y el número de la tabla, como \code{"D_17"}. En 2015 no da claves, y la función las arma con la misma regla.}
#'   \item{Errores de 2015}{El INEGI publica mal la precisión de 100 cifras. En la tabla \code{"12"} de Chihuahua, la función pone las 30 cifras correctas, que están en otro archivo del INEGI, sin su precisión. En las microempresas, pasa los límites de 10 cifras de la tabla \code{"15"} a la unidad correcta y deja en \code{NA} los indicadores de 60 de la \code{"16"}.}
#' }
#' De 2018, el INEGI publica también datos abiertos. La función no los usa: traen las mismas cifras, pero no su precisión ni el total de las micro, pequeñas y medianas empresas, y describen mal algunas variables.
#'
#' @section Contenido de las tablas:
#' Cada fila es una cifra (\code{VALOR}). \code{DESCRIPCION} dice de qué es, con el título de la tabla, la unidad de medida y los encabezados de su columna, y \code{ANIO}, de qué año. Las primeras columnas dicen de qué empresas: \code{TAMANO}, \code{SECTOR} o \code{REGION} y, en \code{"entidad"}, \code{ID_ENTIDAD}, \code{NOMBRE_ENTIDAD}, \code{ID_SECTOR} y \code{NOMBRE_SECTOR}. Las cifras y su precisión son números; lo demás, texto.
#'
#' \code{NA} indica un dato que el INEGI reserva, porque es de una a tres empresas o permite deducirlas, o una pregunta que no aplica a las microempresas.
#'
#' La misma clave no siempre es la misma variable. Cambia de una edición a otra y, en las tablas \code{"15"}, \code{"19"} y \code{"75"} de 2018, las bases \code{"grandes"} y \code{"entidad"} usan algunas para otras variables. También hay tablas parecidas que no miden lo mismo: las remuneraciones, por ejemplo, son un promedio mensual por persona en 2015 y un total anual en 2018. El INEGI no dice que los montos estén ajustados por inflación.
#'
#' @param year Año de la edición en formato numérico. Es obligatorio. Los años disponibles, desde 2015, se consultan con \code{bases_importinegi("enaproce")}: la lista se actualiza sin instalar otra versión del paquete. Cada edición trae también datos de los dos años anteriores.
#' @param base Base de datos: \code{"micro"}, \code{"tamano"}, \code{"sector"}, \code{"grandes"} o \code{"entidad"}. Es obligatoria.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. Solo elige en la base \code{"entidad"}. Por omisión, todas las entidades.
#' @param tabla Tabla o tablas que se devuelven, con su número, o bien \code{"indice"}. Es obligatoria. El número se puede escribir de varias formas: \code{"54.1"}, \code{54.1} y \code{"Cuadro 54.1"} son la misma tabla.
#'
#' @examples
#'
#' # Consulta las ediciones y las bases disponibles, sin descargar nada
#' ediciones = bases_importinegi("enaproce")
#'
#' # Consulta las tablas de una base, sin descargar nada
#' indice = enaproce(2018, base = "tamano", tabla = "indice")
#'
#' \dontrun{
#' # Descarga las empresas que capacitaron a su personal, por tamaño
#' capacitacion = enaproce(year = 2018, base = "tamano", tabla = "17")
#'
#' # Descarga las que tuvieron financiamiento, por sector
#' credito = enaproce(2018, base = "sector", tabla = "53")
#'
#' # Conserva las cifras con precisión alta o moderada
#' precisas = subset(credito, COEFICIENTE_DE_VARIACION < 30)
#'
#' # Descarga dos tablas de Chihuahua y extrae una
#' tablas = enaproce(2018, base = "entidad", estado = "Chihuahua", tabla = c("1", "17"))
#' empresas = tablas[["1"]]
#'
#' # Descarga los programas de apoyo que conocen las microempresas, por región
#' programas = enaproce(2015, base = "micro", tabla = "38")
#'
#' # Consulta las notas de la tabla y la dirección del archivo
#' attr(credito, "nota")
#' attr(credito, "fuente")
#' }
#' @return Un data.frame o, con varias tablas, una lista con un data.frame por tabla. El atributo \code{"nota"} de cada tabla contiene las notas del INEGI, si las hay, y el atributo \code{"fuente"} del resultado, la dirección del archivo descargado.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las bases disponibles y cuánto pesan. \code{\link{ce}} para los Censos Económicos y \code{\link{denue_tablas}} para el directorio de establecimientos. \code{\link{catalogo_inegi}} para la documentación de la encuesta en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("enaproce")} explica la función con ejemplos.
#' @export

enaproce <- function(year, base, estado = NULL, tabla) {
  enaproce_obtener(
    if (missing(year)) NULL else year, if (missing(base)) NULL else base, estado, if (missing(tabla)) NULL else tabla
  )
}

# Resultados de la ENAPROCE ----------------------------------------------------------
#
# El INEGI no publica los microdatos, que son confidenciales, sino resultados: un libro de Excel
# por base, con un cuadro en cada hoja. La hoja se llama como el cuadro ("17", "54.1", "11a"). De
# cada base hay dos libros con las mismas cifras, y la funcion lee el que trae su precision. La
# forma se reviso el 30 de diciembre de 2026 en los 72 que la traen: 8 de todo el pais y 64 por
# entidad.
#
# En las dos ediciones, un cuadro tiene la misma forma:
#
#   - Arriba, el titulo, el area y la unidad de medida.
#   - Los encabezados, de uno a tres niveles, en celdas combinadas. Cada variable ocupa cuatro
#     columnas (la cifra, su coeficiente de variacion y sus dos limites de confianza) o cinco, si
#     trae tambien el error estandar.
#   - Un renglon por tamaño, sector, region o sector estrategico.
#   - Las notas al pie.
#
# La funcion lo pasa a una fila por cifra. Los datos abiertos, que solo existen en 2018, no se
# usan: traen las mismas cifras sin su precision y sin el total, y su catalogo describe mal
# varias variables.
#
# Que ediciones, bases y cuadros hay sale del registro. Las cuatro tablas estan en data-raw y las
# rehace data-raw/enaproce.R:
#
#   enaproce_bases         year, base  Edicion y base.
#                          grupo       Que numeracion de cuadros usa: "micro" o "mipymes".
#                          titulo      Lo que dice bases_importinegi().
#                          archivo     El libro o, en "entidad", el zip con uno por entidad. Su
#                                      direccion y su tamaño estan en registro_inegi.csv.
#                          aviso       Lo que hay que saber antes de usarla (regla A-9).
#   enaproce_cuadros       year, grupo, tabla, titulo (con la unidad de medida), tema y anios, los de
#                          sus datos.
#   enaproce_sectores      Clave y nombre de los sectores estrategicos.
#   enaproce_correcciones  Las cifras que el libro con la precision trae mal: `publicado` es la que
#                          trae; `correcto`, la del otro libro, y `trae`, que son las que trae.

# Bases en el registro ----------------------------------------------------------------

# Una fila por edicion y base, con la direccion y el tamaño de su archivo.
enaproce_ediciones <- function() {
  bases <- registro_tabla("enaproce_bases")
  bases <- bases[registro_se_lee("enaproce", bases$year, bases$base), , drop = FALSE]
  registro <- registro_inegi()
  registro <- registro[registro$proyecto %in% "enaproce", , drop = FALSE]
  direccion <- registro_url(registro)
  cual <- match(paste(bases$year, bases$archivo), paste(registro$edicion, basename(direccion)))
  bases$url <- direccion[cual]
  bases$bytes <- registro$bytes[cual]
  bases <- bases[!is.na(cual), , drop = FALSE]
  rownames(bases) <- NULL
  bases
}

# Cuadros de una base (una fila de enaproce_ediciones()).
enaproce_cuadros <- function(fila) {
  cuadros <- registro_tabla("enaproce_cuadros")
  cuadros[cuadros$year == fila$year & cuadros$grupo == fila$grupo, , drop = FALSE]
}

# La ENAPROCE con la forma de bases_importinegi(): una fila por edicion y base.
enaproce_bases <- function() {
  bases <- enaproce_ediciones()
  veces <- nrow(bases)
  cuadros <- vapply(seq_len(veces), function(i) nrow(enaproce_cuadros(bases[i, , drop = FALSE])), integer(1))
  data.frame(
    proyecto = rep("enaproce", veces),
    year = bases$year,
    modulo = rep(NA_character_, veces),
    base = bases$base,
    descripcion = paste0(bases$titulo, rep(" (", veces), cuadros, rep(" tablas)", veces)),
    tablas = rep(NA_character_, veces),
    cobertura = ifelse(bases$base == "entidad", "por entidad", "nacional"),
    formato = rep("xlsx", veces),
    tamano_mb = round(bases$bytes / 1024^2, 1),
    stringsAsFactors = FALSE
  )
}

# `tabla = "indice"`: los cuadros de una base, con los años de sus datos.
enaproce_indice <- function(cuadros) {
  data.frame(
    TABLA = cuadros$tabla, CONTENIDO = cuadros$titulo, TEMA = cuadros$tema, ANIO = cuadros$anios,
    stringsAsFactors = FALSE
  )
}

# Validacion de los argumentos -----------------------------------------------------------

# Si se pide el año de los datos y no el de la encuesta, el error dice en que edicion estan.
enaproce_validar_year <- function(year, bases) {
  validar_year(year, bases$year, "enaproce", nota = function(numero) {
    cuadros <- registro_tabla("enaproce_cuadros")
    trae <- vapply(strsplit(cuadros$anios, "-", fixed = TRUE), function(anios) numero %in% anios, logical(1))
    edicion <- intersect(sort(unique(cuadros$year[trae])), bases$year)
    if (length(edicion) == 0) {
      return("")
    }
    paste0("Los datos de ", numero, " est\u00e1n en la edici\u00f3n de ", edicion[1], ". ")
  })
}

# Que es cada base, para el error que las lista.
enaproce_describe <- function(base) {
  dice <- c(
    micro = "microempresas", tamano = "por tama\u00f1o", sector = "por sector", grandes = "empresas grandes",
    entidad = "PyMES por entidad y sector estrat\u00e9gico"
  )[base]
  paste0(comillas(base), ifelse(is.na(dice), "", paste0(" (", dice, ")")))
}

# Numero de un cuadro como esta en el registro: "Cuadro 17", "54_1" y "11A" son "17", "54.1" y "11a".
enaproce_clave_tabla <- function(valor) {
  texto <- tolower(texto_sin_acento(trimws(as.character(valor))))
  gsub("_", ".", sub("^(cuadro|tabla|hoja) +", "", texto), fixed = TRUE)
}

# TRUE si un texto, que no esta en su lugar, es el nombre, la abreviatura o la clave de una entidad.
enaproce_es_entidad <- function(valor) {
  !is.null(tryCatch(estado_clave(valor), error = function(e) NULL))
}

enaproce_validar_base <- function(base, year, bases) {
  propias <- bases$base[bases$year == year]
  opciones <- paste0("Las bases son ", unir_y(enaproce_describe(propias)), ".")
  if (is.null(base) || length(base) == 0 || anyNA(base)) {
    detener("Falta indicar la base en `base`. ", opciones)
  }
  if (length(base) > 1) {
    detener("`base` debe ser una sola. ", opciones)
  }
  clave <- normalizar_texto(base)
  if (clave %in% propias) {
    return(clave)
  }
  escrita <- comillas(base)
  cuadros <- registro_tabla("enaproce_cuadros")
  if (enaproce_clave_tabla(base) %in% c(cuadros$tabla[cuadros$year == year], "indice")) {
    detener("`base = ", escrita, "` no es una base. Si es la tabla, va en `tabla`: tabla = ", escrita, ". ", opciones)
  }
  if (grepl("[[:alpha:]]", base) && enaproce_es_entidad(base)) {
    detener(
      "`base = ", escrita, "` no es una base. Si es la entidad, va en `estado`, con `base = \"entidad\"`. ", opciones
    )
  }
  detener("`base = ", escrita, "` no es una opci\u00f3n v\u00e1lida. ", opciones)
}

enaproce_como_indice <- function(fila, cuadros) {
  paste0(
    "La base ", comillas(fila$base), " de ", fila$year, " tiene ", nrow(cuadros), " tablas: enaproce(", fila$year,
    ", ", comillas(fila$base), ", tabla = \"indice\") da la clave y el contenido de cada una."
  )
}

# Numeros de los cuadros pedidos, sin repetir, o "indice". Es obligatoria: la mayoria de las veces que
# falta es porque se escribio en el lugar de `estado`.
enaproce_validar_tabla <- function(tabla, fila, estado) {
  cuadros <- enaproce_cuadros(fila)
  indice <- enaproce_como_indice(fila, cuadros)
  if (is.null(tabla) || length(tabla) == 0 || anyNA(tabla)) {
    es_tabla <- length(estado) == 1 && !is.na(estado) && enaproce_clave_tabla(estado) %in% c(cuadros$tabla, "indice")
    pista <- if (es_tabla) {
      escrita <- comillas(as.character(estado))
      paste0(
        " Si ", escrita, " es la tabla, va en `tabla`: enaproce(", fila$year, ", ", comillas(fila$base), ", tabla = ",
        escrita, ")."
      )
    }
    detener("Falta indicar la tabla en `tabla`. ", indice, pista)
  }
  claves <- enaproce_clave_tabla(tabla)
  if ("indice" %in% claves) {
    if (length(unique(claves)) > 1) {
      detener("`tabla = \"indice\"` se pide sola, sin otras tablas.")
    }
    return("indice")
  }
  ajena <- which(!claves %in% cuadros$tabla)
  if (length(ajena) > 0) {
    enaproce_tabla_ajena(as.character(tabla[ajena[1]]), fila, cuadros, indice)
  }
  unique(claves)
}

# Error de una tabla que no esta en la base pedida. Dice por que: es la clave de una variable, es
# de otra base o de otra edicion, es el diccionario, una entidad, o no existe.
enaproce_tabla_ajena <- function(valor, fila, cuadros, indice) {
  escrita <- comillas(valor)
  variable <- enaproce_clave_tabla(sub("^ *[A-Za-z]{1,2}[_ ](?=[0-9])", "", valor, perl = TRUE))
  if (grepl("^ *[A-Za-z]{1,2}[_ ][0-9]", valor) && variable %in% cuadros$tabla) {
    detener(
      "`tabla = ", escrita, "` es una variable de la tabla ", comillas(variable), ". Pide esa tabla y elige las filas ",
      "donde `VARIABLE` es ", comillas(toupper(trimws(valor))), "."
    )
  }
  if (normalizar_texto(valor) == "diccionario") {
    detener("La ENAPROCE no necesita diccionario: cada fila trae la descripci\u00f3n de su cifra. ", indice)
  }
  if (grepl("[[:alpha:]]{2}", valor) && enaproce_es_entidad(valor)) {
    detener("`tabla = ", escrita, "` no es una tabla. Si es la entidad, va en `estado`. ", indice)
  }
  bases <- enaproce_ediciones()
  la_tiene <- vapply(seq_len(nrow(bases)), function(i) {
    enaproce_clave_tabla(valor) %in% enaproce_cuadros(bases[i, , drop = FALSE])$tabla
  }, logical(1))
  otras <- bases$base[la_tiene & bases$year == fila$year]
  years <- setdiff(bases$year[la_tiene & bases$base == fila$base], fila$year)
  donde <- if (length(otras) > 0) {
    paste0(", pero s\u00ed en ", unir_y(comillas(otras)))
  } else if (length(years) > 0) {
    paste0(", sino en la de ", unir_y(years), ": los n\u00fameros cambian de una edici\u00f3n a otra")
  }
  detener(
    "`tabla = ", escrita, "` no est\u00e1 en la base ", comillas(fila$base), " de ", fila$year, donde, ". ", indice
  )
}

# Claves de las entidades pedidas, o NULL si no se pidio ninguna. En la base "entidad", la unica que
# las tiene, sin `estado` son las 32.
enaproce_validar_estado <- function(estado, fila) {
  claves <- if (!is.null(estado)) {
    estados_claves(estado, resolver = function(valor) {
      tryCatch(estado_clave(valor), error = function(e) {
        if (enaproce_clave_tabla(valor) %in% c(enaproce_cuadros(fila)$tabla, "indice")) {
          detener("`estado = ", comillas(valor), "` no es una entidad. Si es la tabla, va en `tabla`.")
        }
        stop(e)
      })
    })
  }
  if (!is.null(claves) && !identical(claves, "00")) {
    return(claves)
  }
  if (fila$base == "entidad") setdiff(inegi_estados()$clave, "00")
}

# Descarga ---------------------------------------------------------------------------------

# Lugar de un libro: durante la sesion o, si el usuario la activo, en la copia local.
enaproce_ruta_local <- function(archivo) {
  carpeta <- if (inegi_cache()) inegi_cache_dir() else file.path(tempdir(), "importinegi")
  file.path(carpeta, "enaproce", archivo)
}

# TRUE si ya se tiene un libro, completo. Un XLSX es un zip.
enaproce_se_tiene <- function(rutas) {
  vapply(rutas, function(ruta) file.exists(ruta) && zip_completo(ruta), logical(1), USE.NAMES = FALSE)
}

# Lo que se descarga, para los mensajes. `claves` son las entidades, en la base "entidad".
enaproce_que <- function(fila, claves = NULL) {
  de_quien <- if (length(claves) > 6) {
    paste("las", length(claves), "entidades")
  } else if (length(claves) > 0) {
    estados <- inegi_estados()
    unir_y(estados$nombre[match(claves, estados$clave)])
  } else {
    c(
      micro = "las microempresas", tamano = "las empresas por tama\u00f1o", sector = "las empresas por sector",
      grandes = "las empresas grandes"
    )[[fila$base]]
  }
  paste(de_quien, "de la ENAPROCE de", fila$year)
}

# Descarga lo que falta y devuelve la ruta del libro o, en la base "entidad", la del libro de cada
# entidad.
enaproce_descargar <- function(fila, claves) {
  if (fila$base == "entidad") {
    return(enaproce_descargar_entidades(fila, claves))
  }
  local <- enaproce_ruta_local(basename(fila$url))
  if (enaproce_se_tiene(local)) {
    message("Usando la copia local de ", enaproce_que(fila), ".")
  } else {
    message("Descargando ", enaproce_que(fila), " (", tamano_texto(fila$bytes), ") ...")
    inegi_descargar(fila$url, destino = local, silencioso = TRUE, cache = FALSE)
  }
  local
}

# Los libros por entidad estan juntos en un zip, y el numero de cada una, al final de su nombre
# ("se_ENAPROCE18_ipe_08.xlsx"). Se descarga solo el tramo de los que faltan (regla D-6), uno por uno: si
# algo falla, los anteriores se conservan (regla D-5).
enaproce_descargar_entidades <- function(fila, claves) {
  locales <- enaproce_ruta_local(paste0("enaproce_", fila$year, "_", claves, ".xlsx"))
  faltan <- which(!enaproce_se_tiene(locales))
  if (length(faltan) == 0) {
    message("Usando la copia local de ", enaproce_que(fila, claves), ".")
    return(locales)
  }
  # El zip completo solo se tiene si el servidor no acepto antes la descarga de un tramo (regla D-7)
  completo <- enaproce_ruta_local(basename(fila$url))
  fuente <- if (enaproce_se_tiene(completo)) {
    zip_fuente_local(completo)
  } else {
    zip_fuente_remota(fila$url, completo, tamano_texto(fila$bytes))
  }
  indice <- zip_fuente_indice(fuente)
  de_quien <- sub("^.*?([0-9]{2})[.]xlsx$", "\\1", indice$nombre, ignore.case = TRUE, perl = TRUE)
  entradas <- indice[match(claves[faltan], de_quien), , drop = FALSE]
  sin_libro <- is.na(entradas$nombre)
  if (any(sin_libro)) {
    detener(
      "El archivo ", basename(fila$url), " no trae el de ", enaproce_que(fila, claves[faltan][sin_libro]),
      ". Es posible que el INEGI haya cambiado el archivo; puedes reportarlo en ",
      "https://github.com/crenteriam/importinegi/issues"
    )
  }
  if (identical(fuente$tipo, "remota")) {
    message("Descargando ", enaproce_que(fila, claves[faltan]), " (", tamano_texto(entradas$comprimido), ") ...")
  }
  for (i in seq_along(faltan)) {
    zip_entrada_comprimida(fuente, entradas[i, , drop = FALSE], locales[faltan[i]])
  }
  locales
}

# Lectura de un cuadro ------------------------------------------------------------------------

# Letra de la columna que ocupa la variable `i` en el libro sin la precision, donde la primera esta en
# la C. Con el numero del cuadro es la clave que usa el INEGI: "D_17", "C_54_1".
enaproce_letra <- function(i) {
  antes <- i + 1
  paste0(c("", LETTERS)[antes %/% 26 + 1], LETTERS[antes %% 26 + 1])
}

# Encabezados sin las llamadas a las notas al pie, y las llamadas. En Excel son superindices; al leer
# la hoja quedan como una letra al final del encabezado o, en 2015, como un numero pegado a la
# ultima palabra. En unos cuantos de 2018 estan en medio o pegadas a la palabra: `sueltas` dice
# cuales, y el concepto al que se refieren.
enaproce_limpiar <- function(texto) {
  sueltas <- data.frame(
    hay = c(
      "ecursos propiosa ", " carrerab ", " productosa ", " productos a (?=est|que |se )", " redes sociales b ",
      " outsourcinga$", " mercadoa$"
    ),
    debe = c(
      "ecursos propios ", " carrera ", " productos ", " productos ", " redes sociales ", " outsourcing", " mercado"
    ),
    marca = c("a", "b", "a", "a", "b", "a", "a"),
    concepto = c(
      "Recursos propios", "Carrera", "Productos", "Productos", "Redes sociales", "Outsourcing",
      "Cercan\u00eda a mercado"
    ),
    stringsAsFactors = FALSE
  )
  llamadas <- data.frame(marca = character(), concepto = character(), stringsAsFactors = FALSE)
  for (i in seq_len(nrow(sueltas))) {
    con <- grepl(sueltas$hay[i], texto, perl = TRUE)
    texto[con] <- gsub(sueltas$hay[i], sueltas$debe[i], texto[con], perl = TRUE)
    if (any(con)) {
      llamadas <- rbind(llamadas, sueltas[i, c("marca", "concepto")])
    }
  }
  final <- "^(.*[^ ]) ([a-d])$|^(.*[[:alpha:]])([1-3])$"
  con <- !is.na(texto) & grepl(final, texto)
  finales <- data.frame(
    marca = sub(final, "\\2\\4", texto[con]), concepto = sub(final, "\\1\\3", texto[con]), stringsAsFactors = FALSE
  )
  texto[con] <- finales$concepto
  llamadas <- rbind(llamadas, finales[!finales$marca %in% llamadas$marca, , drop = FALSE])
  # "0%" y "100%" estan guardados como numeros
  texto[texto %in% "0"] <- "0%"
  texto[texto %in% "1"] <- "100%"
  list(texto = sub(" *[.]*\u2026$", "", texto), llamadas = unique(llamadas))
}

# Encabezados de cada variable. En una celda combinada, Excel guarda el texto en la primera
# columna: vale para las que siguen hasta la proxima que tenga texto, en su nivel o en uno de
# arriba. Devuelve una matriz con un renglon por nivel y una columna por variable.
enaproce_encabezados <- function(niveles, columnas) {
  empieza <- rep(FALSE, ncol(niveles))
  for (i in seq_len(nrow(niveles))) {
    empieza <- empieza | !is.na(niveles[i, ])
    inicio <- cummax(ifelse(empieza, seq_along(empieza), 0L))
    niveles[i, inicio > 0] <- niveles[i, inicio[inicio > 0]]
  }
  niveles[, columnas, drop = FALSE]
}

# Año de cada encabezado, si lo dice al final ("2017", "Gasto en innovacion. 2013"), y el encabezado
# sin el.
enaproce_anios <- function(texto) {
  final <- "^(.*?)(^|[., ] *)((19|20)[0-9]{2})( *(y|o|a|-) *((19|20)[0-9]{2}))?$"
  con <- !is.na(texto) & grepl(final, texto, perl = TRUE)
  anio <- rep(NA_character_, length(texto))
  anio[con] <- sub("-$", "", sub(final, "\\3-\\7", texto[con], perl = TRUE))
  texto[con] <- sub(final, "\\1", texto[con], perl = TRUE)
  texto[!is.na(texto) & !nzchar(texto)] <- NA_character_
  list(texto = texto, anio = anio)
}

# Cuantas columnas hay de la cifra a cada uno de sus indicadores (ver precision_columnas()).
enaproce_saltos <- function(textos, renglon, columnas) {
  bloque <- columnas[1]:(min(columnas[-1], ncol(textos) + 1) - 1)
  abajo <- textos[renglon + 1, bloque]
  cual <- c(
    match("limite inferior", abajo), match("limite superior", abajo),
    which(startsWith(textos[renglon, bloque], "c v"))[1]
  ) - 1
  if (anyNA(cual)) {
    detener("el cuadro no tiene los indicadores de precisi\u00f3n esperados")
  }
  cual
}

# "*" es un dato reservado, y "NA", uno que no aplica.
enaproce_numeros <- function(celdas) {
  numeros <- suppressWarnings(as.numeric(celdas))
  ilegibles <- which(!is.na(celdas) & is.na(numeros) & !celdas %in% c("*", "NA"))
  if (length(ilegibles) > 0) {
    detener("trae un valor que no es un n\u00famero: ", comillas(celdas[ilegibles[1]]))
  }
  numeros
}

# Notas al pie de un cuadro: lo que hay antes de la fuente, sin las que explican las marcas ni, en
# 2015, la leyenda de la precision. Las que llevaban una letra dicen ahora a que concepto se refieren.
enaproce_notas <- function(renglones, llamadas) {
  textos <- apply(renglones, 1, function(celdas) paste(celdas[!is.na(celdas)], collapse = " "))
  textos <- trimws(gsub("[[:space:]]+", " ", textos))
  textos <- textos[seq_len(match(TRUE, startsWith(textos, "Fuente:"), nomatch = 1L) - 1)]
  if ("Coeficiente de Variaci\u00f3n" %in% substr(textos, 1, 24)) {
    textos <- textos[-seq_len(match(TRUE, startsWith(textos, "Utilizar \u00fanicamente"), nomatch = length(textos)))]
  }
  textos <- textos[nzchar(textos) & !grepl("^(NA:|PyMES:|[*]:? *Cifra)", textos)]
  for (marca in unique(llamadas$marca)) {
    suya <- grepl(paste0("^", marca, " *[[:upper:]]"), textos)
    textos[suya] <- paste0(
      paste(llamadas$concepto[llamadas$marca == marca], collapse = "; "), ": ",
      sub(paste0("^", marca, " *"), "", textos[suya])
    )
  }
  textos <- sub("^Nota: *", "", textos)
  paste0(toupper(substr(textos, 1, 1)), substring(textos, 2), recycle0 = TRUE)
}

# TRUE si lo que dice arriba la hoja es el titulo del cuadro, sin contar la unidad de medida: los
# libros por entidad de 2018 no la traen.
enaproce_es_el_cuadro <- function(areas, titulo) {
  palabras <- function(x) unique(strsplit(normalizar_texto(x), " ", fixed = TRUE)[[1]])
  propias <- palabras(sub(" [(][^()]*(pesos|porcentaje)[)]$", "", titulo))
  mean(propias %in% palabras(paste(areas[!is.na(areas)], collapse = " "))) >= 0.8
}

# Lee un cuadro. `hoja` es la matriz de textos de leer_hoja_xlsx() y `cuadro`, su fila en el registro.
# Devuelve las cifras (`datos`); la etiqueta del renglon de cada una y lo que dicen esas etiquetas
# (`corte`); lo que la hoja dice arriba (`areas`), y las notas.
enaproce_leer <- function(hoja, cuadro) {
  textos <- matrix(normalizar_texto(hoja), nrow(hoja))
  textos[is.na(textos)] <- ""
  if (ncol(hoja) < 3) {
    detener("el cuadro no tiene el encabezado esperado")
  }
  renglon <- which(textos[seq_len(min(20, nrow(hoja))), 3] == "estimacion total")[1]
  if (is.na(renglon) || renglon + 2 > nrow(hoja)) {
    detener("el cuadro no tiene el encabezado esperado")
  }
  # Cada variable empieza en "Estimacion total" y sigue con su coeficiente de variacion. En 2015, el
  # cuadro 2 de Chiapas repite ese titulo donde van los limites
  columnas <- which(textos[renglon, ] == "estimacion total" & startsWith(c(textos[renglon, -1], ""), "c v"))
  if (length(columnas) == 0) {
    detener("el cuadro no tiene el coeficiente de variaci\u00f3n")
  }
  saltos <- enaproce_saltos(textos, renglon, columnas)
  # Los encabezados empiezan donde esta el de la primera columna ("Tamaño de empresa", "Region")
  arriba <- max(0, which(nzchar(textos[seq_len(renglon), 1])))
  if (arriba >= renglon || arriba < 2 || !nzchar(textos[arriba, 3])) {
    detener("el cuadro no tiene los encabezados de sus variables")
  }
  areas <- hoja[seq_len(arriba - 1), 1]
  if (!enaproce_es_el_cuadro(areas, cuadro$titulo)) {
    detener("el t\u00edtulo de la hoja no es el de la tabla")
  }

  niveles <- enaproce_encabezados(hoja[arriba:(renglon - 1), , drop = FALSE], columnas)
  limpios <- enaproce_limpiar(gsub("[[:space:]]+", " ", niveles))
  anios <- enaproce_anios(limpios$texto)
  dim(anios$texto) <- dim(anios$anio) <- dim(niveles)
  descripcion <- apply(anios$texto, 2, function(partes) {
    paste(c(cuadro$titulo, unique(partes[!is.na(partes)])), collapse = "_")
  })
  anio <- apply(anios$anio, 2, function(partes) c(partes[!is.na(partes)], cuadro$anios)[1])

  # Los renglones van de lo que sigue a los limites hasta el primero que no tiene cifras
  primera <- hoja[, columnas[1]]
  con_cifra <- !is.na(hoja[, 1]) & (primera %in% c("*", "NA") | !is.na(suppressWarnings(as.numeric(primera))))
  filas <- which(con_cifra & seq_len(nrow(hoja)) >= renglon + 2)
  if (length(filas) == 0 || filas[1] != renglon + 2 || any(diff(filas) != 1)) {
    detener("no se reconocen sus renglones")
  }

  tomar <- function(salto) enaproce_numeros(as.vector(hoja[filas, columnas + salto]))
  por <- rep(seq_along(columnas), each = length(filas))
  datos <- data.frame(
    VARIABLE = paste0(enaproce_letra(por), "_", gsub(".", "_", cuadro$tabla, fixed = TRUE)),
    DESCRIPCION = descripcion[por], ANIO = anio[por], VALOR = tomar(0), stringsAsFactors = FALSE
  )
  datos[precision_columnas()] <- lapply(saltos, tomar)
  list(
    datos = datos, etiquetas = rep(trimws(hoja[filas, 1]), length(columnas)), corte = textos[arriba, 1], areas = areas,
    notas = enaproce_notas(hoja[-seq_len(max(filas)), , drop = FALSE], limpios$llamadas)
  )
}

# Pone delante la columna que dice de que empresas es cada cifra. Se llama como el encabezado de los
# renglones, sin la eñe.
enaproce_poner_corte <- function(leido) {
  nombres <- c(tamano = "TAMANO", region = "REGION", gran = "SECTOR", sector = "SECTOR")
  palabra <- sub(" .*$", "", leido$corte)
  nombre <- if (palabra %in% names(nombres)) nombres[[palabra]] else toupper(palabra)
  cbind(stats::setNames(data.frame(leido$etiquetas, stringsAsFactors = FALSE), nombre), leido$datos)
}

# Pone delante la entidad y el sector estrategico, con sus claves, que el libro no trae.
enaproce_poner_entidad <- function(leido, clave) {
  dichas <- vapply(unique(leido$areas[!is.na(leido$areas)]), function(texto) {
    tryCatch(estado_clave(texto), error = function(e) NA_character_)
  }, character(1))
  if (!clave %in% dichas) {
    detener("el archivo no es el de esa entidad")
  }
  sectores <- registro_tabla("enaproce_sectores")
  cual <- match(normalizar_texto(leido$etiquetas), normalizar_texto(sectores$nombre))
  if (anyNA(cual)) {
    detener("trae un sector que no se reconoce: ", comillas(leido$etiquetas[is.na(cual)][1]))
  }
  estados <- inegi_estados()
  data.frame(
    ID_ENTIDAD = clave, NOMBRE_ENTIDAD = estados$nombre[match(clave, estados$clave)], ID_SECTOR = sectores$clave[cual],
    NOMBRE_SECTOR = sectores$nombre[cual], leido$datos, stringsAsFactors = FALSE
  )
}

# Error de un libro que no tiene la forma de siempre.
enaproce_detener_forma <- function(fila, tabla, clave, detalle) {
  # readxl lo dice en ingles
  if (grepl("^Sheet .* not found", detalle)) {
    detalle <- "el archivo no trae su hoja"
  }
  estados <- inegi_estados()
  detener(
    "No se pudo leer la tabla ", comillas(tabla), " de la base ", comillas(fila$base), " de ", fila$year,
    if (!is.null(clave)) paste0(" (", estados$nombre[match(clave, estados$clave)], ")"), ": ", sub("[.]$", "", detalle),
    ". Es posible que el INEGI haya cambiado el archivo; puedes reportarlo en ",
    "https://github.com/crenteriam/importinegi/issues"
  )
}

# Lee un cuadro en los libros que haga falta: uno, o el de cada entidad de `claves`. Si uno no se puede
# leer, se borra, para que no se vuelva a usar.
enaproce_leer_libros <- function(fila, libros, claves, cuadro) {
  partes <- lapply(seq_along(libros), function(i) {
    clave <- if (fila$base == "entidad") claves[i]
    tryCatch({
      leido <- enaproce_leer(leer_hoja_xlsx(libros[i], cuadro$tabla), cuadro)
      leido$datos <- if (is.null(clave)) enaproce_poner_corte(leido) else enaproce_poner_entidad(leido, clave)
      leido[c("datos", "notas")]
    }, error = function(e) {
      unlink(libros[i])
      enaproce_detener_forma(fila, cuadro$tabla, clave, conditionMessage(e))
    })
  })
  datos <- do.call(rbind, lapply(partes, `[[`, "datos"))
  rownames(datos) <- NULL
  list(datos = datos, notas = unique(unlist(lapply(partes, `[[`, "notas"))))
}

# Errores de los archivos ------------------------------------------------------------------------

# Pone la cifra correcta donde el libro trae la de otra variable. Sus indicadores tambien son de la
# otra, y quedan en NA. Si el INEGI corrige el libro, el valor ya no es el mismo y la funcion no lo
# toca. Devuelve la tabla y las filas del registro que se aplicaron.
enaproce_corregir <- function(datos, year, tabla) {
  lista <- registro_tabla("enaproce_correcciones")
  lista <- lista[lista$year == year & lista$tabla == tabla, , drop = FALSE]
  if (nrow(lista) == 0 || !"ID_ENTIDAD" %in% names(datos)) {
    return(list(datos = datos, corregidas = lista[0, , drop = FALSE]))
  }
  fila <- match(
    paste(lista$entidad, lista$sector, lista$variable), paste(datos$ID_ENTIDAD, datos$ID_SECTOR, datos$VARIABLE)
  )
  publicado <- as.numeric(lista$publicado)
  igual <- (abs(datos$VALOR[fila] - publicado) <= 1e-9 * abs(publicado)) %in% TRUE
  datos$VALOR[fila[igual]] <- as.numeric(lista$correcto[igual])
  datos[fila[igual], precision_columnas()] <- NA_real_
  list(datos = datos, corregidas = lista[igual, , drop = FALSE])
}

# Revisa que los indicadores de precision sean los de la cifra (ver precision_concuerda()). En las
# microempresas de 2015 no siempre lo son:
#
#   - En el cuadro 15, los limites de dos variables estan en otra unidad: un millon de veces mayores
#     o menores. Se pasan a la de la cifra.
#   - En el cuadro 16, los tres indicadores de 60 cifras son los de otra estimacion. Quedan en NA.
#
# Devuelve la tabla, las variables con los limites en otra unidad y cuantas cifras se quedan sin
# indicadores.
enaproce_revisar <- function(datos) {
  limites <- precision_columnas()[1:2]
  razon <- (datos[[limites[1]]] + datos[[limites[2]]]) / 2 / datos$VALOR
  mayores <- (abs(razon / 1e6 - 1) < 1e-4) %in% TRUE
  menores <- (abs(razon * 1e6 - 1) < 1e-4) %in% TRUE
  datos[mayores, limites] <- datos[mayores, limites] / 1e6
  datos[menores, limites] <- datos[menores, limites] * 1e6
  tiene <- !is.na(datos$VALOR) & !is.na(datos$COEFICIENTE_DE_VARIACION)
  suyos <- precision_concuerda(datos$VALOR, cbind(ESTIMACION = datos$VALOR, datos[precision_columnas()]))
  ajenos <- tiene & !suyos$coeficiente
  datos[ajenos, precision_columnas()] <- NA_real_
  list(datos = datos, escala = unique(datos$VARIABLE[mayores | menores]), ajenos = sum(ajenos))
}

# Avisos ------------------------------------------------------------------------------------------

# La forma de la tabla no es la del INEGI (regla A-11).
enaproce_avisar_forma <- function(fila, tablas) {
  varias <- length(tablas) > 1
  message(
    "El INEGI publica ", if (varias) "estas tablas" else paste("la tabla", comillas(tablas)), " en Excel, con una ",
    "columna por variable. enaproce() ", if (varias) "las" else "la", " devuelve con una fila por cifra, con sus ",
    "l\u00edmites de confianza y su coeficiente de variaci\u00f3n."
  )
  if (fila$year == 2015) {
    message(
      "El INEGI no da claves a las variables de 2015: enaproce() las arma como las de 2018, con la columna y el ",
      "n\u00famero de la tabla. La misma clave puede ser otra variable en 2018."
    )
  }
  invisible(NULL)
}

# Lo que hay que saber de la base (regla A-9), y si `estado` no elige nada (regla E-7).
enaproce_avisar_base <- function(fila, claves) {
  if (nzchar(fila$aviso)) {
    message(fila$aviso, ".")
  }
  if (fila$base != "entidad" && !is.null(claves)) {
    message(
      "La base ", comillas(fila$base), " solo trae datos de todo el pa\u00eds: se devuelve completa. Las cifras por ",
      "entidad est\u00e1n en `base = \"entidad\"`."
    )
  }
  invisible(NULL)
}

# Lo que puede cambiar un resultado, en las cifras que se devuelven (reglas A-9 y A-11).
enaproce_avisar_datos <- function(fila, tabla, leida) {
  escrita <- comillas(tabla)
  # Tres cuadros de 2018 tienen otras columnas en los libros de empresas grandes y por entidad: 15
  # claves son de una variable en unas bases y de otra en las demas
  if (fila$year == 2018 && fila$base %in% c("grandes", "entidad") && tabla %in% c("15", "19", "75")) {
    message(
      "En la tabla ", escrita, ", la misma clave puede ser otra variable en las bases \"tamano\" y \"sector\": ",
      "compara las descripciones antes de unirlas."
    )
  }
  variables <- function(cuales) unir_y(paste0("`", unique(cuales), "`"))
  for (corregidas in split(leida$corregidas, leida$corregidas$trae)) {
    estados <- inegi_estados()
    message(
      "En la tabla ", escrita, " de ", unir_y(estados$nombre[match(unique(corregidas$entidad), estados$clave)]),
      ", el archivo con la precisi\u00f3n trae en ", variables(corregidas$variable), " ", corregidas$trae[1],
      ". enaproce() pone las cifras del otro archivo del INEGI, que no trae la precisi\u00f3n: esos indicadores ",
      "quedan en NA."
    )
  }
  if (length(leida$escala) > 0) {
    message(
      "En la tabla ", escrita, ", los l\u00edmites de confianza de ", variables(leida$escala), " vienen en otra ",
      "unidad: enaproce() los pasa a la de la cifra."
    )
  }
  precision_avisar_ajenos(tabla, leida$ajenos)
  precision_avisar_bajas(tabla, leida$datos$COEFICIENTE_DE_VARIACION)
}

# Flujo de la funcion --------------------------------------------------------------------------------

enaproce_obtener <- function(year, base, estado, tabla) {
  bases <- enaproce_ediciones()
  if (nrow(bases) == 0) {
    detener("El registro de bases de datos no tiene los archivos de la ENAPROCE.")
  }
  year <- enaproce_validar_year(year, bases)
  base <- enaproce_validar_base(base, year, bases)
  fila <- bases[bases$year == year & bases$base == base, , drop = FALSE]
  tabla <- enaproce_validar_tabla(tabla, fila, estado)
  cuadros <- enaproce_cuadros(fila)
  if (identical(tabla, "indice")) {
    return(enaproce_indice(cuadros))
  }
  claves <- enaproce_validar_estado(estado, fila)
  requiere_paquete("readxl")
  libros <- enaproce_descargar(fila, claves)

  leidas <- lapply(tabla, function(cual) {
    leido <- enaproce_leer_libros(fila, libros, claves, cuadros[match(cual, cuadros$tabla), , drop = FALSE])
    corregido <- enaproce_corregir(leido$datos, year, cual)
    c(enaproce_revisar(corregido$datos), corregido["corregidas"], leido["notas"])
  })

  enaproce_avisar_forma(fila, tabla)
  enaproce_avisar_base(fila, claves)
  resultado <- stats::setNames(vector("list", length(tabla)), tabla)
  for (i in seq_along(tabla)) {
    enaproce_avisar_datos(fila, tabla[i], leidas[[i]])
    datos <- leidas[[i]]$datos
    if (length(leidas[[i]]$notas) > 0) {
      attr(datos, "nota") <- leidas[[i]]$notas
    }
    resultado[[i]] <- datos
  }
  if (length(resultado) == 1) {
    resultado <- resultado[[1]]
  }
  attr(resultado, "fuente") <- fila$url
  resultado
}
