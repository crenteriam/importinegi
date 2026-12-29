#' Encuesta Nacional Agropecuaria (ENA)
#'
#' Descarga los resultados de la Encuesta Nacional Agropecuaria (ENA), desde la de 2012, de todo el país y por entidad federativa, y los devuelve como data.frame.
#'
#' La ENA estima, con una muestra de unidades de producción, la superficie y la producción de los principales cultivos, las existencias de animales, la mano de obra, los problemas de las unidades y las características de sus productores. El INEGI la levanta entre un Censo Agropecuario y otro (ver \code{\link{ca}}). No publica sus microdatos: publica tablas de resultados, que son las que descarga la función.
#'
#' Los datos agrícolas van de octubre del año anterior a septiembre del año de la edición, y las existencias de animales son las del 30 de septiembre. La producción de 2025 incluye la cosecha esperada hasta marzo de 2026.
#'
#' El argumento \code{tabla} elige lo que se devuelve:
#' \describe{
#'   \item{Una o varias claves}{Las tablas de resultados, con la clave del INEGI: por ejemplo, \code{"agricola_entidad"} en 2014, \code{"ent_agri03"} en 2017, \code{"nac_agri01"} en 2019 y \code{"agr01"} en 2025. Las claves cambian de una edición a otra.}
#'   \item{\code{"indice"}}{La clave, el contenido, el tema y los niveles de cada tabla, y si trae la precisión de sus cifras. No se descarga.}
#'   \item{\code{"diccionario"}}{La descripción de cada columna de las tablas de 2012 y 2014. Desde 2017, cada fila trae la de su cifra.}
#' }
#'
#' \code{bases_importinegi("ena")} lista las ediciones disponibles, con el número de tablas de cada una. El INEGI publica otras 62 tablas solo en Excel, 58 de 2019 y cuatro de 2014, y la función no las descarga: están en los tabulados de la página de cada edición, como \url{https://www.inegi.org.mx/programas/ena/2019/}.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea. Descarga el archivo de la edición (2.1 MB el mayor) y, si hace falta, el tabulado en Excel de cada tabla. Lo descargado se conserva durante la sesión de R. Requiere conexión a internet.
#'
#' El paquete \pkg{rENA}, de análisis de redes epistémicas, tiene una función con el mismo nombre. Si se cargan los dos, \code{importinegi::ena()} pide siempre la de este.
#'
#' @section Entidades federativas:
#' El INEGI publica cada edición en un solo archivo, con todo el país. El argumento \code{estado} conserva las filas de las entidades indicadas en las tablas que las traen. Las demás solo tienen datos nacionales: se devuelven completas, con un aviso. La columna \code{NIVELES} del índice dice cuáles son.
#'
#' Cada cultivo trae solo las entidades donde la muestra es representativa, y por eso no suman el total del país.
#'
#' @section Precisión de las cifras:
#' Las cifras son estimaciones. La mayoría de las tablas trae, para cada una, sus límites de confianza, de 95 %, y su coeficiente de variación, en porcentaje. La columna \code{PRECISION} del índice dice cuáles son. El INEGI no publica esos indicadores para las aves, que capta sobre todo entre grandes productores y sin muestra probabilística, ni, en 2017, para las tablas forestales y las de agricultura protegida.
#'
#' Desde 2017, esos indicadores solo están en Excel. La función los toma del tabulado y los agrega en las columnas \code{LIMITE_DE_CONFIANZA_INFERIOR}, \code{LIMITE_DE_CONFIANZA_SUPERIOR} y \code{COEFICIENTE_DE_VARIACION}. Para eso requiere el paquete \code{readxl}.
#'
#' El INEGI pide usar con cautela las cifras con un coeficiente de variación de 30 % o más. La función avisa cuántas hay en cada tabla.
#'
#' @section Diferencias con los archivos del INEGI:
#' La función avisa con un mensaje cuando una tabla no sale como la publica el INEGI:
#' \describe{
#'   \item{Columnas agregadas}{Los indicadores de precisión y, hasta 2019, la clave de la entidad (\code{CVE_ENT}). En la tabla \code{"mun_agri13"} de 2017, también la del municipio (\code{CVE_MUN}).}
#'   \item{Datos corregidos}{En 16 tablas, los datos abiertos traen cifras o nombres equivocados, o un 0 donde no hay dato. La función pone lo que dice el tabulado en Excel. En 2012 y 2014, por ejemplo, los datos abiertos llaman "Ciudad de México" al Estado de México.}
#'   \item{Errores que se conservan}{En cinco tablas de 2012 y 2014, el tabulado trae el mismo error. La cifra se queda como está.}
#'   \item{Precisión de otra cifra}{El INEGI publica, para 301 cifras de 2017, indicadores que no les corresponden. Esos quedan en \code{NA}.}
#'   \item{Tablas que solo están en Excel}{\code{"agr26b"}, \code{"gan02b"}, \code{"gan08b"} y \code{"prob02b"}, de 2025, se leen del tabulado y toman las columnas de las demás.}
#' }
#' El archivo de 2025 trae cada cifra una sola vez, y en él a 20 tablas les falta algún total. La función lo repite, para que cada tabla lleve las mismas cifras que su tabulado.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas, y la forma cambia con la edición. En 2012 y 2014, cada variable es una columna, y cada fila, la cifra, uno de sus límites o su coeficiente, según \code{TIPO_DATO}; en los cultivos por entidad, cada fila es una cifra, y los límites y el coeficiente son columnas. Desde 2017, todas las tablas tienen una fila por cifra (\code{VALOR}), y las demás columnas dicen de qué es.
#'
#' Las claves y los nombres son texto, y las cifras, números. La clave \code{"00"} es el país. \code{NA} indica un dato que no hay o que la muestra no alcanza para estimar.
#'
#' Los porcentajes de una tabla pueden sumar más de 100, porque una unidad de producción puede declarar varios conceptos. El archivo de 2019 omite totales en 38 tablas, como la suma del riego y el temporal, y la función no los calcula. Las ediciones no son comparables sin más: cambian las tablas, los cultivos y lo que se cuenta. La producción de 2019, por ejemplo, incluye la agricultura protegida (invernaderos y otros), y la de 2025, solo la de cielo abierto.
#'
#' @param year Año de la edición en formato numérico. Es obligatorio. Los años disponibles, desde 2012, se consultan con \code{bases_importinegi("ena")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. La función descarga la tabla de todo el país y conserva las filas de las entidades indicadas. Por omisión, todo el país.
#' @param tabla Tabla o tablas que se devuelven, con la clave del INEGI, o bien \code{"indice"} o \code{"diccionario"}. Es obligatoria. La clave se puede escribir de varias formas: en 2017, \code{"ent_agri03"} y \code{"ena17_ent_agri03"} son la misma.
#'
#' @examples
#'
#' # Consulta las ediciones disponibles, sin descargar nada
#' ediciones = bases_importinegi("ena")
#'
#' # Consulta las tablas de la edición de 2025, sin descargar nada
#' indice = ena(2025, tabla = "indice")
#'
#' \dontrun{
#' # Descarga la superficie y la producción de los cultivos anuales
#' anuales = ena(year = 2025, tabla = "agr01")
#'
#' # Descarga las de Sinaloa
#' sinaloa = ena(2025, estado = "Sinaloa", tabla = "agr01")
#'
#' # Conserva las cifras con precisión alta o moderada
#' precisas = subset(sinaloa, COEFICIENTE_DE_VARIACION < 30)
#'
#' # Descarga dos tablas y extrae una
#' tablas = ena(2017, tabla = c("cria01", "ent_cria02"))
#' bovinos = tablas[["ent_cria02"]]
#'
#' # Descarga los cultivos por entidad de 2014 y la descripción de sus columnas
#' cultivos14 = ena(2014, tabla = "agricola_entidad")
#' diccionario = ena(2014, tabla = "diccionario")
#'
#' # Consulta las notas de la tabla y la dirección de los archivos
#' attr(sinaloa, "nota")
#' attr(sinaloa, "fuente")
#' }
#' @return Un data.frame o, con varias tablas, una lista con un data.frame por tabla. El atributo \code{"nota"} de cada tabla contiene las notas del INEGI, si las hay, y el atributo \code{"fuente"} del resultado, la dirección de los archivos descargados.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las ediciones disponibles y cuánto pesan. \code{\link{ca}} para el Censo Agropecuario. \code{\link{catalogo_inegi}} para la documentación de la encuesta en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("encuesta-agropecuaria")} explica la función con ejemplos.
#' @export

ena <- function(year, estado = NULL, tabla) {
  ena_obtener(if (missing(year)) NULL else year, estado, if (missing(tabla)) NULL else tabla)
}

# Encuesta Nacional Agropecuaria -----------------------------------------------------
#
# El INEGI publica cinco ediciones en datos abiertos: 2012, 2014, 2017, 2019 y 2025. Son
# resultados del pais y de las entidades; no hay microdatos. La forma se reviso el 28 de
# diciembre de 2026, en los cinco zip y en los 671 tabulados en Excel.
#
#   - 2012 y 2014: diez y cinco tablas anchas, cada una en un CSV. Cada columna es una
#     variable y cada fila, una medida (estimacion, limites de confianza y coeficiente de
#     variacion). En las de cultivos por entidad, las medidas son columnas.
#   - 2017, 2019 y 2025: un CSV largo, donde cada fila es una celda de un tabulado de Excel
#     (en 2017, los forestales van en otro). `tabla` es la clave del tabulado, y el registro
#     dice como se reconocen sus filas.
#
# Desde 2017, el CSV no dice que tan precisa es cada cifra: los limites y el coeficiente de
# variacion solo estan en Excel, en un tabulado aparte o en otra hoja del mismo. La funcion
# los agrega. En 2017 y 2019, el CSV sigue el orden de las celdas del tabulado; en 2025, no,
# y la pareja se encuentra por el valor, que tiene al menos once cifras. Ademas, el CSV de 2025
# trae cada cifra una sola vez: el registro da a cada tabla tambien los totales que su tabulado
# repite de otra. El de 2019 omite casi todos los totales, y la funcion no los calcula.
#
# Los CSV de las cinco ediciones traen errores que los tabulados no tienen. Estan en el
# registro, celda por celda, con la cifra del tabulado (ena_corregir()).
#
# Que tablas hay, donde estan sus filas y que se corrige sale del registro (ena_tablas.csv,
# ena_correcciones.csv y ena_solo_excel.csv, en data-raw). Las notas al pie de los tabulados
# estan en el paquete (`ena_interno`). Todo lo rehace data-raw/ena.R, que sirve tambien para las
# ediciones que sigan.

# Tablas en el registro ----------------------------------------------------------------

# Una fila por tabla, en el orden del INEGI. Las columnas:
#
#   year, tabla     Edicion y clave, como se escribe en `tabla`.
#   titulo, tema    Lo que muestra el indice.
#   niveles         Areas que trae: "nacional", "entidad" y "municipio".
#   archivo         Ruta del CSV dentro del zip.
#   filtro          Que filas del CSV son de la tabla: "COLUMNA: valor | valor; COLUMNA: valor".
#                   Vacio si son todas.
#   entidad         Columna del CSV donde esta la entidad. Vacia si la tabla es del pais.
#   tabulado, bytes Direccion y tamaño del Excel que hace falta. Vacios si basta el CSV.
#   celdas          Donde esta cada cifra en ese Excel (ver ena_casar()).
#   precision       "si" si la tabla lleva limites de confianza y coeficiente de variacion.
#   correccion      Por que se corrige la tabla, como lo dice el mensaje.
#   aviso           Lo que hay que saber antes de usarla (regla A-9).
#   aviso_en        En que filas, como `filtro`. Vacia si es toda la tabla.
ena_tablas <- function() {
  tablas <- registro_tabla("ena_tablas")
  tablas[registro_se_lee("ena", tablas$year), , drop = FALSE]
}

ena_nombre <- function(year) {
  paste("Encuesta Nacional Agropecuaria", year, recycle0 = TRUE)
}

# TRUE en las ediciones de tablas anchas. Las que sigan seran largas, como la de 2025.
ena_es_ancha <- function(year) {
  year %in% c(2012L, 2014L)
}

ena_niveles_de <- function(fila) {
  strsplit(fila$niveles, " ", fixed = TRUE)[[1]]
}

# Zip de los datos abiertos: uno por edicion.
ena_archivos <- function() {
  registro <- registro_inegi()
  filas <- registro[registro$proyecto %in% "ena" & registro$formato %in% "csv", , drop = FALSE]
  data.frame(year = as.integer(filas$edicion), url = registro_url(filas), bytes = filas$bytes, stringsAsFactors = FALSE)
}

# La ENA con la forma de bases_importinegi(): una fila por edicion.
ena_bases <- function() {
  tablas <- ena_tablas()
  archivos <- ena_archivos()
  years <- intersect(sort(unique(archivos$year)), tablas$year)
  veces <- length(years)
  data.frame(
    proyecto = rep("ena", veces),
    year = years,
    modulo = rep(NA_character_, veces),
    base = rep("resultados", veces),
    descripcion = paste0(
      ena_nombre(years), rep(" (", veces), vapply(years, function(year) sum(tablas$year == year), integer(1)),
      rep(" tablas)", veces)
    ),
    tablas = rep(NA_character_, veces),
    cobertura = rep("nacional", veces),
    formato = rep("csv", veces),
    # Con un decimal; con dos, si el tamaño se redondearia a cero (regla I-18)
    tamano_mb = vapply(years, function(year) {
      megas <- sumar_bytes(archivos$bytes[archivos$year == year]) / 1024^2
      round(megas, if (megas < 0.05) 2 else 1)
    }, numeric(1)),
    stringsAsFactors = FALSE
  )
}

# `tabla = "indice"`: las tablas de una edicion, con lo que contiene cada una.
ena_indice <- function(propias) {
  data.frame(
    TABLA = propias$tabla,
    CONTENIDO = propias$titulo,
    TEMA = propias$tema,
    NIVELES = gsub(" ", ", ", propias$niveles, fixed = TRUE),
    PRECISION = propias$precision == "si",
    stringsAsFactors = FALSE
  )
}

# Validacion de los argumentos ------------------------------------------------------------

ena_validar_year <- function(year, tablas) {
  validar_year(year, tablas$year, "ena", nota = function(numero) {
    if (numero %in% ca_tablas()$year) {
      paste0("En ", numero, " se levant\u00f3 el Censo Agropecuario: ca(", numero, "). ")
    } else {
      ""
    }
  })
}

# Escribe la clave de una tabla como el registro: "ena17_ent_agri03", "ENT_AGRI03" y la del
# tabulado con su precision, "ena17_ent_ipagri03", son "ent_agri03".
ena_clave_tabla <- function(valor) {
  texto <- gsub("[ -]", "_", trimws(tolower(texto_sin_acento(as.character(valor)))))
  texto <- sub("^(ena_?([0-9]{2}|[0-9]{4})_|tr_)", "", texto)
  sub("(^|_)ip", "\\1", texto)
}

ena_especiales <- function() {
  c("indice", "diccionario")
}

ena_como_indice <- function(year, propias) {
  paste0(
    "La ENA de ", year, " tiene ", nrow(propias), " tablas: ena(", year,
    ", tabla = \"indice\") da la clave y el contenido de cada una."
  )
}

ena_es_tabla <- function(valor, propias) {
  ena_clave_tabla(valor) %in% propias$tabla || normalizar_texto(valor) %in% ena_especiales()
}

# Claves de las tablas pedidas, sin repetir, o "indice" o "diccionario". Es obligatoria: la
# mayoria de las veces que falta es porque se escribio en el lugar de `estado`.
ena_validar_tabla <- function(tabla, year, estado, tablas) {
  propias <- tablas[tablas$year == year, , drop = FALSE]
  indice <- ena_como_indice(year, propias)
  if (is.null(tabla) || length(tabla) == 0 || anyNA(tabla)) {
    pista <- if (length(estado) == 1 && !is.na(estado) && ena_es_tabla(estado, propias)) {
      escrita <- comillas(as.character(estado))
      paste0(" Si ", escrita, " es la tabla, va en `tabla`: ena(", year, ", tabla = ", escrita, ").")
    }
    detener("Falta indicar la tabla en `tabla`. ", indice, pista)
  }
  especial <- intersect(normalizar_texto(tabla), ena_especiales())
  if (length(especial) > 0) {
    if (length(unique(normalizar_texto(tabla))) > 1) {
      detener("`tabla = ", comillas(especial[1]), "` se pide sola, sin otras tablas.")
    }
    return(especial)
  }
  claves <- ena_clave_tabla(tabla)
  ajena <- which(!claves %in% propias$tabla)
  if (length(ajena) > 0) {
    ena_tabla_ajena(as.character(tabla[ajena[1]]), year, tablas, indice)
  }
  unique(claves)
}

# Error de una tabla que no esta en la edicion pedida. Dice por que: solo esta en Excel, es
# de otra edicion, es una entidad o no existe. Si le falta el prefijo ("agri01" por
# "nac_agri01", en 2019), sugiere la completa.
ena_tabla_ajena <- function(valor, year, tablas, indice) {
  escrita <- comillas(valor)
  clave <- ena_clave_tabla(valor)
  solo_excel <- registro_tabla("ena_solo_excel")
  if (clave %in% solo_excel$tabla[solo_excel$year == year]) {
    detener(
      "El INEGI publica la tabla ", escrita, " de ", year, " solo en Excel, y ena() no la descarga. Est\u00e1 en los ",
      "tabulados de https://www.inegi.org.mx/programas/ena/", year, "/."
    )
  }
  completas <- tablas$tabla[tablas$year == year & endsWith(tablas$tabla, paste0("_", clave))]
  if (nzchar(clave) && length(completas) > 0) {
    indice <- paste0("\u00bfQuisiste decir ", enumerar(completas), "? ", indice)
  }
  otras <- setdiff(sort(unique(tablas$year[tablas$tabla == clave])), year)
  if (length(otras) > 0) {
    detener(
      "`tabla = ", escrita, "` es de la edici\u00f3n de ", paste(otras, collapse = " y de la de "),
      ": las claves cambian de una edici\u00f3n a otra. ", indice
    )
  }
  if (grepl("[[:alpha:]]", valor) && !is.null(tryCatch(estado_clave(valor), error = function(e) NULL))) {
    detener(
      "`tabla = ", escrita, "` no es una tabla. Si es la entidad, va en `estado`: estado = ", escrita, ". ", indice
    )
  }
  detener("`tabla = ", escrita, "` no est\u00e1 en la edici\u00f3n de ", year, ". ", indice)
}

# Claves de las entidades pedidas, o NULL si es todo el pais.
ena_validar_estado <- function(estado, year, propias) {
  if (is.null(estado)) {
    return(NULL)
  }
  claves <- estados_claves(estado, resolver = function(valor) {
    tryCatch(estado_clave(valor), error = function(e) {
      if (ena_es_tabla(valor, propias)) {
        detener(
          "`estado = ", comillas(valor), "` no es una entidad. Si es la tabla, va en `tabla`: ena(", year,
          ", tabla = ", comillas(valor), ")."
        )
      }
      stop(e)
    })
  })
  if (identical(claves, "00")) NULL else claves
}

# Descarga -------------------------------------------------------------------------------------

# Archivos que hacen falta para leer unas tablas: el zip de la edicion, que es pequeño (2.1 MB
# el mayor), y el Excel de cada tabla que lo necesita. Se conservan durante la sesion o, si el
# usuario la activo, en la copia local.
ena_partes <- function(year, filas) {
  archivos <- ena_archivos()
  zip <- archivos[archivos$year == year, , drop = FALSE]
  if (nrow(zip) != 1) {
    detener(
      "El registro de bases de datos (", registro_generado(), ") no tiene el archivo de datos abiertos de la ENA de ",
      year, "."
    )
  }
  excel <- filas[nzchar(filas$tabulado), , drop = FALSE]
  partes <- data.frame(
    url = c(zip$url, inegi_url(excel$tabulado)[nzchar(excel$tabulado)]), bytes = c(zip$bytes, excel$bytes),
    stringsAsFactors = FALSE
  )
  partes <- partes[!duplicated(partes$url), , drop = FALSE]
  carpeta <- if (inegi_cache()) file.path(inegi_cache_dir(), "ena") else file.path(tempdir(), "importinegi", "ena")
  partes$local <- file.path(carpeta, basename(partes$url))
  partes
}

# Descarga lo que falta y devuelve ena_partes(). `claves` son las entidades que se conservan.
ena_descargar <- function(year, filas, claves) {
  partes <- ena_partes(year, filas)
  faltan <- !vapply(partes$local, function(local) file.exists(local) && zip_completo(local), logical(1))
  que <- paste("la", ena_nombre(year))
  if (!any(faltan)) {
    message("Usando la copia local de ", que, ".")
    return(partes)
  }
  tamano <- tamano_texto(partes$bytes[faltan])
  if (!is.null(claves) && any(nzchar(filas$entidad))) {
    avisar_archivo_nacional(que, claves, tamano, sum(faltan))
  } else {
    message("Descargando ", que, " (", tamano, ") ...")
  }
  for (i in which(faltan)) {
    inegi_descargar(partes$url[i], destino = partes$local[i], silencioso = TRUE, cache = FALSE)
  }
  partes
}

# Lectura ---------------------------------------------------------------------------------------

# Error de un archivo que no tiene la forma de siempre.
ena_detener_forma <- function(fila, detalle) {
  detener(
    "No se pudo leer la tabla ", comillas(fila$tabla), " de ", fila$year, ": ", sub("[.]$", "", detalle), ". ",
    "Es posible que el INEGI haya cambiado el archivo; puedes reportarlo en ",
    "https://github.com/crenteriam/importinegi/issues"
  )
}

# Lee un CSV del zip de la edicion, con todas sus columnas como texto.
ena_leer_csv <- function(zip, archivo) {
  carpeta <- inegi_descomprimir(zip, anidados = FALSE, archivos = archivo)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  datos <- leer_csv(file.path(carpeta, archivo))
  names(datos) <- trimws(names(datos))
  datos
}

# Texto para comparar valores del registro con los del CSV: sin acentos, mayusculas ni
# espacios de mas. Conserva los signos, que distinguen variables ("JORN<18").
ena_comparable <- function(x) {
  trimws(gsub("[[:space:]]+", " ", tolower(texto_sin_acento(x))))
}

# TRUE en las filas que cumplen un filtro del registro (ver `filtro` en ena_tablas()).
ena_cumplen <- function(datos, filtro) {
  filas <- rep(TRUE, nrow(datos))
  for (condicion in strsplit(filtro, "; ", fixed = TRUE)[[1]]) {
    columna <- sub(":.*$", "", condicion)
    if (!columna %in% names(datos)) {
      detener("el archivo no tiene la columna ", columna)
    }
    buscados <- ena_comparable(strsplit(sub("^[^:]*: ", "", condicion), " | ", fixed = TRUE)[[1]])
    hay <- unique(datos[[columna]])
    filas <- filas & datos[[columna]] %in% hay[ena_comparable(hay) %in% buscados]
  }
  filas
}

# Filas del CSV que son de una tabla.
ena_filtrar <- function(datos, filtro) {
  datos <- datos[ena_cumplen(datos, filtro), , drop = FALSE]
  if (nrow(datos) == 0) {
    detener("el archivo no trae sus filas")
  }
  rownames(datos) <- NULL
  datos
}

# Pone las cifras y los nombres de los tabulados donde el CSV esta mal. El registro dice la
# fila de la tabla, la columna, lo que trae el CSV y lo correcto. Si el INEGI corrige el
# archivo, el valor ya no es el mismo y la funcion no lo toca. Devuelve la tabla y las filas
# que cambiaron.
ena_corregir <- function(datos, fila) {
  lista <- registro_tabla("ena_correcciones")
  suya <- lista$year == fila$year & lista$tabla == fila$tabla & as.integer(lista$fila) <= nrow(datos)
  lista <- lista[suya, , drop = FALSE]
  corregidas <- rep(FALSE, nrow(datos))
  for (columna in intersect(unique(lista$columna), names(datos))) {
    celdas <- lista[lista$columna == columna, , drop = FALSE]
    donde <- as.integer(celdas$fila)
    hay <- datos[[columna]][donde]
    hay[is.na(hay)] <- ""
    igual <- hay == celdas$publicado
    correcto <- celdas$correcto
    correcto[!nzchar(correcto)] <- NA_character_
    datos[[columna]][donde[igual]] <- correcto[igual]
    corregidas[donde[igual]] <- TRUE
  }
  list(datos = datos, corregidas = corregidas)
}

# Columnas que son texto. Las demas son numeros, sin depender de los datos (regla C-3).
ena_textos <- function() {
  c(
    "TIPO_DATO", "ENTIDAD", "CULTIVO", "ESTATUS", paste0("AGRUPACION", 1:5), "DESCRIPCION", "TABULADO",
    "AREA_GEOGRAFICA", "TEMA", "SUBTEMA", "VARIABLE", "DENOMINACION", "UNIDAD_MEDIDA", "CVEGEO", "CVE_ENT", "CVE_MUN",
    "NOM_ENT", "NEM_VAR", "UNID_MED", "NOM_CULT", "TEMATICA"
  )
}

ena_numeros <- function(datos) {
  for (columna in setdiff(names(datos), ena_textos())) {
    valores <- datos[[columna]]
    numeros <- suppressWarnings(as.numeric(valores))
    ilegibles <- which(!is.na(valores) & is.na(numeros))
    if (length(ilegibles) > 0) {
      detener("la columna ", columna, " trae un valor que no es un n\u00famero: ", comillas(valores[ilegibles[1]]))
    }
    datos[[columna]] <- numeros
  }
  datos
}

# En estas tablas de 2012 y 2014, una estimacion de 0 con limites de 0 es un dato que falta:
# "se presenta 0 o vacio debido a que estadisticamente es insuficiente para la estimacion",
# dicen los metadatos del INEGI. En las demas, el 0 es una cifra. Devuelve la tabla y las filas
# donde un 0 paso a NA.
ena_sin_dato <- function(datos, fila) {
  con_ceros <- c(
    "agricola_ent_estimacion", "agricola_nac_estimacion", "pecuaria_ent_estimacion", "pecuaria_ent_existencias",
    "agricola_entidad", "agricola_nacional"
  )
  vacias <- rep(FALSE, nrow(datos))
  medidas <- setdiff(names(datos), ena_textos())
  if (!ena_es_ancha(fila$year) || !fila$tabla %in% con_ceros) {
    return(list(datos = datos, vacias = vacias))
  }
  if ("TIPO_DATO" %in% names(datos)) {
    # Cada estimacion son cuatro filas: la cifra, los dos limites y el coeficiente
    grupo <- (seq_len(nrow(datos)) - 1) %/% 4
    for (columna in medidas) {
      ceros <- stats::ave(as.numeric(datos[[columna]] %in% 0), grupo, FUN = min) == 1
      datos[[columna]][ceros] <- NA
      vacias <- vacias | ceros
    }
  } else {
    vacias <- Reduce(`&`, lapply(datos[setdiff(medidas, "ESTIMACION")], function(x) x %in% 0))
    datos[vacias, medidas] <- NA
  }
  list(datos = datos, vacias = vacias)
}

# Claves de las areas ------------------------------------------------------------------------------

# Clave de la entidad de cada fila, por su nombre. "00" es el pais, que en 2017 viene sin
# nombre; "Resto de entidades" no tiene clave. Un cuadro de 2017 corta "Veracruz de Ignacio de
# la Llave".
ena_entidad <- function(nombres) {
  unicos <- unique(nombres)
  claves <- vapply(unicos, function(nombre) {
    if (is.na(nombre)) {
      "00"
    } else if (startsWith(normalizar_texto(nombre), "resto de")) {
      NA_character_
    } else {
      estado_clave(sub("^Veracruz de Ignacio de la$", "Veracruz", nombre))
    }
  }, character(1), USE.NAMES = FALSE)
  claves[match(nombres, unicos)]
}

# Clave del municipio de cada fila del cuadro municipal de 2017, que solo trae el nombre, cortado
# a 26 letras. El tabulado tiene los mismos municipios, en el mismo orden, con su clave y el
# nombre cortado a 20 ("01 006 Pabellon de Artea ..."). "000" son los totales.
ena_municipio <- function(datos, hoja) {
  nombre <- datos$AGRUPACION3
  con <- !is.na(nombre)
  llave <- paste(datos$AGRUPACION2, nombre)
  inicio <- con & (c(NA_character_, llave[-length(llave)]) != llave) %in% TRUE
  renglones <- hoja[!is.na(hoja[, 2]) & grepl("^[0-9]{3} ", hoja[, 2]), 1:2, drop = FALSE]
  areas <- unique(paste(substr(renglones[, 1], 1, 2), renglones[, 2]))
  propias <- ena_comparable(nombre[inicio])
  suyas <- ena_comparable(sub(" [.]{3}$", "", substring(areas, 8)))
  if (length(areas) != sum(inicio) || !all(startsWith(propias, suyas) | startsWith(suyas, propias))) {
    detener("los municipios del tabulado no son los del archivo")
  }
  clave <- rep("000", nrow(datos))
  clave[con] <- substr(areas, 4, 6)[cumsum(inicio)[con]]
  clave
}

# Precision -----------------------------------------------------------------------------------------

ena_indicadores <- function() {
  c("LIMITE_DE_CONFIANZA_INFERIOR", "LIMITE_DE_CONFIANZA_SUPERIOR", "COEFICIENTE_DE_VARIACION")
}

# Hoja de un Excel, como una matriz de textos donde el renglon y la columna son los de Excel. Si no
# se dice cual, es la de la precision, que lleva "ip" en el nombre ("ena2025_ipagr01"), o la primera.
ena_hoja <- function(archivo, cual = NULL) {
  cual <- cual %||% c(grep("_ip", readxl::excel_sheets(archivo), ignore.case = TRUE), 1L)[1]
  hoja <- as.data.frame(suppressMessages(readxl::read_excel(
    archivo, sheet = cual, range = readxl::cell_limits(c(1, 1), c(NA, NA)), col_names = FALSE, col_types = "text",
    .name_repair = "minimal"
  )), stringsAsFactors = FALSE)
  names(hoja) <- paste0("V", seq_along(hoja))
  hoja <- as.matrix(texto_ordenar(hoja))
  dimnames(hoja) <- NULL
  hoja
}

# Cifras de una hoja de precision, con sus indicadores: las columnas del encabezado que dicen
# "Estimado" y las que las siguen (error estandar, limites y coeficiente de variacion; en 2014,
# sin el error). Devuelve las columnas, los renglones con datos y una funcion que da los cuatro
# valores de unas celdas.
ena_estimaciones <- function(hoja) {
  titulos <- matrix(normalizar_texto(hoja), nrow(hoja))
  arriba <- seq_len(min(17, nrow(hoja)))
  dice <- matrix(titulos[arriba, ] %in% c("estimado", "estimada", "estimacion", "valor estimado"), length(arriba))
  columnas <- which(colSums(dice) > 0)
  if (length(columnas) == 0) {
    detener("el tabulado no tiene el encabezado esperado")
  }
  con_error <- any(startsWith(titulos[arriba, columnas[1] + 1], "error"), na.rm = TRUE)
  numeros <- matrix(suppressWarnings(as.numeric(hoja)), nrow(hoja))
  # Un renglon con datos tiene etiqueta y, en alguna de esas columnas, una cifra o "NA"
  datos <- !is.na(numeros) | hoja %in% c("NA", "NA*", "*", "ND", "-")
  dim(datos) <- dim(hoja)
  etiqueta <- rowSums(!is.na(hoja[, seq_len(columnas[1] - 1), drop = FALSE])) > 0
  renglones <- which(etiqueta & rowSums(datos[, columnas, drop = FALSE]) > 0)
  renglones <- renglones[renglones > max(which(rowSums(dice) > 0))]
  leer <- function(celdas, todas = columnas) {
    # Una cifra seguida de otra no tiene indicadores (la agricultura protegida de 2017)
    siguiente <- vapply(celdas[, 2], function(columna) min(c(todas[todas > columna], Inf)), numeric(1))
    tiene <- siguiente - celdas[, 2] >= 4
    tomar <- function(salto, si = tiene) {
      columna <- celdas[, 2] + salto
      ifelse(si & columna <= ncol(numeros), numeros[cbind(celdas[, 1], pmin(columna, ncol(numeros)))], NA_real_)
    }
    stats::setNames(
      data.frame(tomar(0, TRUE), tomar(con_error + 1), tomar(con_error + 2), tomar(con_error + 3)),
      c("ESTIMACION", ena_indicadores())
    )
  }
  list(columnas = columnas, renglones = renglones, leer = leer)
}

# Numero de una columna de Excel: "A" es 1 y "AA", 27.
ena_columna_excel <- function(letras) {
  vapply(strsplit(letras, "", fixed = TRUE), function(letra) {
    sum(match(letra, LETTERS) * 26^(rev(seq_along(letra)) - 1))
  }, numeric(1))
}

# Celdas del tabulado en el orden del CSV. La regla del registro dice como se recorren: "filas"
# (renglon por renglon) o "columnas" y, si no son todas, las columnas y los renglones:
# "columnas G,L,Q 13-24; columnas AA 13-24".
ena_celdas <- function(regla, hoja) {
  tramos <- lapply(strsplit(regla, "; ", fixed = TRUE)[[1]], function(tramo) {
    partes <- strsplit(tramo, " ", fixed = TRUE)[[1]]
    columnas <- hoja$columnas
    renglones <- hoja$renglones
    for (parte in partes[-1]) {
      if (grepl("^[A-Z]", parte)) {
        columnas <- ena_columna_excel(strsplit(parte, ",", fixed = TRUE)[[1]])
      } else {
        limites <- as.numeric(strsplit(paste0(parte, "-Inf"), "-+")[[1]][1:2])
        renglones <- renglones[renglones >= limites[1] & renglones <= limites[2]]
      }
    }
    if (partes[1] == "filas") {
      cbind(rep(renglones, each = length(columnas)), rep(columnas, length(renglones)))
    } else {
      cbind(rep(renglones, length(columnas)), rep(columnas, each = length(renglones)))
    }
  })
  do.call(rbind, tramos)
}

# Pareja de cada fila en el tabulado: la estimacion y sus indicadores. `celdas`, en el registro,
# dice como se encuentra:
#
#   "filas...", "columnas..."  Por el orden (2017 y 2019, ver ena_celdas()).
#   "valor"                    Por la cifra (2025).
#   "limites"                  Por los limites de confianza (cultivos por entidad de 2014, donde
#                              el CSV trae los limites y no la estimacion).
#
# Si mas de una de cada diez cifras no tiene pareja, el tabulado es otro y la lectura se detiene:
# hoy no la tienen 3 de 18,964.
ena_casar <- function(datos, regla, hoja) {
  estimaciones <- ena_estimaciones(hoja)
  limites <- ena_indicadores()[1:2]
  if (!regla %in% c("valor", "limites")) {
    celdas <- ena_celdas(regla, estimaciones)
    if (nrow(celdas) != nrow(datos)) {
      detener("el tabulado tiene ", nrow(celdas), " cifras, y el archivo, ", nrow(datos))
    }
    parejas <- estimaciones$leer(celdas, sort(unique(c(estimaciones$columnas, celdas[, 2]))))
  } else {
    todas <- estimaciones$leer(ena_celdas("filas", estimaciones))
    cual <- if (regla == "valor") {
      vapply(datos$VALOR, function(valor) {
        which(abs(todas$ESTIMACION - valor) <= 1e-10 * max(1, abs(valor)))[1]
      }, integer(1))
    } else {
      mapply(function(inferior, superior) {
        which(abs(todas[[limites[1]]] - inferior) <= 0.06 & abs(todas[[limites[2]]] - superior) <= 0.06)[1]
      }, datos[[limites[1]]], datos[[limites[2]]])
    }
    parejas <- todas[cual, , drop = FALSE]
    rownames(parejas) <- NULL
  }
  cifra <- if (regla == "limites") datos[[limites[2]]] else datos$VALOR
  pareja <- if (regla == "limites") parejas[[limites[2]]] else parejas$ESTIMACION
  if (mean(!ena_es_la_misma(cifra, pareja)[!is.na(cifra)]) > 0.1) {
    detener("sus cifras no son las del tabulado")
  }
  parejas
}

# TRUE si una cifra de la tabla es la del tabulado, salvo el redondeo del CSV.
ena_es_la_misma <- function(valor, estimacion) {
  (abs(valor - estimacion) <= pmax(0.5, 1e-3 * abs(estimacion))) %in% TRUE
}

# Que indicadores del tabulado son de la cifra de la tabla: `limites` y `coeficiente`. La
# estimacion a la que acompañan tiene que ser la misma, salvo el redondeo del CSV, y ellos,
# concordar con ella: el intervalo de 95 % esta centrado en la estimacion y su ancho es el que da
# el coeficiente de variacion. Los limites vienen redondeados hasta a un decimal, y el inferior
# se corta en 0.
#
# No concuerdan en 301 cifras de 19 tabulados de 2017; en 2019 y 2025, en ninguna. En 150 el
# intervalo es correcto y el coeficiente es una copia de la cifra. En las demas son los de otra
# cifra o estan mal calculados.
ena_concuerda <- function(valor, parejas) {
  estimacion <- parejas$ESTIMACION
  inferior <- parejas[[ena_indicadores()[1]]]
  superior <- parejas[[ena_indicadores()[2]]]
  coeficiente <- parejas[[ena_indicadores()[3]]]
  misma <- ena_es_la_misma(valor, estimacion)
  ancho <- 1.96 * coeficiente * abs(estimacion) / 100
  margen <- ifelse(abs(estimacion) <= 1000, 0.06, 1) + 0.03 * ancho + 2e-4 * abs(estimacion)
  abajo <- abs(estimacion - inferior - ancho) <= margen | (inferior <= margen & estimacion - ancho <= margen)
  todos <- misma & abajo & abs(superior - estimacion - ancho) <= margen
  centrado <- abs(inferior + superior - 2 * estimacion) <= 0.01 * abs(estimacion) |
    (inferior == 0 & superior >= 2 * estimacion)
  copia <- misma & centrado & abs(coeficiente - estimacion) <= 1e-3 * abs(estimacion)
  data.frame(limites = (todos | copia) %in% TRUE, coeficiente = todos %in% TRUE)
}

# Lo que hay que avisar de cada fila: si se corrigio, si sus indicadores de precision son de otra
# cifra y si su coeficiente de variacion es una copia de ella.
ena_marcas <- function(datos) {
  ninguna <- rep(FALSE, nrow(datos))
  data.frame(corregida = ninguna, ajenos = ninguna, copia = ninguna)
}

# Agrega a una tabla larga los indicadores de precision, despues de `VALOR`. Los que no son de la
# cifra quedan en NA. Devuelve la tabla y sus marcas.
ena_agregar_precision <- function(datos, parejas) {
  marcas <- ena_marcas(datos)
  indicadores <- parejas[ena_indicadores()]
  tiene <- !is.na(datos$VALOR) & !is.na(indicadores[[3]])
  suyos <- ena_concuerda(datos$VALOR, parejas)
  marcas$ajenos <- tiene & !suyos$limites
  marcas$copia <- tiene & suyos$limites & !suyos$coeficiente
  indicadores[!tiene | marcas$ajenos, ] <- NA_real_
  indicadores[marcas$copia, 3] <- NA_real_
  lugar <- match("VALOR", names(datos))
  list(datos = cbind(datos[seq_len(lugar)], indicadores, datos[-seq_len(lugar)]), marcas = marcas)
}

# Tabla que solo esta en Excel (cuatro de 2025: una variable, por entidad), con la forma de las
# demas. `modelo` es la fila del pais en el CSV, de donde salen el nombre de la variable y su
# tematica.
ena_de_excel <- function(modelo, hoja) {
  estimaciones <- ena_estimaciones(hoja)
  celdas <- ena_celdas("filas", estimaciones)
  cifras <- estimaciones$leer(celdas)
  entidad <- hoja[celdas[, 1], 1]
  datos <- modelo[rep(1L, nrow(celdas)), , drop = FALSE]
  rownames(datos) <- NULL
  datos$CVE_ENT <- datos$CVEGEO <- ena_entidad(entidad)
  datos$NOM_ENT <- entidad
  unidad <- hoja[seq_len(celdas[1, 1] - 1), celdas[1, 2]]
  datos$UNID_MED <- unidad[!is.na(unidad) & !normalizar_texto(unidad) %in% "estimacion"][1]
  datos$NOM_CULT <- NA_character_
  datos$VALOR <- cifras$ESTIMACION
  ena_agregar_precision(datos, cifras)
}

# Lee una tabla: elige sus filas en el CSV, corrige lo que esta mal, le da tipos y claves, y le
# agrega su precision. `crudo` es el CSV y `excel`, la ruta del tabulado o NULL. Devuelve la
# tabla (`datos`), las marcas de sus filas (ver ena_marcas()) y las claves que se agregaron.
ena_leer <- function(fila, crudo, excel) {
  hoja <- if (!is.null(excel)) ena_hoja(excel)
  datos <- ena_filtrar(crudo, fila$filtro)
  if (fila$celdas == "entidades") {
    return(ena_de_excel(datos[datos$CVE_ENT == "00", , drop = FALSE], hoja))
  }
  corregido <- ena_corregir(datos, fila)
  completo <- ena_sin_dato(ena_numeros(corregido$datos), fila)
  datos <- completo$datos
  marcas <- ena_marcas(datos)
  corregidas <- corregido$corregidas | completo$vacias
  if (nzchar(fila$celdas) && fila$celdas != "municipios") {
    parejas <- ena_casar(datos, fila$celdas, hoja)
    if (fila$celdas == "limites") {
      faltan <- is.na(datos$ESTIMACION) & !is.na(parejas$ESTIMACION)
      datos$ESTIMACION[faltan] <- parejas$ESTIMACION[faltan]
      corregidas <- corregidas | faltan
    } else {
      agregado <- ena_agregar_precision(datos, parejas)
      datos <- agregado$datos
      marcas <- agregado$marcas
    }
  }
  marcas$corregida <- corregidas
  if ("NOM_CULT" %in% names(datos)) {
    datos <- nulos_a_na(datos, "NO APLICA")
  }
  nuevas <- list()
  if (nzchar(fila$entidad) && !"CVE_ENT" %in% names(datos)) {
    nuevas$CVE_ENT <- ena_entidad(datos[[fila$entidad]])
  }
  if (fila$celdas == "municipios") {
    nuevas$CVE_MUN <- ena_municipio(datos, hoja)
  }
  if (length(nuevas) > 0) {
    datos <- cbind(as.data.frame(nuevas, stringsAsFactors = FALSE), datos)
  }
  list(datos = datos, marcas = marcas, agregadas = names(nuevas))
}

# `tabla = "diccionario"`: los diccionarios que trae el zip de 2012 y 2014, que describen cada
# variable, en una sola tabla. Desde 2017 no hacen falta: cada fila trae la descripcion de su
# cifra. En 2014, dos columnas de bovinos tienen la descripcion de otra.
ena_diccionario <- function(year, zip) {
  indice <- utils::unzip(zip, list = TRUE)$Name
  rutas <- indice[grepl("diccionario_de_datos/[^/]+[.]csv$", indice)]
  if (length(rutas) == 0) {
    detener("El archivo de datos abiertos de la ENA de ", year, " no trae el diccionario.")
  }
  partes <- lapply(rutas, function(ruta) {
    hoja <- ena_leer_csv(zip, ruta)
    tabla <- sub("^diccionario_de_datos_(tr_)?", "", sub("[.]csv$", "", basename(ruta)))
    data.frame(TABLA = rep(tabla, nrow(hoja)), hoja, stringsAsFactors = FALSE)
  })
  diccionario <- do.call(rbind, partes)
  # Los nombres, como en las tablas
  diccionario$COLUMNA <- ca_mayusculas(diccionario$COLUMNA)
  diccionario$COLUMNA[diccionario$COLUMNA == "TIPO_DE_DATO"] <- "TIPO_DATO"
  calidad <- diccionario$COLUMNA == "CB131_NO_CLAS" & grepl("seg\u00fan calidad", diccionario$DESCRIPCION)
  raza <- diccionario$COLUMNA == "CB131_3_1_1" & grepl("^Raza no especificada", diccionario$DESCRIPCION)
  if (sum(calidad) == 1 && sum(raza) == 1) {
    texto <- diccionario$DESCRIPCION[calidad]
    diccionario$DESCRIPCION[raza] <- texto
    diccionario$DESCRIPCION[calidad] <- sub("calidad del ganado", "funci\u00f3n zoot\u00e9cnica", texto)
  }
  rownames(diccionario) <- NULL
  diccionario
}

# Avisos -------------------------------------------------------------------------------------------------

# Lo que la funcion agrega a las tablas (regla A-11), en un solo mensaje para las que llevan lo
# mismo.
ena_avisar_agregados <- function(filas, leidas) {
  agregado <- vapply(seq_along(leidas), function(i) {
    celdas <- filas$celdas[i]
    claves <- leidas[[i]]$agregadas
    paste(c(
      if (length(claves) > 0) {
        paste0(if (length(claves) == 1) "la clave " else "las claves ", paste0("`", claves, "`", collapse = " y "))
      },
      if (nzchar(celdas) && !celdas %in% c("entidades", "municipios", "limites")) {
        paste(
          "los l\u00edmites de confianza y el coeficiente de variaci\u00f3n de cada cifra,",
          "que el INEGI solo publica en Excel"
        )
      }
    ), collapse = " y ")
  }, character(1))
  for (texto in setdiff(unique(agregado), "")) {
    tablas <- comillas(filas$tabla[agregado == texto])
    cuantas <- length(tablas)
    if (cuantas > 6) {
      tablas <- c(paste(tablas[1:5], collapse = ", "), paste(cuantas - 5, "m\u00e1s"))
    }
    message("ena() agrega a ", if (cuantas == 1) "la tabla " else "las tablas ", ca_lista(tablas), " ", texto, ".")
  }
  invisible(NULL)
}

# De donde salio la tabla y lo que se corrigio en las filas que se devuelven (regla A-11).
ena_avisar_forma <- function(fila, leido) {
  tabla <- comillas(fila$tabla)
  if (fila$celdas == "entidades") {
    message(
      "El INEGI publica la tabla ", tabla, " solo en Excel. ena() la lee del tabulado y le da las columnas de las ",
      "dem\u00e1s; el nombre de la variable, `", leido$datos$NEM_VAR[1], "`, es el que usa el INEGI para el total ",
      "del pa\u00eds."
    )
  } else if (any(leido$marcas$corregida)) {
    message("ena() corrige la tabla ", tabla, " con los tabulados en Excel del INEGI: ", fila$correccion, ".")
  }
  invisible(NULL)
}

# Cifras de una tabla, y cuantas tienen un coeficiente de variacion de 30 % o mas.
ena_contar_bajas <- function(datos) {
  if ("COEFICIENTE_DE_VARIACION" %in% names(datos)) {
    coeficientes <- datos$COEFICIENTE_DE_VARIACION
  } else if ("TIPO_DATO" %in% names(datos)) {
    filas <- startsWith(normalizar_texto(datos$TIPO_DATO), "coeficiente")
    coeficientes <- unlist(datos[filas, setdiff(names(datos), ena_textos())], use.names = FALSE)
  } else {
    coeficientes <- numeric()
  }
  c(total = sum(!is.na(coeficientes)), bajas = sum(coeficientes >= 30, na.rm = TRUE))
}

# Lo que puede cambiar un resultado (regla A-9). `leido` tiene solo las filas que se devuelven, y
# `claves` son las entidades pedidas.
ena_avisar_datos <- function(fila, leido, claves) {
  datos <- leido$datos
  tabla <- comillas(fila$tabla)
  ausentes <- if (!is.null(claves) && nzchar(fila$entidad)) setdiff(claves, datos$CVE_ENT)
  if (length(ausentes) > 0) {
    estados <- inegi_estados()
    message("La tabla ", tabla, " no trae datos de ", ca_lista(estados$nombre[match(ausentes, estados$clave)]), ".")
  }
  if (nrow(datos) == 0) {
    return(invisible(NULL))
  }
  en_filas <- function(marca) {
    cuantas <- sum(marca)
    paste0("En ", cuantas, if (cuantas == 1) " fila" else " filas", " de la tabla ", tabla, ", ")
  }
  if (any(leido$marcas$ajenos)) {
    message(
      en_filas(leido$marcas$ajenos), "los indicadores de precisi\u00f3n que publica el INEGI no corresponden a la ",
      "cifra: quedan en NA."
    )
  }
  if (any(leido$marcas$copia)) {
    message(
      en_filas(leido$marcas$copia), "el coeficiente de variaci\u00f3n que publica el INEGI es una copia de la cifra: ",
      "queda en NA."
    )
  }
  cuenta <- ena_contar_bajas(datos)
  if (cuenta[["bajas"]] > 0) {
    texto <- format(cuenta, big.mark = ",", trim = TRUE)
    message(
      "Precisi\u00f3n baja en ", texto[["bajas"]], " de ", texto[["total"]],
      if (cuenta[["total"]] == 1) " cifra" else " cifras", " de la tabla ", tabla,
      " (coeficiente de variaci\u00f3n de 30 % o m\u00e1s): el INEGI pide ",
      if (cuenta[["bajas"]] == 1) "usarla" else "usarlas", " con cautela."
    )
  }
  if (nzchar(fila$aviso) && any(ena_cumplen(datos, fila$aviso_en))) {
    message(fila$aviso, ".")
  }
  invisible(NULL)
}

# Flujo de la funcion --------------------------------------------------------------------------------------

ena_obtener <- function(year, estado, tabla) {
  tablas <- ena_tablas()
  if (nrow(tablas) == 0) {
    detener("El registro de bases de datos no tiene las tablas de la Encuesta Nacional Agropecuaria.")
  }
  year <- ena_validar_year(year, tablas)
  propias <- tablas[tablas$year == year, , drop = FALSE]
  tabla <- ena_validar_tabla(tabla, year, estado, tablas)
  if (identical(tabla, "indice")) {
    return(ena_indice(propias))
  }
  diccionario <- identical(tabla, "diccionario")
  if (diccionario && !ena_es_ancha(year)) {
    detener("La ENA de ", year, " no necesita diccionario: cada fila trae la descripci\u00f3n de su cifra.")
  }
  claves <- ena_validar_estado(estado, year, propias)
  filas <- if (diccionario) propias[0, , drop = FALSE] else propias[match(tabla, propias$tabla), , drop = FALSE]
  if (any(nzchar(filas$tabulado))) {
    requiere_paquete("readxl")
  }
  partes <- ena_descargar(year, filas, claves)
  zip <- partes$local[1]
  if (diccionario) {
    salida <- ena_diccionario(year, zip)
    attr(salida, "fuente") <- partes$url[1]
    return(salida)
  }

  # Desde 2017, varias tablas salen del mismo CSV, que se lee una vez
  crudos <- list()
  leidas <- stats::setNames(vector("list", nrow(filas)), filas$tabla)
  for (i in seq_len(nrow(filas))) {
    fila <- filas[i, , drop = FALSE]
    excel <- if (nzchar(fila$tabulado)) partes$local[match(inegi_url(fila$tabulado), partes$url)]
    leidas[[i]] <- tryCatch({
      if (is.null(crudos[[fila$archivo]])) {
        crudos[[fila$archivo]] <- ena_leer_csv(zip, fila$archivo)
      }
      ena_leer(fila, crudos[[fila$archivo]], excel)
    }, error = function(e) {
      unlink(c(zip, excel))
      ena_detener_forma(fila, conditionMessage(e))
    })
  }
  ena_avisar_agregados(filas, leidas)
  for (i in seq_len(nrow(filas))) {
    leidas[[i]] <- ena_terminar(filas[i, , drop = FALSE], leidas[[i]], claves)
  }
  resultado <- if (length(leidas) == 1) leidas[[1]] else leidas
  attr(resultado, "fuente") <- partes$url
  resultado
}

# Conserva las filas de las entidades pedidas, da los avisos de la tabla y le pone sus notas.
ena_terminar <- function(fila, leido, claves) {
  por_entidad <- nzchar(fila$entidad)
  if (!is.null(claves) && por_entidad) {
    conservar <- leido$datos$CVE_ENT %in% claves
    leido$datos <- leido$datos[conservar, , drop = FALSE]
    rownames(leido$datos) <- NULL
    leido$marcas <- leido$marcas[conservar, , drop = FALSE]
  } else if (!is.null(claves)) {
    message("La tabla ", comillas(fila$tabla), " solo trae datos de todo el pa\u00eds: se devuelve completa.")
  }
  ena_avisar_forma(fila, leido)
  ena_avisar_datos(fila, leido, claves)
  datos <- leido$datos
  notas <- ena_interno$notas
  notas <- notas$NOTA[notas$year == fila$year & notas$TABLA == fila$tabla]
  if (length(notas) > 0) {
    attr(datos, "nota") <- notas
  }
  datos
}
