#' Censo Agropecuario (CA)
#'
#' Descarga los resultados del Censo Agropecuario (CA), desde el de 2007, por entidad federativa y municipio, y los devuelve como data.frame.
#'
#' El CA cuenta las unidades de producción agropecuarias y forestales del país, y mide su superficie, sus cultivos, sus animales, sus recursos y las características de sus productores. El de 2007 se llamó Censo Agrícola, Ganadero y Forestal. El INEGI no publica sus microdatos, que se consultan en su Laboratorio de Microdatos: publica tablas de resultados, que son las que descarga la función. Del censo de 1991 solo hay publicaciones.
#'
#' Los datos de 2022 son de octubre de 2021 a septiembre de 2022, y los de 2007, del año agrícola 2006-2007. Las existencias de animales son las de septiembre del año del censo.
#'
#' El argumento \code{tabla} elige lo que se devuelve:
#' \describe{
#'   \item{Una o varias claves}{Las tablas de resultados, con la clave del INEGI: por ejemplo, \code{"04"} o \code{"gan03"} en 2022 y \code{"1"} u \code{"8a"} en 2007. Las claves cambian de un censo a otro.}
#'   \item{\code{"indice"}}{La clave, el contenido, el tema y los niveles de cada tabla: 118 en 2022 y 135 en 2007.}
#'   \item{\code{"diccionario"}}{La descripción y la unidad de cada columna de las tablas de 2022. En 2007, los nombres de las columnas dicen qué contienen.}
#' }
#'
#' El índice y el diccionario no se descargan. En 2022, el INEGI publica otras 112 tablas solo en Excel, sin nombres de variable, y la función no las descarga: están en los tabulados de \url{https://www.inegi.org.mx/programas/ca/2022/}. \code{bases_importinegi("ca")} lista los censos disponibles.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga solo la tabla que se pide (1.4 MB la mayor) y la lee en formato CSV o Excel. Lo descargado se conserva durante la sesión de R: pedir otras filas de la misma tabla no repite la descarga. Requiere conexión a internet.
#'
#' El paquete \pkg{ca}, de análisis de correspondencias, tiene una función con el mismo nombre. Si se cargan los dos, \code{importinegi::ca()} pide siempre la de este.
#'
#' @section Entidades federativas:
#' El INEGI publica cada tabla en un solo archivo, con todo el país, y el argumento \code{estado} conserva las filas de las entidades indicadas. Las tablas \code{"00"} y \code{"for26"} de 2022 solo traen datos nacionales: se devuelven completas, con un aviso.
#'
#' @section Niveles de agregación:
#' Las tablas mezclan totales y detalle: sumar una columna completa cuenta varias veces las mismas unidades. El argumento \code{nivel} elige las filas. Se escriben los niveles que se necesitan, y lo que no se menciona sale en su total:
#' \describe{
#'   \item{Área}{\code{"nacional"}, \code{"entidad"} y \code{"municipio"}. Si no se mencionan, el total del país o, con \code{estado}, el de la entidad.}
#'   \item{Desglose}{\code{"cultivo"}, \code{"unidad"} (tipo o tamaño de la unidad de producción), \code{"sexo"}, \code{"especie"} o \code{"producto"}. Una tabla tiene uno como máximo.}
#' }
#' Por ejemplo, \code{nivel = c("municipio", "cultivo")} devuelve los cultivos de cada municipio. La columna \code{NIVELES} del índice dice cuáles tiene cada tabla.
#'
#' El INEGI solo publica los cultivos principales: en la tabla \code{"agr01"}, suman 90 % de la superficie. Algunas tablas no traen el total de sus cultivos, especies o productos: salen siempre desglosadas, con un aviso.
#'
#' @section Cómo unir las tablas:
#' Las columnas \code{CVE_ENT} y \code{CVE_MUN} identifican a la entidad y al municipio en todas las tablas que los traen. \code{"00"} es el país y \code{"000"}, el total de la entidad. Con ellas se unen las tablas entre sí y con las capas de \code{\link{sig_mg}}. Los municipios del censo de 2022 son los de \code{sig_mg(2023, "municipios", version = "censo agropecuario 2022")}.
#'
#' @section Diferencias con los archivos del INEGI:
#' La función avisa con un mensaje cuando una tabla no sale como la publica el INEGI:
#' \describe{
#'   \item{Claves agregadas}{En 2022, a 51 tablas les falta la clave de la entidad o la del municipio; en 2007, a todas. La función las agrega a partir del nombre del área.}
#'   \item{Cifras tomadas de Excel}{En 13 tablas de 2022 y en tres cuadros de 2007 (\code{"84"}, \code{"130"} y, por entidad, \code{"80"}), los datos abiertos traen cifras que el INEGI ya corrigió, o que están mal o incompletas. La función las toma del tabulado en Excel, y requiere el paquete \code{readxl}. Por municipio, al cuadro \code{"80"} le faltan filas, y se devuelve así.}
#'   \item{Nombres de columna}{El INEGI no da nombre de variable a 24 columnas de las tablas \code{"agr24"}, \code{"gan40"}, \code{"mo01"} y \code{"for32"}. Cinco llevan el nombre que tienen en otra tabla, y 19, uno que les pone la función.}
#'   \item{Cuadros de 2007}{Se publican como reportes. La función quita el título y las notas, y pone el cultivo o el producto en una columna, \code{CULTIVO} o \code{PRODUCTO}.}
#' }
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI, en mayúsculas. Los de 2007 son largos y, si llevan paréntesis, se escriben entre comillas: \code{datos[["SUPERFICIE_TOTAL_(HECTAREAS)"]]}. Las claves y los nombres son texto, y las demás columnas, números. \code{NA} indica un dato que el INEGI omite por confidencialidad o que no aplica: por eso, sumar el detalle puede dar menos que el total.
#'
#' En 2007, los cuadros \code{"8"}, \code{"9"} y \code{"10"} por municipio solo nombran cuatro o cinco cultivos de cada entidad, los principales, y juntan los demás en "Otros cultivos". Ahí cuentan casi todo el algodón de Baja California y de Coahuila, el limón agrio y algunos pastos, que los cuadros \code{"8a"} y \code{"10a"} traen aparte. Para un cultivo se pueden sumar la superficie y la producción de los dos cuadros; para el total de los cultivos no, porque el primero ya incluye las del segundo.
#'
#' @param year Año del censo en formato numérico. Es obligatorio. Los años disponibles, desde 2007, se consultan con \code{bases_importinegi("ca")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. La función descarga la tabla de todo el país y conserva las filas de las entidades indicadas. Por omisión, todo el país.
#' @param tabla Tabla o tablas que se devuelven, con la clave del INEGI, o bien \code{"indice"} o \code{"diccionario"}. Es obligatoria. La clave se puede escribir de varias formas: en 2022, \code{4}, \code{"04"} y \code{"ca2022_04"} son la misma.
#' @param nivel Nivel o niveles que se conservan: \code{"nacional"}, \code{"entidad"}, \code{"municipio"}, \code{"cultivo"}, \code{"unidad"}, \code{"sexo"}, \code{"especie"} y \code{"producto"} (ver la sección Niveles de agregación), o \code{"todos"} para conservar todas las filas. Por omisión, todas, con un aviso.
#'
#' @examples
#'
#' # Consulta los censos disponibles, sin descargar nada
#' censos = bases_importinegi("ca")
#'
#' # Consulta las tablas del censo de 2022, sin descargar nada
#' indice = ca(2022, tabla = "indice")
#'
#' \dontrun{
#' # Descarga la superficie agrícola de todo el país, con todas las filas
#' agricola = ca(year = 2022, tabla = "11")
#'
#' # Descarga la de los municipios de Jalisco
#' jalisco = ca(2022, estado = "Jalisco", tabla = "11", nivel = "municipio")
#'
#' # Descarga dos tablas por entidad y extrae una
#' tablas = ca(2022, tabla = c("agr01", "gan03"), nivel = "entidad")
#' ganado = tablas[["gan03"]]
#'
#' # Descarga los cultivos de cada municipio en el censo de 2007
#' cultivos07 = ca(2007, tabla = "8", nivel = c("municipio", "cultivo"))
#'
#' # Une la tabla con la capa de los municipios del censo
#' municipios = sig_mg(2023, "municipios", estado = "Jalisco",
#'                     version = "censo agropecuario 2022")
#' municipios = merge(municipios, jalisco, by = c("CVE_ENT", "CVE_MUN"))
#'
#' # Consulta la descripción de las columnas, las notas y la dirección del archivo
#' diccionario = ca(2022, tabla = "diccionario")
#' attr(jalisco, "nota")
#' attr(jalisco, "fuente")
#' }
#' @return Un data.frame o, con varias tablas, una lista con un data.frame por tabla. El atributo \code{"nota"} de cada tabla contiene las notas del INEGI, y el atributo \code{"fuente"} del resultado, la dirección de los archivos descargados.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, los censos disponibles y cuánto pesan. \code{\link{sig_mg}} para las capas del Marco Geoestadístico. \code{\link{catalogo_inegi}} para la documentación del censo en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("censo-agropecuario")} explica la función con ejemplos.
#' @export

ca <- function(year, estado = NULL, tabla, nivel = NULL) {
  ca_obtener(if (missing(year)) NULL else year, estado, if (missing(tabla)) NULL else tabla, nivel)
}

# Censo Agropecuario --------------------------------------------------------------
#
# El INEGI publica dos ediciones en datos abiertos: el Censo Agropecuario (CA) 2022 y el
# Censo Agricola, Ganadero y Forestal (CAGF) 2007. Las dos son tablas de resultados, por
# pais, entidad y municipio; los microdatos solo se consultan en el Laboratorio de
# Microdatos. La forma se reviso el 28 de diciembre de 2026, en los 398 archivos de los
# cinco zip y en los tabulados en Excel.
#
#   - 2022: 118 tablas, cada una en un CSV, en cuatro zip. Una fila es un area y, en
#     algunas, un cultivo, un tipo de unidad, un sexo o una especie; los totales traen
#     vacia esa columna. Las columnas que identifican la fila cambian de una tabla a otra
#     (hay 17 combinaciones), y muchas no traen la clave de la entidad o la del municipio.
#     13 tablas se leen del tabulado en Excel, porque el CSV trae cifras que el INEGI ya
#     corrigio o que estan mal.
#   - 2007: 135 cuadros, en un zip. Cada CSV es un reporte impreso: titulo, encabezado,
#     datos y notas. Una sola columna reune al pais, las entidades y los municipios, por
#     nombre y sin claves; en siete cuadros, el cultivo o el producto es una fila aparte.
#     Hay un juego de cuadros por entidad y otro por municipio, que casi siempre trae
#     tambien a las entidades y al pais. Tres archivos tienen datos mal, y sus cifras se
#     toman del tabulado.
#
# De cada zip se descarga solo la tabla pedida, con las fuentes de R/utils-zip-remoto.R, y
# se conserva durante la sesion: pedir otro `nivel` no repite la descarga.
#
# Que tablas hay, donde estan y como se llaman sus columnas en Excel sale del registro
# (ca_tablas.csv y ca_solo_excel.csv, en data-raw). Los municipios de cada edicion, el
# diccionario y las notas al pie de 2022 estan en el paquete (`ca_interno`). Los de 2022
# los rehace data-raw/ca.R, que sirve tambien para las ediciones que sigan.

# Tablas en el registro -------------------------------------------------------------

# Una fila por archivo, en el orden del INEGI. Los cuadros 8, 9, 10 y 80 de 2007 tienen
# dos: el de entidades, que es mas completo, y el de municipios. Las columnas:
#
#   year, tabla     Edicion y clave, como se escribe en `tabla`.
#   titulo, tema    Lo que muestra el indice.
#   niveles         Los que trae el archivo, separados por espacios (ver ca_niveles()).
#   total           "no" si no trae el total de los cultivos, las especies o los productos.
#   zip, archivo    Zip del INEGI y ruta del CSV dentro de el. Vacios si no hace falta.
#   tabulado, bytes Direccion y tamaño del Excel. Vacios si la tabla se lee solo del CSV.
#   motivo          Por que se lee del Excel, como lo dice el mensaje.
#   identificacion, columnas
#                   Nombres de las columnas del Excel, que no los trae. Los que puso el
#                   paquete terminan en "*", y los que el INEGI usa en otra tabla, en "@" y
#                   la clave de esa tabla.
#
# Si el INEGI corrige un CSV, basta cambiar su fila en el registro.
ca_tablas <- function() {
  tablas <- registro_tabla("ca_tablas")
  tablas[registro_se_lee("ca", tablas$year), , drop = FALSE]
}

ca_area <- function() {
  c("nacional", "entidad", "municipio")
}

# Los demas niveles, con la columna que los trae. Una tabla tiene uno como maximo.
ca_desgloses <- function() {
  c(cultivo = "CULTIVO", unidad = "TIPO_UNIDAD", sexo = "ESTRATO", especie = "ESPECIE", producto = "PRODUCTO")
}

ca_niveles <- function() {
  c(ca_area(), names(ca_desgloses()))
}

# Niveles de una o varias filas de ca_tablas(), en el orden de ca_niveles().
ca_niveles_de <- function(filas) {
  intersect(ca_niveles(), unlist(strsplit(filas$niveles, " ", fixed = TRUE)))
}

# Columna del desglose de una tabla, o "" si solo tiene areas.
ca_desglose <- function(filas) {
  columna <- ca_desgloses()[setdiff(ca_niveles_de(filas), ca_area())]
  if (length(columna) == 0) "" else unname(columna)
}

# TRUE en la edicion que se publico como reportes. Las que sigan seran como la de 2022.
ca_es_reporte <- function(year) {
  year == 2007L
}

ca_nombre <- function(year) {
  ifelse(ca_es_reporte(year), "Censo Agr\u00edcola, Ganadero y Forestal 2007", paste("Censo Agropecuario", year))
}

# Zip de los datos abiertos: uno por fila del registro, con su direccion.
ca_archivos <- function() {
  registro <- registro_inegi()
  filas <- registro[registro$proyecto %in% "ca" & registro$formato %in% "csv", , drop = FALSE]
  data.frame(year = as.integer(filas$edicion), url = registro_url(filas), bytes = filas$bytes, stringsAsFactors = FALSE)
}

# Censo Agropecuario con la forma de bases_importinegi(): una fila por edicion. Son
# demasiadas tablas para listarlas, como en los censos de gobierno: se consultan con
# `tabla = "indice"`. El tamaño es el de los zip completos.
ca_bases <- function() {
  tablas <- ca_tablas()
  archivos <- ca_archivos()
  years <- intersect(sort(unique(archivos$year)), tablas$year)
  veces <- length(years)
  cuantas <- vapply(years, function(year) length(unique(tablas$tabla[tablas$year == year])), integer(1))
  data.frame(
    proyecto = rep("ca", veces),
    year = years,
    modulo = rep(NA_character_, veces),
    base = rep("resultados", veces),
    descripcion = paste0(ca_nombre(years), rep(" (", veces), cuantas, rep(" tablas)", veces)),
    tablas = rep(NA_character_, veces),
    cobertura = rep("nacional", veces),
    formato = rep("csv", veces),
    tamano_mb = vapply(years, function(year) {
      round(sumar_bytes(archivos$bytes[archivos$year == year]) / 1024^2, 1)
    }, numeric(1)),
    stringsAsFactors = FALSE
  )
}

# Tablas que no se descargan --------------------------------------------------------

# `tabla = "indice"`: las tablas de una edicion, con lo que contiene cada una.
ca_indice <- function(propias) {
  claves <- unique(propias$tabla)
  primeras <- propias[match(claves, propias$tabla), , drop = FALSE]
  data.frame(
    TABLA = claves,
    CONTENIDO = primeras$titulo,
    TEMA = primeras$tema,
    NIVELES = vapply(claves, function(clave) {
      paste(ca_niveles_de(propias[propias$tabla == clave, , drop = FALSE]), collapse = ", ")
    }, character(1), USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )
}

# Filas de una edicion en una de las tablas de `ca_interno`, sin la columna del año.
ca_internas <- function(nombre, year) {
  filas <- ca_interno[[nombre]]
  filas <- filas[filas$year == year, names(filas) != "year", drop = FALSE]
  rownames(filas) <- NULL
  filas
}

# `tabla = "diccionario"`: que es cada columna de las tablas de 2022. El INEGI describe
# en su diccionario 65 de las 118 tablas; este se armo con los encabezados de los
# tabulados.
ca_diccionario <- function(year) {
  if (ca_es_reporte(year)) {
    detener(
      "El censo de ", year, " no tiene diccionario: los nombres de sus columnas dicen qu\u00e9 contiene cada una."
    )
  }
  diccionario <- ca_internas("diccionario", year)
  if (nrow(diccionario) == 0) {
    detener(
      "Esta versi\u00f3n de importinegi (", utils::packageVersion("importinegi"), ") no tiene el diccionario del censo ",
      "de ", year, ". Actualiza el paquete con install.packages(\"importinegi\")."
    )
  }
  diccionario
}

# Notas al pie de una tabla de 2022, que los datos abiertos no traen.
ca_notas <- function(year, tabla) {
  notas <- ca_internas("notas", year)
  notas$NOTA[notas$TABLA == tabla]
}

# Validacion de los argumentos --------------------------------------------------------

ca_validar_year <- function(year, tablas) {
  validar_year(year, tablas$year, "ca", nota = function(numero) {
    if (numero == 1991L) {
      "El INEGI no publica datos descargables del censo de 1991, solo publicaciones. "
    } else if (numero %in% ena_tablas()$year) {
      paste0("En ", numero, " se levant\u00f3 la Encuesta Nacional Agropecuaria: ena(", numero, "). ")
    } else {
      ""
    }
  })
}

# Escribe la clave de una tabla como el INEGI: "4", 4, "ca2022_04" y "04" son la misma. En
# 2007, los cuadros van sin ceros a la izquierda.
ca_clave_tabla <- function(valor, year) {
  texto <- sub(paste0("^ca", year), "", gsub("[ _-]", "", tolower(as.character(valor))))
  if (ca_es_reporte(year)) {
    return(sub("^0+([0-9])", "\\1", texto))
  }
  texto <- sub("^(gen|str)", "\\1_", texto)
  sub("^([a-z_]*)([0-9])([a-z]?)$", "\\10\\2\\3", texto)
}

ca_como_indice <- function(year, propias) {
  paste0(
    "El censo de ", year, " tiene ", length(unique(propias$tabla)), " tablas: ca(", year,
    ", tabla = \"indice\") da la clave y el contenido de cada una."
  )
}

# Claves de las tablas pedidas, sin repetir, o "indice" o "diccionario". Es obligatoria: la
# mayoria de las veces que falta es porque se escribio en el lugar de `estado`.
ca_validar_tabla <- function(tabla, year, estado, tablas) {
  propias <- tablas[tablas$year == year, , drop = FALSE]
  indice <- ca_como_indice(year, propias)
  if (is.null(tabla) || length(tabla) == 0 || anyNA(tabla)) {
    pista <- if (length(estado) == 1 && !is.na(estado) && ca_es_tabla(estado, year, propias)) {
      escrita <- comillas(as.character(estado))
      paste0(" Si ", escrita, " es la tabla, va en `tabla`: ca(", year, ", tabla = ", escrita, ").")
    }
    detener("Falta indicar la tabla en `tabla`. ", indice, pista)
  }
  especial <- intersect(normalizar_texto(tabla), ca_especiales())
  if (length(especial) > 0) {
    if (length(unique(normalizar_texto(tabla))) > 1) {
      detener("`tabla = ", comillas(especial[1]), "` se pide sola, sin otras tablas.")
    }
    return(especial)
  }
  claves <- ca_clave_tabla(tabla, year)
  ajena <- which(!claves %in% propias$tabla)
  if (length(ajena) > 0) {
    ca_tabla_ajena(as.character(tabla[ajena[1]]), year, tablas, indice)
  }
  unique(claves)
}

# Valores de `tabla` que no son una clave del INEGI.
ca_especiales <- function() {
  c("indice", "diccionario")
}

# Dice si un valor escrito en otro argumento es una tabla de la edicion.
ca_es_tabla <- function(valor, year, propias) {
  ca_clave_tabla(valor, year) %in% propias$tabla || normalizar_texto(valor) %in% ca_especiales()
}

# Error de una tabla que no esta en la edicion pedida. Dice por que: solo esta en Excel, es
# un nivel o una entidad, es de otro censo o no existe.
ca_tabla_ajena <- function(valor, year, tablas, indice) {
  escrita <- comillas(valor)
  solo_excel <- registro_tabla("ca_solo_excel")
  if (ca_clave_tabla(valor, year) %in% solo_excel$tabla[solo_excel$year == year]) {
    detener(
      "El INEGI publica la tabla ", escrita, " de ", year, " solo en Excel, sin nombres de variable, y ca() no la ",
      "descarga. Est\u00e1 en los tabulados de https://www.inegi.org.mx/programas/ca/", year, "/."
    )
  }
  if (normalizar_texto(valor) %in% ca_niveles()) {
    detener("`tabla = ", escrita, "` no es una tabla. Si es el nivel, va en `nivel`: nivel = ", escrita, ". ", indice)
  }
  for (otro in setdiff(unique(tablas$year), year)) {
    if (ca_clave_tabla(valor, otro) %in% tablas$tabla[tablas$year == otro]) {
      detener("`tabla = ", escrita, "` es del censo de ", otro, ": las claves cambian de un censo a otro. ", indice)
    }
  }
  if (grepl("[[:alpha:]]", valor) && !is.null(tryCatch(estado_clave(valor), error = function(e) NULL))) {
    detener("`tabla = ", escrita, "` no es una tabla. Si es la entidad, va en `estado`: estado = ", escrita, ". ", indice)
  }
  detener("`tabla = ", escrita, "` no est\u00e1 en el censo de ", year, ". ", indice)
}

# Claves de las entidades pedidas, o NULL si es todo el pais. Si el valor es un nivel o una
# tabla, el error lo dice.
ca_validar_estado <- function(estado, year, propias) {
  if (is.null(estado)) {
    return(NULL)
  }
  claves <- estados_claves(estado, resolver = function(valor) {
    tryCatch(estado_clave(valor), error = function(e) {
      if (normalizar_texto(valor) %in% ca_niveles()) {
        detener(
          "`estado = ", comillas(valor), "` no es una entidad. Si es el nivel, va en `nivel`: nivel = ",
          comillas(valor), "."
        )
      }
      if (ca_es_tabla(valor, year, propias)) {
        detener(
          "`estado = ", comillas(valor), "` no es una entidad. Si es la tabla, va en `tabla`: ca(", year, ", tabla = ",
          comillas(valor), ")."
        )
      }
      stop(e)
    })
  })
  if (identical(claves, "00")) NULL else claves
}

# `nivel` es NULL (todas las filas, con un aviso), "todos" o uno o varios niveles, que deben
# tener todas las tablas pedidas. `claves` son las entidades.
ca_validar_nivel <- function(nivel, pedidas, claves) {
  if (is.null(nivel)) {
    return(NULL)
  }
  opciones <- paste0("Opciones: ", enumerar(ca_niveles()), ", o \"todos\".")
  if (!is.character(nivel) || length(nivel) == 0 || anyNA(nivel)) {
    detener("`nivel` debe ser \"todos\" o uno o varios niveles. ", opciones)
  }
  limpio <- unique(normalizar_texto(nivel))
  if ("todos" %in% limpio) {
    if (length(limpio) > 1) {
      detener("`nivel = \"todos\"` conserva todas las filas y se pide solo. ", opciones)
    }
    return("todos")
  }
  ajenos <- nivel[!normalizar_texto(nivel) %in% ca_niveles()]
  if (length(ajenos) > 0) {
    detener("`nivel = ", enumerar(ajenos), "` no es una opci\u00f3n v\u00e1lida. ", opciones)
  }
  por_entidad <- FALSE
  for (filas in pedidas) {
    propios <- ca_niveles_de(filas)
    if (!all(limpio %in% propios)) {
      detener(
        "La tabla ", comillas(filas$tabla[1]), " no tiene el nivel ", enumerar(setdiff(limpio, propios)),
        ". Los suyos son ", enumerar(propios), "."
      )
    }
    por_entidad <- por_entidad || "entidad" %in% propios
  }
  if (!is.null(claves) && "nacional" %in% limpio && por_entidad) {
    detener(
      "`nivel = \"nacional\"` es el total del pa\u00eds y no se combina con una entidad en `estado`. ",
      "El total de la entidad se pide con nivel = \"entidad\"."
    )
  }
  limpio
}

# Areas que se conservan: las que se nombran en `nivel` o, si no se nombra ninguna, el total
# del pais, o el de la entidad si se pidio una o si la tabla no trae el del pais.
ca_areas <- function(nivel, filas, claves) {
  areas <- intersect(ca_area(), nivel)
  if (length(areas) > 0) {
    areas
  } else if (is.null(claves) && "nacional" %in% ca_niveles_de(filas)) {
    "nacional"
  } else {
    "entidad"
  }
}

# Archivo del que se lee una tabla (una fila de ca_tablas()). Donde hay dos, el de entidades,
# si trae todas las areas que se piden; si no, el de municipios.
ca_elegir_archivo <- function(filas, nivel, claves) {
  if (nrow(filas) == 1) {
    return(filas)
  }
  areas <- if (is.null(nivel) || identical(nivel, "todos")) "municipio" else ca_areas(nivel, filas, claves)
  sirve <- vapply(strsplit(filas$niveles, " ", fixed = TRUE), function(niveles) all(areas %in% niveles), logical(1))
  filas[if (any(sirve)) which(sirve)[1] else nrow(filas), , drop = FALSE]
}

# Descarga -----------------------------------------------------------------------------

# Carpeta donde se guardan las descargas del Censo Agropecuario: la copia local del usuario
# si la activo (opcion importinegi.cache) o, si no, una carpeta temporal que dura la sesion
# de R.
ca_ruta_local <- function(nombre) {
  carpeta <- if (inegi_cache()) {
    file.path(inegi_cache_dir(), "ca")
  } else {
    file.path(tempdir(), "importinegi", "ca")
  }
  file.path(carpeta, nombre)
}

# Lo que hay que tener para leer una fila de ca_tablas(): la direccion y la ruta local del CSV
# (un zip pequeño, con la tabla), del Excel o de los dos.
ca_partes <- function(fila) {
  partes <- list()
  if (nzchar(fila$archivo)) {
    archivos <- ca_archivos()
    archivos <- archivos[archivos$year == fila$year & basename(archivos$url) == fila$zip, , drop = FALSE]
    if (nrow(archivos) == 0) {
      detener(
        "El registro de bases de datos (", registro_generado(), ") no tiene el archivo ", fila$zip, " del censo de ",
        fila$year, "."
      )
    }
    partes$csv <- list(
      url = archivos$url[1], bytes = archivos$bytes[1],
      local = ca_ruta_local(sub("[.]csv$", ".zip", basename(fila$archivo)))
    )
  }
  if (nzchar(fila$tabulado)) {
    url <- inegi_url(fila$tabulado)
    partes$excel <- list(url = url, bytes = fila$bytes, local = ca_ruta_local(basename(url)))
  }
  partes
}

ca_guardada <- function(parte) {
  if (grepl("[.]xls$", parte$local)) es_xls(parte$local) else file.exists(parte$local) && zip_completo(parte$local)
}

# Fuente del zip que trae el CSV (ver R/utils-zip-remoto.R) y fila de su indice. Si el
# servidor no atiende las solicitudes parciales, envia el zip completo: se conserva, y la
# tabla se toma de el.
ca_ubicar <- function(parte, archivo) {
  completo <- ca_ruta_local(basename(parte$url))
  if (file.exists(completo) && zip_completo(completo)) {
    message("Usando la copia local de ", basename(parte$url), ".")
    fuente <- zip_fuente_local(completo)
  } else {
    fuente <- zip_fuente_remota(parte$url, completo, tamano_texto(parte$bytes))
    if (isTRUE(fuente$completa) && !isTRUE(fuente$avisado)) {
      message(
        "El servidor del INEGI no permiti\u00f3 descargar solo una parte de ", basename(parte$url),
        ": se descarg\u00f3 completo (", tamano_texto(fuente$tamano), ")."
      )
    }
  }
  indice <- zip_fuente_indice(fuente)
  esta <- which(tolower(indice$nombre) == tolower(archivo))
  if (length(esta) != 1) {
    detener(
      "El archivo ", basename(parte$url), " no tiene la estructura esperada: no se encontr\u00f3 ", basename(archivo),
      ". Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
    )
  }
  list(fuente = fuente, entrada = indice[esta, , drop = FALSE])
}

# Descarga lo que falta para leer una tabla y devuelve ca_partes(). `que` es lo que se
# descarga, para los mensajes, y `claves`, las entidades que se conservan.
ca_descargar <- function(fila, que, claves) {
  partes <- ca_partes(fila)
  faltan <- !vapply(partes, ca_guardada, logical(1))
  if (!any(faltan)) {
    message("Usando la copia local de ", que, ".")
    return(partes)
  }
  bytes <- 0
  if (isTRUE(faltan["csv"])) {
    ubicada <- ca_ubicar(partes$csv, fila$archivo)
    if (identical(ubicada$fuente$tipo, "remota")) {
      bytes <- bytes + ubicada$entrada$comprimido
    }
  }
  if (isTRUE(faltan["excel"])) {
    bytes <- bytes + partes$excel$bytes
  }
  # No hay nada que descargar si el zip completo ya esta en la computadora
  if (bytes > 0 && !is.null(claves) && "entidad" %in% ca_niveles_de(fila)) {
    avisar_archivo_nacional(que, claves, tamano_texto(bytes))
  } else if (bytes > 0) {
    message("Descargando ", que, " (", tamano_texto(bytes), ") ...")
  }
  if (isTRUE(faltan["csv"])) {
    zip_fuente_empacar(ubicada$fuente, ubicada$entrada, "tabla.csv", partes$csv$local, progreso = TRUE)
  }
  if (isTRUE(faltan["excel"])) {
    inegi_descargar(partes$excel$url, destino = partes$excel$local, silencioso = TRUE, cache = FALSE)
  }
  partes
}

# Lectura ------------------------------------------------------------------------------

# Error de un archivo que no tiene la forma de siempre.
ca_detener_forma <- function(fila, detalle) {
  detener(
    "No se pudo leer la tabla ", comillas(fila$tabla), " de ", fila$year, ": ", sub("[.]$", "", detalle), ". ",
    "Es posible que el INEGI haya cambiado el archivo; puedes reportarlo en ",
    "https://github.com/crenteriam/importinegi/issues"
  )
}

# Lee una tabla con todas sus filas. `partes` es lo que devuelve ca_descargar(). Lo que no se
# puede leer no se conserva: la siguiente llamada lo descarga otra vez.
ca_leer <- function(fila, partes) {
  carpeta <- tempfile("importinegi_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  csv <- NULL
  if (!is.null(partes$csv)) {
    extraido <- tryCatch(zip_extraer_completo(partes$csv$local, carpeta), error = function(e) e)
    if (inherits(extraido, "error")) {
      unlink(partes$csv$local)
      detener(
        "La descarga lleg\u00f3 incompleta o da\u00f1ada (", sub("[.]$", "", conditionMessage(extraido)), "). ",
        "Intenta de nuevo."
      )
    }
    csv <- file.path(carpeta, "tabla.csv")
  }
  lector <- if (ca_es_reporte(fila$year)) ca_leer_2007 else ca_leer_2022
  leido <- tryCatch(lector(fila, csv, partes$excel$local), error = function(e) e)
  if (inherits(leido, "error")) {
    unlink(vapply(partes, function(parte) parte$local, character(1)))
    ca_detener_forma(fila, conditionMessage(leido))
  }
  leido
}

# Columnas que identifican la fila: son texto. Las demas son numeros, sin depender de los
# datos (regla C-3).
ca_identificacion <- function() {
  c(
    "CONCEPTO", "CULTIVO", "CVE_ENT", "CVE_MUN", "DESCRIPCION", "E03", "ENTIDAD", "ENT_ABR", "ENT_FED", "ENT_FED_DET",
    "ENT_FED_ESPECIE", "ENT_FED_SEXO", "ENT_FED_SUPERFICIE", "ESPECIE", "ESTRATO", "MUNICIPIO", "NIVEL", "NOMBRE",
    "NOM_MUN", "TIPO_UNIDAD"
  )
}

# Convierte en numero las columnas indicadas. "*" y "C" son datos reservados, y "NA", que no
# aplica. En 2007, 12 celdas separan los miles con un espacio ("96 384.78").
ca_numeros <- function(datos, columnas) {
  for (columna in columnas) {
    valores <- trimws(datos[[columna]])
    valores[valores %in% c("", "*", "C", "NA")] <- NA
    numeros <- suppressWarnings(as.numeric(gsub(" ", "", valores, fixed = TRUE)))
    ilegibles <- which(!is.na(valores) & is.na(numeros))
    if (length(ilegibles) > 0) {
      varios <- length(ilegibles) > 1
      warning(
        "La columna `", columna, "` tiene ", length(ilegibles),
        if (varios) " valores que no son n\u00fameros" else " valor que no es un n\u00famero",
        " (por ejemplo, ", comillas(valores[ilegibles[1]]), "): se devuelve", if (varios) "n", " como NA.",
        call. = FALSE
      )
    }
    datos[[columna]] <- numeros
  }
  datos
}

# TRUE en las filas que no tienen ningun valor. is.na() de una tabla completa da una
# advertencia si una columna se llama con ñ y la sesion de R no puede escribirla.
ca_sin_datos <- function(tabla) {
  Reduce(`&`, lapply(tabla, is.na), rep(TRUE, nrow(tabla)))
}

# Texto para comparar nombres: sin acentos, espacios ni puntuacion.
ca_comparable <- function(x) {
  gsub(" ", "", normalizar_texto(x), fixed = TRUE)
}

# Primera hoja de un Excel, con todas las celdas como texto y sin nombres de columna.
ca_hoja <- function(archivo) {
  hoja <- as.data.frame(suppressMessages(readxl::read_excel(
    archivo, sheet = 1, col_names = FALSE, col_types = "text", .name_repair = "minimal"
  )), stringsAsFactors = FALSE)
  names(hoja) <- paste0("V", seq_along(hoja))
  nulos_a_na(texto_ordenar(hoja))
}

# Nombres de las columnas de un Excel, sin las marcas del registro (ver ca_tablas()).
ca_columnas <- function(fila) {
  sub("[*@].*$", "", strsplit(fila$columnas, " ", fixed = TRUE)[[1]])
}

# Edicion 2022 ----------------------------------------------------------------------------

# Devuelve la tabla (`datos`), las claves que se le agregaron (`agregadas`) y las notas.
ca_leer_2022 <- function(fila, csv, excel) {
  datos <- if (is.null(excel)) {
    leer_csv(csv)
  } else {
    ca_leer_xlsx(excel, strsplit(fila$identificacion, " ", fixed = TRUE)[[1]], ca_columnas(fila))
  }
  names(datos) <- ca_mayusculas(names(datos))
  datos <- ca_numeros(datos, setdiff(names(datos), ca_identificacion()))
  niveles <- ca_niveles_de(fila)
  nuevas <- list()
  if ("entidad" %in% niveles) {
    entidad <- ca_entidad(datos)
    if (!"CVE_ENT" %in% names(datos)) {
      nuevas$CVE_ENT <- entidad
    }
    if ("municipio" %in% niveles && !"CVE_MUN" %in% names(datos)) {
      nuevas$CVE_MUN <- ca_clave_municipio(datos, entidad, ca_desglose(fila), ca_municipios(fila$year))
    }
  }
  if (length(nuevas) > 0) {
    datos <- cbind(as.data.frame(nuevas, stringsAsFactors = FALSE), datos)
  }
  list(datos = datos, agregadas = names(nuevas), notas = ca_notas(fila$year, fila$tabla))
}

# Lee un tabulado de 2022. El ultimo renglon de su encabezado tiene una letra por columna de
# datos ("A", "B<=A"); lo que sigue son los datos, hasta la primera nota.
ca_leer_xlsx <- function(archivo, identificacion, columnas) {
  hoja <- as.matrix(ca_hoja(archivo))
  dimnames(hoja) <- NULL
  letras <- matrix(grepl("^[A-Z]{1,2} *([<=].*)?$", hoja) & !is.na(hoja), nrow(hoja))
  renglon <- which(rowSums(letras) == length(columnas) & rowSums(!is.na(hoja)) == length(columnas))
  if (length(renglon) != 1 || min(which(letras[renglon, ])) != length(identificacion) + 1) {
    detener("el encabezado del tabulado ", basename(archivo), " no es el esperado")
  }
  cuerpo <- hoja[-seq_len(renglon), c(seq_along(identificacion), which(letras[renglon, ])), drop = FALSE]
  fin <- which(grepl("^(nota|fuente|na:|[*]|[0-9] )", tolower(cuerpo[, 1])))
  if (length(fin) > 0) {
    cuerpo <- cuerpo[seq_len(fin[1] - 1), , drop = FALSE]
  }
  datos <- as.data.frame(cuerpo[rowSums(!is.na(cuerpo)) > 0, , drop = FALSE], stringsAsFactors = FALSE)
  names(datos) <- c(identificacion, columnas)
  datos
}

# Clave de la entidad de cada fila, de la columna que la traiga: sola, pegada a la abreviatura
# ("01 AGS") o, si solo esta el nombre, la del nombre.
ca_entidad <- function(datos) {
  for (columna in intersect(c("CVE_ENT", "E03"), names(datos))) {
    return(datos[[columna]])
  }
  for (columna in intersect(c("ENT_FED", "NOMBRE", "ENT_ABR"), names(datos))) {
    if (grepl("^[0-9]{2} [A-Z]{3}$", datos[[columna]][1])) {
      return(substr(datos[[columna]], 1, 2))
    }
  }
  nombres <- unique(datos$ENT_FED)
  claves <- vapply(nombres, estado_clave, character(1), USE.NAMES = FALSE)
  claves[match(datos$ENT_FED, nombres)]
}

# Municipios de una edicion, en el orden de sus claves. Si el paquete no trae la lista de una
# posterior, usa la ultima que tiene.
ca_municipios <- function(year) {
  conocidos <- unique(ca_interno$municipios$year)
  ca_internas("municipios", if (year %in% conocidos) year else max(conocidos))
}

# Clave del municipio de cada fila; en los totales, "000", como el INEGI.
#
# 25 tablas traen la clave en una columna y no llegan aqui; 10 la traen pegada al nombre
# ("001 Aguascalientes"), y en las demas solo esta el nombre. Ahi se busca en la lista de la
# edicion. Los municipios van en el mismo orden en todas las tablas: cuando en una entidad hay
# dos con el mismo nombre (San Juan Mixtepec y San Pedro Mixtepec, en Oaxaca), el primero que
# aparece es el primero de la lista. Se comprobo con las 49 tablas que traen el numero de
# unidades: es el mismo que en la tabla "04", que si trae la clave.
ca_clave_municipio <- function(datos, entidad, desglose, municipios) {
  nombre <- datos[[if ("NOM_MUN" %in% names(datos)) "NOM_MUN" else "MUNICIPIO"]]
  clave <- rep("000", nrow(datos))
  con <- !is.na(nombre)
  if (all(grepl("^[0-9]{3}( |$)", nombre[con]))) {
    clave[con] <- substr(nombre[con], 1, 3)
    return(clave)
  }
  # En los tabulados, los homonimos de Oaxaca llevan su distrito
  texto <- sub("dist[a-z]*[0-9]{2}$", "", ca_comparable(nombre))
  # Donde empieza cada municipio: en su total o, si la tabla no lo trae, donde cambia el nombre
  total <- if (nzchar(desglose)) is.na(datos[[desglose]]) else rep(TRUE, nrow(datos))
  antes <- c(NA, texto[-length(texto)])
  inicio <- con & (total | is.na(antes) | antes != texto)
  llave <- paste(entidad[inicio], texto[inicio])
  lista <- paste(municipios$CVE_ENT, ca_comparable(municipios$NOMBRE))
  vez <- function(x) stats::ave(seq_along(x), x, FUN = seq_along)
  halladas <- municipios$CVE_MUN[match(paste(llave, vez(llave)), paste(lista, vez(lista)))]
  # Si faltara uno de los homonimos, no se sabria cual es el que esta
  homonimos <- unique(lista[duplicated(lista)])
  dudosos <- homonimos[vapply(homonimos, function(uno) sum(llave == uno) != sum(lista == uno), logical(1))]
  halladas[llave %in% dudosos] <- NA
  clave[con] <- halladas[cumsum(inicio)[con]]
  clave
}

# Edicion 2007 ----------------------------------------------------------------------------

ca_leer_2007 <- function(fila, csv, excel) {
  cuerpo <- ca_leer_reporte(csv)
  notas <- attr(cuerpo, "notas")
  if (!is.null(excel)) {
    cuerpo <- ca_cambiar_cifras(cuerpo, ca_leer_xls(excel), fila)
  }
  # Los renglones que solo tienen nombre son el titulo de un cultivo o de un producto
  titulo <- ca_sin_datos(cuerpo[-1])
  datos <- ca_ubicar_2007(cuerpo[[1]], titulo, "municipio" %in% ca_niveles_de(fila))
  desglose <- ca_desglose(fila)
  if (nzchar(desglose)) {
    datos[[desglose]] <- ca_cultivo(cuerpo[[1]][titulo][cumsum(titulo)])
  }
  datos <- cbind(datos, cuerpo)[!titulo, , drop = FALSE]
  rownames(datos) <- NULL
  datos <- ca_numeros(datos, setdiff(names(cuerpo)[-1], "UNIDAD_DE_MEDIDA"))
  list(datos = datos, agregadas = c("CVE_ENT", "CVE_MUN"), notas = notas)
}

# Lee un cuadro de 2007, que es un reporte: titulo, renglones vacios, encabezado, datos y
# notas. Devuelve los datos; las notas van en el atributo "notas".
ca_leer_reporte <- function(archivo) {
  columnas <- max(utils::count.fields(archivo, sep = ",", quote = "\"", blank.lines.skip = FALSE), na.rm = TRUE)
  celdas <- utils::read.csv(
    archivo,
    header = FALSE, colClasses = "character", encoding = "UTF-8", na.strings = "", fill = TRUE,
    strip.white = !espacio_duro_es_espacio(), col.names = paste0("V", seq_len(columnas)), stringsAsFactors = FALSE
  )
  celdas <- nulos_a_na(texto_ordenar(celdas))
  encabezado <- which(
    grepl("^(entidad|cultivo|principalproducto)", ca_comparable(celdas[[1]])) & rowSums(!is.na(celdas)) >= 2
  )
  if (length(encabezado) == 0) {
    detener("no se encontr\u00f3 el encabezado del cuadro")
  }
  nombres <- gsub("_+", "_", unlist(celdas[encabezado[1], ], use.names = FALSE))
  nombres <- ca_mayusculas(gsub(" ", "", nombres, fixed = TRUE))
  cuerpo <- celdas[-seq_len(encabezado[1]), , drop = FALSE]
  # Una columna sin nombre no tiene datos o, en el cuadro 28 por entidad, repite la anterior
  cuerpo <- cuerpo[, !is.na(nombres), drop = FALSE]
  names(cuerpo) <- nombres[!is.na(nombres)]
  partido <- ca_separar_notas(cuerpo)
  datos <- partido$datos
  attr(datos, "notas") <- partido$notas[!grepl("^http", partido$notas)]
  datos
}

# Separa los datos de un cuadro de 2007 de las notas que lleva al pie.
ca_separar_notas <- function(cuerpo) {
  texto <- ca_comparable(cuerpo[[1]])
  solo_texto <- ca_sin_datos(cuerpo[-1])
  nota <- grepl(
    "^(nota|fuente|http|cdato|lainformacionque|lasumade|enlaconformacion|alasuma|aincluye|bincluye|cincluye)", texto
  ) & (solo_texto | grepl("^nota", texto))
  fin <- if (any(nota)) which(nota)[1] - 1 else nrow(cuerpo)
  notas <- cuerpo[[1]][seq_len(nrow(cuerpo)) > fin]
  datos <- cuerpo[seq_len(fin), , drop = FALSE]
  datos <- datos[!is.na(datos[[1]]) & !texto[seq_len(fin)] %in% c("continua", "conclusion"), , drop = FALSE]
  rownames(datos) <- NULL
  list(datos = datos, notas = notas[!is.na(notas)])
}

# Lee un tabulado de 2007. Los datos empiezan en el primer renglon con cifras o asteriscos, o
# en el titulo del producto que lo precede. Se quitan las columnas que no tienen cifras.
ca_leer_xls <- function(archivo) {
  hoja <- ca_hoja(archivo)
  cifra <- function(x) !is.na(x) & (x == "*" | grepl("^-?[0-9][0-9 .,Ee+-]*$", x))
  con_datos <- rowSums(vapply(hoja[-1], cifra, logical(nrow(hoja)))) > 0 & !is.na(hoja[[1]])
  if (!any(con_datos)) {
    detener("el tabulado ", basename(archivo), " no tiene datos")
  }
  inicio <- which(con_datos)[1]
  while (inicio > 1 && !is.na(hoja[[1]][inicio - 1]) && all(is.na(hoja[inicio - 1, -1]))) {
    inicio <- inicio - 1
  }
  cuerpo <- ca_separar_notas(hoja[inicio:nrow(hoja), , drop = FALSE])$datos
  util <- vapply(cuerpo, function(x) any(cifra(x)), logical(1))
  util[1] <- TRUE
  cuerpo[, util, drop = FALSE]
}

# Pone las cifras del tabulado en un cuadro cuyo CSV las trae mal. Los nombres de las filas son
# los del CSV, que se escriben como en los demas cuadros. En el 80 por entidad hay dos mal: se
# toman del tabulado.
ca_cambiar_cifras <- function(cuerpo, tabulado, fila) {
  columnas <- ca_columnas(fila)
  if (ncol(tabulado) != length(columnas) + 1 || nrow(tabulado) != nrow(cuerpo)) {
    detener(
      "el tabulado tiene ", ncol(tabulado), " columnas y ", nrow(tabulado), " filas, y se esperaban ",
      length(columnas) + 1, " y ", nrow(cuerpo)
    )
  }
  nombres <- cuerpo[[1]]
  if (fila$tabla == "80") {
    correctos <- ca_comparable(tabulado[[1]])
    malos <- which(ca_comparable(nombres) != correctos)
    # Escritos como en otra fila del cuadro, si esta
    otra <- match(correctos[malos], ca_comparable(nombres))
    nombres[malos] <- ifelse(is.na(otra), tabulado[[1]][malos], nombres[otra])
  }
  tabulado[[1]] <- nombres
  names(tabulado) <- c(names(cuerpo)[1], columnas)
  tabulado
}

# Claves de las entidades por su nombre, como se escriben en los cuadros de 2007. En algunos
# hay dos mal escritas.
ca_entidades_2007 <- function() {
  estados <- inegi_estados()[-1, ]
  alias <- lapply(estados$clave, function(clave) {
    ca_comparable(c(estados$nombre[estados$clave == clave], estados_alias()[[clave]]))
  })
  names(alias) <- estados$clave
  alias[["02"]] <- c(alias[["02"]], "bajacaliformia")
  alias[["16"]] <- c(alias[["16"]], "michoacandeocampo", "michoacanndeocampo")
  stats::setNames(rep(names(alias), lengths(alias)), unlist(alias, use.names = FALSE))
}

# Clave de la entidad y del municipio de cada fila de un cuadro de 2007. Los municipios siguen
# a la fila de su entidad y van en el orden de su clave: por eso, el municipio Morelos, de
# Michoacan, no se confunde con la entidad. Lo mismo dicen los cuadros que el INEGI publica
# aparte para cada entidad: en el primero coinciden las 2,480 filas.
ca_ubicar_2007 <- function(nombre, titulo, municipal) {
  texto <- sub("distr([0-9]{2})$", "dto\\1", ca_comparable(nombre))
  entidades <- ca_entidades_2007()
  # El censo escribe 13 municipios de otra manera que el Marco Geoestadistico de 2005
  municipios <- ca_municipios(2007L)
  otros <- municipios[nzchar(municipios$OTRO), ]
  otros$NOMBRE <- otros$OTRO
  municipios <- rbind(municipios, otros)
  de_la_entidad <- split(stats::setNames(municipios$CVE_MUN, ca_comparable(municipios$NOMBRE)), municipios$CVE_ENT)
  entidad <- municipio <- rep(NA_character_, length(nombre))
  actual <- NA_character_
  ultima <- "000"
  for (i in seq_along(nombre)) {
    if (titulo[i]) {
      actual <- NA_character_
      ultima <- "000"
      next
    }
    if (texto[i] == "estadosunidosmexicanos") {
      actual <- "00"
      ultima <- "000"
    } else {
      # En los cuadros por entidad no hay municipios: ahi, Morelos es la entidad
      clave <- if (municipal && !is.na(actual) && actual != "00") unname(de_la_entidad[[actual]][texto[i]]) else NA
      if (!is.na(clave) && clave > ultima) {
        ultima <- clave
      } else if (texto[i] %in% names(entidades) && (is.na(actual) || entidades[[texto[i]]] > actual)) {
        actual <- entidades[[texto[i]]]
        ultima <- "000"
      } else {
        detener("no se reconoce el \u00e1rea \"", nombre[i], "\"")
      }
    }
    entidad[i] <- actual
    municipio[i] <- ultima
  }
  data.frame(CVE_ENT = entidad, CVE_MUN = municipio, stringsAsFactors = FALSE)
}

# Nombre de un cultivo o de un producto. El mismo viene escrito de varias maneras ("avena
# forrajera", "Avena Forrajera", "Tomate_Rojo"): se deja con mayuscula inicial en todos los
# cuadros.
ca_cultivo <- function(x) {
  x <- tolower(chartr(ca_acentos(TRUE), ca_acentos(FALSE), gsub("_", " ", x, fixed = TRUE)))
  paste0(ca_mayusculas(substr(x, 1, 1)), substring(x, 2))
}

# Letras con acento, dieresis o tilde del español. Una sesion de R que no puede escribirlas no
# las cambia con toupper() ni con tolower().
ca_acentos <- function(mayusculas) {
  if (mayusculas) "\u00c1\u00c9\u00cd\u00d3\u00da\u00dc\u00d1" else "\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc\u00f1"
}

ca_mayusculas <- function(x) {
  toupper(chartr(ca_acentos(FALSE), ca_acentos(TRUE), x))
}

# Niveles ------------------------------------------------------------------------------------

# Conserva las filas del desglose pedido en `nivel`. Las areas se juntan y se cruzan con el
# otro desglose, que sale en su total si no se nombra. Si la tabla no trae ese total, sale
# siempre desglosada. Los titulos ("Anuales", "Perennes") no son un cultivo.
ca_elegir_nivel <- function(datos, fila, nivel, claves) {
  if (is.null(nivel) || identical(nivel, "todos")) {
    return(datos)
  }
  filas <- rep(TRUE, nrow(datos))
  if ("CVE_ENT" %in% names(datos)) {
    municipio <- if ("CVE_MUN" %in% names(datos)) datos$CVE_MUN else "000"
    area <- ifelse(datos$CVE_ENT == "00", "nacional", ifelse(municipio %in% "000", "entidad", "municipio"))
    filas <- area %in% ca_areas(nivel, fila, claves)
  }
  desglose <- ca_desglose(fila)
  if (desglose %in% names(datos)) {
    valor <- datos[[desglose]]
    detalle <- names(ca_desgloses())[ca_desgloses() == desglose] %in% nivel || fila$total == "no"
    filas <- filas & if (detalle) !is.na(valor) & !valor %in% c("Anuales", "Perennes") else is.na(valor)
  } else if (nzchar(desglose)) {
    # La "for26" trae la especie en la columna del area: el titulo es la fila sin cifras
    filas <- filas & !ca_sin_datos(datos[setdiff(names(datos), ca_identificacion())])
  }
  datos <- datos[filas, , drop = FALSE]
  rownames(datos) <- NULL
  datos
}

# Avisos -------------------------------------------------------------------------------------

# Lo que no va como lo publica el INEGI (regla A-11): la tabla se leyo del Excel, columnas a
# las que el paquete puso nombre, claves agregadas y, en 2007, un reporte convertido en tabla.
ca_avisar_forma <- function(fila, agregadas) {
  tabla <- comillas(fila$tabla)
  reporte <- ca_es_reporte(fila$year)
  if (nzchar(fila$tabulado)) {
    message(if (reporte) "El cuadro " else "La tabla ", tabla, " se lee del tabulado en Excel: ", fila$motivo, ".")
    ca_avisar_nombres(fila)
  }
  if (reporte) {
    desglose <- ca_desglose(fila)
    message(
      "El INEGI publica los cuadros de ", fila$year, " como reportes. ca() quita del cuadro ", tabla,
      " el t\u00edtulo y las notas (las notas quedan en el atributo \"nota\")",
      if (nzchar(desglose)) paste0(", pone el ", tolower(desglose), " en la columna `", desglose, "`"),
      " y agrega las claves `CVE_ENT` y `CVE_MUN`."
    )
  } else if (length(agregadas) > 0) {
    message(
      "ca() agrega a la tabla ", tabla, if (length(agregadas) == 1) " la columna " else " las columnas ",
      paste0("`", agregadas, "`", collapse = " y "), ", que el archivo del INEGI no trae."
    )
  }
  invisible(NULL)
}

# Columnas del tabulado a las que el INEGI no da nombre, porque no estan en los datos abiertos de
# esa tabla. El paquete usa el que tienen en otra tabla o, si no estan en ninguna, uno propio.
ca_avisar_nombres <- function(fila) {
  marcadas <- strsplit(fila$columnas, " ", fixed = TRUE)[[1]]
  marcadas <- marcadas[grepl("[*@]", marcadas)]
  if (length(marcadas) == 0) {
    return(invisible(NULL))
  }
  de_otra <- grepl("@", marcadas, fixed = TRUE)
  nombres <- paste0("`", sub("[*@].*$", "", marcadas), "`")
  message(
    "El INEGI no da nombre de variable a algunas columnas de la tabla ", comillas(fila$tabla), ". ca() las llama ",
    if (any(de_otra)) {
      paste0(
        paste(nombres[!de_otra], collapse = ", "), " y, como en la tabla ",
        comillas(sub("^.*@", "", marcadas[de_otra][1])), ", ", ca_lista(nombres[de_otra])
      )
    } else {
      ca_lista(nombres)
    },
    ". El diccionario dice qu\u00e9 es cada una: ca(", fila$year, ", tabla = \"diccionario\")."
  )
}

# "a", "a y b", "a, b y c"
ca_lista <- function(textos) {
  if (length(textos) < 2) {
    return(textos)
  }
  paste(paste(textos[-length(textos)], collapse = ", "), "y", textos[length(textos)])
}

# Lo que puede cambiar un resultado (regla A-9). Se dice solo si las filas que se devuelven lo
# traen. `datos` son esas filas, y `claves`, las entidades pedidas.
ca_avisar_anomalias <- function(datos, fila, nivel, claves) {
  tabla <- comillas(fila$tabla)
  niveles <- ca_niveles_de(fila)
  ausentes <- if (!is.null(claves) && "entidad" %in% niveles) setdiff(claves, datos$CVE_ENT)
  if (length(ausentes) > 0) {
    estados <- inegi_estados()
    message("La tabla ", tabla, " no trae datos de ", ca_lista(estados$nombre[match(ausentes, estados$clave)]), ".")
  }
  if ("nacional" %in% nivel && !"nacional" %in% niveles) {
    message(
      "El cuadro ", tabla, " por municipio no trae el total del pa\u00eds: p\u00eddelo aparte, con nivel = \"nacional\"."
    )
  }
  desglose <- setdiff(niveles, ca_area())
  if (fila$total == "no" && !is.null(nivel) && !any(c("todos", desglose) %in% nivel)) {
    message("La tabla ", tabla, " no trae el total por ", desglose, ": sale desglosada.")
  }
  if (fila$year == 2007L && "municipio" %in% niveles) {
    ca_avisar_2007(fila$tabla, claves)
  } else if (fila$year == 2022L) {
    ca_avisar_2022(fila$tabla, datos)
  }
  invisible(NULL)
}

ca_avisar_2022 <- function(tabla, datos) {
  aves <- intersect(c("UO_AVES", "EXIST_AVES_UO"), names(datos))
  if (tabla %in% c("gan01", "gan02") && length(aves) > 0 && any(datos$CVE_MUN != "000")) {
    message(
      "En los municipios de la tabla ", comillas(tabla), ", no uses `", aves, "` (aves): el INEGI capt\u00f3 por ",
      "entidad a los grandes productores av\u00edcolas, y en sus tabulados marca ese dato como \u00abno aplica\u00bb."
    )
  }
  if (tabla %in% paste0("soc0", 1:4) && !all(is.na(datos$ESTRATO))) {
    message(
      "En las filas de hombres y de mujeres de la tabla ", comillas(tabla), ", el 0 de `UP_TOTAL` significa que ",
      "no aplica."
    )
  }
  if (tabla == "for17" && anyNA(datos$ESPECIE)) {
    message("En las filas sin especie de la tabla \"for17\", el 0 no es un total: el tabulado las deja vac\u00edas.")
  }
}

# Los cuadros de cultivos por municipio solo nombran cuatro o cinco principales por entidad y juntan
# los demas en "Otros cultivos", tambien los que el INEGI publico aparte: los del "8a", de dos
# entidades, y los del "10a", de todas menos tres. En las 32 entidades, el 10 por municipio suma
# lo mismo que el 10 por entidad, sin contar el "10a".
ca_avisar_2007 <- function(tabla, claves) {
  if (tabla %in% c("8", "9", "10")) {
    aparte <- if (tabla == "8" && (is.null(claves) || any(c("02", "05") %in% claves))) {
      paste0(
        " Ah\u00ed cuenta casi todo el algod\u00f3n de Baja California y de Coahuila: el cuadro \"8a\" lo trae aparte. ",
        "Por entidad, el cuadro \"8\" s\u00ed lo nombra."
      )
    } else if (tabla == "10" && (is.null(claves) || !all(claves %in% c("03", "09", "29")))) {
      paste0(
        " Ah\u00ed cuenta el lim\u00f3n agrio, que es casi todo el lim\u00f3n, y algunos pastos cultivados: el cuadro \"10a\" ",
        "los trae aparte, para algunas entidades. Por entidad, el cuadro \"10\" s\u00ed los nombra."
      )
    }
    message(
      "Por municipio, el cuadro ", comillas(tabla), " solo nombra los cultivos principales de cada entidad y junta ",
      "los dem\u00e1s en \"Otros cultivos\".", aparte
    )
  }
  if (tabla == "80") {
    message(
      "Al cuadro \"80\" por municipio le faltan filas: trae 132 de municipios y los tabulados por entidad suman 519. ",
      "Est\u00e1n en https://www.inegi.org.mx/programas/cagf/2007/."
    )
  }
}

# Avisa que las tablas mezclan totales y detalle, cuando no se indico `nivel` (regla A-5).
ca_avisar_totales <- function(filas, claves) {
  mezclan <- vapply(filas, function(fila) "entidad" %in% ca_niveles_de(fila), logical(1))
  if (!any(mezclan)) {
    return(invisible(NULL))
  }
  niveles <- ca_niveles_de(do.call(rbind, filas[mezclan]))
  if (!is.null(claves)) {
    niveles <- setdiff(niveles, "nacional")
  }
  message(
    if (sum(mezclan) == 1) "La tabla trae" else "Las tablas traen", " totales y detalle: sumar una columna completa ",
    "cuenta varias veces las mismas unidades. Elige las filas con `nivel`: ", enumerar(niveles), "."
  )
}

# Flujo de la funcion ---------------------------------------------------------------------------

ca_obtener <- function(year, estado, tabla, nivel) {
  tablas <- ca_tablas()
  if (nrow(tablas) == 0) {
    detener("El registro de bases de datos no tiene las tablas del Censo Agropecuario.")
  }
  year <- ca_validar_year(year, tablas)
  propias <- tablas[tablas$year == year, , drop = FALSE]
  tabla <- ca_validar_tabla(tabla, year, estado, tablas)
  if (identical(tabla, "indice")) {
    return(ca_indice(propias))
  }
  if (identical(tabla, "diccionario")) {
    return(ca_diccionario(year))
  }
  claves <- ca_validar_estado(estado, year, propias)
  pedidas <- lapply(tabla, function(clave) propias[propias$tabla == clave, , drop = FALSE])
  nivel <- ca_validar_nivel(nivel, pedidas, claves)
  filas <- lapply(pedidas, ca_elegir_archivo, nivel = nivel, claves = claves)
  if (any(vapply(filas, function(fila) nzchar(fila$tabulado), logical(1)))) {
    requiere_paquete("readxl")
  }

  leidas <- stats::setNames(vector("list", length(filas)), tabla)
  fuentes <- character()
  for (i in seq_along(filas)) {
    leida <- tryCatch(
      ca_leer_tabla(filas[[i]], nivel, claves),
      error = function(e) {
        # Lo que ya se descargo sigue en la carpeta de la sesion
        if (i == 1) {
          stop(e)
        }
        detener(conditionMessage(e), " ", aviso_reintento(i - 1))
      }
    )
    leidas[[i]] <- leida$datos
    fuentes <- c(fuentes, leida$fuente)
  }
  if (is.null(nivel) && sum(vapply(leidas, nrow, integer(1))) > 0) {
    ca_avisar_totales(filas, claves)
  }
  resultado <- if (length(leidas) == 1) leidas[[1]] else leidas
  attr(resultado, "fuente") <- unique(fuentes)
  resultado
}

# Descarga y lee una tabla, conserva las filas pedidas y da sus avisos.
ca_leer_tabla <- function(fila, nivel, claves) {
  que <- paste0("la tabla ", comillas(fila$tabla), " del ", ca_nombre(fila$year))
  partes <- ca_descargar(fila, que, claves)
  por_entidad <- "entidad" %in% ca_niveles_de(fila)
  if (!is.null(claves) && !por_entidad) {
    message("La tabla ", comillas(fila$tabla), " solo trae datos de todo el pa\u00eds: se devuelve completa.")
  }
  leido <- ca_leer(fila, partes)
  ca_avisar_forma(fila, leido$agregadas)
  datos <- leido$datos
  if (!is.null(claves) && por_entidad) {
    datos <- datos[datos$CVE_ENT %in% claves, , drop = FALSE]
    rownames(datos) <- NULL
  }
  datos <- ca_elegir_nivel(datos, fila, nivel, claves)
  ca_avisar_anomalias(datos, fila, nivel, claves)
  if (length(leido$notas) > 0) {
    attr(datos, "nota") <- leido$notas
  }
  list(datos = datos, fuente = vapply(partes, function(parte) parte$url, character(1), USE.NAMES = FALSE))
}
