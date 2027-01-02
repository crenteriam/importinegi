#' Censos Económicos (CE)
#'
#' Descarga los resultados de los Censos Económicos (CE), desde el de 2004, por municipio, actividad económica y estrato de personal ocupado, y los devuelve como data.frame.
#'
#' Los CE se levantan cada cinco años y cubren todas las actividades económicas, salvo las agrícolas, ganaderas y forestales. El INEGI no publica sus microdatos: publica resultados agregados, que son los que descarga la función. Comprenden a las unidades económicas del sector privado y a las empresas paraestatales; no incluyen los establecimientos de las zonas rurales, que el INEGI publica aparte, ni los del sector público. Los datos son del año anterior al censo: los de 2024 son de 2023.
#'
#' Cada fila es una combinación de área, actividad y estrato, con 98 variables: unidades económicas (\code{UE}), personal ocupado, remuneraciones, gastos, ingresos, producción, valor agregado, existencias y activos fijos. El argumento \code{tabla} elige lo que se devuelve:
#' \describe{
#'   \item{\code{"resultados"}}{La tabla de datos.}
#'   \item{\code{"catalogos"}}{Los nombres de las actividades, de los municipios y de los estratos, en tres tablas.}
#'   \item{\code{"diccionario"}}{La descripción de cada columna de los datos.}
#' }
#'
#' En cada edición, el INEGI vuelve a publicar los censos anteriores. El argumento \code{scian} elige la edición por el clasificador de actividades que usa:
#' \describe{
#'   \item{\code{2023}}{Edición de 2024. Cubre los censos de 2004 a 2024 con el mismo clasificador.}
#'   \item{\code{2018}}{Edición de 2019. No tiene el censo de 2024, pero omite menos datos de los anteriores y agrega 84 indicadores (promedios y porcentajes).}
#' }
#'
#' \code{bases_importinegi("ce")} lista los censos y sus ediciones sin descargar nada.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga solo la tabla que se pide y la lee en formato CSV. Lo descargado se conserva durante la sesión de R: pedir otro desglose de los mismos datos no repite la descarga. Las 32 entidades del censo de 2024 pesan 86 MB; completas ocupan 1.5 GB de memoria, y R usa cerca de 2.6 GB al leerlas. Requiere conexión a internet.
#'
#' @section Entidades federativas:
#' El archivo nacional, que se descarga por omisión, trae solo los totales del país, sin entidades ni municipios. Con una o varias entidades, la función descarga el archivo de cada una, que trae sus totales y los de sus municipios, y los combina en una sola tabla. Las 32 entidades se piden con \code{estado = 1:32}.
#'
#' @section Niveles de agregación:
#' La tabla mezcla totales y detalle: sumar una columna completa cuenta varias veces las mismas unidades. El argumento \code{nivel} elige un desglose. Se escriben los niveles que se necesitan, y lo que no se menciona sale en su total:
#' \describe{
#'   \item{Área}{\code{"entidad"} y \code{"municipio"}. Si no se mencionan, el total de la entidad o, en el archivo nacional, el del país.}
#'   \item{Actividad}{\code{"total"}, \code{"sector"}, \code{"subsector"}, \code{"rama"}, \code{"subrama"} y \code{"clase"}. Si no se mencionan, el total de las actividades.}
#'   \item{Personal ocupado}{\code{"estrato"}. Si no se menciona, la suma de los estratos.}
#' }
#' Por ejemplo, \code{nivel = c("municipio", "sector")} devuelve los sectores de cada municipio.
#'
#' En los censos de 2004 y 2009, el INEGI no desglosa la rama 7225 (restaurantes y servicios similares): su fila se conserva también en los niveles \code{"subrama"} y \code{"clase"}, para que sumen el total. En los censos de 2004 a 2019 con \code{scian = 2023}, cerca de un tercio de las combinaciones de área y actividad no tiene estratos: con \code{"estrato"} no aparecen, y la función lo avisa.
#'
#' @section Cómo unir las tablas:
#' Los nombres de las claves están en los catálogos. El de actividades se une por \code{CODIGO}; el de municipios, por \code{E03} y \code{E04} o, con \code{scian = 2018}, por \code{ENTIDAD} y \code{MUNICIPIO}. Ninguna columna indica el año: para juntar varios censos hay que agregarla antes, y conviene que sean de la misma edición, porque el clasificador cambia de una a otra.
#'
#' @section Contenido de las tablas:
#' Los nombres de las columnas son los del INEGI y cambian con la edición. Con \code{scian = 2023}, el área está en \code{E03} (entidad) y \code{E04} (municipio), y la actividad, en una columna por nivel, de \code{SECTOR} a \code{CLASE}, y en \code{CODIGO}. Con \code{scian = 2018}, están en \code{ENTIDAD}, \code{MUNICIPIO} y \code{CODIGO}. Las claves son texto, con sus ceros a la izquierda, y las demás columnas son números. Los valores monetarios están en millones de pesos corrientes y las horas trabajadas, en miles.
#'
#' En una clave, \code{NA} indica un total. En una variable, indica un dato que el INEGI omite por confidencialidad: por eso, sumar el detalle puede dar menos que el total. La fila conserva las unidades económicas y, con \code{scian = 2018}, también los indicadores cuando son dos unidades o más. El texto \code{"NULL"} también se convierte en \code{NA}.
#'
#' El estrato (\code{ID_ESTRATO}) vale \code{1} (hasta 10 personas), \code{2} (de 11 a 50), \code{3} (de 51 a 250) o \code{4} (251 o más). El \code{99} reúne los estratos que el INEGI agrupa por confidencialidad y repite el total.
#'
#' @param year Año del censo en formato numérico. Es obligatorio. Los años disponibles, desde 2004, se consultan con \code{bases_importinegi("ce")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. \code{"nacional"} devuelve los totales del país, sin entidades. Por omisión, \code{"nacional"}.
#' @param tabla Tabla que se devuelve: \code{"resultados"} (por omisión), \code{"catalogos"} o \code{"diccionario"}. En las dos últimas, \code{estado} y \code{nivel} no cambian el resultado.
#' @param nivel Nivel o niveles que se conservan: \code{"entidad"}, \code{"municipio"}, \code{"total"}, \code{"sector"}, \code{"subsector"}, \code{"rama"}, \code{"subrama"}, \code{"clase"} y \code{"estrato"} (ver la sección Niveles de agregación), o \code{"todos"} para conservar todas las filas. Por omisión, todas, con un aviso.
#' @param scian Año del clasificador de actividades (Sistema de Clasificación Industrial de América del Norte, SCIAN), que identifica la edición de los datos: \code{2023} o \code{2018}. Por omisión, la que \code{bases_importinegi("ce")} lista primero en cada censo: \code{2023} en los de 2004 a 2024.
#'
#' @examples
#'
#' # Consulta los censos disponibles y sus ediciones, sin descargar nada
#' censos = bases_importinegi("ce")
#'
#' \dontrun{
#' # Descarga los resultados nacionales del censo de 2024, con todas las filas
#' nacional = ce(year = 2024)
#'
#' # Descarga los totales de cada sector en las 32 entidades
#' sectores = ce(2024, estado = 1:32, nivel = "sector")
#'
#' # Descarga las clases de actividad de cada municipio de Jalisco
#' jalisco = ce(2024, estado = "Jalisco", nivel = c("municipio", "clase"))
#'
#' # Descarga los mismos resultados del censo de 2014, en la edición de 2019
#' jalisco14 = ce(2014, estado = "Jalisco", nivel = c("municipio", "clase"),
#'                scian = 2018)
#'
#' # Agrega el nombre de cada sector
#' catalogos = ce(2024, tabla = "catalogos")
#' sectores = merge(sectores, catalogos$actividades, by = "CODIGO")
#'
#' # Calcula el personal ocupado por unidad económica
#' sectores$PERSONAL = sectores$H001A / sectores$UE
#'
#' # Consulta la descripción de las variables y la dirección de los archivos
#' diccionario = ce(2024, tabla = "diccionario")
#' attr(jalisco, "fuente")
#' }
#' @return Con \code{tabla = "resultados"} o \code{"diccionario"}, un data.frame. Con \code{"catalogos"}, una lista con tres data.frame: \code{actividades}, \code{municipios} y \code{estratos}. El atributo \code{"fuente"} contiene la dirección de los archivos descargados.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, los censos disponibles y cuánto pesan. \code{\link{enaproce}} para la productividad y la competitividad de las empresas. \code{\link{catalogo_inegi}} para la documentación de los censos en la Red Nacional de Metadatos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("censos-economicos")} explica la función con ejemplos.
#' @export

ce <- function(year, estado = NULL, tabla = "resultados", nivel = NULL, scian = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  ce_obtener(year, estado, tabla, nivel, scian)
}

# Censos Economicos -------------------------------------------------------------
#
# El INEGI no publica los microdatos de los Censos Economicos. Lo que se puede
# descargar son los datos abiertos: resultados agregados, en una sola tabla con
# una fila por area, actividad y estrato de personal ocupado. Hay un zip por
# censo y entidad, mas uno nacional, y los censos de 2004 a 2019 estan en dos
# ediciones. La forma se reviso el 24 y el 25 de diciembre de 2026: el indice,
# el encabezado y la primera fila de los 297 zip, y completas las tablas
# nacionales de las dos ediciones y las de Aguascalientes, Colima y Tlaxcala de
# varios censos (20 tablas).
#
#   - Edicion de 2024 (SCIAN 2023; censos de 2004 a 2024): 107 columnas, con un
#     nivel de actividad por columna (SECTOR a CLASE). CSV en UTF-8 sin marca de
#     orden de bytes; las claves de sector de dos digitos traen un espacio al
#     final ("11 "); la celda omitida esta vacia.
#   - Edicion de 2019 (SCIAN 2018; censos de 2004 a 2019): 186 columnas, las
#     mismas variables y 84 indicadores, con la actividad solo en CODIGO. CSV
#     con marca de orden de bytes; las claves empiezan con un tabulador; la
#     celda omitida es un espacio (vacia en el censo de 2019), y cada fila
#     termina con una coma de mas: 187 campos con 186 nombres.
#   - Totales: las columnas de area y de actividad van vacias, y tambien
#     ID_ESTRATO en la suma de los estratos. Cada nivel es una particion
#     completa: suma el total. La excepcion es la rama 7225 en los censos de
#     2004 y 2009, que el INEGI no desglosa (ver ce_filas_nivel()).
#   - El estrato 99 (agrupados por confidencialidad) es el unico estrato de su
#     combinacion y repite la suma.
#   - Los archivos nacionales no traen entidades ni municipios.
#   - El zip trae ademas los catalogos y el diccionario, que son iguales en
#     todas las entidades, y en la edicion de 2019, una bitacora de
#     correcciones que pesa cerca del 60 % del zip en los censos de 2004 a 2014.
#
# Del zip se descarga solo lo que se pide, con las fuentes de
# R/utils-zip-remoto.R, y se conserva durante la sesion: pedir otro `nivel` del
# mismo archivo no repite la descarga.

# Ediciones de los datos abiertos, del registro (ce_ediciones.csv, en data-raw):
# el clasificador de actividades que usa cada una; los censos en los que es la
# edicion que se descarga por omision (`omision`, separados por espacios), y la
# expresion regular que reconoce sus archivos y lee de su nombre el censo
# (`year`) y la entidad. La mas reciente va primero.
#
# Cuando el INEGI publica una edicion nueva, los censos que ya estaban conservan
# la suya por omision: una llamada que funcionaba no cambia de resultado (regla
# D-13).
ce_ediciones <- function() {
  ediciones <- registro_tabla("ce_ediciones")
  ediciones <- ediciones[registro_se_lee("ce", ediciones$edicion), , drop = FALSE]
  ediciones[order(-ediciones$edicion), , drop = FALSE]
}

# Clasificador de la edicion que se descarga por omision en cada censo.
ce_scian_omision <- function(year, ediciones = ce_ediciones()) {
  de_omision <- strsplit(ediciones$omision, " ", fixed = TRUE)
  vapply(as.character(year), function(censo) {
    ediciones$scian[vapply(de_omision, function(censos) censo %in% censos, logical(1))][1]
  }, integer(1), USE.NAMES = FALSE)
}

# Valores de `tabla`. El primero es el que se descarga por omision.
ce_tablas <- function() {
  c("resultados", "catalogos", "diccionario")
}

# Valores de `nivel`, por dimension.
ce_niveles <- function() {
  list(
    area = c("entidad", "municipio"),
    actividad = c("total", "sector", "subsector", "rama", "subrama", "clase"),
    personal = "estrato"
  )
}

# Columnas que identifican cada fila, en las dos ediciones. Se devuelven como
# texto; las demas son cifras. El diccionario del INEGI no les da el mismo tipo
# en las dos ediciones: CLASE e ID_ESTRATO son numeros en la de 2024.
ce_identificacion <- function() {
  c("E03", "E04", "ENTIDAD", "MUNICIPIO", "SECTOR", "SUBSECTOR", "RAMA", "SUBRAMA", "CLASE", "ID_ESTRATO", "CODIGO")
}

# Archivos en el registro ---------------------------------------------------------

# Archivos de los Censos Economicos en el registro del paquete: una fila por
# censo, clasificador y entidad ("00" es el archivo nacional). El año del censo
# y la entidad se leen del nombre del archivo ("conjunto_de_datos_ce_ags_2024"
# o "ce2014_ags"), porque el servicio del INEGI registra el año de los datos,
# que es el anterior. De cada censo va primero la edicion que se descarga por
# omision.
ce_archivos <- function() {
  registro <- registro_inegi()
  filas <- registro[registro$proyecto %in% "ce" & registro$formato %in% "csv", , drop = FALSE]
  ediciones <- ce_ediciones()
  estados <- inegi_estados()
  archivos <- do.call(rbind, lapply(seq_len(nrow(ediciones)), function(i) {
    propias <- filas[filas$edicion %in% ediciones$edicion[i], , drop = FALSE]
    partes <- registro_partes(basename(as.character(propias$ruta)), ediciones$archivo[i])
    data.frame(
      year = as.integer(partes$year),
      edicion = as.integer(propias$edicion),
      scian = rep(ediciones$scian[i], nrow(propias)),
      clave = estados$clave[match(sub("^nac$", "nal", partes$entidad), estados$abreviatura)],
      url = registro_url(propias),
      bytes = propias$bytes,
      stringsAsFactors = FALSE
    )
  }))
  archivos <- archivos[!is.na(archivos$year) & !is.na(archivos$clave), , drop = FALSE]
  otra <- archivos$scian != ce_scian_omision(archivos$year, ediciones)
  orden <- order(archivos$year, otra, match(archivos$scian, ediciones$scian), archivos$clave)
  archivos <- archivos[orden, , drop = FALSE]
  archivos <- archivos[!duplicated(archivos[c("year", "scian", "clave")]), , drop = FALSE]
  rownames(archivos) <- NULL
  archivos
}

# Censos Economicos con la forma de bases_importinegi(): una fila por censo y
# clasificador. `base` es el clasificador, como se escribe en `scian`; el tamaño
# es el del archivo nacional, que es lo que se descarga sin `estado`.
ce_bases <- function() {
  archivos <- ce_archivos()
  archivos <- archivos[archivos$clave == "00", , drop = FALSE]
  veces <- nrow(archivos)
  data.frame(
    proyecto = rep("ce", veces),
    year = archivos$year,
    modulo = rep(NA_character_, veces),
    base = as.character(archivos$scian),
    descripcion = paste0(
      rep("Edici\u00f3n de ", veces), archivos$edicion, " de los datos abiertos, con el SCIAN ", archivos$scian
    ),
    tablas = rep(paste(ce_tablas(), collapse = ", "), veces),
    cobertura = rep("nacional y por entidad", veces),
    formato = rep("csv", veces),
    tamano_mb = round(round(archivos$bytes) / 1024^2, 1),
    stringsAsFactors = FALSE
  )
}

# Validacion de los argumentos ------------------------------------------------------

# Dice si un valor de otro argumento es uno de los niveles y lo devuelve, para
# las pistas de los errores; si no lo es, NULL.
ce_es_nivel <- function(valor) {
  if (!is.character(valor) || length(valor) != 1 || is.na(valor)) {
    return(NULL)
  }
  nivel <- normalizar_texto(valor)
  if (nivel %in% unlist(ce_niveles())) nivel else NULL
}

ce_pista_nivel <- function(argumento, valor, nivel) {
  detener(
    "`", argumento, " = ", comillas(valor), "` no es una opci\u00f3n v\u00e1lida. ", comillas(nivel), " es un nivel: ",
    "escr\u00edbelo con `nivel = ", comillas(nivel), "`."
  )
}

# `year` es el año del censo. Quien escribe el año de los datos (2023) recibe
# la equivalencia.
ce_validar_year <- function(year, archivos) {
  validar_year(year, archivos$year, "ce", nota = function(numero) {
    if ((numero + 1L) %in% archivos$year) {
      paste0(
        "`year` es el a\u00f1o del censo: los datos de ", numero, " son los del censo de ", numero + 1L, ". "
      )
    } else if (numero < min(archivos$year)) {
      paste0("El INEGI no publica datos abiertos de los censos anteriores a ", min(archivos$year), ". ")
    } else {
      ""
    }
  })
}

# Claves de las entidades pedidas en `estado`; "00" es el archivo nacional, que
# es lo que se descarga por omision. En los Censos Economicos ese archivo trae
# solo los totales del pais: por eso los errores de "todas" y de "nacional" con
# otras entidades llevan su propio texto.
ce_claves <- function(estado) {
  if (is.null(estado)) {
    return("00")
  }
  estados_claves(
    estado,
    resolver = ce_entidad,
    combinada = paste0(
      "`estado = \"nacional\"` son los totales del pa\u00eds, sin entidades, y se pide solo. ",
      "Indica las entidades que necesitas; `estado = 1:32` son todas."
    )
  )
}

ce_entidad <- function(valor) {
  if (is.character(valor) && normalizar_texto(valor) %in% c("todas", "todos", "todo")) {
    detener(
      "`estado = ", comillas(valor), "` no es una entidad. Las 32 entidades se piden con `estado = 1:32`; ",
      "\"nacional\" son solo los totales del pa\u00eds."
    )
  }
  tryCatch(estado_clave(valor), error = function(e) {
    nivel <- ce_es_nivel(valor)
    if (!is.null(nivel)) {
      ce_pista_nivel("estado", valor, nivel)
    }
    stop(e)
  })
}

ce_validar_tabla <- function(tabla) {
  opciones <- paste0("Opciones: ", enumerar(ce_tablas()), ".")
  if (!is.character(tabla) || length(tabla) != 1 || is.na(tabla)) {
    detener("`tabla` debe ser una sola opci\u00f3n. ", opciones)
  }
  texto <- normalizar_texto(tabla)
  if (!texto %in% ce_tablas()) {
    nivel <- ce_es_nivel(tabla)
    if (!is.null(nivel)) {
      ce_pista_nivel("tabla", tabla, nivel)
    }
    detener("`tabla = ", comillas(tabla), "` no es una opci\u00f3n v\u00e1lida. ", opciones)
  }
  texto
}

# `nivel` es NULL (todas las filas, con un aviso), "todos" o uno o varios
# niveles. `claves` son las entidades pedidas: los niveles de area no existen
# en el archivo nacional.
ce_validar_nivel <- function(nivel, claves) {
  if (is.null(nivel)) {
    return(NULL)
  }
  niveles <- ce_niveles()
  opciones <- paste0("Opciones: ", enumerar(unlist(niveles, use.names = FALSE)), ", o \"todos\".")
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
  ajenos <- nivel[!normalizar_texto(nivel) %in% unlist(niveles)]
  if (length(ajenos) > 0) {
    detener("`nivel = ", enumerar(ajenos), "` no es una opci\u00f3n v\u00e1lida. ", opciones)
  }
  if (identical(claves, "00") && any(limpio %in% niveles$area)) {
    detener(
      "El archivo nacional no trae entidades ni municipios. Para usar `nivel = ",
      enumerar(intersect(limpio, niveles$area)), "`, indica una o varias entidades en `estado`; `1:32` son todas."
    )
  }
  limpio
}

# El clasificador se acepta como numero o como texto ("2018", "SCIAN 2018"). Sin
# `scian`, el de la edicion que el registro señala para ese censo.
ce_validar_scian <- function(scian, year = NULL) {
  ediciones <- ce_ediciones()
  if (is.null(scian) && !is.null(year)) {
    return(ce_scian_omision(year, ediciones))
  }
  opciones <- paste0(
    "Opciones: ", paste0(ediciones$scian, " (edici\u00f3n de ", ediciones$edicion, ")", collapse = " y "), "."
  )
  if (is.null(scian) || length(scian) != 1 || is.na(scian)) {
    detener("`scian` debe ser el a\u00f1o del clasificador de actividades (un solo valor). ", opciones)
  }
  texto <- sub("^scian *", "", tolower(trimws(as.character(scian))))
  if (!texto %in% ediciones$scian) {
    de_edicion <- match(texto, ediciones$edicion)
    detener(
      "`scian = ", comillas(scian), "` no es una opci\u00f3n v\u00e1lida. ",
      if (!is.na(de_edicion)) {
        paste0("La edici\u00f3n de ", texto, " usa el SCIAN ", ediciones$scian[de_edicion], ". ")
      },
      opciones
    )
  }
  as.integer(texto)
}

# Archivos de un censo en una edicion, una fila por entidad.
ce_elegir <- function(archivos, year, scian) {
  propios <- archivos[archivos$year == year & archivos$scian == scian, , drop = FALSE]
  if (nrow(propios) == 0) {
    detener(
      "El censo de ", year, " no est\u00e1 con el SCIAN ", scian, ". Censos con `scian = ", scian, "`: ",
      enumerar(sort(unique(archivos$year[archivos$scian == scian]))), "."
    )
  }
  propios
}

# Descarga -----------------------------------------------------------------------------

# Carpeta donde se guardan las descargas de los Censos Economicos: la copia
# local del usuario si la activo (opcion importinegi.cache) o, si no, una
# carpeta temporal que dura la sesion de R.
ce_ruta_local <- function(nombre) {
  carpeta <- if (inegi_cache()) {
    file.path(inegi_cache_dir(), "ce")
  } else {
    file.path(tempdir(), "importinegi", "ce")
  }
  file.path(carpeta, nombre)
}

# Archivos del zip que forman cada tabla, con el nombre que les da el paquete y
# el patron con el que se reconocen. En la edicion de 2019, la carpeta de los
# datos trae tambien la bitacora de correcciones, que no se descarga.
ce_patrones <- function(tabla) {
  switch(
    tabla,
    resultados = c(resultados = "(^|/)conjunto_de_datos/(tr_ce_|ce[0-9]{4}_)[^/]*[.]csv$"),
    catalogos = c(
      actividades = "(^|/)catalogos/[^/]*actividad[^/]*[.]csv$",
      municipios = "(^|/)catalogos/[^/]*municipio[^/]*[.]csv$",
      estratos = "(^|/)catalogos/[^/]*estrato[^/]*[.]csv$"
    ),
    diccionario = c(diccionario = "(^|/)diccionario_de_datos/[^/]*[.]csv$")
  )
}

# Filas del indice de un zip con los archivos de una tabla.
ce_ubicar <- function(fuente, tabla) {
  indice <- zip_fuente_indice(fuente)
  patrones <- ce_patrones(tabla)
  filas <- lapply(patrones, function(patron) grep(patron, tolower(indice$nombre)))
  if (any(lengths(filas) != 1)) {
    detener(
      "El archivo ", fuente$nombre, " no tiene la estructura esperada: no se encontr\u00f3 ",
      enumerar(names(patrones)[lengths(filas) != 1]),
      ". Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
    )
  }
  partes <- indice[unlist(filas), ]
  partes$parte <- names(patrones)
  partes
}

# Zip local donde se guardan los archivos de una tabla de un zip del INEGI.
ce_destino <- function(url, tabla) {
  ce_ruta_local(paste0(sub("[.]zip$", "", basename(url)), "_", tabla, ".zip"))
}

# Zip local con los archivos de una tabla. Si no se tiene, se arma con esos
# archivos, que se descargan del zip del INEGI sin descargar lo demas. Si el
# servidor no atiende las solicitudes parciales, envia el zip completo: se
# conserva, y la tabla se toma de el. `que` es lo que se descarga, para el
# mensaje.
ce_paquete <- function(archivo, tabla, que) {
  url <- inegi_url(archivo$url)
  destino <- ce_destino(url, tabla)
  if (file.exists(destino) && zip_completo(destino)) {
    message("Usando la copia local ", sub("^de el ", "del ", paste("de", que)), ".")
    return(destino)
  }
  completo <- ce_ruta_local(basename(url))
  if (file.exists(completo) && zip_completo(completo)) {
    message("Usando la copia local de ", basename(url), ".")
    fuente <- zip_fuente_local(completo)
  } else {
    fuente <- zip_fuente_remota(url, completo, tamano_texto(archivo$bytes))
    if (isTRUE(fuente$completa) && !isTRUE(fuente$avisado)) {
      message(
        "El servidor del INEGI no permiti\u00f3 descargar solo una parte de ", basename(url),
        ": se descarg\u00f3 completo (", tamano_texto(fuente$tamano), ")."
      )
    }
  }
  partes <- ce_ubicar(fuente, tabla)
  if (identical(fuente$tipo, "remota")) {
    message("Descargando ", que, " (", tamano_texto(partes$comprimido), " de ", fuente$nombre, ") ...")
  }
  zip_fuente_empacar(fuente, partes, paste0(partes$parte, ".csv"), destino, progreso = TRUE)
  destino
}

# Descomprime un zip local y aplica `leer` a la carpeta donde quedan sus
# archivos, que se borra al terminar. Una copia dañada no se conserva: la
# siguiente llamada la descarga otra vez.
ce_descomprimir <- function(zip, leer) {
  carpeta <- tempfile("importinegi_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  extraido <- tryCatch(zip_extraer_completo(zip, carpeta), error = function(e) e)
  if (inherits(extraido, "error")) {
    unlink(zip)
    detener(
      "La descarga lleg\u00f3 incompleta o da\u00f1ada (", sub("[.]$", "", conditionMessage(extraido)), "). Intenta de nuevo."
    )
  }
  leer(carpeta)
}

# Lectura -----------------------------------------------------------------------------

# Lee un CSV de los Censos Economicos: la tabla de datos (`cifras = TRUE`), un
# catalogo o el diccionario. leer_csv() no sirve para la edicion de 2019: cada
# fila termina con una coma de mas y read.csv() toma la primera columna como
# nombres de fila. Aqui los nombres se leen aparte y se descartan los campos que
# sobran, siempre vacios.
#
# Las cifras se leen como numeros desde el principio. En una tabla de 130 mil
# filas, el tamaño de la entidad mas grande, tarda 1 segundo; leer todo como
# texto y convertirlo despues tarda 6.
ce_leer <- function(archivo, cifras = FALSE) {
  inicio <- readLines(archivo, n = 2, encoding = "UTF-8", warn = FALSE)
  nombres <- toupper(trimws(strsplit(sub("^\ufeff", "", inicio[1]), ",", fixed = TRUE)[[1]]))
  conexion <- textConnection(inicio[2])
  campos <- utils::count.fields(conexion, sep = ",", quote = "\"")
  close(conexion)
  sobra <- max(campos - length(nombres), 0)
  clases <- rep("character", length(nombres))
  if (cifras) {
    clases[!nombres %in% ce_identificacion()] <- "numeric"
  }
  datos <- tryCatch(
    utils::read.csv(
      archivo,
      header = FALSE,
      skip = 1,
      col.names = c(nombres, rep("sobra", sobra)),
      colClasses = c(clases, rep("NULL", sobra)),
      na.strings = c("", "NULL", "Null", "null"),
      strip.white = TRUE,
      check.names = FALSE,
      encoding = "UTF-8",
      stringsAsFactors = FALSE
    ),
    error = function(e) {
      detener(
        "No se pudo leer la tabla: ", conditionMessage(e), ". Es posible que el INEGI haya cambiado el archivo; ",
        "puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
      )
    }
  )
  nulos_a_na(texto_ordenar(datos))
}

# Niveles -----------------------------------------------------------------------------

# Nivel de actividad de cada fila, de 0 (el total) a 5 (la clase). La edicion de
# 2024 tiene una columna por nivel, y el de la fila es la ultima con valor. En la
# de 2019 lo dice el largo de la clave; los sectores que reunen varias llevan
# guion ("31-33").
ce_grado <- function(datos) {
  columnas <- c("SECTOR", "SUBSECTOR", "RAMA", "SUBRAMA", "CLASE")
  if (all(columnas %in% names(datos))) {
    grado <- integer(nrow(datos))
    for (i in seq_along(columnas)) {
      grado[!is.na(datos[[columnas[i]]])] <- i
    }
    return(grado)
  }
  grado <- nchar(datos$CODIGO) - 1L
  grado[grepl("-", datos$CODIGO, fixed = TRUE)] <- 1L
  grado[is.na(datos$CODIGO)] <- 0L
  grado
}

# Conserva las filas del desglose pedido en `nivel`. Los niveles de una misma
# dimension se juntan y los de dimensiones distintas se cruzan; la dimension que
# no se nombra sale en su total: el de la entidad (o el del pais), el de las
# actividades y la suma de los estratos.
ce_elegir_nivel <- function(datos, nivel) {
  if (is.null(nivel) || identical(nivel, "todos")) {
    return(datos)
  }
  por_estrato <- !is.na(datos$ID_ESTRATO)
  de_estrato <- if ("estrato" %in% nivel) por_estrato else !por_estrato
  datos <- datos[which(ce_filas_nivel(datos, nivel) & de_estrato), , drop = FALSE]
  rownames(datos) <- NULL
  datos
}

# Filas de las areas y las actividades pedidas en `nivel`, con la suma de los
# estratos y con cada uno.
#
# El INEGI no desglosa la rama 7225 (preparacion de alimentos y bebidas) en los
# censos de 2004 y 2009. En la edicion de 2024 la repite como subrama y como
# clase; en la de 2019 aparece una sola vez, como rama, y sin ella las subramas
# y las clases suman 8 y 9 % menos unidades que el total del pais. Por eso, la
# fila de una rama sin subramas se conserva tambien en esos dos niveles. Es la
# unica: comprobado el 25 de diciembre de 2026 en las nueve tablas nacionales.
ce_filas_nivel <- function(datos, nivel) {
  niveles <- ce_niveles()
  areas <- intersect(niveles$area, nivel)
  actividades <- intersect(niveles$actividad, nivel)
  if (length(areas) == 0) {
    areas <- "entidad"
  }
  if (length(actividades) == 0) {
    actividades <- "total"
  }

  municipio <- !is.na(datos[[if ("E04" %in% names(datos)) "E04" else "MUNICIPIO"]])
  grado <- ce_grado(datos)
  de_actividad <- grado %in% (match(actividades, niveles$actividad) - 1L)
  if (any(c("subrama", "clase") %in% actividades)) {
    claves <- datos$CODIGO
    sin_desglose <- setdiff(unique(claves[grado == 3L]), substr(unique(claves[grado == 4L]), 1, 4))
    de_actividad <- de_actividad | (grado == 3L & claves %in% sin_desglose)
  }
  de_area <- (municipio & "municipio" %in% areas) | (!municipio & "entidad" %in% areas)
  de_actividad & de_area
}

# Cuenta las combinaciones de area y actividad que no salen al pedir los
# estratos, porque el INEGI solo publica su suma, y todas las pedidas. Pasa en la
# edicion de 2024, en los censos de 2004 a 2019: cerca de un tercio en
# Aguascalientes, Colima y Tlaxcala. En la de 2019 cada combinacion trae sus
# estratos o el 99.
ce_sin_estratos <- function(datos, nivel) {
  if (!"estrato" %in% nivel) {
    return(c(sin_estratos = 0L, pedidas = 0L))
  }
  claves <- setdiff(intersect(names(datos), ce_identificacion()), "ID_ESTRATO")
  filas <- ce_filas_nivel(datos, nivel)
  por_estrato <- !is.na(datos$ID_ESTRATO)
  suma <- do.call(paste, datos[which(filas & !por_estrato), claves])
  detalle <- do.call(paste, datos[which(filas & por_estrato), claves])
  c(sin_estratos = sum(!suma %in% detalle), pedidas = length(suma))
}

# Flujo de la funcion --------------------------------------------------------------------

ce_obtener <- function(year, estado, tabla, nivel, scian) {
  archivos <- ce_archivos()
  if (nrow(archivos) == 0) {
    detener("El registro de bases de datos no tiene los archivos de los Censos Econ\u00f3micos.")
  }
  year <- ce_validar_year(year, archivos)
  claves <- ce_claves(estado)
  tabla <- ce_validar_tabla(tabla)
  nivel <- ce_validar_nivel(nivel, if (tabla == "resultados") claves)
  propios <- ce_elegir(archivos, year, ce_validar_scian(scian, year))
  if (tabla != "resultados") {
    return(ce_documentacion(propios, tabla))
  }

  estados <- inegi_estados()
  seleccion <- propios[match(claves, propios$clave), , drop = FALSE]
  if (anyNA(seleccion$url)) {
    detener(
      "El registro de bases de datos (", registro_generado(), ") no tiene el censo de ", year, " de ",
      enumerar(estados$nombre[match(claves[is.na(seleccion$url)], estados$clave)]), "."
    )
  }
  nacional <- identical(claves, "00")
  if (nacional) {
    message(
      "El archivo nacional trae solo los totales del pa\u00eds. Para datos por entidad o municipio, indica una o varias ",
      "entidades en `estado`; `1:32` son todas."
    )
  }
  if (is.null(nivel)) {
    message(
      "La tabla trae totales y detalle: sumar una columna completa cuenta varias veces las mismas unidades. ",
      "Elige un desglose con `nivel`, por ejemplo `nivel = \"sector\"`."
    )
  }
  faltan <- !file.exists(ce_destino(seleccion$url, tabla))
  if (sum(faltan) > 1) {
    message(
      "Se descargar\u00e1n los datos de ", sum(faltan), " entidades (hasta ", tamano_texto(seleccion$bytes[faltan]),
      " en total)."
    )
  }

  que <- if (nacional) "los datos nacionales" else paste("los datos de", estados$nombre[match(claves, estados$clave)])
  leido <- ce_leer_entidades(seleccion, paste(que, "del censo de", year), nivel)
  ce_avisar_estratos(leido$conteo, seleccion, archivos)
  resultado <- leido$datos
  attr(resultado, "fuente") <- seleccion$url
  resultado
}

# Avisa si al pedir los estratos quedan fuera combinaciones que el INEGI publica
# solo con la suma (regla A-9). La edicion de 2019, que las trae todas, se sugiere
# cuando tiene el censo pedido.
ce_avisar_estratos <- function(conteo, seleccion, archivos) {
  if (conteo[["sin_estratos"]] == 0) {
    return(invisible(NULL))
  }
  numero <- function(n) format(n, big.mark = ",", scientific = FALSE)
  esta <- any(archivos$year == seleccion$year[1] & archivos$scian == 2018L)
  message(
    "En la edici\u00f3n de ", seleccion$edicion[1], ", el INEGI no da los estratos de ",
    numero(conteo[["sin_estratos"]]), " de las ", numero(conteo[["pedidas"]]),
    " combinaciones de \u00e1rea y actividad que pediste: no aparecen en la tabla.",
    if (esta && seleccion$scian[1] != 2018L) " Con `scian = 2018` aparecen todas."
  )
}

# Lee los archivos de `seleccion` (uno por entidad, o el nacional), conserva en
# cada uno el desglose pedido y los une en una tabla (`datos`). `conteo` es lo
# que cuenta ce_sin_estratos() en todos. `que` es lo que se descarga de cada
# archivo, para los mensajes.
#
# Todas las tablas de una edicion tienen las mismas columnas. Se unen columna por
# columna, y cada una se suelta de sus tablas al unirla. Las 32 entidades del censo
# de 2024 son 1.92 millones de filas y 1.5 GB, y R usa 2.6 GB como maximo (medido
# con los archivos del INEGI el 25 de diciembre de 2026). En una prueba con tablas
# inventadas, rbind(), que copia las tablas completas, usaba 4.1 GB en lugar de 2.4.
ce_leer_entidades <- function(seleccion, que, nivel) {
  tablas <- vector("list", nrow(seleccion))
  conteo <- c(sin_estratos = 0L, pedidas = 0L)
  for (i in seq_along(tablas)) {
    tablas[[i]] <- tryCatch(
      {
        zip <- ce_paquete(seleccion[i, ], "resultados", que[i])
        datos <- ce_descomprimir(zip, function(carpeta) ce_leer(file.path(carpeta, "resultados.csv"), cifras = TRUE))
        conteo <- conteo + ce_sin_estratos(datos, nivel)
        ce_elegir_nivel(datos, nivel)
      },
      error = function(e) {
        # Lo que ya se descargo sigue en la carpeta de la sesion
        if (i == 1) {
          stop(e)
        }
        detener(conditionMessage(e), " ", aviso_reintento(i - 1))
      }
    )
  }
  columnas <- names(tablas[[1]])
  iguales <- vapply(tablas, function(tabla) identical(names(tabla), columnas), logical(1))
  if (length(tablas) == 1 || !all(iguales)) {
    return(list(datos = combinar_tablas(tablas), conteo = conteo))
  }
  unida <- vector("list", length(columnas))
  names(unida) <- columnas
  for (columna in columnas) {
    unida[[columna]] <- unlist(lapply(tablas, function(tabla) tabla[[columna]]), use.names = FALSE)
    for (i in seq_along(tablas)) {
      tablas[[i]][[columna]] <- NULL
    }
  }
  list(datos = as.data.frame(unida, stringsAsFactors = FALSE, optional = TRUE), conteo = conteo)
}

# Catalogos o diccionario de un censo. Son iguales en todas las entidades: se
# toman del archivo nacional.
ce_documentacion <- function(propios, tabla) {
  nacional <- propios[propios$clave == "00", , drop = FALSE]
  if (nrow(nacional) != 1) {
    detener("El registro de bases de datos (", registro_generado(), ") no tiene el archivo nacional del censo.")
  }
  que <- if (tabla == "catalogos") "los cat\u00e1logos" else "el diccionario"
  zip <- ce_paquete(nacional, tabla, paste(que, "del censo de", nacional$year))
  partes <- names(ce_patrones(tabla))
  resultado <- ce_descomprimir(zip, function(carpeta) {
    leidas <- lapply(file.path(carpeta, paste0(partes, ".csv")), ce_leer)
    stats::setNames(leidas, partes)
  })
  if (tabla == "diccionario") {
    resultado <- resultado[[1]]
  }
  attr(resultado, "fuente") <- nacional$url
  resultado
}
