# Genera los datos del Censo Agropecuario que usa ca(), para las ediciones que tienen la forma de
# la de 2022: una tabla por CSV, cada una con su tabulado en Excel.
#
# Uso, desde la carpeta raiz del paquete, en una sesion en UTF-8:
#
#   Rscript data-raw/ca.R 2022
#   Rscript data-raw/armar.R
#
# Para una edicion nueva hay que anotarla antes en data-raw/proyectos.csv y correr
# data-raw/registro.R, que agrega sus zip a data-raw/registro_inegi.csv.
#
# Requiere el paquete readxl y conexion a internet con acceso a https://www.inegi.org.mx.
# Descarga completos los zip de datos abiertos y los tabulados de sus tablas (59 MB en 2022): por
# eso no corre en registro-inegi.yaml. Rehace las filas de la edicion en cinco archivos:
#
#   ca_tablas.csv       Las tablas: titulo, tema, niveles, archivo y fuente. Cada columna se
#                       explica junto a ca_tablas(), en R/ca.R.
#   ca_solo_excel.csv   Las que el INEGI publica solo en Excel.
#   ca_municipios.csv   Los municipios, que salen de la tabla "04", la que trae su clave.
#   ca_diccionario.csv  Que es cada columna, con el encabezado del tabulado.
#   ca_notas.csv        Las notas al pie del tabulado.
#
# Que tablas se leen del tabulado y no del CSV se decide a mano. El script compara las cifras de
# los dos y dice donde no coinciden. Las que ya estan anotadas en ca_tablas.csv conservan sus
# niveles, su motivo y los nombres de sus columnas. Para anotar otra se llenan `tabulado`,
# `motivo`, `identificacion` y `columnas`, y se vacian `zip` y `archivo`. Para que una vuelva a
# leerse del CSV se borra su fila y se corre otra vez el script.
#
# Las filas de 2007 no cambian: esa edicion tiene otra forma y el INEGI no la ha tocado desde
# 2019. Se hicieron una sola vez, el 28 de diciembre de 2026. Sus municipios salen del Marco
# Geoestadistico Municipal 2005; `OTRO` es el nombre que les da el censo, cuando es distinto.
#
# El script se detiene, sin escribir nada, si una tabla no tiene la forma esperada.

if (!file.exists("DESCRIPTION") || !file.exists("data-raw/ca_tablas.csv")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (!isTRUE(l10n_info()[["UTF-8"]])) {
  stop("Esta sesion de R no trabaja en UTF-8 (", Sys.getlocale("LC_CTYPE"), "). Ejecuta el script con LC_ALL=C.UTF-8.")
}
year <- suppressWarnings(as.integer(commandArgs(trailingOnly = TRUE)))
if (length(year) != 1 || is.na(year) || year <= 2007) {
  stop("Indica la edicion, posterior a 2007: Rscript data-raw/ca.R 2022")
}
if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(".", quiet = TRUE)
} else {
  loadNamespace("importinegi")
}
interna <- function(nombre) utils::getFromNamespace(nombre, "importinegi")
identificacion <- interna("ca_identificacion")()

leer <- function(nombre) {
  tabla <- utils::read.csv(
    file.path("data-raw", paste0(nombre, ".csv")), encoding = "UTF-8", colClasses = "character", na.strings = character(),
    stringsAsFactors = FALSE
  )
  if ("bytes" %in% names(tabla)) tabla$bytes <- as.numeric(tabla$bytes)
  if ("year" %in% names(tabla)) tabla$year <- as.integer(tabla$year)
  tabla
}
problemas <- character()
anotar <- function(...) problemas <<- c(problemas, paste0(...))
un_espacio <- function(x) trimws(gsub("[[:space:]]+", " ", x))

# Lo que publica el INEGI ---------------------------------------------------------------

zips <- leer("registro_inegi")
zips <- zips[zips$proyecto == "ca" & zips$edicion == year, ]
if (nrow(zips) == 0) {
  stop("data-raw/registro_inegi.csv no tiene archivos del Censo Agropecuario ", year, ".")
}
message("Consultando los tabulados del Censo Agropecuario ", year, " ...")
tabulados <- interna("inegi_api_archivos")(as.integer(zips$id_api[1]), tipo = 5)
tabulados <- tabulados[tabulados$formato == "xlsx", ]
tabulados$tabla <- sub(paste0("^ca", year, "_"), "", basename(tabulados$ruta))
# "universo|tema|titulo <strong>Nuevo</strong>"
partes <- strsplit(gsub("<strong>[^<]*</strong>", "", tabulados$titulo), "|", fixed = TRUE)
if (any(lengths(partes) != 3)) {
  stop("El listado de tabulados tiene titulos con otra forma: ", tabulados$titulo[lengths(partes) != 3][1])
}
parte <- function(i) un_espacio(vapply(partes, function(x) x[i], character(1)))
tabulados$titulo <- sub("[ .]+$", "", parte(3))
tema <- sub("^Agricultura,.*$", "Agricultura", parte(2))
tema <- sub("^Cr\u00eda y explotaci\u00f3n de animales,.*$", "Ganader\u00eda", tema)
tabulados$tema <- paste0(ifelse(parte(1) == "Unidades de producci\u00f3n forestal", "Forestal: ", ""), tema)

carpeta <- tempfile("ca_")
dir.create(carpeta)
descargar <- function(url) interna("inegi_descargar")(url, destino = file.path(carpeta, basename(url)), cache = FALSE)

# Los CSV, en el orden de sus zip y de sus claves
orden <- match(sub("^.*_", "", basename(zips$ruta)), c("upaf", "superficie", "upagro", "upfores"))
zips$ruta <- paste0("/contenidos", zips$ruta, zips$sufijo)
csv <- do.call(rbind, lapply(zips$ruta[order(orden)], function(ruta) {
  lugar <- file.path(carpeta, sub("[.]zip$", "", basename(ruta)))
  dir.create(lugar)
  interna("zip_extraer_completo")(descargar(ruta), lugar)
  # Los zip traen ademas un indice de sus archivos
  archivos <- list.files(file.path(lugar, "conjunto_datos"), pattern = paste0("^ca", year, "_.*[.]csv$"))
  data.frame(
    tabla = sub(paste0("^ca", year, "_(.*)[.]csv$"), "\\1", archivos), zip = basename(ruta),
    archivo = file.path("conjunto_datos", archivos), ruta = file.path(lugar, "conjunto_datos", archivos)
  )[order(archivos, method = "radix"), ]
}))
if (anyDuplicated(csv$tabla) > 0) {
  anotar("Una tabla esta en dos zip: ", csv$tabla[duplicated(csv$tabla)][1])
}
sin_tabulado <- setdiff(csv$tabla, tabulados$tabla)
if (length(sin_tabulado) > 0) {
  anotar("Tablas sin tabulado: ", paste(sin_tabulado, collapse = ", "))
}

# Lectura de una tabla --------------------------------------------------------------------

# Niveles de un CSV y si le falta el total de sus cultivos, especies o unidades
niveles_de <- function(datos) {
  desgloses <- interna("ca_desgloses")()
  propio <- desgloses[desgloses %in% names(datos)]
  entidad <- tryCatch(interna("ca_entidad")(datos), error = function(e) character())
  municipio <- unlist(datos[intersect(c("CVE_MUN", "NOM_MUN", "MUNICIPIO"), names(datos))], use.names = FALSE)
  sin_total <- length(propio) == 1 && {
    totales <- datos[is.na(datos[[propio]]), setdiff(names(datos), identificacion), drop = FALSE]
    all(unlist(totales, use.names = FALSE) %in% c(NA, "0", "0.0"))
  }
  list(
    niveles = paste(c(
      "nacional", if (length(unique(entidad)) > 1) "entidad", if (any(!municipio %in% c(NA, "000"))) "municipio",
      names(propio)
    ), collapse = " "),
    total = if (sin_total) "no" else ""
  )
}

# Celdas de la primera hoja de un tabulado, con las combinadas, que readxl no da. `origen` dice
# en que celda esta el texto de cada una.
leer_tabulado <- function(ruta) {
  # Desde A1, para que las posiciones sean las de la hoja
  celdas <- as.matrix(suppressMessages(readxl::read_excel(
    ruta, sheet = 1, range = readxl::cell_limits(c(1, 1), c(NA, NA)), col_names = FALSE, col_types = "text",
    .name_repair = "minimal"
  )))
  dimnames(celdas) <- NULL
  celdas[] <- un_espacio(celdas)
  xml <- utils::unzip(ruta, files = "xl/worksheets/sheet1.xml", exdir = dirname(ruta))
  xml <- readChar(xml, file.size(xml), useBytes = TRUE)
  combinadas <- regmatches(xml, gregexpr("<mergeCell ref=\"[A-Z]+[0-9]+:[A-Z]+[0-9]+\"", xml, useBytes = TRUE))[[1]]
  combinadas <- strsplit(gsub("^.*\"(.*)\"$", "\\1", combinadas), ":", fixed = TRUE)
  origen <- matrix(seq_along(celdas), nrow(celdas))
  columna <- function(letras) Reduce(function(suma, letra) suma * 26 + match(letra, LETTERS), strsplit(letras, "")[[1]], 0)
  for (combinada in combinadas) {
    renglones <- pmin(as.integer(gsub("[A-Z]", "", combinada)), nrow(celdas))
    columnas <- pmin(vapply(gsub("[0-9]", "", combinada), columna, numeric(1)), ncol(celdas))
    origen[renglones[1]:renglones[2], columnas[1]:columnas[2]] <- origen[renglones[1], columnas[1]]
  }
  list(celdas = celdas, origen = origen)
}

# Encabezado de un tabulado. Su ultimo renglon tiene una letra por columna de datos ("A", "B<=A",
# "C=% de B"). Devuelve esas letras, los textos que hay encima de cada una, de arriba abajo, y la
# unidad de toda la tabla, que a veces va bajo el titulo.
leer_encabezado <- function(hoja) {
  arriba <- hoja$celdas[seq_len(min(25, nrow(hoja$celdas))), , drop = FALSE]
  vacias <- is.na(arriba)
  letras <- matrix(grepl("^[A-Z]{1,2} *([<>=\u2264].*)?$", arriba), nrow(arriba))
  ultimo <- max(which(rowSums(!letras & !vacias) == 0 & rowSums(!vacias) > 0))
  distintos <- apply(arriba, 1, function(x) length(unique(x[!is.na(x)])))
  primero <- which(distintos >= 2 & seq_len(nrow(arriba)) >= 4)[1]
  textos <- vapply(seq_len(ncol(arriba)), function(j) {
    x <- hoja$celdas[unique(hoja$origen[primero:(ultimo - 1), j])]
    # Sin el numero de la nota al pie
    paste(sub("(?<=[[:lower:])])[0-9]$", "", x[!is.na(x)], perl = TRUE), collapse = " / ")
  }, character(1))
  de_la_tabla <- "^(Superficie|Producci\u00f3n|Volumen|Pago del jornal) en |^(N\u00famero de cabezas|Cabezas)$"
  unidad <- grep(de_la_tabla, arriba[3:(primero - 1), 1], value = TRUE)
  con_letra <- which(!vacias[ultimo, ])
  list(renglon = ultimo, columnas = con_letra, letras = arriba[ultimo, con_letra], textos = textos[con_letra],
       unidad = paste(unidad, collapse = " "))
}

# Renglon donde empiezan las notas de un tabulado
inicio_notas <- function(hoja, encabezado) {
  primera <- tolower(hoja$celdas[, 1])
  notas <- which(grepl("^(nota|fuente|na:|[*]|[0-9] )", primera) & seq_along(primera) > encabezado$renglon)
  if (length(notas) == 0) length(primera) + 1 else notas[1]
}

# Diccionario ---------------------------------------------------------------------------------

de_identificacion <- c(
  CVE_ENT = "Clave de la entidad federativa. 00 es todo el pa\u00eds",
  CVE_MUN = "Clave del municipio. 000 es el total de la entidad o del pa\u00eds",
  E03 = "Clave de la entidad federativa", ENT_ABR = "Clave y abreviatura de la entidad federativa",
  NOM_MUN = "Nombre del municipio", MUNICIPIO = "Nombre del municipio", ENTIDAD = "Nombre del \u00e1rea de la fila",
  NOMBRE = "Nombre del \u00e1rea de la fila", DESCRIPCION = "Nombre de la fila", ENT_FED = "Entidad federativa",
  CULTIVO = "Cultivo. Vac\u00edo en los totales", ESPECIE = "Especie forestal. Vac\u00edo en los totales",
  ESTRATO = "Sexo. Vac\u00edo en los totales", TIPO_UNIDAD = "Tipo o tama\u00f1o de la unidad. Vac\u00edo en los totales",
  CONCEPTO = "Concepto de la fila", NIVEL = "Columna de trabajo del INEGI", ENT_FED_DET = "Nombre de la fila",
  ENT_FED_ESPECIE = "Nombre de la fila", ENT_FED_SEXO = "Nombre de la fila", ENT_FED_SUPERFICIE = "Nombre de la fila"
)
# Columnas que el CSV trae y el tabulado no
sin_encabezado <- list(ULT_TOTAL_MAQ = paste0(
  "Total de maquinaria, equipo e implementos propios del \u00e1rea que contiene a la de la fila: el pa\u00eds o la entidad"
))

# Unidad de una columna. La de toda la tabla solo es la de las columnas que se miden en ella: las
# demas cuentan unidades de produccion, terrenos o personas.
unidad_de <- function(columna, descripcion, de_la_tabla) {
  ultimo <- sub("^.* / ", "", descripcion)
  propias <- c(
    "Hect\u00e1reas" = "Hect\u00e1reas", Toneladas = "Toneladas", Litros = "Litros", "Litros/d\u00eda" = "Litros al d\u00eda",
    Cabezas = "Cabezas", "Metros c\u00fabicos" = "Metros c\u00fabicos", "Metros c\u00fabicos de madera" = "Metros c\u00fabicos"
  )
  if (ultimo %in% names(propias)) {
    propias[[ultimo]]
  } else if (grepl("^Superficie en", de_la_tabla) && grepl("^(SUP|TOT_SUP_|UPF_SUP_)", columna)) {
    "Hect\u00e1reas"
  } else if (grepl("en toneladas", de_la_tabla) && startsWith(columna, "TON_")) {
    "Toneladas"
  } else if (grepl("abezas$", de_la_tabla) && !startsWith(ultimo, "N\u00famero")) {
    "Cabezas"
  } else if (grepl("en pesos", de_la_tabla) && grepl("PAG", columna)) {
    "Pesos"
  } else {
    ""
  }
}

# Una fila por columna de la tabla. `columnas` son todas, en su orden
diccionario_de <- function(tabla, columnas, encabezado) {
  datos <- setdiff(columnas, identificacion)
  medidas <- setdiff(datos, names(sin_encabezado))
  # Una tabla de porcentajes puede traer ademas las cifras con que se calculan
  if (length(medidas) != length(encabezado$letras)) medidas <- grep("^P_", medidas, value = TRUE)
  if (length(medidas) != length(encabezado$letras)) {
    anotar(
      "La tabla ", tabla, " tiene ", length(datos), " columnas de datos y su tabulado, ", length(encabezado$letras),
      ". Si el CSV esta mal, anotala para leerla del tabulado."
    )
    return(NULL)
  }
  names(medidas) <- sub("[^A-Z].*$", "", encabezado$letras)
  descripcion <- stats::setNames(encabezado$textos, medidas)
  unidad <- vapply(medidas, function(una) unidad_de(una, descripcion[[una]], encabezado$unidad), character(1))
  names(unidad) <- medidas
  # "E=% de D": la columna E es un porcentaje de la D
  base <- sub("^.*= *% *de *", "", ifelse(grepl("= *%", encabezado$letras), encabezado$letras, NA))
  unidad[!is.na(base)] <- paste("Porcentaje de", medidas[base[!is.na(base)]])
  otras <- setdiff(datos, medidas)
  con_p <- paste0("P_", otras) %in% medidas
  descripcion[otras[con_p]] <- descripcion[paste0("P_", otras[con_p])]
  unidad[otras] <- ""
  if (any(con_p)) {
    # Los porcentajes son de las cifras, que tambien estan en la tabla
    unidad[] <- sub("^Porcentaje de P_", "Porcentaje de ", unidad)
  }
  descripcion[names(sin_encabezado)] <- unlist(sin_encabezado)
  if (all(c("P_TOTAL_MAQ", "ULT_TOTAL_MAQ") %in% datos)) {
    unidad[["P_TOTAL_MAQ"]] <- "Porcentaje de ULT_TOTAL_MAQ"
  }
  propias <- columnas %in% identificacion
  data.frame(
    year = year, TABLA = tabla, COLUMNA = columnas,
    DESCRIPCION = unname(ifelse(propias, de_identificacion[columnas], descripcion[columnas])),
    UNIDAD = unname(ifelse(propias, "", unidad[columnas]))
  )
}

# Comparacion ---------------------------------------------------------------------------------

# Cuantas cifras del CSV son distintas en el tabulado. Las dos deben ser un numero: en los
# municipios, el tabulado escribe "NA" en algunas que el CSV si trae.
cifras_distintas <- function(datos, medidas, hoja, encabezado) {
  cuerpo <- hoja$celdas[seq(encabezado$renglon + 1, inicio_notas(hoja, encabezado) - 1), , drop = FALSE]
  cuerpo <- cuerpo[rowSums(!is.na(cuerpo)) > 0, encabezado$columnas, drop = FALSE]
  if (nrow(cuerpo) != nrow(datos) || ncol(cuerpo) != length(medidas)) {
    return(NA_integer_)
  }
  a <- suppressWarnings(as.numeric(unlist(datos[medidas], use.names = FALSE)))
  b <- suppressWarnings(as.numeric(cuerpo))
  sum(abs(a - b) > 1e-6 * pmax(1, abs(b)), na.rm = TRUE)
}

# Todas las tablas ------------------------------------------------------------------------------

anteriores <- lapply(
  c(tablas = "ca_tablas", solo_excel = "ca_solo_excel", municipios = "ca_municipios", diccionario = "ca_diccionario",
    notas = "ca_notas"),
  leer
)
anotadas <- anteriores$tablas[anteriores$tablas$year == year & nzchar(anteriores$tablas$tabulado), ]
nuevas <- list()
comparadas <- list()
for (i in seq_len(nrow(csv))) {
  tabla <- csv$tabla[i]
  suyo <- tabulados[match(tabla, tabulados$tabla), ]
  if (is.na(suyo$url)) next
  message("  ", tabla)
  excel <- descargar(suyo$url)
  datos <- interna("leer_csv")(csv$ruta[i])
  names(datos) <- interna("ca_mayusculas")(names(datos))
  hoja <- leer_tabulado(excel)
  encabezado <- leer_encabezado(hoja)
  # Las que se leen del tabulado conservan lo que se anoto a mano
  fila <- anotadas[anotadas$tabla == tabla, ]
  if (nrow(fila) == 1) {
    fila$bytes <- file.size(excel)
    columnas <- c(strsplit(fila$identificacion, " ", fixed = TRUE)[[1]], interna("ca_columnas")(fila))
  } else {
    fila <- data.frame(
      year = year, tabla = tabla, titulo = "", tema = "", niveles_de(datos), zip = csv$zip[i], archivo = csv$archivo[i],
      tabulado = "", bytes = NA_real_, motivo = "", identificacion = "", columnas = ""
    )
    columnas <- names(datos)
  }
  fila[c("titulo", "tema")] <- suyo[c("titulo", "tema")]
  # Las claves que agrega ca()
  de_area <- c(CVE_ENT = "entidad", CVE_MUN = "municipio")
  agregadas <- names(de_area)[de_area %in% interna("ca_niveles_de")(fila) & !names(de_area) %in% columnas]
  notas <- hoja$celdas[seq_len(nrow(hoja$celdas)) >= inicio_notas(hoja, encabezado), 1]
  notas <- notas[!is.na(notas) & !grepl("^fuente", tolower(notas))]
  nuevas[[tabla]] <- list(
    fila = fila, diccionario = diccionario_de(tabla, c(agregadas, columnas), encabezado),
    notas = if (length(notas) > 0) data.frame(year = year, TABLA = tabla, NOTA = notas)
  )
  medidas <- setdiff(names(datos), identificacion)
  if (length(medidas) != length(encabezado$letras)) medidas <- grep("^P_", medidas, value = TRUE)
  comparadas[[tabla]] <- cifras_distintas(datos, medidas, hoja, encabezado)
}
juntar <- function(cual) do.call(rbind, unname(lapply(nuevas, function(nueva) nueva[[cual]])))

# La tabla "04" trae la clave del municipio pegada a su nombre
lugares <- interna("leer_csv")(csv$ruta[csv$tabla == "04"])
lugares <- lugares[!is.na(lugares$NOM_MUN), ]
if (nrow(lugares) == 0 || !all(grepl("^[0-9]{3} ", lugares$NOM_MUN)) || !all(grepl("^[0-9]{2} ", lugares$ENT_FED))) {
  anotar("La tabla 04 ya no trae la clave del municipio pegada a su nombre")
}
ahora <- list(
  tablas = juntar("fila"),
  solo_excel = data.frame(year = year, tabla = sort(setdiff(tabulados$tabla, csv$tabla), method = "radix")),
  municipios = data.frame(
    year = year, CVE_ENT = substr(lugares$ENT_FED, 1, 2), CVE_MUN = substr(lugares$NOM_MUN, 1, 3),
    NOMBRE = trimws(substring(lugares$NOM_MUN, 5)), OTRO = ""
  ),
  diccionario = juntar("diccionario"), notas = juntar("notas")
)
if (any(!nzchar(ahora$diccionario$DESCRIPCION) | is.na(ahora$diccionario$DESCRIPCION))) {
  sin <- ahora$diccionario[!nzchar(ahora$diccionario$DESCRIPCION) | is.na(ahora$diccionario$DESCRIPCION), ]
  anotar("Columnas sin descripcion: ", paste(sin$TABLA, sin$COLUMNA, collapse = ", "))
}
if (length(problemas) > 0) {
  message("\nNo se modificaron los datos del Censo Agropecuario:")
  message(paste0("  ", problemas, collapse = "\n"))
  quit(status = 1)
}

# Escritura ---------------------------------------------------------------------------------------

message("\nCenso Agropecuario ", year, ":")
for (cual in names(ahora)) {
  antes <- anteriores[[cual]]
  tabla <- rbind(antes[antes$year != year, ], ahora[[cual]][names(antes)])
  tabla <- tabla[order(tabla$year), ]
  utils::write.csv(
    tabla, file.path("data-raw", paste0("ca_", cual, ".csv")), row.names = FALSE, fileEncoding = "UTF-8", na = ""
  )
  como <- function(x) do.call(paste, c(unname(x), sep = "|"))
  viejas <- como(antes[antes$year == year, ])
  actuales <- como(ahora[[cual]][names(antes)])
  message(
    "  ca_", cual, ".csv: ", nrow(ahora[[cual]]), " filas (", length(setdiff(actuales, viejas)), " nuevas o distintas, ",
    length(setdiff(viejas, actuales)), " que ya no estan)"
  )
}
distintas <- unlist(comparadas)
otras <- names(distintas)[is.na(distintas) | distintas > 0]
if (length(setdiff(otras, anotadas$tabla)) > 0) {
  message(
    "Tablas cuyo CSV no coincide con su tabulado. Hay que revisar cual es la vigente y, si es el tabulado, anotarla: ",
    paste(setdiff(otras, anotadas$tabla), collapse = ", ")
  )
}
if (length(setdiff(anotadas$tabla, otras)) > 0) {
  message(
    "Tablas que se leen del tabulado y cuyo CSV ya coincide con el: ", paste(setdiff(anotadas$tabla, otras), collapse = ", ")
  )
}
message("Falta armar el registro: Rscript data-raw/armar.R")
