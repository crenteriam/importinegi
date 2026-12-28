# Genera R/utils-letras.R: con que letras se sabe cual falta en una palabra.
#
# En algunos archivos del INEGI, las mayusculas con acento y las enies se guardaron
# dos veces en UTF-8 y se perdio la mitad de la letra. texto_deshacer_perdidas()
# (R/utils-texto.R) sabe que ahi falta una, y la elige por las letras que la rodean,
# con las reglas que hace este script.
#
# Uso, desde la carpeta raiz del paquete, en una sesion en UTF-8:
#
#   Rscript data-raw/letras_perdidas.R
#   Rscript data-raw/letras_perdidas.R palabras.csv
#
# Sin argumentos lee las palabras de los archivos del INEGI: las tablas (CSV) que
# corresponden a los trece SHP del DENUE que perdieron letras, que las traen completas, y
# las de todo el pais de noviembre de 2023 y de 2024, con los nombres de sus calles,
# colonias, localidades y negocios. Descarga cerca de 1.3 GB y guarda las palabras en
# palabras.csv, con las veces que aparecen en todas las tablas y en las de los trece SHP.
# Con ese archivo se puede repetir el resto sin volver a descargar.
#
# Las reglas de la version 2.1.0 se hicieron el 27 de diciembre de 2026 con las palabras
# de esas tablas, leidas desde un navegador; de noviembre de 2023, solo las de 16 entidades.
#
# Como se hacen las reglas. De cada palabra que tiene una de esas letras se toma lo que
# la rodea, hacia afuera: la letra que sigue, la que esta antes, la segunda que sigue,
# la segunda que esta antes... Se empieza por la letra mas comun ("Í") y se agrega una
# regla solo donde las letras que se han leido piden otra: "R" da "Á" (como en
# "JUÁREZ"), y "RP", "Í". Se siguen agregando letras hasta que todas las palabras dan
# la suya. Para completar una palabra se usa la regla mas larga que se cumple.
#
# Hay dos juegos, porque cada daño borra letras distintas (`clases`). Las demas letras de
# la palabra van sin acento, y las que tambien se perdieron, como "?". Cuentan todas las
# palabras de los trece SHP, tambien las que el INEGI escribio mal ("PAPELEÍA"), y las
# demas, si aparecen varias veces.

if (!file.exists("DESCRIPTION") || !dir.exists("data-raw")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (!isTRUE(l10n_info()[["UTF-8"]])) {
  stop("Esta sesion de R no trabaja en UTF-8 (", Sys.getlocale("LC_CTYPE"), "). Ejecuta el script con LC_ALL=C.UTF-8.")
}

# Las letras cuyo segundo caracter no existe en Windows y las que lo tienen ahi, pero no
# en Latin-1
clases <- list(windows = c("\u00c1", "\u00cd"), latin1 = c("\u00c9", "\u00d3", "\u00da", "\u00d1", "\u00dc"))
acentuadas <- paste(c(unlist(clases), tolower(unlist(clases))), collapse = "")

# Palabras -----------------------------------------------------------------------------

# Cuenta las palabras de una tabla que tienen alguna de esas letras, en mayusculas
contar <- function(datos) {
  patron <- sprintf("[A-Za-z%s]*[%s][A-Za-z%s]*", acentuadas, acentuadas, acentuadas)
  textos <- unlist(datos[vapply(datos, is.character, logical(1))], use.names = FALSE)
  textos <- textos[grepl("[^ -~]", textos)]
  distintos <- unique(textos)
  veces <- tabulate(match(textos, distintos), length(distintos))
  palabras <- regmatches(distintos, gregexpr(patron, distintos, perl = TRUE))
  tabla <- data.frame(palabra = toupper(unlist(palabras)), veces = rep(veces, lengths(palabras)), stringsAsFactors = FALSE)
  juntar(tabla)
}
juntar <- function(tabla) {
  if (nrow(tabla) == 0) {
    return(tabla)
  }
  suma <- rowsum(as.matrix(tabla[setdiff(names(tabla), "palabra")]), tabla$palabra)
  data.frame(palabra = rownames(suma), suma, row.names = NULL, stringsAsFactors = FALSE)
}
descargar_palabras <- function() {
  pkgload::load_all(".", quiet = TRUE)
  estados <- setdiff(utils::getFromNamespace("inegi_estados", "importinegi")()$nombre, "Nacional")
  perdidos <- c("Morelos", "Nuevo Le\u00f3n", "Oaxaca", "Puebla", "Quer\u00e9taro", "Quintana Roo", "San Luis Potos\u00ed", "Sinaloa")
  # Las tablas de los trece SHP y las de todo el pais
  pedidos <- c(
    list(list(2017, "marzo", "Coahuila"), list(2018, "marzo", "nacional", "46")),
    lapply(perdidos, function(estado) list(2018, "marzo", estado)),
    lapply(estados, function(estado) list(2023, "noviembre", estado)),
    lapply(estados, function(estado) list(2024, "noviembre", estado))
  )
  tabla <- NULL
  for (pedido in pedidos) {
    message(paste(unlist(pedido), collapse = " "))
    propia <- contar(do.call(utils::getFromNamespace("denue_tablas", "importinegi"), pedido))
    propia$shp <- propia$veces * (pedido[[1]] < 2023)
    tabla <- juntar(rbind(tabla, propia))
  }
  tabla
}

# Reglas -------------------------------------------------------------------------------

sin_acento <- function(x) chartr("\u00c1\u00c9\u00cd\u00d3\u00da\u00dc", "AEIOUU", x)

# Cada lugar donde una palabra tiene una de las letras de `clase`, con lo que la rodea.
# Las demas letras se ven de dos maneras: si solo se pierden las de una pagina, o las
# de las dos
ejemplos <- function(palabras, clase) {
  propias <- clases[[clase]]
  perdidas <- list(propias, unlist(clases))
  caracteres <- strsplit(palabras$palabra, "")
  largo <- lengths(caracteres)
  tabla <- data.frame(
    palabra = rep(seq_along(largo), largo), lugar = sequence(largo), letra = unlist(caracteres), stringsAsFactors = FALSE
  )
  tabla <- tabla[tabla$letra %in% propias, ]
  partes <- lapply(perdidas, function(faltan) {
    vistas <- gsub(paste0("[", paste(faltan, collapse = ""), "]"), "?", palabras$palabra)
    vistas <- sin_acento(vistas)[tabla$palabra]
    tabla$contexto <- rodear(substr(vistas, 1, tabla$lugar - 1), substring(vistas, tabla$lugar + 1))
    tabla
  })
  tabla <- unique(do.call(rbind, partes))
  suma <- rowsum(palabras$veces[tabla$palabra], paste(tabla$contexto, tabla$letra))
  llave <- strsplit(rownames(suma), " ", fixed = TRUE)
  data.frame(
    contexto = vapply(llave, `[`, "", 1), letra = vapply(llave, `[`, "", 2), veces = as.numeric(suma), stringsAsFactors = FALSE
  )
}

# Las letras que rodean al hueco, hacia afuera, como las lee texto_letra_perdida()
rodear <- function(antes, despues) {
  antes <- strsplit(paste0("^", antes), "")
  despues <- strsplit(paste0(despues, "$"), "")
  mapply(function(a, d) {
    n <- max(length(a), length(d))
    a <- rev(a)[seq_len(n)]
    d <- d[seq_len(n)]
    todas <- as.vector(rbind(d, a))
    todas[is.na(todas)] <- "_"
    sub("_+$", "", paste(todas, collapse = ""))
  }, antes, despues, USE.NAMES = FALSE)
}

# Reglas de una clase: la letra que piden las primeras letras de cada contexto, solo
# donde es distinta de la que piden con una letra menos
reglas <- function(tabla, propias) {
  tabla <- tabla[order(tabla$contexto), ]
  heredada <- rep(NA_character_, nrow(tabla))
  salida <- list()
  largo <- 0
  while (nrow(tabla) > 0) {
    inicio <- substr(tabla$contexto, 1, largo)
    grupos <- unique(inicio)
    veces <- matrix(0, length(grupos), length(propias))
    lugar <- cbind(match(inicio, grupos), match(tabla$letra, propias))
    sumas <- rowsum(tabla$veces, paste(lugar[, 1], lugar[, 2]))
    veces[do.call(rbind, lapply(strsplit(rownames(sumas), " "), as.integer))] <- sumas[, 1]
    antes <- heredada[match(grupos, inicio)]
    # Si dos letras empatan, se queda la que ya se pedia
    empate <- outer(antes, propias, function(a, b) !is.na(a) & a == b) / 2
    mejor <- propias[max.col(veces + empate, ties.method = "first")]
    cambia <- is.na(antes) | mejor != antes
    salida[[largo + 1]] <- data.frame(contexto = grupos[cambia], letra = mejor[cambia], stringsAsFactors = FALSE)
    # Se sigue solo donde todavia hay palabras con distintas letras
    sigue <- (rowSums(veces > 0) > 1)[lugar[, 1]] & nchar(tabla$contexto) > largo
    heredada <- mejor[lugar[, 1]][sigue]
    tabla <- tabla[sigue, ]
    largo <- largo + 1
  }
  do.call(rbind, salida)
}

# Archivo --------------------------------------------------------------------------------

escribir <- function(reglas_de, archivo) {
  ascii <- function(x) gsub("\u00d1", "\\u00d1", x, fixed = TRUE)
  codigo <- function(letra) sprintf("\\u%04x", utf8ToInt(letra))
  renglones <- function(contextos) {
    texto <- strwrap(paste(contextos, collapse = " "), width = 108)
    paste0("        \"", ascii(texto), c(rep(" \",", length(texto) - 1), "\""))
  }
  lineas <- c(
    "# Archivo que genera data-raw/letras_perdidas.R: no se edita a mano.",
    "#",
    "# Las letras que rodean a una mayuscula con acento, a una enie o a una u con dieresis que se",
    "# perdio, y cual de ellas es. Las usa texto_letra_perdida() (R/utils-texto.R). Cada grupo de",
    "# signos se lee desde el hueco hacia afuera: la letra que sigue, la que esta antes, la segunda",
    "# que sigue, la segunda que esta antes... \"^\" y \"$\" son el principio y el fin de la palabra;",
    "# \"_\", que de ese lado ya no hay mas, y \"?\", otra letra que tambien falta. Vale el grupo mas",
    "# largo que se cumple, y si no hay ninguno, la letra de `ultima`. Los grupos van en el orden de",
    "# `letras`.",
    "texto_reglas <- list("
  )
  for (clase in names(reglas_de)) {
    tabla <- reglas_de[[clase]]
    raiz <- tabla$letra[tabla$contexto == ""]
    propias <- intersect(clases[[clase]], tabla$letra[tabla$contexto != ""])
    lineas <- c(
      lineas, paste0("  ", clase, " = list("), paste0("    ultima = \"", codigo(raiz), "\","),
      paste0("    letras = c(", paste0("\"", vapply(propias, codigo, ""), "\"", collapse = ", "), "),"), "    grupos = c("
    )
    for (letra in propias) {
      cierre <- if (letra == propias[length(propias)]) "      )" else "      ),"
      lineas <- c(
        lineas, "      paste0(", renglones(tabla$contexto[tabla$letra == letra & tabla$contexto != ""]), cierre
      )
    }
    lineas <- c(lineas, "    )", if (clase == names(reglas_de)[length(reglas_de)]) "  )" else "  ),")
  }
  writeLines(c(lineas, ")"), archivo, useBytes = TRUE)
}

if (sys.nframe() == 0L) {
  archivo <- commandArgs(trailingOnly = TRUE)
  if (length(archivo) == 0) {
    archivo <- "palabras.csv"
    utils::write.csv(descargar_palabras(), archivo, row.names = FALSE, fileEncoding = "UTF-8")
  }
  palabras <- utils::read.csv(archivo[1], encoding = "UTF-8", stringsAsFactors = FALSE)
  # Nombres que texto_deshacer_perdidas() reconoce por la palabra de antes ("GÓMEZ MORÍN"):
  # las reglas dan el otro ("MORÁN")
  palabras <- palabras[!palabras$palabra %in% c("MOR\u00cdN", "DUBL\u00c1N", "PAR\u00c1S", "MAN\u00cd"), ]
  # Si una palabra existe con dos letras, vale la mas comun en los trece SHP, donde
  # estan casi todas las perdidas
  palabras$veces <- ifelse(palabras$shp > 0, palabras$shp, palabras$veces)
  minimo <- c(windows = 3, latin1 = 2)
  reglas_de <- lapply(stats::setNames(names(clases), names(clases)), function(clase) {
    reglas(ejemplos(palabras[palabras$shp > 0 | palabras$veces >= minimo[[clase]], ], clase), clases[[clase]])
  })
  escribir(reglas_de, "R/utils-letras.R")
  message(
    nrow(palabras), " palabras; reglas: ", paste(names(reglas_de), vapply(reglas_de, nrow, integer(1)), collapse = ", "), "."
  )
}
