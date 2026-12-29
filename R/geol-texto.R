# Texto de la petrografia de sig_geol() ------------------------------------------------------
#
# En dos de las cuatro capas de petrografia, las rocas sedimentarias y los fosiles, el archivo
# del INEGI no tiene ninguna letra con acento. En su lugar quedo un signo cualquiera, que puede
# ser otra letra, un numero, un espacio o una coma ("Yucat1n", "disolucisn", "aloqu,mica"), o el
# texto se corta ahi ("Nuevo Le"). La misma letra se cambio por signos distintos, asi que no hay
# una tabla de equivalencias y el metodo comun (utils-texto.R) no sirve: se repara palabra por
# palabra, con las que solo tienen una lectura posible (decision del autor, 28-dic-2026).
#
# Las palabras estan en `geol_interno$palabras` (data-raw/geol_palabras.csv). Salen de las otras dos
# capas, que no tienen el daño, del diccionario petrografico del INEGI y de un diccionario del
# español, y se revisaron a mano. Cada una lleva una sola letra con acento, dieresis o ñ:
#
#   palabra  La palabra, en minusculas.
#   salvo    Las letras que, en el lugar del acento, forman otra palabra: no se cambian. En
#            "está" son la a, la e y la o ("esta", "este", "esto").
#   signos   "si" cuando en el lugar del acento puede haber un signo que no es letra ni numero, y
#            "no" cuando las dos partes pueden ser dos palabras ("mayor a").
#   corte    "si" cuando el inicio de la palabra no es otra palabra: una celda que termina con el
#            ("disoluci") esta cortada.
#
# No cambia lo que tiene dos lecturas posibles. De una celda cortada se completa solo la ultima
# palabra: lo que seguia no esta en el archivo.

# TRUE si un texto trae el daño: ninguna letra fuera de ASCII y alguna palabra con un numero en
# medio. Si el INEGI corrige los archivos, la funcion no cambia nada.
geol_texto_danado <- function(textos) {
  textos <- unique(textos[!is.na(textos)])
  !any(grepl("[^ -~\\s]", textos, perl = TRUE)) && any(grepl("[a-z][0-9][a-z]", textos))
}

# Palabras de la lista, con lo que va antes y despues de su letra con acento.
geol_palabras <- function(palabras = geol_interno$palabras) {
  lugar <- as.integer(regexpr("[^a-z ]", palabras$palabra))
  palabras$antes <- substr(palabras$palabra, 1, lugar - 1)
  palabras$letra <- substr(palabras$palabra, lugar, lugar)
  palabras$despues <- substr(palabras$palabra, lugar + 1, nchar(palabras$palabra))
  # De la mas larga a la mas corta, para que "fosil,fera" no se lea como "fosil"
  palabras[order(-nchar(palabras$palabra)), ]
}

# Pone la letra con acento en las palabras de la lista.
geol_reponer_letras <- function(textos, palabras = geol_palabras()) {
  distintos <- unique(textos[!is.na(textos)])
  minusculas <- tolower(distintos)
  reparados <- distintos
  for (i in seq_len(nrow(palabras))) {
    palabra <- palabras[i, ]
    cuales <- which(
      grepl(palabra$antes, minusculas, fixed = TRUE) & grepl(palabra$despues, minusculas, fixed = TRUE)
    )
    if (length(cuales) == 0) {
      next
    }
    aceptados <- paste0(
      "[", paste(setdiff(letters, strsplit(palabra$salvo, "")[[1]]), collapse = ""), "0-9",
      if (palabra$signos == "si") "\\x20-\\x2f\\x3a-\\x40\\x5b-\\x60\\x7b-\\x7e", "]"
    )
    reparados[cuales] <- gsub(
      paste0("(?i)(?<!\\p{L})(", palabra$antes, ")", aceptados, "(", palabra$despues, ")(?!\\p{L})"),
      paste0("\\1", palabra$letra, "\\2"), reparados[cuales], perl = TRUE
    )
  }
  geol_mayusculas(reparados)[match(textos, distintos)]
}

# Pone en mayuscula las palabras que empiezan con la letra repuesta al inicio de la celda, despues
# de un punto, dos puntos, punto y coma o parentesis, y en una lista cuyo elemento anterior empieza
# con mayuscula ("Cuarzo, \u00d3xidos"). En las dos capas sin daño, esta regla coincide con lo que
# escribio el INEGI en 98 de cada 100 casos.
geol_mayusculas <- function(textos) {
  minusculas <- c("\u00e1", "\u00e9", "\u00ed", "\u00f3", "\u00fa")
  mayusculas <- c("\u00c1", "\u00c9", "\u00cd", "\u00d3", "\u00da")
  cambiar <- function(textos, antes) {
    for (i in seq_along(minusculas)) {
      textos <- gsub(paste0(antes, minusculas[i], "(?=\\p{L})"), paste0("\\1", mayusculas[i]), textos, perl = TRUE)
    }
    textos
  }
  textos <- cambiar(textos, "((?:^|[.:;(])\\s*)")
  # Un elemento que cambia puede ser el anterior del que sigue
  repeat {
    previos <- textos
    textos <- cambiar(textos, "((?:^|[,.:;(]\\s*)\\p{Lu}[^,.:;()]*,\\s*)")
    if (identical(previos, textos)) {
      return(textos)
    }
  }
}

# Letras con que termina cada texto, en minusculas, o "" si no termina con una letra.
geol_final <- function(textos) {
  letras <- regmatches(textos, regexpr("(?<!\\p{L})\\p{L}*$", textos, perl = TRUE))
  chartr("\u00c1\u00c9\u00cd\u00d3\u00da", "\u00e1\u00e9\u00ed\u00f3\u00fa", tolower(letras))
}

# Completa la ultima palabra de las celdas cortadas si, de las palabras de la lista que empiezan
# asi, solo una esta completa en la misma columna. `cortadas` dice cuantas celdas lo estaban.
geol_completar_finales <- function(textos, palabras = geol_palabras()) {
  distintos <- unique(textos[!is.na(textos)])
  letras <- unlist(regmatches(distintos, gregexpr("\\p{L}+", distintos, perl = TRUE)))
  presentes <- unique(geol_final(unique(letras)))
  cortables <- palabras[palabras$corte == "si", ]
  finales <- geol_final(distintos)
  cortados <- distintos[finales %in% cortables$antes]
  completos <- distintos
  for (inicio in intersect(unique(cortables$antes), finales)) {
    posibles <- cortables[cortables$antes == inicio & cortables$palabra %in% presentes, ]
    if (nrow(posibles) == 1) {
      cuales <- finales == inicio
      completos[cuales] <- paste0(distintos[cuales], posibles$letra, posibles$despues)
    }
  }
  list(textos = completos[match(textos, distintos)], cortadas = sum(textos %in% cortados))
}

# Nombres de las entidades que llevan acento, como los escribe el INEGI en las capas sin daño.
geol_entidades <- function() {
  c(
    "Ciudad de M\u00e9xico", "M\u00e9xico", "Michoac\u00e1n de Ocampo", "Nuevo Le\u00f3n", "Quer\u00e9taro",
    "San Luis Potos\u00ed", "Yucat\u00e1n"
  )
}

# Repara el nombre de la entidad: con un signo en lugar del acento ("M9xico") o cortado ahi
# ("Nuevo Le").
geol_reponer_entidades <- function(nombres) {
  for (nombre in geol_entidades()) {
    lugar <- as.integer(regexpr("[^ -~]", nombre))
    antes <- substr(nombre, 1, lugar - 1)
    despues <- substr(nombre, lugar + 1, nchar(nombre))
    danado <- !is.na(nombres) & (
      (nchar(antes) > 1 & nombres == antes) |
        (nchar(nombres) == nchar(nombre) & startsWith(nombres, antes) & endsWith(nombres, despues))
    )
    nombres[danado] <- nombre
  }
  nombres
}

# Repara una capa de petrografia. Devuelve la capa y, si traia el daño, cuantas celdas cambiaron y
# cuantas estaban cortadas.
geol_reparar_texto <- function(datos) {
  columnas <- setdiff(names(datos)[vapply(datos, is.character, logical(1))], attr(datos, "sf_column"))
  tabla <- lapply(stats::setNames(columnas, columnas), function(columna) datos[[columna]])
  if (!geol_texto_danado(unlist(tabla, use.names = FALSE))) {
    return(list(datos = datos, cambios = NULL))
  }
  # Las demas columnas son claves y fechas
  textos <- setdiff(columnas, c("NOM_ESTADO", "REPORTE", "CVE_CARTA", "FECHA", "CALIF_POS"))
  palabras <- geol_palabras()
  # Todas las columnas a la vez: muchas celdas se repiten entre ellas
  reparados <- geol_reponer_letras(unlist(tabla[textos], use.names = FALSE), palabras)
  reparados <- split(reparados, rep(seq_along(textos), each = nrow(datos)))
  cambios <- list(celdas = 0, cortadas = 0)
  for (i in seq_along(textos)) {
    completa <- geol_completar_finales(reparados[[i]], palabras)
    cambios$celdas <- cambios$celdas + sum(completa$textos != tabla[[textos[i]]], na.rm = TRUE)
    cambios$cortadas <- cambios$cortadas + completa$cortadas
    datos[[textos[i]]] <- completa$textos
  }
  if ("NOM_ESTADO" %in% columnas) {
    datos$NOM_ESTADO <- geol_reponer_entidades(tabla$NOM_ESTADO)
    cambios$celdas <- cambios$celdas + sum(datos$NOM_ESTADO != tabla$NOM_ESTADO, na.rm = TRUE)
  }
  list(datos = datos, cambios = cambios)
}
