# Texto de los archivos del INEGI: codificacion y acentos -------------------------------
#
# Una sola manera de tratar el texto, para todos los formatos y todas las
# funciones. Cada lector entrega los textos como estan en el archivo, byte por
# byte, y texto_ordenar() los devuelve en UTF-8 y sin los danos que se pueden
# deshacer. Son cuatro pasos:
#
#   1. Decodificar (texto_decodificar()). Deciden los bytes, no lo que declara
#      el archivo: un texto que es UTF-8 valido es UTF-8, y los demas estan en
#      una pagina de codigos de un byte. Cual, se elige con toda la tabla: la
#      que deja mas textos escritos con letras del espanol. Lo que declara el
#      archivo solo desempata.
#   2. Deshacer (texto_deshacer_*()). Un texto que se leyo con la codificacion
#      equivocada y se volvio a guardar se puede recuperar si se sabe que
#      conversion lo dano. Una conversion se deshace solo con evidencia: en la
#      palabra, si trae signos que no pueden ir dentro de una palabra; en la
#      tabla completa, si las letras danadas tambien existen en espanol. Si en el
#      camino se perdio la mitad de una letra, la dicen las que la rodean
#      (texto_deshacer_perdidas()).
#   3. Ordenar lo que no se ve (texto_invisibles()): el espacio duro, que se ve
#      igual que un espacio y R no toma por igual, los espacios de los extremos
#      y los restos de una conversion.
#   4. Poner la letra donde el INEGI dejo un signo ("CA#ADA"), solo en las bases
#      que se indican (texto_poner_letras() y texto_completar_signos()). Lo hace el
#      motor de cada funcion, que es el que sabe que base leyo.
#
# Un texto escrito con letras que no son del espanol ("Tsijixen" con dieresis,
# "DIRECCION" con el acento al reves) no es un dano de codificacion y no cambia.
# Lo que no tiene arreglo tampoco: texto_danado() lo encuentra, y con ella se
# revisan las tablas en las pruebas en vivo y en data-raw/fidelidad.R.
#
# Ninguna otra parte del paquete convierte texto (lo comprueba
# test-utils-texto.R). La unica excepcion son los temas de agua y de residuos de
# cngmd() de 2011, donde una misma columna mezcla varios danos y se reparan
# palabra por palabra (utils-acentos.R).
#
# Solo se trabaja con los textos distintos que tienen algun byte fuera de
# ASCII, y con unos cuantos mas (texto_ordenar_vectores()), asi que en las tablas
# de codigos y numeros no cuesta casi nada. No usa
# iconv(): sus nombres de codificacion no son los mismos en todos los sistemas.

# Puntos de codigo de los 256 bytes en cada pagina. En Windows-1252 los cinco
# bytes sin definir quedan como caracteres de control, que es lo que hacen los
# programas que danaron estos archivos.
texto_pagina <- local({
  paginas <- NULL
  function(nombre) {
    if (is.null(paginas)) {
      tablas <- acentos_paginas()
      win <- tablas$win
      win[win == 0] <- (128:255)[win == 0]
      paginas <<- list(CP1252 = c(0:127, win), CP850 = c(0:127, tablas$dos), MAC = c(0:127, tablas$mac))
    }
    paginas[[nombre]]
  }
})

# Los textos (bytes) leidos en una pagina de un byte, en UTF-8. Se convierten
# todos juntos, separados por un byte de control; si algun texto trae ese byte,
# uno por uno.
texto_de_pagina <- function(x, pagina) {
  if (length(x) == 0) {
    return(character())
  }
  Encoding(x) <- "unknown"
  leer <- function(texto) intToUtf8(texto_pagina(pagina)[as.integer(charToRaw(texto)) + 1L])
  leidos <- strsplit(leer(paste(x, collapse = "\001")), "\001", fixed = TRUE)[[1]]
  if (length(leidos) == length(x)) leidos else vapply(x, leer, character(1), USE.NAMES = FALSE)
}

# Letras del espanol fuera de ASCII, y los signos que aparecen en un texto bien
# escrito.
texto_letras <- "\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc\u00f1\u00c1\u00c9\u00cd\u00d3\u00da\u00dc\u00d1"
texto_signos <- "\u00bf\u00a1\u00ba\u00aa\u00b0\u00b4\u00a8\u00b7\u2013\u2014\u2018\u2019\u201c\u201d\u2026\u2022\u00ab\u00bb\u00a0"

# Los que no van entre dos letras de una palabra. El acento suelto si: varias
# lenguas indigenas lo usan ("Ch´ol").
texto_signos_dentro <- "\u00bf\u00a1\u00ba\u00aa\u00b0\u00a8\u00b7\u2013\u2014\u2018\u201c\u201d\u2026\u2022\u00ab\u00bb"

# Signos que no van dentro de una palabra en ningun idioma: fracciones,
# mas-menos, monedas, lineas y cuadros, la eth islandesa, caracteres de control.
texto_imposibles <- paste0(
  "\u00be\u00bd\u00bc\u00b1\u00b6\u00a7\u00a4\u00f7\u00d7\u00a6\u00ac\u00a2\u00a3\u00a5\u0192\u2020\u2021\u2030",
  "\u00d0\u00f0\u00de\u00fe\u02c6\u02dc\u2039\u203a\u201a\u201e\u2500-\u25a0\u0080-\u009f"
)

# Letras que no son de ninguna lengua de Mexico.
texto_extranjeras <- "\u00df\u00dd\u00fd"

# Un espacio duro que no separa dos palabras: es la a con acento de la pagina de
# DOS, leida en la de Windows ("Yucatán", con ese espacio en lugar de la letra). La
# "n" o la "s" que sigue no puede ser otra palabra. En lo demas no se distingue de
# un espacio de verdad, y decide la tabla (texto_partidas()).
texto_duro_letra <- paste0("[A-Za-z][b-df-hj-np-tv-xziu]\u00a0[ns](?![A-Za-z", texto_letras, "])")

# TRUE si el texto solo tiene ASCII, letras del espanol y sus signos en su
# lugar: ninguna mayuscula acentuada entre minusculas ("MÚxico"), ninguna
# admiracion entre letras ("R¡o") ni un espacio duro en lugar de una letra.
texto_espanol <- function(x) {
  !grepl(paste0("[^\\x01-\\x7f", texto_letras, texto_signos, "]"), x, perl = TRUE) &
    !grepl("[A-Za-z][\u00c1\u00c9\u00cd\u00d3\u00da\u00dc\u00d1][a-z]|[a-z][\u00c1\u00c9\u00cd\u00d3\u00da\u00dc\u00d1]|[A-Za-z]\u00a1[A-Za-z]", x, perl = TRUE) &
    !grepl(texto_duro_letra, x, perl = TRUE)
}

# Paso 1 ------------------------------------------------------------------------------

# Textos en UTF-8 a partir de sus bytes. `x` son textos distintos con algun byte
# fuera de ASCII; `declarada`, la pagina que declara el archivo ("CP1252",
# "CP850", "UTF-8") o NA.
texto_decodificar <- function(x, declarada = NA_character_) {
  Encoding(x) <- "unknown"
  salida <- x
  utf8 <- validUTF8(x)
  # Un campo de ancho fijo puede cortar a la mitad la ultima letra de un texto
  # en UTF-8. Ningun texto en espanol termina con esos bytes en otra pagina.
  cola <- "(\\xe2[\\x80\\x82\\x84]?|[\\xc2\\xc3])$"
  cortados <- which(!utf8 & grepl(cola, x, perl = TRUE, useBytes = TRUE))
  if (length(cortados) > 0) {
    sin_cola <- sub(cola, "", x[cortados], perl = TRUE, useBytes = TRUE)
    Encoding(sin_cola) <- "unknown"
    sirven <- validUTF8(sin_cola)
    salida[cortados[sirven]] <- sin_cola[sirven]
    utf8[cortados[sirven]] <- TRUE
  }
  Encoding(salida[utf8]) <- "UTF-8"
  # Una letra que se perdio al codificar dos veces el texto queda en UTF-8 como una y con
  # dieresis: son sus dos caracteres juntos (ver texto_deshacer_perdidas()). Junto a una
  # mayuscula se separan; antes de un signo, el que se perdio era una A con tilde
  mayuscula <- paste0("[A-Z", substr(texto_letras, 8, 14), "]")
  juntas <- which(utf8)[grepl("\u00ff", salida[utf8], fixed = TRUE)]
  salida[juntas] <- gsub("\u00ff(?=[\u0080-\u00bf])", "\u00c3", salida[juntas], perl = TRUE)
  salida[juntas] <- gsub(paste0("(?<=", mayuscula, ")\u00ff|\u00ff(?=", mayuscula, ")"), "\u00c3\u00bf", salida[juntas], perl = TRUE)
  if (all(utf8)) {
    return(salida)
  }
  # La tabla tiene textos en una pagina de un byte. Dos letras seguidas de esa
  # pagina pueden formar por casualidad un caracter valido en UTF-8 que no
  # existe en Windows: esos textos tambien son de la pagina
  propios <- intToUtf8(setdiff(texto_pagina("CP1252"), 0:127))
  ajenos <- utf8
  ajenos[utf8] <- grepl(paste0("[^\\x01-\\x7f", propios, "]"), salida[utf8], perl = TRUE)
  de_pagina <- which(!utf8 | ajenos)
  pagina <- texto_elegir_pagina(x[de_pagina], declarada)
  salida[de_pagina] <- texto_de_pagina(x[de_pagina], pagina)
  salida
}

# Pagina de un byte en que estan los textos. Se parte de la que declara el
# archivo, si no deja peor el texto que la de Windows, y si no, de la de Windows.
# Se cambia por otra solo si deja mas textos escritos con letras del espanol y, a
# la vez, menos con caracteres que no van ahi. Un signo entre dos letras no
# cuenta como bien escrito: "CA-A", con una raya, es lo que da Mac Roman donde
# otra pagina da una enie danada. Bastan unos miles de textos.
texto_elegir_pagina <- function(x, declarada = NA_character_) {
  x <- utils::head(x, 5000)
  # La 437 tiene las letras del espanol en los mismos lugares que la 850, y menos
  declarada <- sub("CP437", "CP850", declarada, fixed = TRUE)
  cuenta <- vapply(c("CP1252", "CP850", "MAC"), function(pagina) {
    leidos <- texto_de_pagina(x, pagina)
    limpios <- texto_espanol(leidos) & !grepl(paste0("[A-Za-z][", texto_signos_dentro, "][A-Za-z]"), leidos, perl = TRUE)
    c(bien = sum(limpios & grepl(paste0("[", texto_letras, "]"), leidos, perl = TRUE)), mal = sum(!limpios))
  }, numeric(2))
  base <- "CP1252"
  if (declarada %in% c("CP850", "MAC") && cuenta["bien", declarada] >= cuenta["bien", base] &&
      cuenta["mal", declarada] <= cuenta["mal", base]) {
    base <- declarada
  }
  mejores <- cuenta["bien", ] > cuenta["bien", base] & cuenta["mal", ] < cuenta["mal", base]
  if (!any(mejores)) {
    return(base)
  }
  colnames(cuenta)[mejores][which.max(cuenta["bien", mejores])]
}

# Texto completo de un archivo, a partir de sus bytes: en UTF-8, en UTF-16 (con
# marca de orden de bytes) o en una pagina de un byte.
texto_de_bytes <- function(bytes) {
  marca <- if (length(bytes) >= 2) paste(sprintf("%02x", as.integer(bytes[1:2])), collapse = "") else ""
  texto <- if (marca %in% c("fffe", "feff")) {
    pares <- matrix(as.integer(bytes[seq_len(2 * (length(bytes) %/% 2))]), nrow = 2)
    pesos <- if (marca == "fffe") c(1L, 256L) else c(256L, 1L)
    puntos <- colSums(pares * pesos)
    intToUtf8(puntos[puntos > 0], allow_surrogate_pairs = TRUE)
  } else {
    rawToChar(bytes[bytes != as.raw(0)])
  }
  texto <- texto_ordenar(texto)
  if (is.na(texto)) "" else texto
}

# Paso 2 ------------------------------------------------------------------------------

# Cambia cada trozo de los textos que cumple `patron` por lo que devuelve `cambiar`
texto_cambiar_trozos <- function(x, patron, cambiar) {
  lugares <- gregexpr(patron, x, perl = TRUE)
  con <- which(vapply(lugares, function(lugar) lugar[1] != -1L, logical(1)))
  if (length(con) == 0) {
    return(x)
  }
  elegidos <- lugares[con]
  trozos <- regmatches(x[con], elegidos)
  distintos <- unique(unlist(trozos))
  nuevos <- vapply(distintos, cambiar, character(1), USE.NAMES = FALSE)
  regmatches(x[con], elegidos) <- lapply(trozos, function(trozo) nuevos[match(trozo, distintos)])
  x
}

# Signos de Windows (puntos suspensivos, comillas, rayas) que se guardaron como
# caracteres de control, porque el texto se leyo como Latin-1.
texto_deshacer_control <- function(x) {
  win <- texto_pagina("CP1252")[129:160]
  definidos <- win > 159
  chartr(intToUtf8((128:159)[definidos]), intToUtf8(win[definidos]), x)
}

# Texto en UTF-8 que se leyo en la pagina 850 de DOS y se volvio a guardar. Cada letra quedo
# como dos signos, y el primero es una linea de cuadro que no va en ningun texto:
# "ADMINISTRACI├ôN". Unas comillas quedan como tres ("ÔÇØ"). Es otro daño que el que deshace
# texto_deshacer_pagina(), donde cada letra queda como un solo signo.
texto_deshacer_850 <- function(x) {
  texto_cambiar_trozos(x, "\u251c.|\u00d4\u00c7.", function(trozo) {
    bytes <- match(utf8ToInt(trozo), texto_pagina("CP850")) - 1L
    if (anyNA(bytes) || any(bytes == 0L)) {
      return(trozo)
    }
    nuevo <- rawToChar(as.raw(bytes))
    if (!validUTF8(nuevo)) {
      return(trozo)
    }
    Encoding(nuevo) <- "UTF-8"
    nuevo
  })
}

# Los cinco bytes que la pagina de Windows no define, guardados como caracteres de uso
# privado: el 8D es U+F18D. Son la segunda mitad de una letra que se codifico dos veces, y
# texto_deshacer_doble() los espera como caracteres de control.
texto_deshacer_privados <- function(x) {
  chartr("\uf181\uf18d\uf18f\uf190\uf19d", "\u0081\u008d\u008f\u0090\u009d", x)
}

# Restos de una doble codificacion en la que el primer caracter ya se habia
# cambiado por la vocal, con acento o sin el ("TRA" y un caracter de control
# antes de "MITE"): el segundo dice que letra era.
texto_deshacer_restos <- function(x) {
  patron <- paste0("[AEIOUNaeioun", texto_letras, "][\u0080-\u009f\u00ad]")
  x <- texto_cambiar_trozos(x, patron, function(trozo) {
    puntos <- utf8ToInt(trozo)
    letra <- puntos[2] + 64L
    enies <- c(209L, 241L)
    misma <- if (letra %in% enies) puntos[1] %in% c(78L, 110L, enies) else acentos_base(letra) == acentos_base(puntos[1])
    if (!letra %in% utf8ToInt(texto_letras) || !misma) {
      return(trozo)
    }
    minuscula <- (puntos[1] >= 97L & puntos[1] <= 122L) | puntos[1] >= 224L
    # Una letra y su minuscula estan a 32 lugares
    intToUtf8(if (minuscula) letra + 32L * (letra < 224L) else letra - 32L * (letra >= 224L))
  })
  # En un catalogo del CNGSPSPE de 2019, el resto quedo delante de la letra ya corregida.
  # Solo estos dos: los demas son signos en la pagina de Windows ("\u0093" abre comillas)
  gsub("\u0081(?=\u00c1)|\u008d(?=\u00cd)", "", x, perl = TRUE)
}

# Unos textos se codificaron dos veces y ademas pasaron por la pagina de DOS: cada letra
# quedo como dos o tres signos. Son pocos y, en las tablas del DENUE de 2010 a 2012
# leidas completas, cada grupo es siempre lo mismo:
#
#   Ç y una comilla o "?"   La enie, antes de una vocal: "NIÇ`OS", "BAÇ?OS"
#   +æ y +Æ                 La enie: "MONTA+æA", "PE+ÆA"
#   ¶ÿ                      Un espacio duro: "SIMILARES¶ÿ SA"
#   â¿¦ y ƒ¨Ý               La O con acento: "INVERSIâ¿¦N"
#   â¿¤ y ƒ¨Ï               Un apostrofo: "CARLâ¿¤S"
#   â¿` y ƒ¨`               El signo de grados: "1â¿` DE MAYO"
#   â¿¿ y ƒ¨¨               Cualquier letra: "JAGâ¿¿EY" queda con un solo signo, y
#                           texto_completar_signos() lo cambia por la letra
texto_deshacer_fijos <- function(x) {
  grupos <- c(
    "\u00c7[`'?](?=[AEIOUaeiou])", "[+][\u00c6\u00e6](?=[A-Z])", "\u00b6\u00ff", "\u00e2\u00bf\u00a6|\u0192\u00a8\u00dd",
    "\u00e2\u00bf\u00a4|\u0192\u00a8\u00cf", "\u00e2\u00bf`|\u0192\u00a8`", "\u00e2\u00bf\u00bf|\u0192\u00a8\u00a8"
  )
  nuevos <- c("\u00d1", "\u00d1", " ", "\u00d3", "'", "\u00b0", "\u00bf")
  con <- grep("[+\u00b6\u00c7\u00e2\u0192]", x, perl = TRUE)
  for (i in seq_along(grupos)) {
    x[con] <- gsub(grupos[i], nuevos[i], x[con], perl = TRUE)
  }
  x
}

# Doble codificacion: un texto en UTF-8 que se leyo en una pagina de Windows y
# se volvio a guardar. Cada letra quedo como dos o tres caracteres, y el primero
# es casi siempre una A con tilde o con circunflejo; en algunos archivos, ese
# primer caracter se cambio despues por una A o una I con acento, o paso a
# minuscula. Se deshace solo si queda un caracter de Windows; en los casos con
# el primer caracter cambiado, solo si queda una letra del espanol. Si el texto
# paso a minusculas despues de danarse (los servicios de 2017 a 2021 de sig_mg()),
# la letra que vuelve tambien va en minuscula, salvo que la siguiente sea mayuscula.
#
# La enie mayuscula deja como segundo caracter una comilla. En el DENUE de 2010, y en unas
# cuantas celdas de 2012 a 2015, esa comilla se guardo despues como un acento grave
# ("NIÃ`OS") y, una vez, como un apostrofo ("OÃ'ATE"). Antes de una vocal solo puede ser
# una enie; antes de una consonante, el apostrofo tambien es lo que queda de una O con el
# acento al reves ("DIRECCIÒN"), y no cambia.
texto_deshacer_doble <- function(x) {
  x <- gsub("\u00c3[`'](?=[AEIOUaeiou])", "\u00d1", x, perl = TRUE)
  win <- texto_pagina("CP1252")
  segundo <- intToUtf8(unique(c(win[129:192], 128:191)))
  altos <- intToUtf8(unique(c(win[129:160], 128:159)))
  # Una A con tilde y una interrogacion que abre no son la letra que dan (una y con
  # dieresis), sino una que se perdio: son de texto_deshacer_perdidas()
  patron <- paste0(
    "(?!\u00c3\u00bf)[\u00c2\u00c3\u00c5\u00c6\u00cb][", segundo, "]",
    "|\u00e2[\u20ac\u201a\u201e\u0082\u0080\u0084][", segundo, "]",
    "|[\u00c1\u00cd]([\u0080-\u009f\u00ad\u00b1\u00bc\u00a9\u00b3]|[\u00a1\u00ba", altos, "](?=[A-Za-z]))",
    "|\u00e3[", altos, "]"
  )
  letras <- utf8ToInt(texto_letras)
  convertir <- function(trozo) {
    puntos <- utf8ToInt(trozo)
    lugar <- match(puntos, win)
    bytes <- ifelse(is.na(lugar), puntos, lugar - 1L)
    cambiado <- bytes[1] %in% c(0xc1, 0xcd, 0xe3)
    if (cambiado) {
      bytes[1] <- 0xc3
    }
    nuevo <- rawToChar(as.raw(bytes))
    if (!validUTF8(nuevo)) {
      return(trozo)
    }
    Encoding(nuevo) <- "UTF-8"
    if (utf8ToInt(nuevo) %in% (if (cambiado) letras else win)) nuevo else trozo
  }
  x <- texto_cambiar_trozos(x, paste0("\u00e3[", altos, "](?=[a-z])"), function(trozo) texto_minusculas(convertir(trozo)))
  # Un texto que paso dos veces por la conversion y perdio la mitad del primer caracter:
  # con el que sigue se sabe que era una A con tilde
  x <- gsub("\u00c3\u00bf(?:\u00c2(?=[\u0080-\u00bf\ufffd?])|(?=[\u0080-\u009f]))", "\u00c3", x, perl = TRUE)
  for (vuelta in 1:3) {
    antes <- x
    x <- texto_cambiar_trozos(x, patron, convertir)
    if (identical(x, antes)) {
      break
    }
  }
  x
}

# Letras que perdieron la mitad en una doble codificacion. Una mayuscula con acento, una
# enie o una u con dieresis quedaron como dos caracteres, y el segundo no existe en la
# pagina en que se volvio a guardar el texto. En su lugar hay un signo, el mismo para
# varias letras, que va despues de una A con tilde:
#
#   U+FFFD    El caracter de sustitucion: la A o la I, porque su segundo caracter no
#             esta definido en Windows. Les paso a todas las de trece SHP del DENUE, de
#             marzo de 2017 y de 2018 ("MARIA" y "JUAREZ", con su acento).
#   ?         Tambien la A o la I, en el DENUE de 2019 a 2021, 2023 y 2024. Entre dos
#             vocales es la enie ("BAÑOS"), salvo despues de QU o de GU ("MURGUIA") y en
#             "ISAIAS".
#   ¿         La E, la O, la U, la enie o la u con dieresis: el suyo es un signo de
#             Windows que no existe en Latin-1. En el DENUE de 2023 y 2024 ("SECCION").
#
# Con las minusculas no pasa, porque su segundo caracter existe en las dos paginas: un
# signo despues de una minuscula es otra cosa y no cambia. Tampoco los de interrogacion
# que estan solos o junto a un numero (en 2010), ni el de cerrar, si en la tabla falta la
# O de "SECCION": ahi puede ser cualquier letra.
#
# La letra la dicen las que la rodean (texto_letra_perdida()). Unos cuantos nombres solo
# se distinguen en ella ("Moran" y "Morin"), y la dice la palabra de antes: es "GOMEZ
# MORIN", "MANUEL DUBLAN" y "JOSE MARIA PARAS", y en cualquier otro lugar, "MORAN",
# "DUBLIN" y "PARIS". "MANI", un municipio, va solo en su celda; si no, es "MANA". Y en
# "MUÑOZ" es la enie: el INEGI la escribio a veces como una eth, que tambien se pierde.
texto_deshacer_perdidas <- function(x) {
  perdida <- "\u00c3[\ufffd?\u00bf]"
  if (!any(grepl(perdida, x, perl = TRUE))) {
    return(x)
  }
  otras <- any(grepl("[CS]I\u00c3[?]N", x, perl = TRUE))
  vocal <- "[AEIOU\u00c1\u00c9\u00cd\u00d3\u00da]"
  x <- gsub(paste0("(?<=", vocal, ")(?<![QG]U|ISA)\u00c3[?](?=", vocal, "|\u00c3\u00bf)"), "\u00d1", x, perl = TRUE)
  nombres <- list(
    c("G(?:[O\u00d3]|\u00c3\u00bf)M[E\u00c9][ZS] MOR", "N", "\u00cd"), c("MANUEL DUBL", "N", "\u00c1"),
    c("MAR(?:[I\u00cd]|\u00c3[\ufffd?])A PAR", "S", "\u00c1"), c("^MAN", "$", "\u00cd"), c("MU", "OZ", "\u00d1")
  )
  for (nombre in nombres) {
    x <- gsub(paste0("(", nombre[1], ")\u00c3[\ufffd?](?=", nombre[2], ")"), paste0("\\1", nombre[3]), x, perl = TRUE)
  }
  parte <- paste0("(?:[0-9A-Za-z", texto_letras, "]|", perdida, ")*")
  texto_cambiar_trozos(x, paste0(parte, perdida, parte), function(palabra) {
    partes <- regmatches(palabra, gregexpr(paste0(perdida, "|."), palabra, perl = TRUE))[[1]]
    huecos <- which(nchar(partes) == 2L)
    # Un numero termina la palabra
    limites <- c(0L, which(grepl("[0-9]", partes)), length(partes) + 1L)
    vistas <- texto_sin_acento(partes)
    vistas[huecos] <- "?"
    suelta <- length(limites) > 2L || !any(grepl("[A-Z]", vistas))
    for (hueco in huecos) {
      signo <- substring(partes[hueco], 2)
      minuscula <- hueco > 1 && grepl(paste0("[a-z", substr(texto_letras, 1, 7), "]"), partes[hueco - 1])
      if (!minuscula && (signo == "\ufffd" || !suelta) && !(signo == "?" && otras)) {
        desde <- max(limites[limites < hueco])
        letras <- vistas[(desde + 1L):(min(limites[limites > hueco]) - 1L)]
        partes[hueco] <- texto_letra_perdida(letras, hueco - desde, if (signo == "\u00bf") "latin1" else "windows")
      }
    }
    paste(partes, collapse = "")
  })
}

# La letra que falta en el lugar `hueco` de una palabra. `letras` son las de la palabra,
# en mayusculas y sin acento, con "?" en las que faltan, y `clase`, las que se pudieron
# perder (las listas de texto_reglas, en R/utils-letras.R). Se leen las letras desde el
# hueco hacia afuera, y vale la regla mas larga que se cumple: la hicieron las palabras
# de todo el directorio de establecimientos del INEGI, completas.
texto_letra_perdida <- function(letras, hueco, clase) {
  reglas <- texto_reglas_de(clase)
  despues <- c(letras[-seq_len(hueco)], "$")
  antes <- c(rev(letras[seq_len(hueco - 1L)]), "^")
  largo <- max(length(antes), length(despues))
  alrededor <- as.vector(rbind(despues[seq_len(largo)], antes[seq_len(largo)]))
  alrededor[is.na(alrededor)] <- "_"
  hay <- match(vapply(seq_along(alrededor), function(n) paste(alrededor[seq_len(n)], collapse = ""), character(1)), names(reglas))
  hay <- hay[!is.na(hay)]
  if (length(hay) > 0) reglas[[hay[length(hay)]]] else reglas[[1]]
}

# Reglas de una clase, como vector: su nombre es lo que rodea al hueco y su valor, la
# letra. La primera, sin nombre, es la que vale si no se cumple ninguna otra.
texto_reglas_de <- local({
  listas <- list()
  function(clase) {
    if (is.null(listas[[clase]])) {
      propias <- texto_reglas[[clase]]
      grupos <- strsplit(propias$grupos, " ", fixed = TRUE)
      listas[[clase]] <<- c(propias$ultima, stats::setNames(rep(propias$letras, lengths(grupos)), unlist(grupos)))
    }
    listas[[clase]]
  }
})

# Letras en mayusculas y sin acento, menos la enie
texto_sin_acento <- function(x) {
  chartr(
    "abcdefghijklmnopqrstuvwxyz\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc\u00f1\u00c1\u00c9\u00cd\u00d3\u00da\u00dc",
    "ABCDEFGHIJKLMNOPQRSTUVWXYZAEIOUU\u00d1AEIOUU", x
  )
}

# Cambia cada caracter de una pagina por el que tiene el mismo byte en otra.
# NA si el texto tiene algun caracter que no esta en la primera.
texto_recodificar <- function(x, de, a) {
  de <- texto_pagina(de)
  a <- texto_pagina(a)
  vapply(x, function(texto) {
    lugar <- match(utf8ToInt(texto), de)
    if (anyNA(lugar)) NA_character_ else intToUtf8(a[lugar])
  }, character(1), USE.NAMES = FALSE)
}

# En minusculas. tolower() no convierte las letras con acento en una sesion que no
# las puede escribir, y el resultado dependeria del equipo.
texto_minusculas <- function(x) {
  chartr(
    "ABCDEFGHIJKLMNOPQRSTUVWXYZ\u00c1\u00c9\u00cd\u00d3\u00da\u00dc\u00d1",
    "abcdefghijklmnopqrstuvwxyz\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc\u00f1", x
  )
}

texto_separadores <- "[^ \t\r\n,;:()/\"]+"

# Palabras distintas que tienen algun caracter fuera de ASCII
texto_palabras <- function(x) {
  palabras <- unique(unlist(regmatches(x, gregexpr(texto_separadores, x, perl = TRUE)), use.names = FALSE))
  palabras[grepl("[^\\x01-\\x7f]", palabras, perl = TRUE)]
}

# Cambia en los textos cada palabra de `antes` por la de `despues`. Busca todas las
# palabras juntas: texto por texto, en una tabla grande tardaria minutos.
texto_cambiar_palabras <- function(x, antes, despues) {
  lugares <- gregexpr(texto_separadores, x, perl = TRUE)
  grupos <- regmatches(x, lugares)
  palabras <- unlist(grupos, use.names = FALSE)
  texto <- rep(seq_along(x), lengths(grupos))
  lugar <- match(palabras, antes)
  hay <- !is.na(lugar)
  if (!any(hay)) {
    return(x)
  }
  palabras[hay] <- despues[lugar[hay]]
  con <- sort(unique(texto[hay]))
  suyas <- texto %in% con
  regmatches(x[con], lugares[con]) <- unname(split(palabras[suyas], texto[suyas]))
  x
}

# Texto que se leyo en una pagina de un byte que no era la suya: Windows-1252
# leido como la 850 de DOS (en lugar de la a con acento de "Michoacan", una
# eszett), al reves, o cualquiera de las dos leida como Mac Roman. Cada
# conversion se deshace segun la evidencia que da la tabla:
#
#   - `toda`: explica casi todas las palabras mal escritas y casi ninguna bien
#     escrita la contradice. La tabla completa paso por ella: se deshace en
#     todas las palabras que no empeoren, tambien en las que el dano dejo con
#     letras del espanol ("MÚxico").
#   - Dos palabras o mas con signos imposibles que ella explica: una parte de la
#     tabla paso por ella. Se deshace en las palabras mal escritas que quedan bien
#     y, si tienen una letra de ninguna lengua de Mexico, en las que quedan con una
#     combinacion rara (en 2007, "Santa Rosaliíta").
#   - Una sola: se corrige esa palabra.
#   - Ninguna: se corrige la palabra mal escrita que, corregida, ya esta bien
#     escrita en otro lugar de la tabla, y la que tiene entre dos letras una de
#     ninguna lengua de Mexico (una sola "Michoacßn").
#   - Dos veces la misma: se corrige la palabra con un signo imposible que asi, y
#     solo asi, queda bien escrita.
#
# Una parte de la tabla puede haber pasado por una conversion y otra parte, por
# otra (las localidades rurales de 2007 de sig_mg()).
texto_deshacer_pagina <- function(x) {
  palabras <- texto_palabras(x)
  bien_escritas <- texto_espanol(palabras)
  malas <- palabras[!bien_escritas]
  if (length(malas) == 0) {
    return(x)
  }
  buenas <- palabras[bien_escritas]
  letras <- strsplit(texto_letras, "")[[1]]
  imposible <- paste0("[A-Za-z][", texto_imposibles, "]|[", texto_imposibles, "][A-Za-z]|[A-Za-z]\u00a1[A-Za-z]|", texto_duro_letra)
  fuertes <- grepl(imposible, malas, perl = TRUE)
  ajenas <- grepl(paste0("[^\\x01-\\x7f", texto_letras, texto_signos, "]"), malas, perl = TRUE)
  extranjeras <- grepl(paste0("[", texto_extranjeras, "]"), malas, perl = TRUE)
  propuestas <- lapply(list(c("CP850", "CP1252"), c("CP1252", "CP850"), c("MAC", "CP1252"), c("MAC", "CP850")), function(camino) {
    propuesta <- texto_proponer(malas, camino)
    bien <- propuesta$estado == 0
    # Letras del espanol que ese dano deja en lugar de otras: no lo contradicen
    deja <- intersect(letras, texto_recodificar(letras, camino[2], camino[1]))
    quedan <- gsub(paste0("[", paste(c("\001", deja), collapse = ""), "]"), "", buenas, perl = TRUE)
    contrarias <- sum(grepl(paste0("[", texto_letras, "]"), quedan, perl = TRUE))
    c(propuesta, list(
      camino = camino, pruebas = sum(fuertes & propuesta$estado <= 1),
      toda = sum(bien) >= 2 && mean(bien) >= 0.9 && any(ajenas & bien) && contrarias <= 0.1 * (contrarias + sum(bien))
    ))
  })
  cambio <- rep(NA_character_, length(malas))
  orden <- order(-vapply(propuestas, function(propuesta) propuesta$pruebas + 1e6 * propuesta$toda, numeric(1)))
  probadas <- logical(length(orden))
  for (i in seq_along(orden)) {
    propuesta <- propuestas[[orden[i]]]
    # Dos conversiones pueden explicar los mismos signos: a cada una solo le
    # cuentan los que no explico la anterior
    prueba <- fuertes & propuesta$estado <= 1 & is.na(cambio)
    usar <- prueba
    if (i == 1 && propuesta$toda) {
      usar <- usar | propuesta$estado < 2
      probadas[i] <- TRUE
    } else if (sum(prueba) >= 2) {
      usar <- usar | propuesta$estado == 0 | (extranjeras & propuesta$estado < 2)
      probadas[i] <- TRUE
    }
    usar <- usar & is.na(cambio)
    cambio[usar] <- propuesta$nuevas[usar]
  }
  conocidas <- texto_minusculas(buenas)
  ajena_dentro <- grepl(paste0("[A-Za-z][", texto_extranjeras, "][A-Za-z]"), malas, perl = TRUE)
  for (propuesta in propuestas[orden]) {
    conocida <- propuesta$estado == 0 & texto_minusculas(propuesta$nuevas) %in% conocidas
    usar <- is.na(cambio) & (conocida | (ajena_dentro & propuesta$estado <= 1))
    cambio[usar] <- propuesta$nuevas[usar]
  }
  # Un signo que solo se explica si la palabra paso dos veces por la conversion
  # ("Ampliaci½n"): cambia si la palabra queda bien escrita
  dobles <- which(is.na(cambio) & grepl(paste0("[A-Za-z][", texto_imposibles, "][A-Za-z]"), malas, perl = TRUE))
  for (camino in list(c("CP1252", "CP850"), c("CP850", "CP1252"))) {
    propuesta <- texto_proponer(texto_recodificar(malas[dobles], camino[1], camino[2]), camino)
    usar <- propuesta$estado == 0
    cambio[dobles[usar]] <- propuesta$nuevas[usar]
    dobles <- dobles[!usar]
  }
  antes <- malas[!is.na(cambio)]
  despues <- cambio[!is.na(cambio)]
  # Palabras que el dano dejo con letras o signos del espanol. Si toda la tabla
  # paso por la conversion, cambian las que no empeoren; si fue solo una parte,
  # las que tienen un signo entre dos letras ("Jes·s", "S nchez")
  for (i in which(probadas)) {
    propuesta <- propuestas[[orden[i]]]
    dudosas <- if (i == 1 && propuesta$toda) buenas else texto_partidas(buenas, x, propuesta$camino)
    corregidas <- texto_proponer(dudosas, propuesta$camino)
    bien <- corregidas$estado == 0
    antes <- c(antes, dudosas[bien])
    despues <- c(despues, corregidas$nuevas[bien])
  }
  if (length(antes) > 0) {
    x <- texto_cambiar_palabras(x, antes, despues)
  }
  caminos <- lapply(propuestas[orden[probadas]], function(propuesta) propuesta$camino)
  if (list(c("CP850", "CP1252")) %in% caminos) texto_poner_iniciales(x) else x
}

# Las mayusculas con acento con que empieza una palabra, en un texto de Windows que
# se leyo en la pagina de DOS. Ahi quedan como lineas de cuadro, que algunos
# programas guardan como un guion (la A y la I) o como un signo de mas (la E y la
# U).
texto_poner_iniciales <- function(x) {
  x <- texto_completar_iniciales(x, "-", c("\u00c1", "\u00cd"))
  texto_completar_iniciales(x, "[+]", c("\u00c9", "\u00da"))
}

# Completa las palabras que perdieron su primera letra. `resto` es lo que quedo en su
# lugar, como expresion regular, y `letras`, las que pudo ser. La letra ya no esta en
# el archivo: se toma de las demas palabras de la tabla. "-ngeles" es "Ángeles" solo
# si esta en ella y, si varias letras dan palabras que estan, la mas comun. Si ninguna
# esta, o si empatan, la palabra no cambia. `otras` son palabras que se sabe, por otra
# edicion, que estaban en el archivo.
texto_completar_iniciales <- function(x, resto, letras, otras = character()) {
  palabras <- unlist(regmatches(x, gregexpr(texto_separadores, x, perl = TRUE)), use.names = FALSE)
  sueltas <- unique(palabras[grepl(paste0("^", resto, "[a-z\u00f1]{2}"), palabras, perl = TRUE)])
  if (length(sueltas) == 0) {
    return(x)
  }
  finales <- sub(paste0("^", resto), "", sueltas, perl = TRUE)
  posibles <- outer(finales, letras, function(final, letra) paste0(letra, final))
  buscadas <- texto_minusculas(as.vector(posibles))
  distintas <- unique(buscadas)
  veces <- tabulate(match(texto_minusculas(c(palabras, otras)), distintas), length(distintas))
  veces <- matrix(veces[match(buscadas, distintas)], nrow = length(sueltas))
  mejor <- max.col(veces, ties.method = "first")
  maximo <- veces[cbind(seq_along(sueltas), mejor)]
  una <- maximo > 0 & rowSums(veces == maximo) == 1
  if (any(una)) texto_cambiar_palabras(x, sueltas[una], posibles[cbind(seq_along(sueltas), mejor)][una]) else x
}

# De las palabras bien escritas, las que pueden tener otra cosa en lugar de una
# letra. `camino` es la conversion que se va a deshacer:
#
#   - Un signo entre dos letras, o una admiracion o un punto medio al final
#     ("Jes·s", "Cant·"). No va ahi en ningun caso.
#   - Un espacio duro pegado a una letra: en la pagina de DOS es la a con acento. Es
#     de verdad un espacio si lo que separa son palabras que estan en la tabla ("San
#     Luis"), salvo que tambien este la palabra completa ("Tomás"), y si separa una
#     cifra o dos letras solas ("10 m", "s n").
#   - Una e con acento o un punto medio donde la otra pagina tiene una u con acento
#     ("éltimo", "PéBLICO", "·nico"). Pueden estar bien: solo cambian si la palabra
#     corregida esta mas veces en la tabla.
texto_partidas <- function(palabras, textos, camino) {
  signo <- grepl(paste0("[A-Za-z][", texto_signos_dentro, "][A-Za-z]|[A-Za-z][\u00a1\u00b7]$"), palabras, perl = TRUE)
  duro <- grepl("[A-Za-z]\u00a0|\u00a0[A-Za-z]", palabras, perl = TRUE) & !grepl("[0-9]\u00a0|\u00a0[0-9]", palabras, perl = TRUE)
  normal <- grepl("^[\u00e9\u00b7][a-z]|[A-Z\u00d1]\u00e9[A-Z\u00d1]", palabras, perl = TRUE)
  dudosas <- which(duro | normal)
  if (length(dudosas) > 0) {
    # Sin las palabras que tienen ese espacio pegado, para que un trozo no se
    # tome a si mismo por palabra
    sueltas <- unlist(strsplit(texto_minusculas(textos), "[ \t\r\n,;:()/\".-]+", perl = TRUE), use.names = FALSE)
    sueltas <- sueltas[!grepl("\u00a0", sueltas, fixed = TRUE)]
    originales <- texto_minusculas(palabras[dudosas])
    corregidas <- texto_minusculas(texto_recodificar(palabras[dudosas], camino[1], camino[2]))
    buscadas <- unique(c(originales, corregidas))
    cuenta <- tabulate(match(sueltas, buscadas), length(buscadas))
    veces <- function(palabra) ifelse(is.na(palabra), 0, cuenta[match(palabra, buscadas)])
    trozos <- strsplit(originales, "[\u00a0.-]+", perl = TRUE)
    # Una consonante sola no es una palabra ("C" y "ceres", de "Caceres")
    separa <- vapply(trozos, function(trozo) {
      trozo <- trozo[nzchar(trozo)]
      sola <- grepl("^[^aeiouy]$", trozo)
      all(sola) || all(trozo %in% sueltas & !sola)
    }, logical(1))
    duro[dudosas] <- duro[dudosas] & (veces(corregidas) > 0 | !separa)
    normal[dudosas] <- normal[dudosas] & veces(corregidas) > veces(originales)
  }
  palabras[signo | duro | normal]
}

# Como quedarian las palabras si se deshace una conversion, y como quedan escritas
texto_proponer <- function(palabras, camino) {
  nuevas <- texto_recodificar(palabras, camino[1], camino[2])
  estado <- rep(9, length(palabras))
  utiles <- which(!is.na(nuevas))
  estado[utiles] <- texto_estado(nuevas[utiles])
  list(nuevas = nuevas, estado = estado)
}

# Como queda escrita una palabra: 0, como en espanol; 1, con una letra acentuada
# en minuscula entre mayusculas; 1.5, con una combinacion rara (una enie antes de
# una consonante, dos vocales iguales) o con el acento al reves, que es un error de
# captura comun; 2, con algo que no es del espanol. Una mayuscula y una vocal con
# acento ("Sí", "Nicte-Há") estan bien escritas.
texto_estado <- function(palabras) {
  letra <- paste0("[A-Za-z", texto_letras, "]")
  dos <- paste0("(?<!", letra, ")([A-Z\u00d1])[\u00e1\u00e9\u00ed\u00f3\u00fa](?!", letra, ")")
  derechas <- chartr(
    "\u00c0\u00c8\u00cc\u00d2\u00d9\u00e0\u00e8\u00ec\u00f2\u00f9", "\u00c1\u00c9\u00cd\u00d3\u00da\u00e1\u00e9\u00ed\u00f3\u00fa", palabras
  )
  estados <- as.numeric(mapply(function(palabra, sin_dos) {
    estado <- acentos_danado(utf8ToInt(sin_dos))
    # La minuscula entre mayusculas ya cuenta 0.5 en acentos_dudas()
    if (estado < 2L && acentos_dudas(utf8ToInt(palabra)) >= 0.5 + 0.5 * estado) 1.5 else estado
  }, derechas, gsub(dos, "\\1a", derechas, perl = TRUE), USE.NAMES = FALSE))
  pmax(estados, 1.5 * (derechas != palabras))
}

# Paso 3 ------------------------------------------------------------------------------

# Signos que no se ven y que hacen distintos dos textos que se leen igual. No
# cambia ninguna letra:
#
#   - El espacio duro (el que ponen Word y las paginas web para no partir un
#     renglon) queda como espacio. El INEGI recorta los espacios al principio y
#     al final de sus textos, pero no este: "Olinalá", municipio de Guerrero,
#     lo trae al final en 2005.
#   - Se quitan los espacios, tabuladores y saltos de linea del principio y del
#     final. Los saltos de linea que estan dentro del texto no cambian.
#   - Se quitan los caracteres de control. Uno que quedo entre dos letras se
#     quita solo si la palabra ya tiene su letra con acento ("QUERÉT" y un
#     control antes de "ARO"): si no la tiene, puede estar en lugar de ella.
#
# Un texto que solo tenia signos invisibles queda como NA, igual que una celda
# vacia.
texto_invisibles <- function(x) {
  # Un espacio duro codificado dos veces y pasado a minusculas
  x <- gsub("\u00e2\u00a0", "\u00a0", x, fixed = TRUE)
  x <- gsub("[\u00a0\u2000-\u200a\u202f\u205f\u3000]", " ", x, perl = TRUE)
  x <- gsub("[\\x01-\\x08\\x0b\\x0c\\x0e-\\x1f\\x7f\u200b-\u200f\u202a-\u202e\u2060-\u2064\ufeff]", "", x, perl = TRUE)
  x <- gsub("^[ \t\r\n]+|[ \t\r\n]+$", "", x, perl = TRUE)
  x[!nzchar(x)] <- NA_character_
  x
}

# Restos de una conversion entre dos letras de una palabra que ya tiene su letra
# con acento. Los que en Windows son un apostrofo, una raya o unos puntos
# suspensivos no son restos: los pone texto_deshacer_control(). Despues de una A o de una
# I con acento, el resto puede haber quedado como un signo de interrogacion: "LAZARO", con
# el signo despues de la primera A, en el DENUE de 2016 y 2017. Si el texto abre una
# pregunta, ese signo la cierra.
texto_quitar_restos <- function(x) {
  letra <- paste0("[A-Za-z", texto_letras, "]")
  sin_pregunta <- !grepl("\u00bf", x, fixed = TRUE)
  x[sin_pregunta] <- gsub(paste0("(?<=[\u00c1\u00cd\u00e1\u00ed])[?](?=", letra, ")"), "", x[sin_pregunta], perl = TRUE)
  resto <- "[\u0080-\u0084\u0086-\u0090\u0093-\u0095\u0098-\u009f]"
  con <- which(grepl(paste0(letra, resto, letra), x, perl = TRUE))
  if (length(con) == 0) {
    return(x)
  }
  palabras <- texto_palabras(x[con])
  palabras <- palabras[grepl(paste0(letra, resto, letra), palabras, perl = TRUE) &
                         grepl(paste0("[", texto_letras, "]"), palabras, perl = TRUE)]
  if (length(palabras) > 0) {
    x[con] <- texto_cambiar_palabras(x[con], palabras, gsub(resto, "", palabras, perl = TRUE))
  }
  x
}

# Paso 4 ------------------------------------------------------------------------------

# Completa las palabras en mayusculas que tienen un signo de interrogacion, o una y con
# dieresis, en lugar de una letra con acento, de una enie o de una u con dieresis ("R?O",
# "SECCI¿N", "UNIÿN"). Que letra era ya no esta en el archivo: se toma de la misma palabra,
# completa en otro renglon de la tabla. Si no esta, o si hay dos posibles ("COL?N"), la
# palabra no cambia. A las de dos letras y un signo se les pide estar completas 20 veces:
# "S?N" puede ser cualquier cosa.
#
# Lo mismo con una A con acento grave, si la que falta es la O ("MISIÀN", "CRISTÀBAL", en
# el DENUE de 2012 a 2015): es la O con acento de la pagina de DOS, que se leyo en la de
# Windows y paso a mayusculas. Donde falta la A es un error de captura ("JUÀREZ"), y no
# cambia.
texto_completar_signos <- function(datos) {
  columnas <- names(datos)[vapply(datos, is.character, logical(1))]
  distintos <- unique(unlist(lapply(columnas, function(columna) unique(datos[[columna]])), use.names = FALSE))
  letra <- paste0("[A-Z", substr(texto_letras, 8, 14), "]")
  signo <- "[?\u00bf\u00ff\u00c0]"
  # Una palabra completa con un solo signo: una direccion de internet tiene otros
  limite <- "[A-Za-z0-9?\u00bf\u00ff\u00c0_=&/]"
  patron <- paste0("(?<!", limite, "|[.])", letra, "+", signo, letra, "+(?!", limite, "|[.][A-Za-z0-9])")
  con <- distintos[grepl(patron, distintos, perl = TRUE)]
  if (length(con) == 0) {
    return(datos)
  }
  rotas <- unique(unlist(regmatches(con, gregexpr(patron, con, perl = TRUE))))
  lugar <- regexpr(signo, rotas)
  acentuadas <- strsplit(substr(texto_letras, 8, 14), "")[[1]]
  posibles <- vapply(acentuadas, function(una) paste0(substr(rotas, 1, lugar - 1), una, substring(rotas, lugar + 1)), character(length(rotas)))
  posibles <- matrix(posibles, nrow = length(rotas))
  # Cuantas veces esta cada una en la tabla. Se buscan en grupos: una expresion regular
  # tiene un tamano maximo
  con_acento <- distintos[grepl("[^ -~]", distintos)]
  buscadas <- unique(as.vector(posibles))
  halladas <- lapply(split(buscadas, ceiling(seq_along(buscadas) / 500)), function(grupo) {
    esta <- paste0("(?<!", letra, ")(?:", paste(grupo, collapse = "|"), ")(?!", letra, ")")
    unlist(regmatches(con_acento, gregexpr(esta, con_acento, perl = TRUE)))
  })
  cuenta <- tabulate(match(unlist(halladas), buscadas), length(buscadas))
  veces <- matrix(cuenta[match(posibles, buscadas)], nrow = length(rotas))
  mejor <- max.col(veces, ties.method = "first")
  maximo <- veces[cbind(seq_along(rotas), mejor)]
  una <- maximo >= ifelse(nchar(rotas) == 3, 20, 1) & maximo >= 20 * (rowSums(veces) - maximo) &
    (substr(rotas, lugar, lugar) != "\u00c0" | acentuadas[mejor] == "\u00d3")
  if (!any(una)) {
    return(datos)
  }
  completas <- stats::setNames(posibles[cbind(seq_along(rotas), mejor)][una], rotas[una])
  nuevos <- texto_cambiar_trozos(con, patron, function(rota) if (rota %in% names(completas)) completas[[rota]] else rota)
  for (columna in columnas) {
    cual <- match(datos[[columna]], con)
    cambian <- which(!is.na(cual))
    datos[[columna]][cambian] <- nuevos[cual[cambian]]
  }
  datos
}

# Signo que el INEGI puso en lugar de una letra, como expresion regular, o NULL
# si la base no tiene ese problema. Son las bases en las que se encontro al leer
# los archivos completos (26 de diciembre de 2026):
#
#   ITER de 1990             CA#ADA, PE%A, CA&ADA, JAG?EY, PA$UELOS
#   ITER de 1995             BOLA&OS, G¿EROS
#   ITER de 2000             JAG¿EY
#   Entorno urbano de 2020   Trevi?o y ?andu (vialidades; tampoco trae acentos)
#   Red Nacional de Caminos  Jagã?Ey (localidades de 2015 a 2019); ca=ada y
#                            Pe&uelas (puentes, en todas las ediciones)
#   Marco Geoestadistico     Ni#os, Espaã?a, Biling?e y, antes de 2021, Bilingše (la
#                            dieresis mayuscula de la pagina de DOS). Son cinco
#                            servicios puntuales de 2017 a 2021; en 2022, el INEGI
#                            ya los publica con su letra
#   Fenomenos geologicos     PUERTO PE?ASCO, en 14 referencias de los sismos (29 de
#                            diciembre de 2026)
#   Bienes inmuebles del     PE?ASCO, CA?ADA, MONTA?A: 187 colonias, en las listas de
#   gobierno federal         2020, 2021 y 2023 (30 de diciembre de 2026)
#
# En el DENUE, el signo esta en lugar de cualquier letra con acento: ver
# texto_completar_signos().
#
# No se busca en otras bases, porque el mismo patron puede estar bien escrito: en
# los programas de gobierno, "documento?id" es parte de una direccion de internet.
texto_signo_sustituto <- function(programa, base, year) {
  switch(
    paste(programa, base),
    "censo iter" = switch(as.character(year), "1990" = "[#%&$?]", "2000" = "\u00bf"),
    "conteo iter" = if (year == 1995) "[&\u00bf]",
    "censo entorno" = if (year == 2020) "[?]",
    "rnc localidad" = if (year %in% 2015:2019) "\u00e3[?]",
    "rnc puente" = "[=&]",
    "geol sismos" = "[?]",
    "cngf inmuebles" = if (year %in% c(2020, 2021, 2023)) "[?]",
    "mg servicios_punto" = if (year %in% 2017:2021) "(?:\u00e3?[?]|#|(?<=[Gg])\u0161)"
  )
}

# Pone la primera letra que perdieron unas 70 localidades de la Red Nacional de
# Caminos en 2018 y casi las mismas en 2019. En su lugar quedaron un caracter
# cualquiera y un signo de interrogacion ("Santa 8?rsula", "Los 1?banos"). Son las
# mayusculas cuyo segundo byte en UTF-8 es un signo en la pagina de Windows: la E, la
# O y la U con acento y la enie. Antes de una vocal solo puede ser la enie. Antes de
# una consonante la dice el resto de la capa (ver texto_completar_iniciales()), salvo
# en tres palabras que no estan completas en ningun otro renglon: son las que el INEGI
# escribe en 2017 y en 2020 para esas mismas localidades.
texto_poner_perdidas <- function(x) {
  resto <- "[0-9A-Za-z][?]"
  inicio <- paste0("(?<![0-9A-Za-z?", texto_letras, "])")
  vocal <- "(?=[aeiou\u00e1\u00e9\u00ed\u00f3\u00fa][a-z\u00f1])"
  x <- gsub(paste0(inicio, resto, vocal), "\u00d1", x, perl = TRUE)
  texto_completar_iniciales(
    x, resto, c("\u00c9", "\u00d3", "\u00da"), otras = c("\u00d3rnelas", "\u00c9xodo", "\u00daltimos")
  )
}

# Pone la enie con que empieza una palabra, en las vialidades del entorno urbano de
# 2020 ("?andu", "Yuku ?uu", "Ichi-?uu"). Antes de una vocal, como en
# texto_poner_perdidas(), el signo solo puede ser una enie, y va en mayuscula: son
# nombres propios. Despues de un apostrofo, que en zapoteco es parte de la palabra
# ("Binni Ra'?aa"), va como la letra que sigue. Son 243 de las 466 palabras que se
# quedaban con el signo en todo el pais, leido completo. Un signo suelto no cambia ("?",
# "Condominio ?-31").
texto_poner_enies <- function(x) {
  x <- gsub("(?<=[A-Za-z]')[?](?=[aeiou])", "\u00f1", x, perl = TRUE)
  gsub(paste0("(?<![0-9A-Za-z?", texto_letras, "])[?](?=[AEIOUaeiou])"), "\u00d1", x, perl = TRUE)
}

# Pone la letra donde el INEGI dejo un signo, en los textos de una tabla o de una
# capa. La letra ya no esta en el archivo, pero en dos lugares el espanol solo
# permite una: entre una G y una E o una I, la u con dieresis; entre dos vocales,
# la enie. En cualquier otro lugar el signo se queda ("CAMPO # 1", "TE&HE"). La
# letra va en mayuscula si la que sigue lo esta. En dos bases se ponen ademas las que
# van al principio de una palabra: las vialidades de 2020 (texto_poner_enies()) y las
# localidades de 2018 y 2019 de la Red Nacional de Caminos (texto_poner_perdidas()).
texto_poner_letras <- function(datos, programa, base, year) {
  signo <- texto_signo_sustituto(programa, base, year)
  if (is.null(signo)) {
    return(datos)
  }
  lugares <- paste0(
    c("(?<=[Gg])", "(?<=[Gg])", "(?<=[AEIOUaeiou])", "(?<=[AEIOUaeiou])"), signo,
    c("(?=[EI])", "(?=[ei])", "(?=[AEIOU])", "(?=[aeiou])")
  )
  letras <- c("\u00dc", "\u00fc", "\u00d1", "\u00f1")
  for (columna in names(datos)[vapply(datos, is.character, logical(1))]) {
    con <- which(grepl(signo, datos[[columna]], perl = TRUE))
    if (length(con) > 0) {
      textos <- datos[[columna]][con]
      distintos <- unique(textos)
      nuevos <- distintos
      for (i in seq_along(lugares)) {
        nuevos <- gsub(lugares[i], letras[i], nuevos, perl = TRUE)
      }
      if (paste(programa, base) == "censo entorno") {
        nuevos <- texto_poner_enies(nuevos)
      }
      datos[[columna]][con] <- nuevos[match(textos, distintos)]
    }
    if (paste(programa, base) == "rnc localidad" && year %in% 2018:2019) {
      distintos <- unique(datos[[columna]][!is.na(datos[[columna]])])
      datos[[columna]] <- texto_poner_perdidas(distintos)[match(datos[[columna]], distintos)]
    }
  }
  datos
}

# Revision ----------------------------------------------------------------------------

# TRUE en los textos que siguen danados despues de texto_ordenar(): les falta una
# letra que ya no esta en el archivo (en su lugar hay un signo, el caracter de
# sustitucion o uno de control) o traen un signo que no va dentro de una palabra.
# No cambia nada: sirve para revisar una edicion nueva, en las pruebas en vivo y
# en data-raw/fidelidad.R. Las direcciones de internet se pasan por alto, porque
# si llevan signos entre letras.
texto_danado <- function(x) {
  x <- gsub("(?i)[^ ]*(https?:|www[.]|[.](gob|com|org|net|edu|mx|html?|php|aspx?|jsp|pdf)\\b)[^ ]*", "", x, perl = TRUE)
  patrones <- c(
    "[A-Za-z0-9][?\u00bf][a-z]", "[A-Z][?\u00bf][A-Z]", "[AEIOUaeiou][#%&$=][AEIOUaeiou]",
    "\ufffd", "[\u00c2\u00c3\u00e3][^ A-Za-z]", "[\u0080-\u009f\u00a0\u00ad]",
    paste0("[A-Za-z][", texto_imposibles, "][A-Za-z]"),
    paste0("[A-Za-z][", texto_extranjeras, "]|[", texto_extranjeras, "][a-z]"), "[A-Za-z]\u00b7([A-Za-z]| |$)",
    # Una mayuscula que se perdio (texto_deshacer_perdidas()) y grupos de signos que
    # siempre son lo mismo (texto_deshacer_fijos())
    "[A-Z]\u00ff|\u00ff[A-Z]|\u00c7[`'?]|[+][\u00c6\u00e6]|\u00b6\u00ff|\u00e2\u00bf|\u0192\u00a8",
    # Lineas de cuadro (texto_deshacer_850()) y caracteres de uso privado
    "[\u2500-\u257f\ue000-\uf8ff]|\u00d4\u00c7"
  )
  grepl(paste(patrones, collapse = "|"), x, perl = TRUE)
}

# Entrada -----------------------------------------------------------------------------

# Deja en UTF-8 y sin danos reversibles todo el texto de una tabla o de una capa
# (columnas de texto, niveles de los factores y nombres de las columnas) o de un
# vector. `declarada` es la pagina que declara el archivo.
texto_ordenar <- function(datos, declarada = NA_character_) {
  if (is.character(datos)) {
    return(texto_ordenar_vectores(list(datos), declarada)[[1]])
  }
  columnas <- which(vapply(datos, function(x) is.character(x) || is.factor(x), logical(1)))
  textos <- lapply(unclass(datos)[columnas], function(x) if (is.factor(x)) levels(x) else x)
  nuevos <- texto_ordenar_vectores(c(list(names(datos)), textos), declarada)
  for (i in seq_along(columnas)) {
    if (!is.null(nuevos[[i + 1]])) {
      columna <- columnas[i]
      if (is.factor(datos[[columna]])) {
        levels(datos[[columna]]) <- nuevos[[i + 1]]
      } else {
        datos[[columna]] <- nuevos[[i + 1]]
      }
    }
  }
  if (!is.null(nuevos[[1]])) {
    datos <- poner_nombres(datos, ifelse(is.na(nuevos[[1]]), "", nuevos[[1]]))
  }
  datos
}

# El trabajo de texto_ordenar() sobre una lista de vectores de texto, que se
# examinan juntos: los que tienen algo fuera de ASCII, un espacio en un extremo o
# una palabra que empieza con un guion o con un signo de mas (ver
# texto_poner_iniciales()). Los que no tienen nada que cambiar se devuelven como
# NULL, salvo que haya uno solo.
texto_ordenar_vectores <- function(vectores, declarada) {
  altos <- lapply(vectores, function(x) {
    which(grepl("[^\\x20-\\x7e]|^ | $|(^|[ (])[-+][a-z]{2}", x, perl = TRUE, useBytes = TRUE) & !is.na(x))
  })
  if (sum(lengths(altos)) == 0) {
    return(if (length(vectores) == 1) vectores else vector("list", length(vectores)))
  }
  crudos <- Map(function(x, alto) {
    x <- x[alto]
    Encoding(x) <- "unknown"
    x
  }, vectores, altos)
  distintos <- unique(unlist(crudos, use.names = FALSE))
  # Algunos archivos en UTF-8 empiezan con una marca de tres bytes (BOM), que queda pegada
  # al nombre de la primera columna: al leer, R la quita solo en una sesion en UTF-8. Sin
  # quitarla aqui, ese nombre contaria como una palabra mal escrita de la tabla
  sin_marca <- sub("^\\xef\\xbb\\xbf", "", distintos, perl = TRUE, useBytes = TRUE)
  limpios <- texto_deshacer_privados(texto_deshacer_850(texto_decodificar(sin_marca, declarada)))
  limpios <- texto_deshacer_doble(limpios)
  limpios <- texto_deshacer_perdidas(texto_deshacer_fijos(limpios))
  limpios <- texto_deshacer_pagina(texto_deshacer_restos(limpios))
  limpios <- texto_invisibles(texto_deshacer_control(texto_quitar_restos(limpios)))
  if (any(grepl("[^\\x01-\\x7f]", limpios, perl = TRUE))) {
    texto_avisar_sesion()
  }
  Map(function(x, alto, crudo) {
    if (length(alto) == 0 && length(vectores) > 1) {
      return(NULL)
    }
    x[alto] <- limpios[match(crudo, distintos)]
    x
  }, vectores, altos, crudos)
}

# Pagina que declara el .cpg de una capa, escrita como la escriba el INEGI
# ("UTF-8", "ISO 88591", "88591", "1252"...). NA si no se reconoce.
texto_pagina_cpg <- function(archivo) {
  bytes <- readBin(archivo, what = "raw", n = 40)
  nombre <- rawToChar(bytes[bytes >= as.raw(0x20) & bytes < as.raw(0x7f)])
  nombre <- gsub("[^A-Z0-9]", "", toupper(nombre))
  if (grepl("UTF8|65001", nombre)) {
    "UTF-8"
  } else if (grepl("1252|8859", nombre)) {
    "CP1252"
  } else if (grepl("850|437", nombre)) {
    "CP850"
  } else {
    NA_character_
  }
}

# TRUE si la sesion puede escribir las letras del espanol. Se convierte una letra a la
# codificacion de la sesion y de regreso, porque no todas las versiones de iconv()
# fallan cuando no pueden: la de algunos macOS pone otro signo en su lugar.
texto_sesion_escribe <- function() {
  letra <- iconv("\u00f1", from = "UTF-8", to = "")
  !is.na(letra) && identical(iconv(letra, from = "", to = "UTF-8"), "\u00f1")
}

# Aviso, una vez por sesion, cuando R no puede escribir las letras del espanol
# (la configuracion regional "C", comun en servidores y en tareas programadas).
# Los datos no cambian, pero al mostrarlos o guardarlos con write.csv() cada
# letra sale como "<U+00F1>". El mensaje no lleva acentos, para que se lea ahi.
texto_avisar_sesion <- function() {
  if (texto_sesion_escribe() || isTRUE(memoria_obtener("aviso_acentos"))) {
    return(invisible())
  }
  memoria_guardar("aviso_acentos", TRUE)
  region <- switch(Sys.info()[["sysname"]], Darwin = "en_US.UTF-8", Windows = ".UTF-8", "C.UTF-8")
  message(
    "R no puede mostrar ni guardar acentos en este equipo: escribe <U+00F1> en lugar de la letra. ",
    "Los datos no cambian. Para corregirlo, ejecuta Sys.setlocale(\"LC_CTYPE\", \"", region, "\")."
  )
}
