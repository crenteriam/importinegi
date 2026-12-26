# Reparacion de letras con acento danadas --------------------------------------------
#
# Los DBF de agua potable y de residuos solidos del censo municipal de 2011
# guardan el texto en UTF-8, pero parte de sus letras con acento, enies y
# signos ya vienen danados: el texto paso por conversiones equivocadas antes de
# publicarse (un signo de micro en lugar de la A con acento, una raya larga en
# lugar de la enie, el signo de infinito en lugar del de grado). Cada dano es
# reversible si se sabe que conversion lo produjo: un texto escrito en
# un codigo de pagina (Windows-1252 o el 850 de DOS) se leyo como si estuviera
# en otro (Mac Roman, Windows-1252 o el 850), o un texto en UTF-8 se leyo como
# Windows-1252 y se volvio a guardar. En los archivos hay de todo, incluso
# dentro de una misma columna, asi que se decide palabra por palabra.
#
# reparar_acentos() recibe una columna de texto. En cada palabra con algun
# caracter que no es del espanol (o con una letra o un signo donde no puede ir)
# prueba las conversiones de acentos_caminos() y se queda con un resultado solo
# si queda escrito por completo con letras y signos del espanol; entre varios,
# elige el que tiene menos rarezas (acentos_dudas()) y menos pasos. Si ninguna
# conversion deja la palabra bien escrita, no la toca. Una palabra en
# mayusculas con una vocal acentuada en minuscula ("TeNEL", con la e
# acentuada) solo se repara con una conversion que ya haya reparado otra
# palabra de la misma columna, porque tambien puede estar bien escrita
# ("COMITe").
#
# La comprobacion con los archivos del INEGI esta en data-raw/fidelidad.R
# (familia gobierno_correcciones): de 3,214 celdas danadas quedan 57.

# Puntos de codigo de los bytes 80 a FF en cada codigo de pagina; 0 donde el
# byte no esta definido.
acentos_paginas <- function() {
  list(
    mac = c(
      196, 197, 199, 201, 209, 214, 220, 225, 224, 226, 228, 227, 229, 231, 233, 232, 234, 235, 237,
      236, 238, 239, 241, 243, 242, 244, 246, 245, 250, 249, 251, 252, 8224, 176, 162, 163, 167, 8226,
      182, 223, 174, 169, 8482, 180, 168, 8800, 198, 216, 8734, 177, 8804, 8805, 165, 181, 8706, 8721,
      8719, 960, 8747, 170, 186, 937, 230, 248, 191, 161, 172, 8730, 402, 8776, 8710, 171, 187, 8230,
      160, 192, 195, 213, 338, 339, 8211, 8212, 8220, 8221, 8216, 8217, 247, 9674, 255, 376, 8260,
      8364, 8249, 8250, 64257, 64258, 8225, 183, 8218, 8222, 8240, 194, 202, 193, 203, 200, 205, 206,
      207, 204, 211, 212, 63743, 210, 218, 219, 217, 305, 710, 732, 175, 728, 729, 730, 184, 733, 731,
      711
    ),
    win = c(
      8364, 0, 8218, 402, 8222, 8230, 8224, 8225, 710, 8240, 352, 8249, 338, 0, 381, 0, 0, 8216, 8217,
      8220, 8221, 8226, 8211, 8212, 732, 8482, 353, 8250, 339, 0, 382, 376, 160, 161, 162, 163, 164,
      165, 166, 167, 168, 169, 170, 171, 172, 173, 174, 175, 176, 177, 178, 179, 180, 181, 182, 183,
      184, 185, 186, 187, 188, 189, 190, 191, 192, 193, 194, 195, 196, 197, 198, 199, 200, 201, 202,
      203, 204, 205, 206, 207, 208, 209, 210, 211, 212, 213, 214, 215, 216, 217, 218, 219, 220, 221,
      222, 223, 224, 225, 226, 227, 228, 229, 230, 231, 232, 233, 234, 235, 236, 237, 238, 239, 240,
      241, 242, 243, 244, 245, 246, 247, 248, 249, 250, 251, 252, 253, 254, 255
    ),
    dos = c(
      199, 252, 233, 226, 228, 224, 229, 231, 234, 235, 232, 239, 238, 236, 196, 197, 201, 230, 198,
      244, 246, 242, 251, 249, 255, 214, 220, 248, 163, 216, 215, 402, 225, 237, 243, 250, 241, 209,
      170, 186, 191, 174, 172, 189, 188, 161, 171, 187, 9617, 9618, 9619, 9474, 9508, 193, 194, 192,
      169, 9571, 9553, 9559, 9565, 162, 165, 9488, 9492, 9524, 9516, 9500, 9472, 9532, 227, 195, 9562,
      9556, 9577, 9574, 9568, 9552, 9580, 164, 240, 208, 202, 203, 200, 305, 205, 206, 207, 9496,
      9484, 9608, 9604, 166, 204, 9600, 211, 223, 212, 210, 245, 213, 181, 254, 222, 218, 219, 217,
      253, 221, 175, 180, 173, 177, 8215, 190, 182, 167, 247, 184, 176, 168, 183, 185, 179, 178, 9632,
      160
    )
  )
}

# Conversiones de un caracter a otro: `desde` es el caracter que se ve y
# `hacia`, el que se escribio. "mw": se escribio en Windows-1252 y se leyo como
# Mac Roman; "md": del 850 leido como Mac Roman; "wd": del 850 leido como
# Windows-1252 o Latin-1; "dw": de Windows-1252 leido como 850. `bytes` da el
# byte de cada caracter en Windows-1252 (o en Latin-1, para los bytes que
# Windows-1252 no define), que se usa para deshacer la doble codificacion.
acentos_tablas <- local({
  tablas <- NULL
  function() {
    if (is.null(tablas)) {
      paginas <- acentos_paginas()
      bytes <- 128:255
      # Windows-1252 con los caracteres de control de Latin-1 (80 a 9F)
      win_desde <- c(paginas$win, 128:159)
      win_bytes <- c(bytes, 128:159)
      validos <- win_desde > 0
      par <- function(desde, hacia) {
        utiles <- desde > 0 & hacia > 0
        list(desde = desde[utiles], hacia = hacia[utiles])
      }
      tablas <<- list(
        mw = par(paginas$mac, paginas$win),
        md = par(paginas$mac, paginas$dos),
        wd = par(win_desde, c(paginas$dos, paginas$dos[1:32])),
        dw = par(paginas$dos, paginas$win),
        bytes = list(desde = win_desde[validos], hacia = win_bytes[validos])
      )
    }
    tablas
  }
})

# Caminos que se prueban, en orden de preferencia: deshacer la doble
# codificacion ("wu"; "Wu" lee como I acentuada el byte que tambien puede ser
# A acentuada), una conversion entre codigos de pagina, o las dos cosas.
acentos_caminos <- function() {
  prefijos <- list(character(), "wu", "Wu", c("wu", "wu"))
  colas <- list(character(), "mw", "md", "wd", "dw", c("dw", "dw"), c("dw", "dw", "dw"))
  caminos <- list()
  for (prefijo in prefijos) {
    for (cola in colas) {
      if (length(prefijo) + length(cola) > 0) {
        caminos[[length(caminos) + 1]] <- c(prefijo, cola)
      }
    }
  }
  caminos
}

# Aplica un paso a los puntos de codigo de una palabra. NULL si no se puede.
acentos_paso <- function(puntos, paso) {
  tablas <- acentos_tablas()
  altos <- which(puntos > 127)
  if (paso %in% c("wu", "Wu")) {
    if (identical(paso, "Wu")) {
      puntos[puntos == 129L] <- 141L
    }
    lugar <- match(puntos[altos], tablas$bytes$desde)
    if (anyNA(lugar)) {
      return(NULL)
    }
    puntos[altos] <- tablas$bytes$hacia[lugar]
    texto <- rawToChar(as.raw(puntos))
    if (!validUTF8(texto)) {
      return(NULL)
    }
    Encoding(texto) <- "UTF-8"
    return(utf8ToInt(texto))
  }
  tabla <- tablas[[paso]]
  lugar <- match(puntos[altos], tabla$desde)
  if (anyNA(lugar)) {
    return(NULL)
  }
  puntos[altos] <- tabla$hacia[lugar]
  puntos
}

# Clases de caracteres, por punto de codigo (ASCII y Latin-1).
acentos_clases <- function(puntos) {
  mayuscula <- (puntos >= 65L & puntos <= 90L) | (puntos >= 192L & puntos <= 222L & puntos != 215L)
  minuscula <- (puntos >= 97L & puntos <= 122L) | (puntos >= 223L & puntos <= 255L & puntos != 247L)
  list(
    mayuscula = mayuscula,
    minuscula = minuscula,
    letra = mayuscula | minuscula,
    digito = puntos >= 48L & puntos <= 57L,
    # Vocales, con y sin acento, y la u con dieresis
    vocal = puntos %in% c(65L, 69L, 73L, 79L, 85L, 97L, 101L, 105L, 111L, 117L,
                          193L, 201L, 205L, 211L, 218L, 225L, 233L, 237L, 243L, 250L, 220L, 252L),
    # Letras del espanol fuera de ASCII: vocales con acento, u con dieresis y enie
    espanol = puntos %in% c(193L, 201L, 205L, 211L, 218L, 220L, 209L, 225L, 233L, 237L, 243L, 250L, 252L, 241L)
  )
}

# Vocal sin acento y en mayuscula de cada caracter (el mismo caracter si no es
# una vocal ni una letra de ASCII).
acentos_base <- function(puntos) {
  con_acento <- c(193L, 201L, 205L, 211L, 218L, 220L, 225L, 233L, 237L, 243L, 250L, 252L)
  sin_acento <- c(65L, 69L, 73L, 79L, 85L, 85L, 65L, 69L, 73L, 79L, 85L, 85L)
  lugar <- match(puntos, con_acento)
  base <- ifelse(is.na(lugar), puntos, sin_acento[lugar])
  minusculas <- base >= 97L & base <= 122L
  base[minusculas] <- base[minusculas] - 32L
  base
}

# Estado de una palabra: 0, bien escrita; 2, con un caracter que no es del
# espanol o con una letra o un signo donde no puede ir; 1, solo con una vocal
# acentuada en minuscula entre mayusculas.
acentos_danado <- function(puntos) {
  altos <- which(puntos < 32L | puntos > 126L)
  if (length(altos) == 0) {
    return(0L)
  }
  n <- length(puntos)
  clases <- acentos_clases(c(32L, puntos, 32L))
  rodeado <- c(32L, puntos, 32L)
  debil <- FALSE
  for (i in altos) {
    punto <- puntos[i]
    antes <- i
    despues <- i + 2L
    if (clases$espanol[i + 1L]) {
      if (clases$digito[antes]) {
        return(2L)
      }
      vecinos <- c(antes, despues)[clases$letra[c(antes, despues)]]
      if (clases$minuscula[i + 1L] && length(vecinos) > 0 && all(clases$mayuscula[vecinos])) {
        debil <- TRUE
      }
    } else if (punto %in% c(191L, 161L)) {
      # Signos de apertura de interrogacion y de admiracion
      if (clases$letra[antes] || clases$minuscula[despues]) {
        return(2L)
      }
    } else if (punto %in% c(180L, 168L)) {
      # Acento suelto y dieresis: van despues de un numero (minutos y segundos)
      if (clases$letra[antes] ||
          (clases$letra[despues] && !clases$digito[antes] && !rodeado[antes] %in% c(180L, 39L, 34L))) {
        return(2L)
      }
    } else if (punto %in% c(176L, 186L, 170L)) {
      # Grado y ordinales
      if (clases$letra[antes] && clases$letra[despues]) {
        return(2L)
      }
    } else {
      return(2L)
    }
  }
  if (debil) 1L else 0L
}

# Rarezas de una palabra ya reparada; sirve para elegir entre candidatas. Una
# enie que no va antes de una vocal o que sigue a una consonante, y una u con
# dieresis que no sigue a una g, cuentan 1; una vocal con acento junto a la
# misma vocal o entre dos vocales (salvo la i), o con las mayusculas cambiadas,
# cuenta 0.5.
acentos_dudas <- function(puntos) {
  clases <- acentos_clases(c(32L, puntos, 32L))
  rodeado <- c(32L, puntos, 32L)
  base <- acentos_base(rodeado)
  dudas <- 0
  for (i in which(clases$espanol[-c(1L, length(rodeado))])) {
    centro <- i + 1L
    antes <- i
    despues <- i + 2L
    punto <- rodeado[centro]
    if (punto %in% c(209L, 241L)) {
      if (!clases$vocal[despues]) {
        dudas <- dudas + 1
      } else if (clases$letra[antes] && !clases$vocal[antes]) {
        dudas <- dudas + 1
      }
    } else if (punto %in% c(220L, 252L)) {
      if (!rodeado[antes] %in% c(71L, 103L)) {
        dudas <- dudas + 1
      }
    } else if (base[antes] == base[centro] || base[despues] == base[centro]) {
      dudas <- dudas + 0.5
    } else if (clases$vocal[antes] && clases$vocal[despues] && !punto %in% c(205L, 237L)) {
      dudas <- dudas + 0.5
    }
    if (clases$mayuscula[centro] && clases$minuscula[antes]) {
      dudas <- dudas + 0.5
    }
    if (clases$minuscula[centro] && clases$mayuscula[despues]) {
      dudas <- dudas + 0.5
    }
  }
  dudas
}

# Repara una palabra. Devuelve la palabra (reparada o igual) y el camino que
# se uso ("" si no cambio). `permitidos` limita los caminos que se prueban.
acentos_reparar_palabra <- function(palabra, permitidos = NULL) {
  igual <- list(palabra = palabra, camino = "")
  puntos <- utf8ToInt(palabra)
  if (anyNA(puntos) || acentos_danado(puntos) == 0L) {
    return(igual)
  }
  mejor <- NULL
  vistos <- list()
  caminos <- acentos_caminos()
  for (orden in seq_along(caminos)) {
    camino <- caminos[[orden]]
    nombre <- paste(camino, collapse = " ")
    if (!is.null(permitidos) && !nombre %in% permitidos) {
      next
    }
    resultado <- puntos
    for (paso in camino) {
      resultado <- acentos_paso(resultado, paso)
      if (is.null(resultado)) {
        break
      }
    }
    if (is.null(resultado) || identical(resultado, puntos)) {
      next
    }
    repetido <- any(vapply(vistos, identical, logical(1), resultado))
    if (repetido || acentos_danado(resultado) != 0L) {
      next
    }
    vistos[[length(vistos) + 1]] <- resultado
    # Varias conversiones seguidas del mismo tipo solo se aceptan para la enie
    if (length(camino) >= 2 && all(utils::tail(camino, 2) == "dw")) {
      nuevos <- setdiff(resultado[resultado > 126L], puntos)
      if (!all(nuevos == 209L)) {
        next
      }
    }
    dudas <- acentos_dudas(resultado) + 0.3 * (length(camino) - 1)
    if (is.null(mejor) || dudas < mejor$dudas || (dudas == mejor$dudas && length(camino) < mejor$pasos)) {
      mejor <- list(dudas = dudas, pasos = length(camino), puntos = resultado, camino = nombre)
    }
  }
  if (is.null(mejor) || mejor$dudas >= 1) {
    return(igual)
  }
  list(palabra = intToUtf8(mejor$puntos), camino = mejor$camino)
}

# Repara las letras con acento danadas de una columna de texto (ver el
# comentario inicial). Los valores que ya estan bien escritos no cambian.
reparar_acentos <- function(valores) {
  if (!is.character(valores)) {
    return(valores)
  }
  candidatos <- which(!is.na(valores) & grepl("[^ -~]", valores, perl = TRUE))
  if (length(candidatos) == 0) {
    return(valores)
  }
  textos <- enc2utf8(valores[candidatos])
  lugares <- gregexpr("[^ ]+", textos)
  palabras <- regmatches(textos, lugares)
  unicas <- unique(unlist(palabras, use.names = FALSE))
  unicas <- unicas[grepl("[^ -~]", unicas, perl = TRUE)]
  estado <- vapply(unicas, function(palabra) {
    puntos <- utf8ToInt(palabra)
    if (anyNA(puntos)) 0L else acentos_danado(puntos)
  }, integer(1), USE.NAMES = FALSE)
  cambios <- character()
  caminos <- character()
  # Primero, las palabras con dano claro
  for (palabra in unicas[estado == 2L]) {
    reparada <- acentos_reparar_palabra(palabra)
    if (nzchar(reparada$camino)) {
      cambios[[palabra]] <- reparada$palabra
      caminos <- union(caminos, reparada$camino)
    }
  }
  # Despues, las de indicio debil, solo con las conversiones ya vistas
  for (palabra in unicas[estado == 1L]) {
    reparada <- acentos_reparar_palabra(palabra, permitidos = caminos)
    if (nzchar(reparada$camino)) {
      cambios[[palabra]] <- reparada$palabra
    }
  }
  if (length(cambios) == 0) {
    return(valores)
  }
  regmatches(textos, lugares) <- lapply(palabras, function(grupo) {
    lugar <- match(grupo, names(cambios))
    grupo[!is.na(lugar)] <- cambios[lugar[!is.na(lugar)]]
    grupo
  })
  valores[candidatos] <- textos
  valores
}

# Repara una tabla completa cuyo texto, escrito en Windows-1252, se leyo como si
# estuviera en la pagina de codigos 850 de DOS y despues se guardo en UTF-8. Asi
# publica el INEGI, en el censo de derechos humanos estatal, el catalogo de
# entidades de 20 de los 21 temas de 2018 y de los 20 de 2019, y seis tablas de
# 2019 ("Michoac\u00dfn", "COORDINACI\u00cbN"; leidos el 25 de diciembre de 2026).
#
# reparar_acentos() no sirve aqui, porque decide palabra por palabra: en este dano
# la e con acento queda como U con acento ("M\u00daxico"), que es una letra del espanol.
# Como el dano es de toda la tabla, basta con encontrar en ella una letra o un signo
# que no exista en espanol y que este dano deja en lugar de una letra con acento o de
# una enie; entonces se deshace la conversion en todos sus textos. Un texto que ya
# trae una letra con acento o una enie bien escritas no cambia: el dano no las
# produce, salvo la U con acento.
reparar_pagina850 <- function(datos) {
  textos <- names(datos)[vapply(datos, is.character, logical(1))]
  # Lo que queda de las letras a, i, o y enie, y O, enie, I, A, E y U mayusculas
  ajenos <- "[\u00df\u00dd\u00be\u00b1\u00cb\u00d0\u2550\u2534\u2554\u250c]"
  danada <- any(vapply(datos[textos], function(valores) any(grepl(ajenos, valores)), logical(1)))
  if (!danada) {
    return(datos)
  }
  buenos <- "[\u00e1\u00e9\u00ed\u00f3\u00fa\u00f1\u00c1\u00c9\u00cd\u00d3\u00d1]"
  datos[textos] <- lapply(datos[textos], function(valores) {
    unicos <- unique(valores)
    unicos <- enc2utf8(unicos[!is.na(unicos) & grepl("[^ -~]", unicos, perl = TRUE) & !grepl(buenos, unicos)])
    reparados <- vapply(unicos, function(texto) {
      puntos <- acentos_paso(utf8ToInt(texto), "dw")
      if (is.null(puntos)) texto else intToUtf8(puntos)
    }, character(1), USE.NAMES = FALSE)
    lugar <- match(valores, unicos)
    valores[!is.na(lugar)] <- reparados[lugar[!is.na(lugar)]]
    valores
  })
  datos
}
