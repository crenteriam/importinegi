# Texto de los archivos del INEGI (R/utils-texto.R). Los ejemplos son textos de
# sus archivos, con el dano que traen.

# Textos en bytes, sin marca de codificacion, como los entregan los lectores
crudo <- function(x) {
  x <- enc2utf8(x)
  Encoding(x) <- "unknown"
  x
}

# Los mismos textos escritos en una pagina de un byte
en_pagina <- function(x, pagina) {
  vapply(enc2utf8(x), function(texto) {
    rawToChar(as.raw(match(utf8ToInt(texto), texto_pagina(pagina)) - 1L))
  }, character(1), USE.NAMES = FALSE)
}

# Texto que se leyo con la pagina equivocada y se volvio a guardar en UTF-8
leido_como <- function(bytes, pagina) {
  crudo(texto_de_pagina(bytes, pagina))
}

nombres <- c(
  "Michoac\u00e1n de Ocampo", "Quer\u00e9taro", "San Luis Potos\u00ed", "Nuevo Le\u00f3n", "Canc\u00fan", "La Monta\u00f1a",
  "G\u00fc\u00e9mez", "CA\u00d1ADA DEL JAG\u00dcEY", "ACATL\u00c1N", "PE\u00d1\u00d3N", "\u00darsulo Galv\u00e1n", "RINC\u00d3N", "Colima"
)

# Codificacion ------------------------------------------------------------------------

test_that("un texto sale igual de cualquier codificacion, sin importar lo que declare el archivo", {
  for (declarada in c(NA, "UTF-8", "CP1252", "CP850")) {
    expect_identical(texto_ordenar(crudo(nombres), declarada), nombres, info = declarada)
    for (pagina in c("CP1252", "CP850", "MAC")) {
      expect_identical(texto_ordenar(en_pagina(nombres, pagina), declarada), nombres, info = paste(pagina, declarada))
    }
  }
  expect_identical(Encoding(texto_ordenar(crudo(nombres)))[c(1, 13)], c("UTF-8", "unknown"))
})

test_that("se leen archivos que mezclan dos codificaciones", {
  # Un catalogo de cngmd() y el directorio de 2013 traen UTF-8 y Windows juntos
  mezcla <- c(crudo(nombres[1:7]), en_pagina(nombres[8:13], "CP1252"))
  expect_identical(texto_ordenar(mezcla), nombres)
  # Un campo de ancho fijo que corta a la mitad la ultima letra
  bytes <- charToRaw(enc2utf8("ASUNCI\u00d3N Y TEPEHU\u00c1"))
  expect_identical(texto_ordenar(c(crudo(nombres), rawToChar(utils::head(bytes, -1))))[14], "ASUNCI\u00d3N Y TEPEHU")
})

test_that("se corrigen las columnas, los factores y los nombres de una tabla", {
  tabla <- data.frame(
    a = en_pagina(nombres, "CP850"), n = seq_along(nombres), f = factor(en_pagina(nombres, "CP850")),
    stringsAsFactors = FALSE
  )
  names(tabla)[1] <- en_pagina("TAMA\u00d1O", "CP850")
  leida <- texto_ordenar(tabla)
  expect_identical(names(leida), c("TAMA\u00d1O", "n", "f"))
  expect_identical(leida[[1]], nombres)
  expect_identical(as.character(leida$f), nombres)
  expect_identical(leida$n, tabla$n)
  # Lo que no tiene acentos se devuelve como estaba
  sin <- data.frame(clave = c("01", NA), valor = c(1.5, 2), stringsAsFactors = FALSE)
  expect_identical(texto_ordenar(sin), sin)
  expect_identical(texto_ordenar(sin[0, ]), sin[0, ])
  expect_identical(texto_ordenar(character()), character())
  expect_identical(texto_ordenar(c("a", NA, "")), c("a", NA, ""))
})

test_that("un archivo de texto se lee en UTF-8, en UTF-16 y en la pagina de Windows", {
  texto <- "Actualizaci\u00f3n de a\u00f1os\u00a0previos.\r\nM\u00e9xico"
  esperado <- "Actualizaci\u00f3n de a\u00f1os previos.\r\nM\u00e9xico"
  bytes <- charToRaw(enc2utf8(texto))
  expect_identical(texto_de_bytes(bytes), esperado)
  expect_identical(texto_de_bytes(c(as.raw(c(0xef, 0xbb, 0xbf)), bytes)), esperado)
  expect_identical(texto_de_bytes(charToRaw(en_pagina(texto, "CP1252"))), esperado)
  puntos <- utf8ToInt(texto)
  pares <- rbind(puntos %% 256L, puntos %/% 256L)
  expect_identical(texto_de_bytes(as.raw(c(0xff, 0xfe, pares))), esperado)
  expect_identical(texto_de_bytes(as.raw(c(0xfe, 0xff, pares[2:1, ]))), esperado)
  expect_identical(texto_de_bytes(raw()), "")
  expect_identical(texto_de_bytes(charToRaw("\r\n \r\n")), "")
})

# Danos que se pueden deshacer ----------------------------------------------------------

test_that("se deshace cada conversion equivocada de una tabla completa", {
  utf8 <- crudo(nombres)
  danos <- list(
    "UTF-8 leido como Windows" = leido_como(utf8, "CP1252"),
    "Windows leido como DOS" = leido_como(en_pagina(nombres, "CP1252"), "CP850"),
    "DOS leido como Windows" = leido_como(en_pagina(nombres, "CP850"), "CP1252"),
    "Windows leido como Mac" = leido_como(en_pagina(nombres, "CP1252"), "MAC")
  )
  for (dano in names(danos)) {
    expect_false(any(danos[[dano]][-13] == utf8[-13]), info = dano)
    expect_identical(texto_ordenar(danos[[dano]]), nombres, info = dano)
  }
})

test_that("se corrigen los textos que el INEGI publica danados", {
  sanas <- c("Tamaulipas", "Ciudad Mante", "Benito Ju\u00e1rez", "Emiliano Zapata", "R\u00edo Bravo")
  casos <- list(
    # Viviendas de 2005: el archivo esta en la pagina de DOS y no lo dice
    list(c(0x43, 0x68, 0x69, 0x6c, 0xa2, 0x6e), "Chil\u00f3n"),
    list(c(0x4a, 0x6f, 0x73, 0x82), "Jos\u00e9")
  )
  for (caso in casos) {
    dos <- c(en_pagina(c("Michoac\u00e1n", "Ocosingo", "Tapach\u00fala"), "CP850"), rawToChar(as.raw(caso[[1]])))
    expect_identical(texto_ordenar(dos)[4], caso[[2]])
  }
  # Marco Geoestadistico de 2007, solo en parte de la tabla
  antes <- c("Rodr\u00a1guez", "Garc\u00a1a", "S\u00a0nchez", "Trevi\u00a4o", "L\u00a2pez", "Jim\u201anez")
  despues <- c("Rodr\u00edguez", "Garc\u00eda", "S\u00e1nchez", "Trevi\u00f1o", "L\u00f3pez", "Jim\u00e9nez")
  expect_identical(texto_ordenar(crudo(c(sanas, antes))), c(sanas, despues))
  # Celdas sueltas de cngmd(), del ITER de 1995 y de sig_rnc() y sig_mg()
  antes <- c("G\u00c3\u00bc\u00c3\u00a9mez", "Car\u00c3\u00a1cter", "1\u0085100", "COMISI\u00e0N", "ALBA\u00a5ILES", "CA\u00d0A", "Jag\u00e3\u0153Ey", "R\u00ddo")
  despues <- c("G\u00fc\u00e9mez", "Car\u00e1cter", "1\u2026100", "COMISI\u00d3N", "ALBA\u00d1ILES", "CA\u00d1A", "Jag\u00dcEy", "R\u00edo")
  expect_identical(texto_ordenar(crudo(c(sanas, "Comisi\u00f3n", antes))), c(sanas, "Comisi\u00f3n", despues))
  # Una localidad de 2010 que paso dos veces por la pagina de DOS
  expect_identical(texto_ordenar(crudo("Colonia Ampliaci\u00bdn 10 de Abril")), "Colonia Ampliaci\u00f3n 10 de Abril")
  # Una sola palabra danada, sin nada mas en la tabla que diga que conversion fue
  # (cngmd(), 2019)
  expect_identical(texto_ordenar(crudo(c("COLONIA JULI\u00dfN ADAME", "Le\u00f3n"))), c("COLONIA JULI\u00e1N ADAME", "Le\u00f3n"))
  expect_identical(texto_ordenar(crudo(c("Michoac\u00dfn", "Colima"))), c("Michoac\u00e1n", "Colima"))
})

test_that("un acento al reves no impide corregir una tabla completa", {
  # cndhe(), 2019: el INEGI escribio "EVALUACION" con el acento al reves, y toda la
  # tabla paso por la pagina de DOS
  textos <- c(nombres, "EVALUACI\u00d2N")
  expect_identical(texto_ordenar(leido_como(en_pagina(textos, "CP1252"), "CP850")), textos)
})

test_that("se corrige una tabla con dos danos distintos", {
  # Localidades rurales de 2007: una parte paso de DOS a Windows y otra, al reves.
  # La "u" con acento quedo como un punto medio, que no es un signo imposible
  antes <- c(
    "Kil\u00a2metro 5", "Rodr\u00a1guez", "Ram\u00a2n", "Rej\u00ben", "Le\u00ben", "S\u00dfnchez", "Jes\u00b7s Mar\u00dda", "Campo Cant\u00b7",
    "Nicte-H\u00df", "S\u00dd", "Santa Rosali\u00ddta"
  )
  despues <- c(
    "Kil\u00f3metro 5", "Rodr\u00edguez", "Ram\u00f3n", "Rej\u00f3n", "Le\u00f3n", "S\u00e1nchez", "Jes\u00fas Mar\u00eda", "Campo Cant\u00fa",
    "Nicte-H\u00e1", "S\u00ed", "Santa Rosali\u00edta"
  )
  expect_identical(texto_ordenar(crudo(antes)), despues)
  # Sin esa evidencia, un punto medio se queda
  sanos <- c("Tr\u00e1mite \u00b7 Pago", "Col\u00b7legi")
  expect_identical(texto_ordenar(crudo(sanos)), sanos)
  # Una palabra sana no se cambia por la forma danada de otra: "epoca" quedo como
  # "Upoca", con acento, en la parte que paso de Windows a DOS, y "Ultimo", como
  # "eltimo" en la que paso al reves
  mezcla <- c(antes, "\u00e9poca", "la \u00e9poca", "\u00dapoca", "\u00daltimo", "El \u00daltimo", "\u00e9ltimo")
  expect_identical(utils::tail(texto_ordenar(crudo(mezcla)), 6), c("\u00e9poca", "la \u00e9poca", "\u00dapoca", "\u00daltimo", "El \u00daltimo", "\u00daltimo"))
})

test_that("una tabla grande se corrige en unos segundos", {
  # Buscar las palabras texto por texto tardaba mas de cinco minutos con 60 mil
  skip_on_cran()
  set.seed(1)
  palabras <- unlist(strsplit(nombres, " "))
  textos <- vapply(seq_len(20000), function(i) paste(c(sample(palabras, 4, replace = TRUE), i), collapse = " "), character(1))
  antes <- c(leido_como(en_pagina(textos[1:5000], "CP1252"), "CP850"), crudo(textos[-(1:5000)]))
  segundos <- system.time(despues <- texto_ordenar(antes))[["elapsed"]]
  expect_identical(despues, textos)
  expect_lt(segundos, 60)
})

test_that("una mayuscula con acento que quedo como un guion o un mas se toma de la tabla", {
  # Prueban que la tabla paso de Windows a DOS
  evidencia <- c("Rej\u00ben", "Le\u00ben")
  antes <- c(
    evidencia, "Los \u00c1ngeles", "Bah\u00dda de los -ngeles", "Los -ngeles (Dos)", "\u00daltimo", "La Fortuna (+ltimo Cartucho)",
    "\u00c1lamos", "\u00c1lamos Dos", "\u00cdlamos", "Los -lamos"
  )
  despues <- c(
    "Rej\u00f3n", "Le\u00f3n", "Los \u00c1ngeles", "Bah\u00eda de los \u00c1ngeles", "Los \u00c1ngeles (Dos)", "\u00daltimo",
    "La Fortuna (\u00daltimo Cartucho)", "\u00c1lamos", "\u00c1lamos Dos", "\u00cdlamos", "Los \u00c1lamos"
  )
  expect_identical(texto_ordenar(crudo(antes)), despues)
  # Si la palabra no esta en la tabla, o si la tabla no tiene ese dano, no cambia
  expect_identical(texto_ordenar(crudo(c(evidencia, "La -vila", "norte -sur")))[3:4], c("La -vila", "norte -sur"))
  sanos <- c("\u00c1rea", "Zona -rea", "agua +drenaje")
  expect_identical(texto_ordenar(crudo(sanos)), sanos)
})

test_that("la letra que se recupera va en minuscula si el texto paso a minusculas", {
  # Servicios de sig_mg(): "ESPANA", con enie, danada y despues con mayusculas iniciales
  antes <- c("Villas De Espa\u00e3\u2018a", "Tecnol\u00e3\u201cgicos", "Jag\u00e3\u0153Ey")
  expect_identical(texto_ordenar(crudo(antes)), c("Villas De Espa\u00f1a", "Tecnol\u00f3gicos", "Jag\u00dcEy"))
})

test_that("no cambian las letras ni los signos que estan bien escritos", {
  textos <- c(
    # Lenguas indigenas y otros idiomas
    "Puk\u00ebp\u00e4jkm", "P\u00e4jk'n\u00eb\u00eb\u00e4m", "N\u00f6j T\u00f6jaapj", "Tsijix\u00efn", "S\u1e3b", "a\ua78cb", "Ch\u00b4ol",
    "Conceio S\u00e3o Jos\u00e9", "Fran\u00e7ois",
    # Errores de captura: el INEGI los escribio asi
    "DIRECCI\u00d2N", "COMIT\u00e9", "Panader\u00eca",
    # Signos y unidades
    "\u201cLa Palma\u201d", "1\u2026100", "N\u00ba 5 \u2013 21\u00b0", "M\u00b3", "\u00bfCu\u00e1l?", "\u00a1Alto!", "\u00bd litro", "KM \u00bd", "10 \u00b1 2",
    # Palabras que solo cambian en un acento o en una enie
    "Pi\u00f1al", "Pinal", "Monta\u00f1a", "Montana", "a\u00f1o", "ano", "p\u00e9rdida", "perdida", "Comit\u00e9"
  )
  expect_identical(texto_ordenar(crudo(textos)), textos)
  for (texto in textos) {
    expect_identical(texto_ordenar(crudo(texto)), texto)
  }
  # Un signo que podria ser otra letra, pero no de una palabra en espanol
  expect_identical(texto_ordenar(crudo("TSIJIX\u00a4N")), "TSIJIX\u00a4N")
  # Era "M2", con el dos en alto: nada en el texto dice que no es una letra
  expect_identical(texto_ordenar(crudo("BANQUETA POR M\u00dd AL INTERIOR")), "BANQUETA POR M\u00dd AL INTERIOR")
})

# Signos que no se ven -------------------------------------------------------------------

test_that("el espacio duro queda como espacio y se recorta en los extremos", {
  # Casos del INEGI: municipio en 2005, respuesta en 2010, calle en la Red
  # Nacional de Caminos de 2024 y area de un municipio en 2021
  antes <- c(
    "Olinal\u00e1\u00a0", "Falta de recursos econ\u00f3micos\u00a0", "Boulevard Adolfo Ruiz\u00a0Cortines",
    "TESORER\u00cdA\u00a0", "Francisco I. Madero\u00a0\u00a0", "Quiz\u00e1\u00e2\u00a0"
  )
  despues <- c(
    "Olinal\u00e1", "Falta de recursos econ\u00f3micos", "Boulevard Adolfo Ruiz Cortines",
    "TESORER\u00cdA", "Francisco I. Madero", "Quiz\u00e1"
  )
  expect_identical(texto_ordenar(crudo(antes)), despues)
  # Una celda que solo tiene un espacio duro es una celda vacia
  expect_identical(texto_ordenar(crudo(c("\u00a0", "Le\u00f3n"))), c(NA, "Le\u00f3n"))
})

test_that("un espacio duro que es una letra se corrige antes de quitar los demas", {
  # Marco Geoestadistico de 2007: parte de la tabla se leyo como Windows y estaba
  # en la pagina de DOS, donde la a con acento es el espacio duro
  sanas <- c(
    "Rub\u00e9n Trevi\u00f1o", "Granja la Noria (Rancho de Jos\u00e9 C.)", "Ceres (La Agr\u00edcola)", "Tom\u00e1s Garc\u00eda",
    "L\u00e1zaro C\u00e1rdenas", "Capit\u00e1n", "San Luis Potos\u00ed", "Paso Real de Le\u00f3n"
  )
  antes <- c(
    "Rub\u201an Garc\u00a1a", "Le\u00a2n Trevi\u00a4o", "L\u00a0zaro C\u00a0rdenas", "Gustavo C\u00a0ceres", "Capit\u00a0n",
    "San\u00a0Luis", "Paso Texca\u00a0", "El Quiz\u00e1\u00a0", "Pozo a 10\u00a0m", "Calle 5 s\u00a0n"
  )
  despues <- c(
    "Rub\u00e9n Garc\u00eda", "Le\u00f3n Trevi\u00f1o", "L\u00e1zaro C\u00e1rdenas", "Gustavo C\u00e1ceres", "Capit\u00e1n",
    "San Luis", "Paso Texca", "El Quiz\u00e1", "Pozo a 10 m", "Calle 5 s n"
  )
  expect_identical(texto_ordenar(crudo(c(sanas, antes))), c(sanas, despues))
})

test_that("un espacio duro que no puede separar dos palabras es una letra, aunque no haya otro dano", {
  # Zonas pendientes de asignar del Marco Geoestadistico de 2010 a escala 1:20 000:
  # tres renglones en la pagina de DOS, y "Yucatan" es la unica palabra con acento
  zonas <- c("Campeche-Quintana Roo-Yucat\u00e1n", "Quintana Roo-Yucat\u00e1n", "Campeche-Yucat\u00e1n")
  for (declarada in c(NA, "CP1252", "CP850", "UTF-8")) {
    expect_identical(texto_ordenar(en_pagina(zonas, "CP850"), declarada), zonas, info = declarada)
  }
  expect_identical(texto_ordenar(leido_como(en_pagina(zonas, "CP850"), "CP1252")), zonas)
  expect_identical(texto_ordenar(crudo("Santo Tom\u00a0s")), "Santo Tom\u00e1s")
  # Entre dos palabras, o antes de una letra que puede ir sola, es un espacio
  separan <- c("San\u00a0Luis", "Manzana\u00a0C", "inciso\u00a0b)", "inciso\u00a0n)", "Ju\u00e1rez s\u00a0n", "Km\u00a05", "a los\u00a0ni\u00f1os")
  expect_identical(texto_ordenar(crudo(separan)), gsub("\u00a0", " ", separan, fixed = TRUE))
  expect_identical(texto_ordenar(en_pagina(separan, "CP1252")), gsub("\u00a0", " ", separan, fixed = TRUE))
})

test_that("los saltos de linea se quitan en los extremos y no dentro del texto", {
  expect_identical(texto_ordenar(crudo(c("Paquim\u00e9\n", "El Granero\n"))), c("Paquim\u00e9", "El Granero"))
  expect_identical(texto_ordenar(crudo("Nuestra Se\u00f1ora de\r\n Guadalupe")), "Nuestra Se\u00f1ora de\r\n Guadalupe")
})

test_that("un caracter de control se quita solo si no falta ninguna letra", {
  expect_identical(texto_ordenar(crudo(c("D\u00cdA\u008dZ", "QUER\u00c9T\u0094ARO"))), c("D\u00cdAZ", "QUER\u00c9TARO"))
  expect_identical(texto_ordenar(crudo("CAMPA\u009dA")), "CAMPA\u009dA")
  # Signos de Windows guardados como caracteres de control
  expect_identical(
    texto_ordenar(crudo(c("D\u0092Angelo", "\u0093La Palma\u0094", "1\u0085100"))),
    c("D\u2019Angelo", "\u201cLa Palma\u201d", "1\u2026100")
  )
})

# Letras que el INEGI sustituyo por un signo ----------------------------------------------

test_that("se pone la letra donde el INEGI dejo un signo, en las bases que lo tienen", {
  poner <- function(x, ...) texto_poner_letras(data.frame(n = 1, x = x, stringsAsFactors = FALSE), ...)$x
  # ITER de 1990
  expect_identical(
    poner(c("CA#ADA", "PE%A", "CA&ADA DEL JAG?EY", "CIG%E#A, LA", "PA$UELOS", "AG?ITA"), "censo", "iter", 1990),
    c("CA\u00d1ADA", "PE\u00d1A", "CA\u00d1ADA DEL JAG\u00dcEY", "CIG\u00dcE\u00d1A, LA", "PA\u00d1UELOS", "AG\u00dcITA")
  )
  # ITER de 2000 y de 1995, vialidades de 2020 y Red Nacional de Caminos
  expect_identical(poner(c("JAG\u00bfEY", "PARAG\u00bfITO"), "censo", "iter", 2000), c("JAG\u00dcEY", "PARAG\u00dcITO"))
  expect_identical(poner(c("BOLA&OS", "G\u00bfEROS"), "conteo", "iter", 1995), c("BOLA\u00d1OS", "G\u00dcEROS"))
  # Servicios puntuales del Marco Geoestadistico, de 2017 a 2021
  servicios <- c("Jard\u00edn de Ni#os Rayito de Luz", "Villas De Espa\u00e3?a", "Primaria Biling?e", "Primaria Biling\u0161e")
  expect_identical(
    poner(servicios, "mg", "servicios_punto", 2021),
    c("Jard\u00edn de Ni\u00f1os Rayito de Luz", "Villas De Espa\u00f1a", "Primaria Biling\u00fce", "Primaria Biling\u00fce")
  )
  expect_identical(poner(c("Ni?os Heroes", "Trevi?o"), "censo", "entorno", 2020), c("Ni\u00f1os Heroes", "Trevi\u00f1o"))
  expect_identical(poner(c("Jag\u00e3?Ey Blanco", "Mag\u00e3?Iras"), "rnc", "localidad", 2016), c("Jag\u00dcEy Blanco", "Mag\u00dcIras"))
  expect_identical(poner(c("la ca=ada", "Pe&uelas"), "rnc", "puente", 2024), c("la ca\u00f1ada", "Pe\u00f1uelas"))
})

test_that("se completa la primera letra que perdieron algunas localidades de la Red Nacional de Caminos", {
  poner <- function(x, ...) texto_poner_letras(data.frame(n = 1, x = x, stringsAsFactors = FALSE), ...)$x
  sanas <- c("Santa \u00darsula", "Los \u00c9banos", "El \u00c9bano", "\u00daltimo Paso", "Los \u00d3rganos", "Ornelas", NA)
  perdidas <- c(
    "Santa 8?rsula", "Los 1?banos", "El Palmar (Los s?banos)", "El 0?bano (San Jos\u00e9 del L?bano)",
    "Mi 3?ltimo Refugio", "Los 1?banos [Colonia Menonita]", "Los n?rganos", "Los 9?a\u00f1itos", "Mata 0?ua Ji"
  )
  completas <- c(
    "Santa \u00darsula", "Los \u00c9banos", "El Palmar (Los \u00c9banos)", "El \u00c9bano (San Jos\u00e9 del \u00c9bano)",
    "Mi \u00daltimo Refugio", "Los \u00c9banos [Colonia Menonita]", "Los \u00d3rganos", "Los \u00d1a\u00f1itos", "Mata \u00d1ua Ji"
  )
  for (year in 2018:2019) {
    expect_identical(poner(c(sanas, perdidas), "rnc", "localidad", year), c(sanas, completas))
  }
  # Si la palabra no esta completa en otro renglon, no se sabe que letra es
  dudosas <- c("Rancho del E?vora", "Santa 8?rsula")
  expect_identical(poner(c("Los \u00c9banos", dudosas), "rnc", "localidad", 2018), c("Los \u00c9banos", dudosas))
  # Salvo tres, que el INEGI escribe completas en otras ediciones
  expect_identical(
    poner(c("Ornelas", "Rancho de V\u00edctor u?rnelas (La Tanga)", "San Mateo s?xodo", "Los 1?ltimos"), "rnc", "localidad", 2019),
    c("Ornelas", "Rancho de V\u00edctor \u00d3rnelas (La Tanga)", "San Mateo \u00c9xodo", "Los \u00daltimos")
  )
  # Lo que no es una primera letra perdida, las demas capas y las demas ediciones
  iguales <- c(sanas, "Bomba #8", "Km 8? ", "Mar?a", "Jos\u00e9?ua", "\u00bfQu\u00e9?")
  expect_identical(poner(iguales, "rnc", "localidad", 2018), iguales)
  for (base in list(list("rnc", "localidad", 2017), list("rnc", "localidad", 2020), list("rnc", "puente", 2018), list("mg", "localidad", 2018))) {
    expect_identical(do.call(poner, c(list(c(sanas, perdidas)), base)), c(sanas, perdidas))
  }
})

test_that("un signo que no esta en lugar de una letra no cambia", {
  poner <- function(x, ...) texto_poner_letras(data.frame(x = x, stringsAsFactors = FALSE), ...)$x
  iguales <- c("CAMPO # 1 EL", "CHICO+EL", "+SAN SIMON+", "TE&HE", "37+320", "TIGRE_", "*", NA)
  expect_identical(poner(iguales, "censo", "iter", 1990), iguales)
  expect_identical(poner("d[progreso]", "rnc", "puente", 2014), "d[progreso]")
  # En las demas bases, un signo entre dos vocales es un signo
  for (base in list(list("censo", "iter", 2010), list("cngmd", "agua", 2015), list("rnc", "red_vial", 2016), list("conteo", "iter", 2005),
                    list("mg", "servicios_punto", 2022), list("mg", "servicios_area", 2021))) {
    expect_identical(do.call(poner, c(list("http://municipio.gob.mx/documento?id=3"), base)), "http://municipio.gob.mx/documento?id=3")
  }
  # Signos de los servicios puntuales de 2017 a 2021 que no estan en lugar de esas letras
  iguales <- c(
    "Escuela Secundaria #14 San Jos\u00e9 Viejo", "Telesecundaria # 5", "P?ochotita", "Jos+e Mar\u00eda Morelos", "Plaza J&K",
    "?Misi\u00f3n Monte Los Olivos?", "Cd Guzn\u00bfman", "La casa \u0161", "Ko\u0161ice", NA
  )
  for (year in 2017:2021) {
    expect_identical(poner(iguales, "mg", "servicios_punto", year), iguales)
  }
})

test_that("las funciones de poblacion y de capas ponen las letras", {
  local_mocked_bindings(poblacion_leer = function(...) {
    data.frame(ENTIDAD = "06", MUN = "001", LOC = "0001", NOM_LOC = "CA#ADA DEL JAG\u00bfEY", NOMVIAL = "Ni?os", stringsAsFactors = FALSE)
  })
  leer <- function(...) suppressMessages(suppressWarnings(poblacion_obtener(..., estado = "06", nivel = NULL)))
  expect_identical(leer("censo", 1990, "iter", tabla = NULL)$NOM_LOC, "CA\u00d1ADA DEL JAG\u00bfEY")
  expect_identical(leer("censo", 2000, "iter", tabla = NULL)$NOM_LOC, "CA#ADA DEL JAG\u00dcEY")
  expect_identical(leer("censo", 2010, "iter", tabla = NULL)$NOM_LOC, "CA#ADA DEL JAG\u00bfEY")
  expect_identical(leer("censo", 2020, "entorno", tabla = "vialidades")$NOMVIAL, "Ni\u00f1os")
  skip_if_not_installed("sf")
  local_mocked_bindings(rnc_leer_shp = function(edicion, capa, tabla) {
    data.frame(NOMBRE = c("la ca=ada", "Jag\u00e3?Ey"), stringsAsFactors = FALSE)
  }, nombrar_geometria = identity)
  expect_identical(rnc_obtener(2016, "puente")$NOMBRE, c("la ca\u00f1ada", "Jag\u00e3?Ey"))
  expect_identical(rnc_obtener(2016, "localidad")$NOMBRE, c("la ca=ada", "Jag\u00dcEy"))
  # Marco Geoestadistico: por capa y, en las dos primeras ediciones de 2018, por entidad
  servicios <- function(edicion, mapa, claves) data.frame(NOMSERV = c("Ni#os", "Biling\u0161e"), stringsAsFactors = FALSE)
  local_mocked_bindings(marcogeo_via_b = servicios, marcogeo_via_p = servicios, crs_mensaje = function(datos) "proyeccion")
  nombres_mg <- function(...) suppressMessages(marcogeo_obtener(...))$NOMSERV
  expect_identical(nombres_mg(2017, "servicios_punto", "Hidalgo", "diciembre"), c("Ni\u00f1os", "Biling\u00fce"))
  expect_identical(nombres_mg(2018, "servicios_punto", "Hidalgo", "febrero"), c("Ni\u00f1os", "Biling\u00fce"))
  expect_identical(nombres_mg(2021, "servicios_area", "Hidalgo"), c("Ni#os", "Biling\u0161e"))
  expect_identical(nombres_mg(2022, "servicios_punto", "Hidalgo"), c("Ni#os", "Biling\u0161e"))
})

# Lectores --------------------------------------------------------------------------------

# Una tabla con los mismos nombres, guardada de cada manera en que puede venir
escribir_dbf <- function(textos, declarada = 0x00, archivo = tempfile(fileext = ".dbf")) {
  foreign::write.dbf(data.frame(ID = seq_along(textos), NOMBRE = textos, stringsAsFactors = FALSE), archivo)
  bytes <- readBin(archivo, "raw", n = file.size(archivo))
  bytes[30] <- as.raw(declarada)
  writeBin(bytes, archivo)
  archivo
}
escribir_csv <- function(textos, bom = FALSE, archivo = tempfile(fileext = ".csv")) {
  lineas <- paste0(c("ID", seq_along(textos)), ",", c("NOMBRE", textos), "\n")
  writeBin(c(if (bom) as.raw(c(0xef, 0xbb, 0xbf)), unlist(lapply(lineas, charToRaw))), archivo)
  archivo
}
maneras <- function() {
  list(
    "UTF-8" = crudo(nombres), "Windows" = en_pagina(nombres, "CP1252"), "DOS" = en_pagina(nombres, "CP850"),
    "mezcla" = c(crudo(nombres[1:7]), en_pagina(nombres[8:13], "CP1252")),
    "doble codificacion" = leido_como(crudo(nombres), "CP1252"),
    "DOS leido como Windows" = leido_como(en_pagina(nombres, "CP850"), "CP1252")
  )
}

test_that("los CSV y los DBF dan el mismo texto en cualquier codificacion", {
  casos <- maneras()
  for (manera in names(casos)) {
    archivos <- c(escribir_csv(casos[[manera]]), escribir_dbf(casos[[manera]]), escribir_dbf(casos[[manera]], 0x57))
    if (manera %in% c("UTF-8", "doble codificacion")) {
      archivos <- c(archivos, escribir_csv(casos[[manera]], bom = TRUE))
    }
    for (archivo in archivos) {
      leida <- leer_tabla(archivo)
      expect_identical(leida$NOMBRE, nombres, info = paste(manera, tools::file_ext(archivo)))
      expect_identical(names(leida), c("ID", "NOMBRE"), info = manera)
    }
    unlink(archivos)
  }
})

test_that("las capas dan el mismo texto en cualquier codificacion, declarada o no", {
  skip_if_not_installed("sf")
  puntos <- sf::st_sf(
    ID = seq_along(nombres), NOMBRE = "x",
    geometry = sf::st_sfc(lapply(seq_along(nombres), function(i) sf::st_point(c(i, i))), crs = 4326)
  )
  carpeta <- withr::local_tempdir()
  casos <- maneras()
  for (manera in names(casos)) {
    # Sin declarar, con la pagina de Windows en el DBF y con un .cpg que no es cierto
    for (declara in c("nada", "dbf", "cpg")) {
      shp <- file.path(carpeta, paste0(gsub(" ", "_", manera), "_", declara, ".shp"))
      sf::st_write(puntos, shp, quiet = TRUE)
      unlink(sub("shp$", "cpg", shp))
      escribir_dbf(casos[[manera]], if (declara == "dbf") 0x57 else 0x00, sub("shp$", "dbf", shp))
      if (declara == "cpg") {
        writeLines("ISO 88591", sub("shp$", "cpg", shp))
      }
      capa <- marcogeo_leer(shp)
      expect_s3_class(capa, "sf")
      expect_identical(capa$NOMBRE, nombres, info = paste(manera, declara))
    }
  }
  # GeoPackage: siempre en UTF-8, pero el dano puede venir de antes
  for (manera in c("UTF-8", "doble codificacion", "DOS leido como Windows")) {
    gpkg <- file.path(carpeta, paste0(gsub(" ", "_", manera), ".gpkg"))
    puntos$NOMBRE <- casos[[manera]]
    Encoding(puntos$NOMBRE) <- "UTF-8"
    sf::st_write(puntos, gpkg, layer = "puente", quiet = TRUE)
    local_mocked_bindings(rnc_gpkg = function(edicion) gpkg)
    expect_identical(rnc_leer_gpkg(list(year = 2025), "puente")$NOMBRE, nombres, info = manera)
  }
})

test_that("la pagina que declara un .cpg se reconoce como la escriba el INEGI", {
  leer <- function(contenido) {
    archivo <- withr::local_tempfile(fileext = ".cpg")
    writeBin(if (is.raw(contenido)) contenido else charToRaw(contenido), archivo)
    texto_pagina_cpg(archivo)
  }
  for (nombre in c("ISO 88591", "ISO 88591\r\n", "iso 8859-1", "88591", "1252", "ANSI 1252")) {
    expect_identical(leer(nombre), "CP1252", info = encodeString(nombre))
  }
  # Con marca de UTF-8 al principio y en UTF-16
  expect_identical(leer(c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("UTF-8"))), "UTF-8")
  expect_identical(leer(as.raw(c(0xff, 0xfe, 0x55, 0, 0x54, 0, 0x46, 0, 0x2d, 0, 0x38, 0))), "UTF-8")
  expect_identical(leer("850"), "CP850")
  expect_identical(leer("Big5"), NA_character_)
  expect_identical(leer(""), NA_character_)
})

test_that("un XLSX con espacios duros y acentos danados se corrige", {
  skip_if_not_installed("readxl")
  leida <- leer_tabla(muestra("intercensal/con_acentos.xlsx"))
  expect_identical(leida$NOM_ENT, c("Michoac\u00e1n de Ocampo", "Quer\u00e9taro", "San Luis Potos\u00ed", "Colima"))
})

test_that("leer_csv() no pierde la primera letra en una sesion en Latin-1", {
  # En la pagina de DOS, la a con acento es el byte 0xA0
  esperado <- c("\u00e1rbol", "Le\u00f3n", "Michoac\u00e1n", "Yucat\u00e1n", "Colima")
  archivo <- escribir_csv(c(en_pagina(esperado[1:4], "CP850"), " Colima "))
  on.exit(unlink(archivo))
  expect_identical(leer_csv(archivo)$NOMBRE, esperado)
  actual <- Sys.getlocale("LC_CTYPE")
  latin1 <- suppressWarnings(Sys.setlocale("LC_CTYPE", "es_MX.ISO-8859-1"))
  if (nzchar(latin1)) {
    leido <- tryCatch(leer_csv(archivo)$NOMBRE, finally = Sys.setlocale("LC_CTYPE", actual))
    expect_identical(leido, esperado)
  }
})

# Regla del paquete ----------------------------------------------------------------------

# Funciones del paquete que usan alguna de las indicadas
funciones_con <- function(usadas) {
  espacio <- asNamespace("importinegi")
  propias <- Filter(function(nombre) is.function(get(nombre, envir = espacio)), ls(espacio, all.names = TRUE))
  propias[vapply(propias, function(nombre) {
    any(all.names(body(get(nombre, envir = espacio))) %in% usadas)
  }, logical(1))]
}

test_that("ninguna funcion convierte por su cuenta el texto de los archivos", {
  convierten <- funciones_con(c("iconv", "iconvlist", "Encoding", "enc2utf8", "enc2native", "utf8ToInt", "intToUtf8"))
  # Las de R/utils-texto.R y, solo para agua y residuos de cngmd() de 2011, las
  # de R/utils-acentos.R
  ajenas <- convierten[!grepl("^(texto_|acentos_|reparar_acentos|dbf_a_utf8$)", convierten)]
  expect_setequal(ajenas, c(
    # Lo que la persona escribe en un argumento
    "normalizar_texto", "catalogo_normalizar",
    # La ruta de un archivo del equipo
    "gobierno_extraer"
  ))
})

test_that("todas las funciones que leen un archivo de datos ordenan su texto", {
  lectores <- funciones_con(c(
    "read.csv", "read.csv2", "read.delim", "read.table", "read.fwf", "scan", "readLines", "read.dbf", "read_excel", "read_xlsx",
    "st_read", "read_sf", "fread", "read_csv", "read_dbf", "read_sav", "read_dta"
  ))
  expect_true(all(c("leer_csv", "leer_dbf", "leer_xlsx", "ce_leer", "marcogeo_leer", "rnc_leer_gpkg") %in% lectores))
  ordenan <- funciones_con("texto_ordenar")
  # El registro publicado es un JSON en UTF-8 que escribe el propio paquete
  expect_setequal(setdiff(lectores, ordenan), "registro_leer")
})

# Revision ---------------------------------------------------------------------------------

test_that("texto_danado() encuentra lo que falta corregir", {
  danados <- c(
    "CAMPA\u009dA", "Pe?a", "JAG\u00bfEY", "CA#ADA", "ca=ada", "Jag\u00e3?Ey", "Santa 8?rsula", "Michoac\u00c3\u00a1n", "Pe\ufffda",
    "Michoac\u00b1n", "a\u00a0b", "CAMPA\u00adA", "Jes\u00b7s", "Cant\u00b7", "Galv\u00dfn", "R\u00ddo"
  )
  expect_true(all(texto_danado(danados)))
  sanos <- c(
    "\u00bfCu\u00e1l?", "\u00bfSabe leer?No", "S\u00e3o Jos\u00e9", "Ch\u00b4ol", "M\u00b3", "10 \u00b1 2", "CAMPO # 1", "Tacos & m\u00e1s",
    "http://municipio.gob.mx/documento?id=3", "www.puebla.gob.mx/a?e=1", "Puk\u00ebp\u00e4jkm", "", NA,
    # El INEGI escribe en mayusculas las direcciones de internet de cngmd()
    "HTTPS://WWW.FACEBOOK.COM/PROFILE.PHP?ID=1000", "1) FACEBOOK.COM/A?LOCALE=ES 2)HTTPS://A.GOB.MX/B?C=D"
  )
  expect_false(any(texto_danado(sanos)))
})

# Sesiones sin acentos -------------------------------------------------------------------

test_that("avisa una vez si la sesion no puede escribir acentos", {
  actual <- Sys.getlocale("LC_CTYPE")
  memoria_borrar("aviso_acentos")
  on.exit({
    Sys.setlocale("LC_CTYPE", actual)
    memoria_borrar("aviso_acentos")
  })
  if (!texto_sesion_escribe()) {
    expect_message(texto_ordenar(crudo("Le\u00f3n")), "Sys.setlocale")
  } else {
    expect_silent(texto_ordenar(crudo("Le\u00f3n")))
    suppressWarnings(Sys.setlocale("LC_CTYPE", "C"))
    skip_if(texto_sesion_escribe(), "La sesion C de este equipo escribe acentos")
    expect_message(texto_ordenar(crudo("Le\u00f3n")), "Sys.setlocale")
  }
  # Tambien si iconv() pone otro signo en lugar de fallar
  local({
    local_mocked_bindings(iconv = function(...) "?", .package = "base")
    expect_false(texto_sesion_escribe())
  })
  # El mensaje se puede leer en esa sesion: no lleva acentos
  memoria_borrar("aviso_acentos")
  aviso <- tryCatch(texto_ordenar(crudo("Le\u00f3n")), message = conditionMessage)
  expect_false(grepl("[^ -~\n]", aviso))
  # Una sola vez, y nunca si los textos no llevan acentos
  expect_silent(texto_ordenar(crudo("Le\u00f3n")))
  memoria_borrar("aviso_acentos")
  expect_silent(texto_ordenar(c("Colima", " Durango ")))
})
