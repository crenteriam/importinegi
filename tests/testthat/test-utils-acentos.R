# Reparacion de las letras con acento danadas de los DBF de agua y de residuos
# del censo municipal de 2011. Los ejemplos son celdas de esos archivos.

test_that("se deshace cada una de las conversiones equivocadas", {
  # Danado y corregido, en dos columnas. Como nombres no servirian: en una sesion que no
  # puede escribir uno de esos signos, R lo guarda como "<U+2014>"
  casos <- matrix(c(
    # UTF-8 leido como Windows-1252 y vuelto a guardar
    "COMISI\u00c3\u201cN DE AGUA", "COMISI\u00d3N DE AGUA",
    "MU\u00c2\u00a5OZ", "MU\u00d1OZ",
    "ACATL\u00c2\u00b5N", "ACATL\u00c1N",
    "BASE N\u00c2\u00af 1", "BASE N\u00b0 1",
    # Windows-1252 leido como Mac Roman
    "CA\u2014ADA DEL GALLO", "CA\u00d1ADA DEL GALLO",
    "POZO 10 SAN RAM\u201dN", "POZO 10 SAN RAM\u00d3N",
    "El\u00ccas Gonz\u00b7lez Ch\u00b7vez", "El\u00edas Gonz\u00e1lez Ch\u00e1vez",
    "LATITUD 21\u221e24\u00a510\u00a5\u00a5 - LONGITUD 100\u221e47\u00a507\u00a5\u00a5", "LATITUD 21\u00b024\u00b410\u00b4\u00b4 - LONGITUD 100\u00b047\u00b407\u00b4\u00b4",
    "19\u222b 36`53.74\"N", "19\u00ba 36`53.74\"N",
    "ANTIG\u2039A", "ANTIG\u00dcA",
    # 850 de DOS leido como Mac Roman
    "VI\u2022EDOS SAN FELIPE", "VI\u00d1EDOS SAN FELIPE",
    "AMPLIACION TORRE\u2021N NUEVO", "AMPLIACION TORRE\u00d3N NUEVO",
    "SAN JOS\u00ea DEL R\u00f7O", "SAN JOS\u00c9 DEL R\u00cdO",
    "EJE N\u00af 1", "EJE N\u00b0 1",
    # 850 de DOS leido como Windows-1252 o Latin-1
    "CAMPA\u00a5A DE CONDONACION", "CAMPA\u00d1A DE CONDONACION",
    "R\u00d6O SAN PEDRO", "R\u00cdO SAN PEDRO",
    "COORDINACI\u00e0N DE OPERATIVOS", "COORDINACI\u00d3N DE OPERATIVOS",
    "COMIT\u0090 DE AGUA", "COMIT\u00c9 DE AGUA",
    "SAN JUAN \u00a5UMI", "SAN JUAN \u00d1UMI",
    # Windows-1252 leido como 850 de DOS, una o varias veces
    "PROGRAMA DE GESTI\u00cbN INTEGRAL", "PROGRAMA DE GESTI\u00d3N INTEGRAL",
    "MICHOAC\u2534N DE OCAMPO", "MICHOAC\u00c1N DE OCAMPO",
    "CASTA\u00d0OS", "CASTA\u00d1OS",
    "DISE\u00adO EST", "DISE\u00d1O EST",
    # El byte que puede ser A o I acentuada
    "REGLAMENTO DE ECOLOG\u00c3\u0081A", "REGLAMENTO DE ECOLOG\u00cdA",
    "L\u00c3\u0081ZARO", "L\u00c1ZARO"
  ), ncol = 2, byrow = TRUE)
  expect_identical(reparar_acentos(casos[, 1]), casos[, 2])
  # Una coordenada no se convierte en una palabra con enie
  expect_identical(reparar_acentos("46\u00a519.1\""), "46\u00b419.1\"")
})

test_that("lo que esta bien escrito, o no tiene arreglo, no cambia", {
  iguales <- c(
    "CONCIENTIZACI\u00d3N", "\"Porque todos somos Rinc\u00f3n mantengamoslo limpio\"", "cloraci\u00d3n",
    "EVALUANDO SU DESEMPE\u00d1", "TE\u00d1HE", "1\u00ba DE MAYO", "N\u00b0 3", "\u00bfSABES CUIDAR EL AGUA?", "RELLENO SANITARIO HASAR\u00b4S",
    # Danadas sin arreglo: ninguna conversion las deja bien escritas
    "EJIDO AGRICULTORES DE\u2022 NORTE", "POZO EL TE\u2022HE", "OBRAS PUBL\u00a5ICAS", "MANANTIALES \u02d8MIRADOR\u02d8",
    "SIN ACENTOS", "", NA
  )
  expect_identical(reparar_acentos(iguales), iguales)
  expect_identical(reparar_acentos(c(1.5, 2)), c(1.5, 2))
  expect_identical(reparar_acentos(character()), character())
  # Los espacios se conservan como estan
  expect_identical(reparar_acentos("  A  LA  CA\u2014ADA "), "  A  LA  CA\u00d1ADA ")
})

test_that("una minuscula con acento entre mayusculas solo se repara si su columna da la pista", {
  # "TeNEL" es TUNEL si en la columna hay texto del 850 leido como Windows-1252...
  expect_identical(
    reparar_acentos(c("BOCA DEL T\u00e9NEL", "R\u00d6O SAN PEDRO", "ORGANISMO P\u00e9BLICO")),
    c("BOCA DEL T\u00daNEL", "R\u00cdO SAN PEDRO", "ORGANISMO P\u00daBLICO")
  )
  # ... y se queda igual si no lo hay: "COMITe" esta bien escrito
  expect_identical(reparar_acentos("COMIT\u00e9 DE PLANEACION"), "COMIT\u00e9 DE PLANEACION")
  expect_identical(
    reparar_acentos(c("COMIT\u00e9S DE PROGRAMAS", "CA\u2014ADA")),
    c("COMIT\u00e9S DE PROGRAMAS", "CA\u00d1ADA")
  )
})

test_that("texto_ordenar() repara tablas completas, tambien la e con acento", {
  danada <- data.frame(
    clave = 1:4,
    entidad = c("Michoac\u00dfn de Ocampo", "M\u00daxico", "Quer\u00dataro", "Aguascalientes"),
    area = c("COORDINACI\u00cbN T\u2554CNICA", "\u2534REA P\u250cBLICA", "SECRETAR\u2550A", NA),
    otra = c("Nuevo Le\u00ben", "San Luis Potos\u00dd", "NI\u00d0EZ", "ni\u00b1ez"),
    stringsAsFactors = FALSE
  )
  sana <- data.frame(
    clave = 1:4,
    entidad = c("Michoac\u00e1n de Ocampo", "M\u00e9xico", "Quer\u00e9taro", "Aguascalientes"),
    area = c("COORDINACI\u00d3N T\u00c9CNICA", "\u00c1REA P\u00daBLICA", "SECRETAR\u00cdA", NA),
    otra = c("Nuevo Le\u00f3n", "San Luis Potos\u00ed", "NI\u00d1EZ", "ni\u00f1ez"),
    stringsAsFactors = FALSE
  )
  expect_identical(texto_ordenar(danada), sana)
  # reparar_acentos(), que decide palabra por palabra, no puede con la e
  expect_identical(reparar_acentos("M\u00daxico"), "M\u00daxico")
  # Una tabla sin ese dano no cambia, aunque tenga una U con acento
  expect_identical(texto_ordenar(sana), sana)
  expect_identical(texto_ordenar(data.frame(x = "SALUD P\u00daBLICA"))$x, "SALUD P\u00daBLICA")
  expect_identical(texto_ordenar(data.frame(x = 1:2)), data.frame(x = 1:2))
  # En una tabla con dano, un texto bien escrito tampoco cambia
  mezclada <- data.frame(x = c("Yucat\u00dfn", "Yucat\u00e1n", "DISE\u00d1O"), stringsAsFactors = FALSE)
  expect_identical(texto_ordenar(mezclada)$x, c("Yucat\u00e1n", "Yucat\u00e1n", "DISE\u00d1O"))
})

test_that("las tablas de conversion son las de los tres codigos de pagina", {
  paginas <- acentos_paginas()
  expect_identical(lengths(paginas), c(mac = 128L, win = 128L, dos = 128L))
  # Byte D1: enie mayuscula en Windows-1252, raya larga en Mac Roman; byte A5: enie en el 850
  expect_identical(intToUtf8(paginas$win[0xD1 - 127]), "\u00d1")
  expect_identical(intToUtf8(paginas$mac[0xD1 - 127]), "\u2014")
  expect_identical(intToUtf8(paginas$dos[0xA5 - 127]), "\u00d1")
  # Windows-1252 deja cinco bytes sin definir
  expect_identical(which(paginas$win == 0) + 127L, c(0x81L, 0x8DL, 0x8FL, 0x90L, 0x9DL))
  expect_length(acentos_caminos(), 27)
})
