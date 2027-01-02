# Pruebas en vivo de cnije(): descargan archivos reales del INEGI. Solo corren con
# IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# Entre el 29 de diciembre de 2026 y el 1 de enero de 2027 se leyeron los 888 zip en CSV, los
# 367 en DBF y sus 8,190 tablas, desde un navegador, con otro programa y con el paquete. Estas
# pruebas leen el tema mas pequeno de cada modulo y edicion (81 descargas), el personal de
# catorce ediciones, las tablas que la funcion corrige o que avisa que estan mal, las listas de
# municipios que une, las que traen totales con su desglose y los ejemplos de la ayuda y de la
# vineta. Comparan el resultado con las cifras que se obtuvieron esos dias; las del personal,
# las del presupuesto de 2016 y las de delitos, tambien con las que publica el INEGI o con otras
# tablas de la misma edicion.
#
# Si cambia una edicion que ya estaba publicada, es porque el INEGI corrigio sus archivos. La
# lectura de los 888 temas se hace con data-raw/fidelidad.R (opcion "revision" de la misma
# tarea, con el valor gobierno:cnije).
#
# Algunas tablas traen nombres, correos, telefonos y domicilios de oficinas y de personas
# servidoras publicas: aqui no se escribe ningun valor de texto en el registro.

pedir_cnije <- function(...) suppressMessages(cnije(...))

# Suma de una columna de cantidades: las siglas no cuentan
sumar_cnije <- function(tabla, columna) sum(suppressWarnings(as.numeric(tabla[[columna]])), na.rm = TRUE)

test_that("EN VIVO: cnije() lee el tema mas pequeno de cada modulo y edicion", {
  en_vivo()
  temas <- gobierno_temas("cnije")
  temas <- temas[temas$year <= 2025, ]
  grupos <- split(temas, paste(temas$year, match(temas$modulo, gobierno_modulos("cnije")$modulo)))
  expect_length(grupos, 81)
  for (grupo in grupos) {
    tema <- grupo[which.min(grupo$bytes), ]
    etiqueta <- paste(tema$year, tema$modulo, tema$base)
    tablas <- tryCatch(pedir_cnije(tema$year, tema$modulo, tema$base), error = function(e) e)
    expect_false(inherits(tablas, "error"), info = paste(etiqueta, if (inherits(tablas, "error")) conditionMessage(tablas)))
    if (inherits(tablas, "error")) {
      cat("[en vivo] ", etiqueta, ": ERROR ", conditionMessage(tablas), "\n", sep = "")
      next
    }
    contenido <- gobierno_contenido(ruta_cache(tema$url), tema$formato, "cnije")
    cat("[en vivo] ", etiqueta, " (", tema$tamano, "): ",
        paste0(names(tablas), "=", vapply(tablas, nrow, integer(1)), "x", vapply(tablas, ncol, integer(1)), collapse = ", "),
        "; columnas de texto: ", sum(vapply(tablas, function(x) sum(vapply(x, is.character, logical(1))), numeric(1))),
        " de ", sum(vapply(tablas, ncol, integer(1))),
        "; archivos: ", paste(names(table(contenido$tipo)), table(contenido$tipo), sep = "=", collapse = ", "),
        if (any(grepl("\\", contenido$original, fixed = TRUE, useBytes = TRUE))) "; rutas con \\", "\n", sep = "")

    expect_gt(length(tablas), 0)
    for (nombre in names(tablas)) {
      tabla <- tablas[[nombre]]
      expect_identical(names(tabla), toupper(names(tabla)), info = paste(etiqueta, nombre))
      # La clave de la entidad que informa, en 2 digitos y en todas las filas
      clave <- gobierno_columnas_clave(tabla, "cnije", tema$modulo, tema$year)$informante
      expect_gt(length(clave), 0)
      expect_true(all(tabla[[clave[1]]] %in% sprintf("%02d", 1:32)), info = paste(etiqueta, nombre))
    }
    texto <- revisar_texto(etiqueta, tablas, mostrar = FALSE)
    expect_false(any(toupper(trimws(texto)) %in% c("", "NA", "N/A", "NO APLICA", "NO APLICABLE", "NULL")),
                 info = paste(etiqueta, "queda una marca"))

    # La descripcion de cada tabla y los catalogos; desde 2020, tambien el diccionario
    indice <- attr(tablas, "indice")
    expect_identical(indice$TABLA, names(tablas), info = etiqueta)
    expect_false(anyNA(indice$CONTENIDO), info = paste(etiqueta, "tabla sin descripcion"))
    revisar_texto(paste(etiqueta, "indice"), indice, mostrar = FALSE)
    if (any(contenido$tipo == "catalogo")) {
      catalogos <- pedir_cnije(tema$year, tema$modulo, tema$base, tabla = "catalogos")
      expect_true(all(contenido$tabla[contenido$tipo == "catalogo"] %in% names(catalogos)), info = etiqueta)
      revisar_texto(paste(etiqueta, "catalogos"), catalogos, mostrar = FALSE)
    }
    if (tema$year >= 2020) {
      diccionario <- pedir_cnije(tema$year, tema$modulo, tema$base, tabla = "diccionario")
      expect_setequal(unique(diccionario$TABLA), names(tablas))
      for (nombre in names(tablas)) {
        expect_setequal(stats::na.omit(diccionario$COLUMNA[diccionario$TABLA == nombre]), names(tablas[[nombre]]))
      }
    }
  }
})

test_that("EN VIVO: el personal de cada edicion es el que publica el INEGI", {
  en_vivo()
  # La serie del comunicado 656/24 y del reporte 43/25. Cada suma sale de una o de dos tablas; hasta
  # 2016 hay que elegir, en cada una, la pregunta con esa clave
  de <- function(tabla, columna, pregunta = NULL, clave = NA) list(tabla = tabla, columna = columna, pregunta = pregunta, clave = clave)
  esperado <- list(
    list(2012, 57255, list(organos_administrativos = de("rec_humo", "TT_PERSO", "CLAS_POA", 36),
                           organos_jurisdiccionales = de("rec_horg", "TT_PERSO", "CLAS_PER", 13))),
    # Magistrados y jueces (1160), y el resto del personal de los organos jurisdiccionales (1210)
    list(2013, 57165, list(recursos_hum = de("rec_humo", "TT_PERSO", "ESTRUCTU", 1260),
                           recursos_hum = de("rec_horg", "TT_PERSO", "ESTRUCTU", c(1160, 1210)))),
    list(2014, 58922, list(estructura_orga_rec_hum = de("per_tsyc", "TT_PERS", "ESTRUCTU", 1120))),
    list(2015, 60536, list(rec_hum = de("per_tsyc", "TT_PERS", "ESTRUCTU", 1120))),
    list(2016, 62152, list(rec_hum = de("per_tsyc", "TT_PERS", "ESTRUCTU", 10401500))),
    list(2017, 64497, list(rec_hum = de("orjurper", "TOTALCA1"), rec_hum = de("oradmper", "TOTALCA1"))),
    list(2018, 65092, list(rec_hum = de("orjurper", "TOTALCA1"), rec_hum = de("oradmper", "TOTALCA1"))),
    list(2019, 66648, list(rec_hum = de("persorgj", "TOTALCA1"), rec_hum = de("persorun", "TOTALCA1"))),
    list(2020, 68624, list(recursos_humanos = de("m1p19", "PAJAPJTT"))),
    list(2021, 70294, list(pers_poder_judic = de("m1s2p11", "PAJAPJTT"))),
    list(2022, 71655, list(rec_huma = de("m1s2p10", "SEXOSTT"))),
    list(2023, 73000, list(rec_huma = de("m1s2p9", "SEXOSTT"))),
    list(2024, 74507, list(rec_huma = de("m1s3p1", "SEXOSTT"))),
    # m1s3p1 suma una persona menos que estas dos
    list(2025, 76066, list(rec_huma = de("m1s3p2", "SEXOSTT"), rec_huma = de("m1s3p28", "SEXOSTT")))
  )
  for (caso in esperado) {
    partes <- caso[[3]]
    suma <- 0
    for (i in seq_along(partes)) {
      parte <- partes[[i]]
      mensajes <- avisos_en_vivo(tabla <- cnije(caso[[1]], "estructura", names(partes)[i], tabla = parte$tabla))
      if (is.null(parte$pregunta)) {
        expect_length(mensajes, 0)
      } else {
        # El aviso nombra la columna que distingue las preguntas
        expect_match(mensajes, paste0("Es el caso de \"", parte$tabla, "\"[.] La columna ", parte$pregunta, " dice a qu\u00e9 pregunta"), all = FALSE)
        tabla <- tabla[tabla[[parte$pregunta]] %in% parte$clave, ]
      }
      suma <- suma + sumar_cnije(tabla, parte$columna)
    }
    cat("[en vivo] ", caso[[1]], ": personal ", suma, "; INEGI: ", caso[[2]], "\n", sep = "")
    expect_equal(suma, caso[[2]], info = caso[[1]])
  }
})

test_that("EN VIVO: los errores de los datos abiertos se corrigen con los microdatos, con aviso", {
  en_vivo()
  # 2011: once columnas con el nombre de otra. Cada una tiene el numero de claves que describe su
  # catalogo
  mensajes <- avisos_en_vivo(funciones <- cnije(2011, "estructura", "ejercicio de funciones", tabla = "ejfn_esp"))
  expect_match(mensajes, "11 columnas de la tabla \"ejfn_esp\" llevan el nombre de otra", all = FALSE)
  expect_identical(nrow(funciones), 663L)
  claves <- vapply(funciones[-1], function(x) length(unique(x[!is.na(x)])), integer(1))
  cat("[en vivo] 2011 ejfn_esp: ", paste(names(claves), claves, sep = "=", collapse = ", "), "\n", sep = "")
  expect_identical(claves[c("EJER_FC", "INF_REGI", "DES_FEG", "EJER_PE", "INF_AREA", "SIS_INFR", "ESTATUS")],
                   c(EJER_FC = 6L, INF_REGI = 6L, DES_FEG = 9L, EJER_PE = 11L, INF_AREA = 7L, SIS_INFR = 9L, ESTATUS = 1L))
  expect_identical(unique(stats::na.omit(funciones$ESTATUS)), 0L, ignore_attr = TRUE)

  # 2012: dos nombres intercambiados
  mensajes <- avisos_en_vivo(comisiones <- cnije(2012, "estructura", "consejo de la judicatura", tabla = "comi_cj"))
  expect_match(mensajes, "los nombres ESTATUS y TT_COMI de la tabla \"comi_cj\" est\u00e1n intercambiados", all = FALSE)
  cat("[en vivo] 2012 comi_cj: ", sum(comisiones$TT_COMI, na.rm = TRUE), " comisiones\n", sep = "")
  expect_setequal(stats::na.omit(unique(comisiones$ESTATUS)), c(0, 2))
  expect_identical(sum(comisiones$TT_COMI, na.rm = TRUE), 125L)

  # 2012: una tabla que perdio sus claves y otra que falta
  mensajes <- avisos_en_vivo(organos <- cnije(2012, "estructura", "jurisdiccionales"))
  expect_match(mensajes, "la tabla \"rec_horg\" perdi\u00f3 las claves", all = FALSE)
  filas <- vapply(organos, nrow, integer(1))
  cat("[en vivo] 2012 organos jurisdiccionales: ", paste(names(filas), filas, sep = "=", collapse = ", "), "\n", sep = "")
  expect_identical(filas, c(e_orga_j = 768L, nom_orga = 67L, rec_horg = 7018L, rec_mato = 9152L, rec_porg = 894L))
  por_sexo <- organos$rec_horg[organos$rec_horg$CLAS_PER %in% 13, ]
  expect_equal(sumar_cnije(por_sexo, "TT_PERSO"), 43373)
  expect_match(attr(organos$rec_porg, "fuente"), "/Cnije/2012/microdatos/.*_dbf[.]zip$")
  expect_match(attr(organos$e_orga_j, "fuente"), "/Cnije/2012/datosabiertos/.*_csv[.]zip$")

  # 2014: los dos temas de justicia alternativa con un archivo que no es el suyo
  expect_length(grep("datos abiertos", avisos_en_vivo(estructura <- cnije(2014, "alternativa", "recursos humanos"))), 0)
  filas <- vapply(estructura, nrow, integer(1))
  cat("[en vivo] 2014 justicia alternativa: ", paste(names(filas), filas, sep = "=", collapse = ", "), "\n", sep = "")
  expect_identical(filas, c(jus_altr = 32L, org_rhum = 9826L))
  expect_match(attr(estructura, "indice")$CONTENIDO, "Justicia Alternativa")
  presupuesto <- pedir_cnije(2014, "alternativa", "recursos presupuestales", tabla = "r_presup")
  expect_identical(nrow(presupuesto), 298L)
  expect_equal(sumar_cnije(presupuesto[presupuesto$ESTRUCTU %in% 5110, ], "TT_PRESU"), 756453596)
  # El de todo el Poder Judicial es otro
  expect_named(pedir_cnije(2014, "estructura", "recursos presupuestales"), "rec_preo")

  # Cuatro catalogos: con el de los microdatos, cada clave de la tabla tiene su descripcion
  esperado <- list(
    list(2012, "estructura", "organos_jurisdiccionales", "rec_horg", "ran_edad", 10L),
    list(2012, "alternativa", "estructura_organizacional", "org_rhum", "clas_per", 7L),
    list(2015, "alternativa", "estructura_org_rec_hum", "org_rhum", "ran_edad", 8L),
    list(2016, "estructura", "admin_archivos", NULL, "estatus", 3L)
  )
  for (caso in esperado) {
    etiqueta <- paste(caso[[1]], caso[[3]], caso[[5]])
    catalogo <- pedir_cnije(caso[[1]], caso[[2]], caso[[3]], tabla = "catalogos")[[caso[[5]]]]
    cat("[en vivo] ", etiqueta, ": ", nrow(catalogo), " claves\n", sep = "")
    expect_identical(nrow(catalogo), caso[[6]], info = etiqueta)
    expect_false(anyNA(catalogo[[2]]), info = etiqueta)
    if (!is.null(caso[[4]])) {
      claves <- pedir_cnije(caso[[1]], caso[[2]], caso[[3]], tabla = caso[[4]])[[toupper(caso[[5]])]]
      expect_true(all(stats::na.omit(unique(claves)) %in% catalogo[[1]]), info = etiqueta)
    }
  }
})

test_that("EN VIVO: las cuatro tablas que estan mal en los dos formatos salen con su aviso", {
  en_vivo()
  # Si una deja de traer el error, el aviso no sale y esta prueba falla: hay que quitarla de la
  # ayuda y de la vineta
  esperado <- list(
    list("penal", "causas penales en existencia", "caup_pen", 381181L, 3036L, "Michoac\u00e1n, Puebla y Tlaxcala"),
    list("estructura", "defensor\u00eda", "re_hu_dp", 7455L, 97L,
         "Coahuila, Chiapas, Chihuahua, Durango, Guerrero, Quintana Roo y Veracruz")
  )
  for (caso in esperado) {
    mensajes <- avisos_en_vivo(tabla <- cnije(2016, caso[[1]], caso[[2]], tabla = caso[[3]]))
    expect_match(mensajes, paste0(
      "publica dos veces ", format(caso[[5]], big.mark = ","), " filas de \"", caso[[3]], "\", de ", caso[[6]], "[.] Qu\u00edtalas con unique[(][)]"
    ), all = FALSE)
    sin_repetir <- unique(tabla)
    cat("[en vivo] 2016 ", caso[[3]], ": ", nrow(tabla), " filas, ", nrow(sin_repetir), " distintas\n", sep = "")
    expect_identical(c(nrow(tabla), nrow(sin_repetir)), c(caso[[4]], caso[[4]] - caso[[5]]))
  }
  # En 2017, los totales de presuorg son los de otras dos tablas del tema y, con los no
  # especificados, el presupuesto que publica el INEGI: 31,512.8 millones de pesos
  mensajes <- avisos_en_vivo(presupuesto <- cnije(2017, "estructura", "recursos presupuestales"))
  expect_match(mensajes, "contenido cambiado las tablas \"preorjur\" y \"presuorg\"", all = FALSE)
  por_clave <- function(tabla, columna) {
    vapply(split(presupuesto[[tabla]], presupuesto[[tabla]][[columna]]), sumar_cnije, numeric(1), columna = "TOTALPR1")
  }
  organos <- por_clave("presuorg", "TIPO_ORJ")
  cat("[en vivo] 2017 presuorg: ", paste(names(organos), organos, sep = "=", collapse = ", "), "\n", sep = "")
  expect_equal(organos[["1"]], sumar_cnije(presupuesto$presujur, "TOTALPR1"))
  expect_equal(organos[["2"]], sumar_cnije(presupuesto$presuadm, "TOTALPR1"))
  expect_equal(round(sum(organos) / 1e6, 1), 31512.8)
  expect_equal(sum(por_clave("preorjur", "ORG_JUAD")), organos[["1"]])
})

test_that("EN VIVO: las listas de municipios se unen y conservan los delitos de cada entidad", {
  en_vivo()
  # Edicion, modulo, tema, las dos partes, filas de la lista unida, suma de la columna completa y
  # sin el desglose, y la entidad en la que las partes del INEGI no cuadran, con su diferencia
  esperado <- list(
    list(2017, "penal", "ingresos", c("delitgeo", "degeocom"), 327360L, c(167014, 135327), NULL),
    list(2017, "adolescentes", "ingresos", c("condugeo", "concomge"), 325808L, c(7356, 5879), NULL),
    list(2018, "penal", "ingresos", c("delitgeo", "degeocom"), 410850L, c(239210, 165156), NULL),
    list(2018, "adolescentes", "ingresos", c("condugeo", "concomge"), 409059L, c(9741, 6183), NULL),
    list(2019, "penal", "geogr\u00e1ficas", c("caracgeo", "carageoa"), 411180L, c(275980, 189230), c("24" = -4)),
    list(2019, "adolescentes", "geogr\u00e1ficas", c("ocurrdel", "comocrde"), 411510L, c(7897, 5097), NULL),
    list(2020, "penal", "geogr\u00e1ficas", c("m2p142", "m2p142a"), 416955L, c(325174, 221289), NULL),
    list(2020, "adolescentes", "geogr\u00e1ficas", c("m3p136", "m3p136a"), 415635L, c(9060, 5779), NULL),
    list(2021, "penal", "geogr\u00e1ficas", c("m2s8p1", "m2s8p1_a"), 454587L, c(288450, 198132), NULL),
    list(2021, "adolescentes", "geogr\u00e1ficas", c("m3s8p1", "m3s8p1_a"), 457749L, NULL, c("30" = 21))
  )
  for (caso in esperado) {
    partes <- caso[[4]]
    etiqueta <- paste(caso[[1]], partes[1])
    mensajes <- avisos_en_vivo(lista <- cnije(caso[[1]], caso[[2]], caso[[3]], tabla = partes[1]))
    expect_length(mensajes, 2)
    expect_match(mensajes[1], paste0("cnije[(][)] las une: \"", partes[1], "\" y \"", partes[2], "\", en \"", partes[1], "\""))
    delito <- grep("^(DELITOS|TIPDELIT(_[A-Z])?|TIPODELI|COND_ANT)$", names(lista), value = TRUE)
    expect_match(mensajes[2], paste0("algunas claves de ", delito, " vienen con su total y con su desglose: 20600 es la suma de 20601 a 20699"))
    expect_identical(nrow(lista), caso[[5]], info = etiqueta)
    cifras <- c(sumar_cnije(lista, "TOTALCA1"), sumar_cnije(lista[grepl("(00|999)$", lista[[delito]]), ], "TOTALCA1"))
    cat("[en vivo] ", etiqueta, ": ", nrow(lista), " filas; ", cifras[1], " delitos con el desglose y ", cifras[2], " sin el\n", sep = "")
    if (!is.null(caso[[6]])) {
      expect_equal(cifras, caso[[6]], info = etiqueta)
    }
    # Cada municipio y delito, una vez
    municipio <- grep("^UBIC", names(lista), value = TRUE)
    expect_identical(anyDuplicated(lista[c(municipio, delito)]), 0L, info = etiqueta)
    # Cada entidad conserva lo que dice la primera tabla del INEGI
    tema <- gobierno_elegir_tema("cnije", caso[[1]], caso[[2]], caso[[3]])
    contenido <- gobierno_contenido(ruta_cache(tema$url), "csv", "cnije")
    extraido <- gobierno_extraer(ruta_cache(tema$url), contenido[contenido$tipo == "datos" & contenido$tabla == partes[1], ])
    publicada <- gobierno_leer_tabla(extraido$archivos, "csv", "cnije")
    unlink(extraido$carpeta, recursive = TRUE)
    por_entidad <- function(tabla) {
      entidades <- sprintf("%02d", as.integer(tabla[[1]]))
      vapply(split(tabla, entidades), sumar_cnije, numeric(1), columna = "TOTALCA1")
    }
    diferencia <- por_entidad(lista) - por_entidad(publicada)
    expect_equal(diferencia[diferencia != 0], caso[[7]] %||% stats::setNames(numeric(), character()), info = etiqueta)
    # La segunda parte no se pide aparte
    expect_error(pedir_cnije(caso[[1]], caso[[2]], caso[[3]], tabla = partes[2]), "no se pide aparte")
  }
})

test_that("EN VIVO: se avisa de las claves con desglose de dos y tres cifras y de los delitos en columnas", {
  en_vivo()
  mensajes <- avisos_en_vivo(autos <- cnije(2019, "penal", "actos procesales", tabla = "autovinc"))
  expect_match(mensajes, "algunas claves de AUTOPROC vienen con su total y con su desglose: 200 incluye a 201")
  por_clave <- vapply(split(autos, autos$AUTOPROC), sumar_cnije, numeric(1), columna = "TOTALCA1")
  # Una fila con el total, entre las categorias, como dice la ayuda
  expect_equal(por_clave[["300"]], sum(por_clave[c("100", "200", "999")]))

  mensajes <- avisos_en_vivo(materiales <- cnije(2020, "estructura", "recursos materiales"))
  expect_match(mensajes, "^En \"m1p45\" y \"m1p47\", algunas claves de ORGANISM_A .*: 10 es la suma de 11 a 19", all = FALSE)
  por_clave <- vapply(split(materiales$m1p47, materiales$m1p47$ORGANISM_A), sumar_cnije, numeric(1), columna = "EQINFO1")
  cat("[en vivo] 2020 m1p47: ", paste(names(por_clave), por_clave, sep = "=", collapse = ", "), "\n", sep = "")
  expect_equal(por_clave[["10"]], sum(por_clave[c("11", "12", "19")]))

  # De 2022 a 2024, las columnas de un desglose son las que tienen un nivel mas en su descripcion
  esperado <- c(`2022` = 258951, `2023` = 282919, `2024` = 291230)
  for (year in names(esperado)) {
    mensajes <- avisos_en_vivo(delitos <- cnije(as.numeric(year), "penal", "geogr\u00e1ficas", tabla = "m2pcp"))
    expect_match(mensajes, "cada delito es una columna, y algunas son el desglose de otras: DELIT12 es la suma de DELIT13 a DELIT18")
    diccionario <- pedir_cnije(as.numeric(year), "penal", "geogr\u00e1ficas", tabla = "diccionario")
    columnas <- diccionario$COLUMNA[grepl("^DELIT", diccionario$COLUMNA) & !grepl(" - .* - ", diccionario$DESCRIPCION)]
    expect_length(columnas, 69)
    suma <- sum(vapply(columnas, function(columna) sumar_cnije(delitos, columna), numeric(1)))
    cat("[en vivo] ", year, " m2pcp: ", suma, " delitos sin el desglose\n", sep = "")
    expect_equal(suma, esperado[[year]])
  }
})

test_that("EN VIVO: los ejemplos de la ayuda y de la vineta dan lo que se documenta", {
  en_vivo()
  recursos <- pedir_cnije(year = 2025, modulo = "estructura", tema = "recursos humanos")
  expect_length(recursos, 42)
  expect_match(attr(recursos, "fuente"), "/programas/cnije/2025/")
  expect_equal(sumar_cnije(recursos$m1s3p2, "SEXOSTT"), 50365)
  dos <- pedir_cnije(2025, "estructura", "recursos humanos", estado = c("Jalisco", "Yucat\u00e1n"))
  expect_identical(names(dos), names(recursos))
  expect_setequal(dos$m1s3p2$CVEGEO, c("14", "31"))
  expect_named(pedir_cnije(2025, "estructura", "recursos humanos", tabla = c("m1s3p1", "m1s3p2")), c("m1s3p1", "m1s3p2"))

  # Las causas de cada entidad y los delitos de cada municipio
  causas <- pedir_cnije(2025, "penal", "ingresos", tabla = "m2s2p2")
  expect_identical(nrow(causas), 32L)
  expect_equal(sumar_cnije(causas, "COMINCTT"), 249136)
  mensajes <- avisos_en_vivo(delitos <- cnije(2025, "penal", "caracter\u00edsticas geogr\u00e1ficas", tabla = "m2pcp"))
  expect_match(mensajes, "algunas claves de TIPDELIT_D vienen con su total y con su desglose")
  delitos <- delitos[grepl("(00|999)$", delitos$TIPDELIT_D), ]
  cat("[en vivo] 2025 m2pcp: ", sumar_cnije(delitos, "TOTALCA1"), " delitos sin el desglose\n", sep = "")
  expect_equal(sumar_cnije(delitos, "TOTALCA1"), 296558)
  expect_match(paste0(delitos$CVE_ENT, delitos$MUNICVE1), "^(0[1-9]|[12][0-9]|3[0-2])[0-9]{3}$")

  # El mismo nombre de tabla, con otra pregunta en la edicion siguiente
  personal <- function(year, tabla) sumar_cnije(pedir_cnije(year, "estructura", "recursos humanos", tabla = tabla), "SEXOSTT")
  expect_equal(c(personal(2022, "m1s2p10"), personal(2023, "m1s2p10")), c(71655, 51870))
  indice <- pedir_cnije(2023, "estructura", "recursos humanos", tabla = "indice")
  expect_identical(indice$TABLA[grepl("seg\u00fan tipo de \u00f3rgano", indice$CONTENIDO)], "m1s2p9")

  # Las 12 preguntas de rec_horg (2016), con su catalogo
  organos <- pedir_cnije(2016, "estructura", "recursos humanos", tabla = "rec_horg")
  catalogos <- pedir_cnije(2016, "estructura", "recursos humanos", tabla = "catalogos")
  expect_length(unique(organos$ESTRUCTU), 12)
  expect_true(all(organos$ESTRUCTU %in% catalogos$estructu$ESTRUCTU))
  expect_match(catalogos$estructu$DESCRIP[catalogos$estructu$ESTRUCTU == 10401700], "seg\u00fan cargo y sexo")
  expect_equal(c(sumar_cnije(organos, "TT_PERSO"), sumar_cnije(organos[organos$ESTRUCTU == 10401700, ], "TT_PERSO")), c(297985, 45864))

  # Mujeres entre las personas magistradas y juzgadoras
  catalogos <- pedir_cnije(2025, "estructura", "recursos humanos", tabla = "catalogos")
  personas <- recursos$m1s3p2[recursos$m1s3p2$CARFUNDE_F %in% c(1, 2), ]
  cat("[en vivo] personas magistradas y juzgadoras: ", sum(personas$SEXOSTT), "; mujeres: ", sum(personas$SEXOS2), "\n", sep = "")
  expect_identical(c(sum(personas$SEXOSTT), sum(personas$SEXOS2)), c(5072L, 2261L))
  expect_identical(nrow(merge(personas, catalogos$cve_ent, by = c("CVEGEO", "CVE_ENT"))), 64L)
})
