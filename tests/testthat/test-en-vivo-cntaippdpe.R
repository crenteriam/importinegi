# Pruebas en vivo de cntaippdpe(): descargan archivos reales del INEGI. Solo corren
# con IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# El 26 de diciembre de 2026 se leyeron los 186 zip de datos abiertos y sus 1,297
# tablas con otro programa, desde un navegador. Estas pruebas leen los archivos con
# el paquete: el tema mas pequeno de cada modulo y edicion (18 descargas), los
# recursos de revision y las listas de sujetos obligados de las seis ediciones, las
# tablas con municipios y coordenadas, las que repiten sus totales y los ejemplos de
# la ayuda y de la vineta. Comparan el resultado con las cifras que se obtuvieron ese
# dia; las de las ediciones 2019 a 2023 coinciden ademas con los tabulados o con el
# reporte de resultados del INEGI.
#
# La lectura de los 186 temas se hace con data-raw/fidelidad.R (opcion "revision"
# de la misma tarea, con el valor gobierno:cntaippdpe).
#
# Las tablas traen nombres, telefonos y correos de los organismos y de personas
# servidoras publicas: aqui no se escribe ningun valor de texto en el registro.

pedir_cntaippdpe <- function(...) suppressMessages(cntaippdpe(...))

test_that("EN VIVO: cntaippdpe() lee el tema mas pequeno de cada modulo y edicion", {
  en_vivo()
  # Tablas de cada tema y sus filas
  temas <- list(
    list(2016, "estructura", "rec_presupuestal", c(rec_pres = 352L)),
    list(2016, "garantia", "denuncias_actos", c(den_acom = 64L)),
    list(2016, "sujetos", "sujetos_obligado", c(sujeobli = 1259L)),
    list(2017, "estructura", "solicitu_tramite", c(solitram = 32L)),
    list(2017, "garantia", "denuncias_actos", c(denu_act = 32L)),
    list(2017, "sujetos", "clasif_info_suj", c(expedcla = 512L, resolcom = 544L)),
    list(2019, "estructura", "cultura_transp", c(lisinstr = 54L, mategobi = 64L)),
    list(2019, "garantia", "denuncias_actos", c(denu_act = 32L)),
    list(2019, "sujetos", "transp_proactiva", c(sujoblti = 448L)),
    list(2020, "estructura", "marco_regulatorio", c(m1p104 = 256L, m1prin7 = 32L)),
    list(2020, "garantia", "denuncias_actos_omisiones", c(m2p40 = 128L, m2prin5 = 32L)),
    list(2020, "sujetos", "indice_expe_clasi_reservados", c(m3p19 = 544L)),
    list(2021, "estructura", "plataforma_nacional_transpa", c(m1s8p1 = 32L, m1s8p2 = 96L, m1s8p3 = 544L)),
    list(2021, "garantia", "denun_acto_omisi", c(m2s5p1 = 32L, m2s5p2 = 128L)),
    list(2021, "sujetos", "indice_exped_clasreserv", c(m3s6p1 = 544L)),
    list(2023, "estructura", "consejo_consultivo", c(m1s1p1 = 32L, m1s1p2 = 32L, m1s1p3 = 83L, m1s1p4 = 32L, m1s1p5 = 32L)),
    list(2023, "garantia", "denun_acto_omisi", c(m2s5p1 = 32L, m2s5p2 = 576L)),
    list(2023, "sujetos", "indice_exped_clasreserv", c(m3s6p1 = 544L))
  )
  for (caso in temas) {
    year <- caso[[1]]
    modulo <- caso[[2]]
    filas <- caso[[4]]
    etiqueta <- paste(year, modulo, caso[[3]])
    tablas <- tryCatch(pedir_cntaippdpe(year, modulo, caso[[3]]), error = function(e) e)
    expect_false(inherits(tablas, "error"), info = paste(etiqueta, if (inherits(tablas, "error")) conditionMessage(tablas)))
    if (inherits(tablas, "error")) {
      cat("[en vivo] ", etiqueta, ": ERROR ", conditionMessage(tablas), "\n", sep = "")
      next
    }
    tema <- gobierno_elegir_tema("cntaippdpe", year, modulo, caso[[3]])
    contenido <- gobierno_contenido(ruta_cache(tema$url), tema$formato, "cntaippdpe")
    cat("[en vivo] ", etiqueta, " (", tema$tamano, "): ",
        paste0(names(tablas), "=", vapply(tablas, nrow, integer(1)), "x", vapply(tablas, ncol, integer(1)), collapse = ", "),
        "; columnas de texto: ", sum(vapply(tablas, function(x) sum(vapply(x, is.character, logical(1))), numeric(1))),
        " de ", sum(vapply(tablas, ncol, integer(1))),
        "; archivos: ", paste(names(table(contenido$tipo)), table(contenido$tipo), sep = "=", collapse = ", "),
        if (any(grepl("\\", contenido$original, fixed = TRUE, useBytes = TRUE))) "; rutas con \\", "\n", sep = "")

    expect_setequal(names(tablas), names(filas))
    expect_identical(vapply(tablas, nrow, integer(1))[names(filas)], filas, info = etiqueta)
    for (nombre in names(tablas)) {
      tabla <- tablas[[nombre]]
      expect_identical(names(tabla), toupper(names(tabla)), info = paste(etiqueta, nombre))
      # La primera columna es la clave de la entidad del organismo, en 2 digitos. En
      # estos temas estan las 32
      expect_identical(names(tabla)[1], if (year >= 2020) "ENTIDAD_A" else "ENTIDAD", info = paste(etiqueta, nombre))
      expect_setequal(tabla[[1]], sprintf("%02d", 1:32))
      if (year == 2023) {
        expect_identical(tabla$ENTICVE1, tabla$ENTIDAD_A, info = paste(etiqueta, nombre))
      }
    }
    texto <- revisar_texto(etiqueta, tablas, mostrar = FALSE)
    expect_false(any(toupper(trimws(texto)) %in% c("", "NA", "N/A", "NO APLICA", "NO APLICABLE", "NULL")),
                 info = paste(etiqueta, "queda una marca"))

    # El catalogo de entidades tiene las 32, con la clave de las tablas
    catalogos <- pedir_cntaippdpe(year, modulo, caso[[3]], tabla = "catalogos")
    revisar_texto(paste(etiqueta, "catalogos"), catalogos)
    entidades <- catalogos[[if (year >= 2020) "entidad_a" else "entidad"]]
    expect_true(all(sprintf("%02d", 1:32) %in% entidades[[1]]), info = etiqueta)
    nombres <- entidades$DESCRIP[match(c("09", "15", "16", "19", "31"), entidades[[1]])]
    expect_identical(nombres, c(if (year == 2016) "Distrito Federal" else "Ciudad de M\u00e9xico", "M\u00e9xico",
                                "Michoac\u00e1n de Ocampo", "Nuevo Le\u00f3n", "Yucat\u00e1n"), info = etiqueta)

    # La descripcion de cada tabla sale del indice y, hasta 2019, del diccionario
    indice <- attr(tablas, "indice")
    expect_identical(indice$TABLA, names(tablas), info = etiqueta)
    expect_false(anyNA(indice$CONTENIDO), info = paste(etiqueta, "tabla sin descripcion"))
    expect_true(all(nchar(indice$CONTENIDO) > 20), info = etiqueta)
    revisar_texto(paste(etiqueta, "indice"), indice)
    if (year >= 2020) {
      diccionario <- pedir_cntaippdpe(year, modulo, caso[[3]], tabla = "diccionario")
      expect_setequal(unique(diccionario$TABLA), names(tablas))
      revisar_texto(paste(etiqueta, "diccionario"), diccionario)
      for (nombre in names(tablas)) {
        expect_setequal(diccionario$COLUMNA[diccionario$TABLA == nombre], names(tablas[[nombre]]))
      }
    } else {
      expect_error(suppressWarnings(pedir_cntaippdpe(year, modulo, caso[[3]], tabla = "diccionario")),
                   "no es una tabla", info = etiqueta)
    }
  }
})

test_that("EN VIVO: los recursos de revision recibidos son los que publica el INEGI", {
  en_vivo()
  esperado <- list(
    list(2017, "recursos de revisi\u00f3n", "recu_rec", "INGRERTT", 33049),
    list(2019, "recursos de revisi\u00f3n", "recu_rec", "INGRERTT", 33031),
    list(2020, "medios de impugnaci\u00f3n", "m2p16", "INGRERTT", 73753),
    list(2021, "medios de impugnaci\u00f3n", "m2s3p1", "INGRERTT", 34539),
    list(2023, "medios de impugnaci\u00f3n", "m2s3p1", "TINGRETT", 72519)
  )
  for (caso in esperado) {
    tabla <- pedir_cntaippdpe(caso[[1]], "garantia", caso[[2]], tabla = caso[[3]])
    # La de 2019 trae ademas una fila por entidad para la materia "No especificado",
    # casi siempre sin dato
    recursos <- sum(tabla[[caso[[4]]]], na.rm = TRUE)
    cat("[en vivo] ", caso[[1]], " ", caso[[3]], ": ", nrow(tabla), " filas; recursos: ", recursos, "\n", sep = "")
    expect_equal(recursos, caso[[5]], info = paste(caso[[1]], caso[[3]]))
    expect_setequal(tabla[[1]], sprintf("%02d", 1:32))
  }
  # En 2016 estan en tres de las preguntas que reune la tabla
  mensajes <- avisos(recibidos <- cntaippdpe(2016, "garantia", "recursos de revisi\u00f3n", tabla = "rev_reci"))
  expect_length(mensajes, 1)
  expect_match(mensajes, "Es el caso de \"rev_reci\"[.]")
  totales <- vapply(split(recibidos$TT_REREC, recibidos$ESTRUCTU), sum, numeric(1), na.rm = TRUE)
  cat("[en vivo] 2016 rev_reci: ", nrow(recibidos), " filas; recursos por pregunta: ",
      paste(names(totales), totales, sep = "=", collapse = ", "), "\n", sep = "")
  expect_equal(unname(totales[c("20301000", "20301100", "20301200")]), rep(17939, 3))
  expect_equal(sum(totales), 3 * 17939)
})

test_that("EN VIVO: las listas de sujetos obligados estan completas y se unen como dice la documentacion", {
  en_vivo()
  esperado <- list(
    list(2017, "garantia", "competencias", "seobliga", 7261L), list(2017, "sujetos", "sujetos_obligado", "suje_obl", 6269L),
    list(2019, "garantia", "competencias", "seobliga", 7708L), list(2019, "sujetos", "sujetos_obligado", "suje_obl", 6988L),
    list(2020, "garantia", "competencia", "m2p1a", 7597L), list(2020, "sujetos", "sujetos obligados", "m3p1a", 6942L),
    list(2021, "garantia", "competencia", "m2s1p1a", 7708L), list(2021, "sujetos", "sujetos obligados", "m3s1p1a", 7089L),
    list(2023, "garantia", "competencia", "m2s1p1a", 7967L), list(2023, "sujetos", "sujetos obligados", "m3s1p1a", 7128L),
    list(2023, "sujetos", "unidad de transparencia", "m3s4p1cp", 6572L)
  )
  for (caso in esperado) {
    tabla <- pedir_cntaippdpe(caso[[1]], caso[[2]], caso[[3]], tabla = caso[[4]])
    cat("[en vivo] ", caso[[1]], " ", caso[[4]], ": ", nrow(tabla), " filas x ", ncol(tabla), " columnas\n", sep = "")
    expect_identical(nrow(tabla), caso[[5]], info = paste(caso[[1]], caso[[4]]))
    expect_setequal(tabla[[1]], sprintf("%02d", 1:32))
    # En las dos listas de 2019, una institucion de Colima trae un signo donde iba un
    # apostrofo ("DONAMOR?S", con el signo invertido): el archivo no dice cual era
    revisar_texto(paste(caso[[1]], caso[[4]]), tabla, sin_arreglo = as.integer(caso[[1]] == 2019), mostrar = FALSE)
  }
  # La clave que da cada organismo a sus sujetos obligados (2023). La segunda lista
  # trae ademas una fila por entidad sin sujeto obligado
  sujetos <- pedir_cntaippdpe(2023, "sujetos", "sujetos obligados", tabla = "m3s1p1a")
  unidades <- pedir_cntaippdpe(2023, "sujetos", "unidad de transparencia", tabla = "m3s4p1cp")
  expect_type(sujetos$INTEGRA1, "character")
  expect_type(unidades$INTEGRA1, "character")
  sin_sujeto <- unidades$NOMBRE1 %in% c("NO ESPECIFICADO", "NO IDENTIFICADO")
  expect_identical(sum(sin_sujeto), 32L)
  expect_identical(is.na(unidades$INTEGRA1) | unidades$INTEGRA1 == "NO IDENTIFICADO", sin_sujeto)
  unidades <- unidades[!sin_sujeto, ]
  claves <- function(tabla) unique(paste(tabla$ENTIDAD_A, tabla$INTEGRA1))
  comunes <- sum(claves(unidades) %in% claves(sujetos))
  unidas <- merge(sujetos, unidades, by = c("ENTIDAD_A", "INTEGRA1"))
  cat("[en vivo] 2023: claves de m3s4p1cp: ", length(claves(unidades)), "; tambien en m3s1p1a: ", comunes, "; filas unidas: ", nrow(unidas), "\n", sep = "")
  expect_identical(length(claves(sujetos)), 7118L)
  expect_identical(length(claves(unidades)), 6528L)
  expect_identical(comunes, 6513L)
  expect_identical(nrow(unidas), 6545L)
})

test_that("EN VIVO: las tablas que repiten sus totales son las que dicen la ayuda y la vineta", {
  en_vivo()
  # 2016: las mismas personas, en siete preguntas
  mensajes <- avisos(personal <- cntaippdpe(2016, "estructura", "recursos humanos", tabla = "rec_hum"))
  expect_length(mensajes, 1)
  expect_match(mensajes, "Es el caso de \"rec_hum\"[.] .* el cat\u00e1logo \"estructu\" la describe")
  expect_identical(nrow(personal), 8519L)
  totales <- vapply(split(personal$TT_PERSO, personal$ESTRUCTU), sum, numeric(1), na.rm = TRUE)
  cat("[en vivo] 2016 rec_hum: personas por pregunta: ", paste(names(totales), totales, sep = "=", collapse = ", "), "\n", sep = "")
  expect_equal(unname(totales[totales > 0]), rep(1435, 7))
  expect_equal(totales[["10200800"]], 1435)
  # Las cantidades que faltan vienen vacias, y otra columna dice por que
  catalogos <- pedir_cntaippdpe(2016, "estructura", "recursos humanos", tabla = "catalogos")
  expect_true("10200800" %in% as.character(catalogos$estructu[[1]]))
  expect_true(all(is.na(personal$TT_PERSO[!is.na(personal$EST_PERS)])))
  # 2017 y 2019: una fila de total entre las categorias, sin mensaje
  esperado <- c("2017" = 1583, "2019" = 1823)
  for (year in c(2017, 2019)) {
    expect_length(avisos(personal <- cntaippdpe(year, "estructura", "recursos humanos", tabla = "perso_og")), 0)
    expect_type(personal$TOTALCA1, "integer")
    expect_equal(sum(personal$TOTALCA1[personal$SEXO == 3]), esperado[[as.character(year)]], info = paste(year, "total"))
    expect_equal(sum(personal$TOTALCA1[personal$SEXO != 3], na.rm = TRUE), esperado[[as.character(year)]], info = paste(year, "por sexo"))
    catalogos <- pedir_cntaippdpe(year, "estructura", "recursos humanos", tabla = "catalogos")
    expect_identical(tolower(catalogos$sexo$DESCRIP[catalogos$sexo$SEXO == 3]), "total", info = paste(year, "catalogo"))
  }
})

test_that("EN VIVO: las claves de municipio y las coordenadas son texto, como las publica el INEGI", {
  en_vivo()
  # Tablas de 2023 con la clave del municipio: filas y claves
  esperado <- list(
    list("estructura", "estructura organizacional", "m1s3p1cp1", 32L, 32L),
    list("estructura", "archivos", "m1s7p3", 64L, 28L),
    list("estructura", "archivos", "m1s7p3cp3", 37L, 28L),
    list("garantia", "competencia", "m2s1p4cp", 138L, 110L)
  )
  for (caso in esperado) {
    tabla <- pedir_cntaippdpe(2023, caso[[1]], caso[[2]], tabla = caso[[3]])
    claves <- grepl("^[0-9]{3}$", tabla$MUNICVE1)
    cat("[en vivo] 2023 ", caso[[3]], ": ", nrow(tabla), " filas, ", sum(claves), " con clave de municipio, ",
        sum(is.na(tabla$MUNICVE1)), " con NA\n", sep = "")
    expect_identical(nrow(tabla), caso[[4]], info = caso[[3]])
    expect_identical(sum(claves), caso[[5]], info = caso[[3]])
    if ("LATITUD1" %in% names(tabla)) {
      expect_identical(sum(grepl("^[0-9]+[.][0-9]+$", tabla$LATITUD1)), caso[[5]], info = caso[[3]])
      expect_identical(sum(grepl("^-[0-9]+[.][0-9]+$", tabla$LONGITU1)), caso[[5]], info = caso[[3]])
    }
  }
  # En 2020, con dos puntos en lugar del punto; una quedo sin separador
  y2020 <- pedir_cntaippdpe(2020, "estructura", "archivos", tabla = "m1p107")
  expect_identical(c(sum(grepl("^[0-9]+:[0-9]+$", y2020$LATITUD1)), sum(is.na(y2020$LATITUD1))), c(31L, 32L))
  expect_identical(c(sum(grepl("^-[0-9]+:[0-9]+$", y2020$LONGITU1)), sum(is.na(y2020$LONGITU1))), c(31L, 32L))
  y2021 <- pedir_cntaippdpe(2021, "estructura", "archivos", tabla = "m1s7p3")
  expect_identical(c(sum(grepl("^[0-9]+[.][0-9]+$", y2021$LATITUD1)), sum(is.na(y2021$LATITUD1))), c(33L, 31L))
})

test_that("EN VIVO: los ejemplos de la ayuda y de la vineta dan lo que se documenta", {
  en_vivo()
  medios <- pedir_cntaippdpe(year = 2023, modulo = "garantia", tema = "medios de impugnaci\u00f3n")
  expect_match(attr(medios, "fuente"), "/programas/cntaippdpe/2023/")
  recibidos <- medios$m2s3p1
  expect_identical(nrow(recibidos), 64L)
  por_entidad <- aggregate(TINGRETT ~ ENTIDAD_A, data = recibidos, FUN = sum)
  expect_identical(nrow(por_entidad), 32L)
  catalogos <- pedir_cntaippdpe(2023, "garantia", "medios de impugnaci\u00f3n", tabla = "catalogos")
  con_nombre <- merge(por_entidad, catalogos$entidad_a, by = "ENTIDAD_A")
  expect_identical(nrow(con_nombre), 32L)
  expect_false(anyNA(con_nombre$DESCRIP))
  dos <- pedir_cntaippdpe(2023, "garantia", "medios de impugnaci\u00f3n", estado = c("Jalisco", "Nuevo Le\u00f3n"))
  expect_identical(names(dos), names(medios))
  expect_identical(dos$m2s3p1$ENTIDAD_A, c("14", "14", "19", "19"))
  expect_equal(sum(dos$m2s3p1$TINGRETT), sum(recibidos$TINGRETT[recibidos$ENTIDAD_A %in% c("14", "19")]))

  recursos <- pedir_cntaippdpe(2023, "estructura", "estructura organizacional", tabla = c("m1s3p3", "m1s3p16"))
  expect_named(recursos, c("m1s3p3", "m1s3p16"))
  expect_identical(vapply(recursos, nrow, integer(1)), c(m1s3p3 = 32L, m1s3p16 = 32L))
  expect_equal(sum(recursos$m1s3p16$PRESUP3), 1290424825)
  expect_equal(sum(recursos$m1s3p3$SEXOSTT), 1794)

  # "NSS" se conserva y su columna queda como texto
  con_nss <- vapply(medios, function(tabla) {
    sum(vapply(tabla, function(x) is.character(x) && any(x %in% "NSS"), logical(1)))
  }, numeric(1))
  cat("[en vivo] 2023 medios de impugnacion: columnas con NSS: ", sum(con_nss), " de ", sum(vapply(medios, ncol, integer(1))), "\n", sep = "")
})
