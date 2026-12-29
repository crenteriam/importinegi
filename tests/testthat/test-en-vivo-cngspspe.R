# Pruebas en vivo de cngspspe(): descargan archivos reales del INEGI. Solo corren con
# IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# El 28 y el 29 de diciembre de 2026 se leyeron los 467 zip en CSV, los 361 en DBF y sus 3,460
# tablas, desde un navegador, con otro programa y con el paquete. Estas pruebas leen el
# tema mas pequeno de cada modulo y edicion (53 descargas), el personal de las diez
# ediciones, las tablas que la funcion corrige, las listas de municipios que une, las que
# traen totales con su desglose, el medio ambiente y los ejemplos de la ayuda y de la
# vineta. Comparan el resultado con las cifras que se obtuvieron ese dia; las del personal
# y las de presuntos delitos, tambien con las que publica el INEGI.
#
# La serie esta cerrada: si algo cambia, es porque el INEGI corrigio sus archivos. La
# lectura de los 468 temas se hace con data-raw/fidelidad.R (opcion "revision" de la misma
# tarea, con el valor gobierno:cngspspe).
#
# Algunas tablas traen nombres, cargos y domicilios de oficinas y de personas servidoras
# publicas: aqui no se escribe ningun valor de texto en el registro.

pedir_cngspspe <- function(...) suppressMessages(cngspspe(...))

# Suma de una columna de cantidades: las siglas no cuentan
sumar_cngspspe <- function(tabla, columna) sum(suppressWarnings(as.numeric(tabla[[columna]])), na.rm = TRUE)

test_that("EN VIVO: cngspspe() lee el tema mas pequeno de cada modulo y edicion", {
  en_vivo()
  temas <- gobierno_temas("cngspspe")
  grupos <- split(temas, paste(temas$year, match(temas$modulo, gobierno_modulos("cngspspe")$modulo)))
  expect_length(grupos, 53)
  todas <- sprintf("%02d", 1:32)
  # Las trece tablas que ningun diccionario describe: su contenido es NA en el indice
  sin_descripcion <- c("capa_ant", "peredad", "infgegeo", "recltiff", "elemenpr", "partcopl", "aregesco", "terdenun", "viocivil",
                       "mun_foto", "entidad1", "arrestos", "norinadm")
  for (grupo in grupos) {
    tema <- grupo[which.min(grupo$bytes), ]
    etiqueta <- paste(tema$year, tema$modulo, tema$base)
    tablas <- tryCatch(pedir_cngspspe(tema$year, tema$modulo, tema$base), error = function(e) e)
    expect_false(inherits(tablas, "error"), info = paste(etiqueta, if (inherits(tablas, "error")) conditionMessage(tablas)))
    if (inherits(tablas, "error")) {
      cat("[en vivo] ", etiqueta, ": ERROR ", conditionMessage(tablas), "\n", sep = "")
      next
    }
    contenido <- gobierno_contenido(ruta_cache(tema$url), tema$formato, "cngspspe")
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
      # La clave de la entidad que informa, en 2 digitos. Dos tablas de 2017 traen ademas filas
      # completamente vacias (135 en tr_spe17m4_p4 y 35 en ofic_gc)
      clave <- gobierno_columnas_clave(tabla, "cngspspe", tema$modulo, tema$year)$informante
      expect_gt(length(clave), 0)
      informa <- tabla[[clave[1]]][rowSums(!is.na(tabla)) > 0]
      expect_true(all(informa %in% if (tema$modulo == "justicia") "09" else todas), info = paste(etiqueta, nombre))
    }
    # "OPDI=Organismo", de 2017, esta bien escrito, aunque la revision lo marque
    sin_arreglo <- if (tema$year == 2017 && tema$modulo == "medio_ambiente") 1 else 0
    texto <- revisar_texto(etiqueta, tablas, sin_arreglo = sin_arreglo, mostrar = FALSE)
    expect_false(any(toupper(trimws(texto)) %in% c("", "NA", "N/A", "NO APLICA", "NO APLICABLE", "NULL")),
                 info = paste(etiqueta, "queda una marca"))

    # La descripcion de cada tabla y los catalogos; en 2020, tambien el diccionario
    indice <- attr(tablas, "indice")
    expect_identical(indice$TABLA, names(tablas), info = etiqueta)
    expect_true(all(indice$TABLA[is.na(indice$CONTENIDO)] %in% sin_descripcion), info = paste(etiqueta, "tabla sin descripcion"))
    revisar_texto(paste(etiqueta, "indice"), indice, mostrar = FALSE)
    if (any(contenido$tipo == "catalogo")) {
      catalogos <- pedir_cngspspe(tema$year, tema$modulo, tema$base, tabla = "catalogos")
      expect_true(all(contenido$tabla[contenido$tipo == "catalogo"] %in% names(catalogos)), info = etiqueta)
      revisar_texto(paste(etiqueta, "catalogos"), catalogos, mostrar = FALSE)
    }
    if (tema$year == 2020) {
      diccionario <- pedir_cngspspe(tema$year, tema$modulo, tema$base, tabla = "diccionario")
      expect_setequal(unique(diccionario$TABLA), names(tablas))
      for (nombre in names(tablas)) {
        expect_setequal(diccionario$COLUMNA[diccionario$TABLA == nombre], names(tablas[[nombre]]))
      }
    }
  }
})

test_that("EN VIVO: el personal de cada edicion es el que publica el INEGI", {
  en_vivo()
  # La serie del reporte de resultados del CNGE 2021, que une los dos censos. Hasta 2016, la
  # tabla reune varias preguntas y hay que elegir una; despues, hay una tabla por pregunta
  esperado <- list(
    list(2011, "ape_recursos", "rec_hum", "TOT_PERS", 1704568, "C_TOT_PE", 1),
    list(2012, "ap_recursos", "rec_huma", "TT_PERSO", 1678528, "ESTRUCTU", 104),
    list(2013, "ap_recursos", "rec_huma", "TT_PERSO", 1941071, "ESTRUCTU", 1040),
    list(2014, "ap_recursos", "rec_huma", "TT_PERSO", 2233749, "ESTRUCTU", 1040),
    list(2015, "recursos", "rec_huma", "TT_PERSO", 2394635, "ESTRUCTU", 110400),
    list(2016, "recursos", "rec_huma", "TT_PERSO", 2283652, "ESTRUCTU", 10100400),
    list(2017, "estructura_rechuma", "percontr", "SEXOSTT", 2407943, NA, NA),
    list(2018, "estructura_rechuma", "percontr", "SEXOSTT", 2501501, NA, NA),
    list(2019, "estructura_rechuma", "percontr", "SEXOSTT", 2507558, NA, NA),
    list(2020, "recursos_humanos", "m1s1p9", "SEXOSTT", 2570443, NA, NA)
  )
  for (caso in esperado) {
    etiqueta <- paste(caso[[1]], caso[[3]])
    mensajes <- avisos_en_vivo(tabla <- cngspspe(caso[[1]], "administracion", caso[[2]], tabla = caso[[3]]))
    if (is.na(caso[[6]])) {
      expect_length(mensajes, 0)
    } else {
      # El aviso nombra la columna que distingue las preguntas, y la columna completa cuenta
      # varias veces a las mismas personas
      expect_match(mensajes, paste0("Es el caso de \"", caso[[3]], "\"[.] La columna ", caso[[6]], " dice a qu\u00e9 pregunta"))
      completa <- sumar_cngspspe(tabla, caso[[4]])
      cat("[en vivo] ", etiqueta, ": la columna completa suma ", completa, "\n", sep = "")
      expect_gte(completa, 2 * caso[[5]])
      tabla <- tabla[tabla[[caso[[6]]]] %in% caso[[7]], ]
    }
    personal <- sumar_cngspspe(tabla, caso[[4]])
    cat("[en vivo] ", etiqueta, ": personal ", personal, "; INEGI: ", caso[[5]], "\n", sep = "")
    expect_equal(personal, caso[[5]], info = etiqueta)
  }
})

test_that("EN VIVO: los errores de los datos abiertos se corrigen con los microdatos, con aviso", {
  en_vivo()
  dobles <- function(year, tablas) {
    paste0("En los datos abiertos de ", year, ", el INEGI repite cada fila de ", tablas, "[.] cngspspe[(][)] la devuelve una sola vez")
  }
  # 2018: casi todas las tablas de territorio
  mensajes <- avisos_en_vivo(movilidad <- cngspspe(2018, "territorio", "movilidad"))
  expect_match(mensajes, dobles(2018, "\"habimovi\", \"mecamovi\", \"movilid\" y \"polimovi\""), all = FALSE)
  filas <- vapply(movilidad, nrow, integer(1))
  cat("[en vivo] 2018 movilidad: ", paste(names(filas), filas, sep = "=", collapse = ", "), "\n", sep = "")
  expect_identical(filas, c(habimovi = 70L, mecamovi = 46L, movilid = 32L, polimovi = 141L))
  # 2014: una tabla de seguridad, con las copias mezcladas
  mensajes <- avisos_en_vivo(infraestructura <- cngspspe(2014, "seguridad", "sp_infraestructura", tabla = "spinfrae"))
  expect_match(mensajes, dobles(2014, "\"spinfrae\""), all = FALSE)
  expect_identical(nrow(infraestructura), 1634L)
  # 2012: dos nombres de columna intercambiados. Las preguntas 207 y 209 son de presuntos
  # delitos; las 210, 211 y 212, de victimas
  mensajes <- avisos_en_vivo(ejercicio <- cngspspe(2012, "seguridad", "sp_ejercicio", tabla = "ejer_fnc"))
  expect_match(mensajes, "los nombres TT_VICTI y TT_PREDE de la tabla \"ejer_fnc\" est\u00e1n intercambiados", all = FALSE)
  expect_identical(nrow(ejercicio), 17242L)
  por_pregunta <- function(columna) {
    totales <- vapply(split(ejercicio[[columna]], ejercicio$ESTRUCTU), function(x) sum(as.numeric(x), na.rm = TRUE), numeric(1))
    totales[totales > 0]
  }
  cat("[en vivo] 2012 ejer_fnc: presuntos delitos ", paste(names(por_pregunta("TT_PREDE")), por_pregunta("TT_PREDE"), sep = "=", collapse = ", "),
      "; victimas ", paste(names(por_pregunta("TT_VICTI")), por_pregunta("TT_VICTI"), sep = "=", collapse = ", "), "\n", sep = "")
  expect_identical(por_pregunta("TT_PREDE"), c(`207` = 2037184, `209` = 30340))
  expect_identical(por_pregunta("TT_VICTI"), c(`210` = 106604, `211` = 100331, `212` = 6273))

  # Tablas que faltan o vienen vacias en los datos abiertos: sin aviso, y su atributo
  # "fuente" dice que salen de los microdatos
  esperado <- list(
    list(2018, "administracion", "estructura_rechuma", "datoinst", 2238L), list(2018, "administracion", "tramite_serv", "tramifre", 533L),
    list(2018, "administracion", "recursos_mater", "actexclu", 32L), list(2018, "administracion", "sist_arch_doc_elec", "aregesdo", 32L),
    list(2019, "penitenciario", "adolesce_trata_ext", "tratasex", 128L)
  )
  for (caso in esperado) {
    expect_length(avisos_en_vivo(tabla <- cngspspe(caso[[1]], caso[[2]], caso[[3]], tabla = caso[[4]])), 0)
    cat("[en vivo] ", caso[[1]], " ", caso[[4]], ": ", nrow(tabla), " filas x ", ncol(tabla), " columnas, de ",
        basename(attr(tabla, "fuente")), "\n", sep = "")
    expect_identical(nrow(tabla), caso[[5]], info = paste(caso[[1]], caso[[4]]))
    expect_match(attr(tabla, "fuente"), "/microdatos/.*_dbf[.]zip$")
  }
  # Un catalogo que en los datos abiertos es de otro tema: con el de los microdatos, cada
  # clave de la tabla tiene su descripcion
  capacitacion <- pedir_cngspspe(2015, "administracion", "transparencia", tabla = "capa_tra")
  temas <- pedir_cngspspe(2015, "administracion", "transparencia", tabla = "catalogos")$temas
  cat("[en vivo] 2015 transparencia: ", nrow(temas), " temas de capacitacion\n", sep = "")
  expect_true(all(stats::na.omit(unique(capacitacion$TEMAS)) %in% temas$TEMAS))
  expect_false(any(grepl("protecci\u00f3n civil", temas$DESCRIP, ignore.case = TRUE)))
})

test_that("EN VIVO: las listas de municipios se unen, y sin el desglose dan el total del INEGI", {
  en_vivo()
  # Edicion, tema, las dos partes, filas de la lista unida y, en las de presuntos delitos (del
  # fuero comun y del federal), la suma de la columna completa y sin el desglose. La segunda es
  # el total que traen otras dos tablas del modulo; la del fuero comun de 2019 es tambien la del
  # comunicado del INEGI
  esperado <- list(
    list(2017, "interprinfradelvic", c("delitofc", "delfccom"), 348056L, c(235825, 160166)),
    list(2017, "interprinfradelvic", c("delitoff", "delffcop"), 327114L, c(16786, 11125)),
    list(2018, "interprinfradelvic", c("delfcubi", "delfccom"), 411675L, c(315433, 200228)),
    list(2018, "interprinfradelvic", c("delffubi", "delffcop"), 411675L, c(23920, 12868)),
    list(2019, "interprinfradelvic", c("delitubi", "deltcomp"), 417015L, c(413984, 260147)),
    list(2019, "interprinfradelvic", c("delfocur", "deltfcop"), 424234L, c(31800, 17669)),
    list(2020, "presunto_delito_interpolic", c("m2p68", "m2p68a"), 433308L, c(494252, 313588)),
    list(2020, "presunto_delito_interpolic", c("m2p71", "m2p71a"), 416955L, c(32740, 17629)),
    list(2020, "asociacion_interinstitu_segpublic", c("m2p103", "m2p103a"), 2501L, NULL),
    list(2020, "aseguramiento_arma_narc_vehiculo", c("m2p114", "m2p114a"), 2519L, NULL),
    list(2020, "aseguramiento_arma_narc_vehiculo", c("m2p118", "m2p118a"), 2527L, NULL),
    list(2020, "aseguramiento_arma_narc_vehiculo", c("m2p122", "m2p122a"), 2527L, NULL)
  )
  for (caso in esperado) {
    partes <- caso[[3]]
    etiqueta <- paste(caso[[1]], partes[1])
    mensajes <- avisos_en_vivo(lista <- cngspspe(caso[[1]], "seguridad", caso[[2]], tabla = partes[1]))
    expect_match(mensajes, paste0("cngspspe[(][)] las une: \"", partes[1], "\" y \"", partes[2], "\", en \"", partes[1], "\""), all = FALSE)
    cat("[en vivo] ", etiqueta, ": ", nrow(lista), " filas, ", round(as.numeric(utils::object.size(lista)) / 1e6, 1), " MB\n", sep = "")
    expect_identical(nrow(lista), caso[[4]], info = etiqueta)
    if (is.null(caso[[5]])) {
      expect_length(mensajes, 1)
    } else {
      # El aviso nombra la columna de las claves, que cambia de una lista a otra
      delito <- grep("^(DELITOS|TE_DELIT|TIPDELIT(_B)?|TIPODELI)$", names(lista), value = TRUE)
      expect_length(mensajes, 2)
      expect_match(mensajes[2], paste0("algunas claves de ", delito, " vienen con su total y con su desglose"))
      cifras <- c(sumar_cngspspe(lista, "TOTALCA1"), sumar_cngspspe(lista[grepl("(00|999)$", lista[[delito]]), ], "TOTALCA1"))
      cat("[en vivo] ", etiqueta, ": ", cifras[1], " presuntos delitos con el desglose y ", cifras[2], " sin el\n", sep = "")
      expect_equal(cifras, caso[[5]], info = etiqueta)
    }
    # La segunda parte no se pide aparte
    expect_error(pedir_cngspspe(caso[[1]], "seguridad", caso[[2]], tabla = partes[2]), "no se pide aparte")
  }
  # Las tres listas del Mando Unico no se unen
  expect_false(any(grepl("las une", avisos_en_vivo(mando <- cngspspe(2018, "seguridad", "probinfra_resp_mup")))))
  expect_true(all(c("muniinco", "municomp") %in% names(mando)))
  # Las claves mal escritas que dice la vineta: cada delito viene dos veces
  repetidas <- function(year, tabla) {
    lista <- pedir_cngspspe(year, "seguridad", "interprinfradelvic", tabla = tabla)
    delito <- grep("^(DELITOS|TE_DELIT|TIPODELI)$", names(lista), value = TRUE)
    unique(lista$UBIC_GEO[duplicated(lista[, c("UBIC_GEO", delito)])])
  }
  expect_setequal(repetidas(2017, "delitofc"), c("26028", "29004"))
  expect_setequal(repetidas(2017, "delitoff"), c("20244", "29003"))
  expect_identical(repetidas(2019, "delitubi"), "32051")
  expect_identical(repetidas(2019, "delfocur"), "32051")
})

test_that("EN VIVO: el medio ambiente se lee completo de 2016 a 2019, con su indice", {
  en_vivo()
  tablas <- c(`2016` = 35L, `2017` = 9L, `2018` = 10L, `2019` = 8L)
  for (year in names(tablas)) {
    # Un solo tema: no hace falta `tema`
    ambiente <- pedir_cngspspe(as.numeric(year), "medio_ambiente")
    indice <- attr(ambiente, "indice")
    cat("[en vivo] ", year, " medio ambiente: ", length(ambiente), " tablas, ", sum(vapply(ambiente, nrow, integer(1))), " filas; ",
        sum(is.na(indice$CONTENIDO)), " sin descripcion\n", sep = "")
    expect_length(ambiente, tablas[[year]])
    expect_match(unlist(lapply(ambiente, names), use.names = FALSE), "^[A-Z0-9_]+$")
    expect_false(anyNA(indice$CONTENIDO), info = year)
    # "OPDI=Organismo", de 2017, esta bien escrito, aunque la revision lo marque
    revisar_texto(paste(year, "medio ambiente"), ambiente, sin_arreglo = if (year == "2017") 1 else 0, mostrar = FALSE)
  }
  # En 2020 tiene veinte temas
  expect_error(pedir_cngspspe(2020, "medio_ambiente"), "Falta indicar el tema")
})

test_that("EN VIVO: los ejemplos de la ayuda y de la vineta dan lo que se documenta", {
  en_vivo()
  recursos <- pedir_cngspspe(year = 2020, modulo = "administracion", tema = "recursos humanos")
  expect_length(recursos, 12)
  expect_match(attr(recursos, "fuente"), "/programas/cngspspe/2020/")
  dos <- pedir_cngspspe(2020, "administracion", "recursos humanos", estado = c("Jalisco", "Yucat\u00e1n"))
  expect_identical(names(dos), names(recursos))
  expect_setequal(dos$m1s1p4$ENTIDAD_A, c("14", "31"))
  catalogos <- pedir_cngspspe(2020, "administracion", "recursos humanos", tabla = "catalogos")
  personal <- merge(recursos$m1s1p4, catalogos$entidad_a, by = "ENTIDAD_A")
  expect_identical(nrow(personal), nrow(recursos$m1s1p4))

  # La misma pregunta en dos ediciones
  indice <- pedir_cngspspe(2019, "administracion", "estructura organizacional", tabla = "indice")
  expect_true("percontr" %in% indice$TABLA[grepl("contrataci\u00f3n", indice$CONTENIDO)])
  indice <- pedir_cngspspe(2020, "administracion", "recursos humanos", tabla = "indice")
  expect_true("m1s1p4" %in% indice$TABLA[grepl("contrataci\u00f3n", indice$CONTENIDO)])

  # Las 17 preguntas de rec_huma (2016), con su catalogo
  huma <- pedir_cngspspe(2016, "administracion", "recursos humanos", tabla = "rec_huma")
  catalogos <- pedir_cngspspe(2016, "administracion", "recursos humanos", tabla = "catalogos")
  expect_length(unique(huma$ESTRUCTU), 17)
  expect_true(all(huma$ESTRUCTU %in% catalogos$estructu$ESTRUCTU))
  expect_match(catalogos$estructu$DESCRIP[catalogos$estructu$ESTRUCTU == 10100400], "contrataci\u00f3n")

  # Una fila con el total, entre las categorias
  perinsti <- pedir_cngspspe(2019, "administracion", "estructura organizacional", tabla = "perinsti")
  por_clase <- vapply(split(suppressWarnings(as.numeric(perinsti$TOTALCA1)), perinsti$CLASADMI), sum, numeric(1), na.rm = TRUE)
  expect_equal(por_clase[["3"]], sum(por_clase[names(por_clase) != "3"]))

  # Los centros penitenciarios que tenian mas personas que lugares
  capacidad <- pedir_cngspspe(2020, "penitenciario", "infraestructura de los centros penitenciarios", tabla = "m3s1p5")
  poblacion <- pedir_cngspspe(2020, "penitenciario", "poblaci\u00f3n privada", tabla = "m3s1p72")
  centros <- merge(capacidad, poblacion, by = c("ENTIDAD_A", "NUMERAL"))
  llenos <- sum(centros$SEXOSTT > centros$CAPINSTT)
  cat("[en vivo] centros penitenciarios: ", nrow(centros), "; con mas personas que lugares: ", llenos, "\n", sep = "")
  expect_identical(c(nrow(centros), llenos), c(254L, 85L))
})
