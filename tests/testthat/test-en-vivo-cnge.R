# Pruebas en vivo de cnge(): descargan archivos reales del INEGI. Solo corren con
# IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# El 28 de diciembre de 2026 se leyeron los 408 zip de datos abiertos y sus 3,687
# tablas, desde un navegador, con otro programa y con el paquete. Estas pruebas leen
# el tema mas pequeno de cada modulo y edicion (39 descargas), el personal de las
# cinco ediciones, las tablas de opcion multiple, las que tienen otra forma, las
# listas de municipios y los ejemplos de la ayuda y de la vineta. Comparan el
# resultado con las cifras que se obtuvieron ese dia; las del personal, tambien con
# las que publica el INEGI en el reporte de resultados de 2025.
#
# La lectura de los 408 temas se hace con data-raw/fidelidad.R (opcion "revision" de
# la misma tarea, con el valor gobierno:cnge).
#
# Las tablas traen nombres, domicilios, telefonos y correos de oficinas y de personas
# servidoras publicas: aqui no se escribe ningun valor de texto en el registro.

pedir_cnge <- function(...) suppressMessages(cnge(...))

# Columna con la clave de la entidad que informa
clave_cnge <- function(tabla) grep("^(ENTIDAD_[AB]|CVEGEO)$", names(tabla), value = TRUE)

# Opciones que aplican, como dicen la ayuda y la vineta
aplican_cnge <- function(tabla) {
  aplica <- suppressWarnings(as.numeric(tabla$SIAPLICA))
  tabla[!is.na(aplica) & aplica != 0, ]
}

test_that("EN VIVO: cnge() lee el tema mas pequeno de cada modulo y edicion", {
  en_vivo()
  # Tablas de cada tema y sus filas
  temas <- list(
    list(2021, "administracion", "marco_regulatorio", c(m1s9p1 = 2239L)),
    list(2021, "justicia", "infractores_fallecidos", c(m3s4p1 = 75L, m3s4p2 = 7L, m3s4p3 = 8L)),
    list(2021, "medio_ambiente", "planeacion_estatal", c(plaesmam = 32L)),
    list(2021, "catastro", "estructura_organizacional", c(
      m1s5p5 = 192L, m1s5p6 = 1100L, m1s5p7 = 347L, m1s5p8 = 6L, m1s5p9 = 160L, m1s5p10 = 971L, m1s5prin1 = 32L
    )),
    list(2021, "registro_publico", "programa_modernizacion", c(m1s14p83 = 352L, m1s14prin8 = 32L)),
    list(2021, "territorio", "ciudadcompacta_movilidad", c(
      m1s13p29 = 106L, m1s13p30 = 192L, m1s13p33 = 126L, m1s13p34 = 70L, m1s13p35 = 57L, m1s13prin4 = 32L
    )),
    list(2022, "administracion", "rec_mate", c(m1s1p25 = 2207L)),
    list(2022, "medio_ambiente", "presupuesto_estatal", c(gasesmam = 32L)),
    list(2022, "catastro", "tecnologia_resguardo", c(
      m1s5p30 = 32L, m1s5p31 = 576L, m1s5p32 = 32L, m1s5p33 = 256L, m1s5p34 = 32L, m1s5p35 = 32L, m1s5p36 = 32L, m1s5p37 = 192L
    )),
    list(2022, "registro_publico", "programa_modernizacion", c(m1s14p79 = 32L, m1s14p80 = 352L)),
    list(2022, "territorio", "ciudadcompacta_movilidad", c(
      m1s13p28 = 32L, m1s13p29 = 288L, m1s13p30 = 192L, m1s13p31 = 32L, m1s13p32 = 32L, m1s13p33 = 480L, m1s13p34 = 224L,
      m1s13p35 = 192L
    )),
    list(2022, "proteccion_civil", "fomento_autoprot_civil", c(m3s8p1 = 288L, m3s8p2 = 32L)),
    list(2022, "periciales", "ejer_func_serv_peric", c(
      m4s2p1 = 32L, m4s2p2 = 49L, m4s2p3 = 288L, m4s2p4 = 288L, m4s2p5 = 224L, m4s2p6 = 49L, m4s2p7 = 1664L, m4s2p8 = 288L,
      m4s2p9 = 320L, m4s2p10 = 1632L, m4s2p11 = 128L
    )),
    list(2023, "administracion", "libertad_condicionada", c(m1s9p1 = 32L, m1s9p2 = 32L)),
    list(2023, "justicia", "proced_admon_deter", c(m5s3p26 = 32L, m5s3p27 = 141L, m5s3p28 = 320L, m5s3p29 = 32L)),
    list(2023, "medio_ambiente", "presupuesto_estatal", c(gasesmam = 32L)),
    list(2023, "catastro", "tecnologia_resguardo", c(
      m7s1p30 = 32L, m7s1p31 = 576L, m7s1p32 = 32L, m7s1p33 = 256L, m7s1p34 = 32L, m7s1p35 = 32L, m7s1p36 = 32L, m7s1p37 = 192L
    )),
    list(2023, "registro_publico", "programa_modernizacion", c(m7s2p82 = 32L, m7s2p83 = 352L)),
    list(2023, "territorio", "ciudadcompacta_movilidad", c(
      m7s3p28 = 32L, m7s3p29 = 288L, m7s3p30 = 192L, m7s3p31 = 32L, m7s3p32 = 32L, m7s3p33 = 480L, m7s3p34 = 224L, m7s3p35 = 192L
    )),
    list(2023, "proteccion_civil", "foment_autoprotec_civil", c(m2s8p1 = 288L, m2s8p2 = 32L)),
    list(2023, "periciales", "ejer_func_serv_medfore", c(
      m3s3p1 = 32L, m3s3p2 = 192L, m3s3p3 = 89L, m3s3p4 = 32L, m3s3p5 = 256L, m3s3p6 = 224L, m3s3p7 = 128L, m3s3p8 = 89L,
      m3s3p9a = 324L, m3s3p9b = 196L, m3s3p10 = 89L, m3s3p11 = 89L, m3s3p12 = 82L, m3s3p13 = 71L
    )),
    list(2023, "defensoria", "ejerc_func_defen_publ", c(
      m4s2p1 = 484L, m4s2p2 = 448L, m4s2p3 = 384L, m4s2p4 = 384L, m4s2p5a = 516L, m4s2p5b = 516L, m4s2p6a = 32L, m4s2p6b = 32L,
      m4s2p7 = 1056L, m4s2p8 = 864L, m4s2p9 = 484L, m4s2p10 = 416L, m4s2p11 = 32L, m4s2p12 = 512L, m4s2p13 = 896L, m4s2p14 = 491L
    )),
    list(2024, "administracion", "informe_fuente_info_regis", c(m1s1p24 = 2247L, m1s1p25 = 32L)),
    list(2024, "medio_ambiente", "presupuesto_estatal", c(gasesmam = 32L)),
    list(2024, "catastro", "tecnologia_resguardo", c(
      m6s1p33 = 32L, m6s1p34 = 576L, m6s1p35 = 32L, m6s1p36 = 256L, m6s1p37 = 32L, m6s1p38 = 32L, m6s1p39 = 32L, m6s1p40 = 224L
    )),
    list(2024, "registro_publico", "prog_mod_registros", c(m6s2p74 = 32L, m6s2p75 = 320L)),
    list(2024, "territorio", "ciudadcompacta_movilidad", c(
      m6s3p28 = 32L, m6s3p29 = 352L, m6s3p30 = 192L, m6s3p31 = 32L, m6s3p32 = 32L, m6s3p33 = 480L, m6s3p34 = 224L, m6s3p35 = 192L
    )),
    list(2024, "proteccion_civil", "fomento_autoprotec_civil", c(m2s9p1 = 288L, m2s9p2 = 32L)),
    list(2024, "periciales", "rec_presup", c(m3s3p1 = 32L, m3s3p2 = 118L, m3s3p3 = 32L)),
    list(2024, "defensoria", "rec_presup", c(m4s3p1 = 32L, m4s3p2 = 494L, m4s3p3 = 32L)),
    list(2025, "administracion", "informe_fuente_info_regis", c(m1s1p27 = 2253L, m1s1p28 = 32L)),
    list(2025, "justicia", "rec_presu", c(m5s3p1 = 1L, m5s3p2 = 73L, m5s3p3 = 1L)),
    list(2025, "medio_ambiente", "presupuesto_estatal", c(gasesmam = 32L)),
    list(2025, "catastro", "tecnologia_resguardo", c(
      m7s1p33 = 32L, m7s1p34 = 576L, m7s1p35 = 32L, m7s1p36 = 256L, m7s1p37 = 32L, m7s1p38 = 32L, m7s1p39 = 32L, m7s1p40 = 224L
    )),
    list(2025, "registro_publico", "prog_mod_registros", c(m7s2p74 = 32L, m7s2p75 = 320L)),
    list(2025, "territorio", "ciudadcompacta_movilidad", c(
      m7s3p29 = 32L, m7s3p30 = 352L, m7s3p31 = 192L, m7s3p32 = 32L, m7s3p33 = 32L, m7s3p34 = 480L, m7s3p35 = 224L, m7s3p36 = 192L
    )),
    list(2025, "proteccion_civil", "informe_activ_labores", c(m2s12p1 = 32L)),
    list(2025, "periciales", "recpresu_sp", c(m3s3p1 = 32L, m3s3p2 = 118L, m3s3p3 = 32L)),
    list(2025, "defensoria", "recpresu_def", c(m4s3p1 = 32L, m4s3p2 = 500L, m4s3p3 = 32L))
  )
  todas <- sprintf("%02d", 1:32)
  for (caso in temas) {
    year <- caso[[1]]
    modulo <- caso[[2]]
    filas <- caso[[4]]
    etiqueta <- paste(year, modulo, caso[[3]])
    tablas <- tryCatch(pedir_cnge(year, modulo, caso[[3]]), error = function(e) e)
    expect_false(inherits(tablas, "error"), info = paste(etiqueta, if (inherits(tablas, "error")) conditionMessage(tablas)))
    if (inherits(tablas, "error")) {
      cat("[en vivo] ", etiqueta, ": ERROR ", conditionMessage(tablas), "\n", sep = "")
      next
    }
    tema <- gobierno_elegir_tema("cnge", year, modulo, caso[[3]])
    contenido <- gobierno_contenido(ruta_cache(tema$url), tema$formato, "cnge")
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
      # En estos temas, la primera columna es la clave de la entidad, en 2 digitos
      clave <- clave_cnge(tabla)
      expect_identical(clave, names(tabla)[1], info = paste(etiqueta, nombre))
      expect_true(all(tabla[[clave]] %in% if (modulo == "justicia" && year != 2023) "09" else todas), info = paste(etiqueta, nombre))
      if (nrow(tabla) == 32) {
        expect_setequal(tabla[[clave]], todas)
      }
      repetida <- intersect(c("ENTICVE1", "CVE_ENT"), names(tabla))
      if (length(repetida) == 1) {
        expect_identical(tabla[[repetida]], tabla[[clave]], info = paste(etiqueta, nombre))
      }
    }
    texto <- revisar_texto(etiqueta, tablas, mostrar = FALSE)
    expect_false(any(toupper(trimws(texto)) %in% c("", "NA", "N/A", "NO APLICA", "NO APLICABLE", "NULL")),
                 info = paste(etiqueta, "queda una marca"))

    # La descripcion de cada tabla, los catalogos y el diccionario
    indice <- attr(tablas, "indice")
    expect_identical(indice$TABLA, names(tablas), info = etiqueta)
    expect_false(anyNA(indice$CONTENIDO), info = paste(etiqueta, "tabla sin descripcion"))
    expect_true(all(nchar(indice$CONTENIDO) > 20), info = etiqueta)
    revisar_texto(paste(etiqueta, "indice"), indice, mostrar = FALSE)
    catalogos <- pedir_cnge(year, modulo, caso[[3]], tabla = "catalogos")
    revisar_texto(paste(etiqueta, "catalogos"), catalogos, mostrar = FALSE)
    entidades <- catalogos[[intersect(c("entidad_a", "entidad_b", "cve_ent"), names(catalogos))[1]]]
    expect_true(all(unique(unlist(lapply(tablas, function(x) x[[1]]))) %in% entidades[[1]]), info = etiqueta)
    diccionario <- pedir_cnge(year, modulo, caso[[3]], tabla = "diccionario")
    expect_setequal(unique(diccionario$TABLA), names(tablas))
    revisar_texto(paste(etiqueta, "diccionario"), diccionario, mostrar = FALSE)
    for (nombre in names(tablas)) {
      expect_setequal(diccionario$COLUMNA[diccionario$TABLA == nombre], names(tablas[[nombre]]))
    }
  }
})

test_that("EN VIVO: el personal de cada edicion es el que publica el INEGI", {
  en_vivo()
  # La serie del reporte de resultados suma dos tablas: el personal adscrito y las
  # personas titulares (hombres, mujeres y sin especificar; no, las vacantes). En dos
  # ediciones difiere en una y en cinco personas
  esperado <- list(
    list(2021, "m1s1p4", 2422505, "m1s1p3", 2165, 2424670), list(2022, "m1s1p8", 2438336, "m1s1p7", 2141, 2440476),
    list(2023, "m1s1p3", 2496858, "m1s1p2", 2194, 2499052), list(2024, "m1s1p5", 2406436, "m1s1p3", 2210, 2408646),
    list(2025, "m1s1p8", 2234990, "m1s1p6", 2195, 2237180)
  )
  for (caso in esperado) {
    tablas <- pedir_cnge(caso[[1]], "administracion", "recursos humanos", tabla = c(caso[[2]], caso[[4]]))
    personal <- sum(suppressWarnings(as.numeric(tablas[[caso[[2]]]]$SEXOSTT)), na.rm = TRUE)
    sexo <- tablas[[caso[[4]]]][[grep("^SEXO", names(tablas[[caso[[4]]]]), value = TRUE)[1]]]
    titulares <- sum(sexo %in% c(1, 2, 9))
    cat("[en vivo] ", caso[[1]], ": personal ", personal, " + titulares ", titulares, " = ", personal + titulares,
        "; INEGI: ", caso[[6]], "\n", sep = "")
    expect_equal(personal, caso[[3]], info = paste(caso[[1]], "personal"))
    expect_equal(titulares, caso[[5]], info = paste(caso[[1]], "titulares"))
    expect_lte(abs(personal + titulares - caso[[6]]), 5)
  }
})

test_that("EN VIVO: en las preguntas de opcion multiple aplican las filas que dice la documentacion", {
  en_vivo()
  cobro <- pedir_cnge(2025, "catastro", "impuesto predial", tabla = "m7s1p89")
  expect_identical(nrow(cobro), 96L)
  expect_identical(nrow(aplican_cnge(cobro)), 42L)
  expect_identical(as.integer(table(aplican_cnge(cobro)$COBROIMP_B)), c(13L, 29L))
  # En 2021, la tabla solo tiene las opciones que aplican
  y2021 <- pedir_cnge(2021, "catastro", "tic_res_proces", tabla = "m1s5p31")
  y2022 <- pedir_cnge(2022, "catastro", "tecnologia_resguardo", tabla = "m1s5p31")
  expect_false("SIAPLICA" %in% names(y2021))
  expect_identical(c(nrow(y2021), nrow(y2022), nrow(aplican_cnge(y2022))), c(298L, 576L, 324L))
  # La lista de inmuebles repite cada uno por cada institucion de su entidad
  inmuebles <- pedir_cnge(2025, "administracion", "estructura organizacional", tabla = "m1s1p2cp1")
  unicos <- sum(!duplicated(inmuebles[, c("CVEGEO", "REFERE_A")]))
  cat("[en vivo] inmuebles de 2025: ", nrow(inmuebles), " filas, ", unicos, " inmuebles, ", nrow(aplican_cnge(inmuebles)),
      " filas que aplican; ", round(as.numeric(utils::object.size(inmuebles)) / 1e6), " MB de memoria\n", sep = "")
  expect_identical(c(nrow(inmuebles), unicos, nrow(aplican_cnge(inmuebles))), c(736887L, 10311L, 11104L))
})

test_that("EN VIVO: se leen los archivos que el INEGI publica con otra forma", {
  en_vivo()
  # 2023: una tabla separada con tabuladores y otra con un guion bajo de mas
  expect_length(avisos(otros <- cnge(2023, "medio_ambiente", "otros_temas")), 0)
  expect_identical(dim(otros$prootros), c(42L, 30L))
  expect_identical(names(otros$prootros)[1:3], c("ID_PROG", "ENTIDAD_A", "NOM_PRO"))
  expect_true(all(grepl("^[0-9]{2}$", otros$prootros$ENTIDAD_A)))
  indice <- pedir_cnge(2023, "medio_ambiente", "gobierno_medio_ambiente", tabla = "indice")
  expect_true("prospmai" %in% indice$TABLA)
  expect_false(anyNA(indice$CONTENIDO))
  # 2024: el diccionario llama muclima a una tabla
  diccionario <- pedir_cnge(2024, "medio_ambiente", "cambio_climatico", tabla = "diccionario")
  expect_true("munclima" %in% diccionario$TABLA)
  expect_false("muclima" %in% diccionario$TABLA)
  # 2022: el catalogo certi_ambi esta en el lugar de la tabla certambi. Si el INEGI lo
  # corrige, hay que quitarlo de la vineta
  certificacion <- pedir_cnge(2022, "medio_ambiente", "certificacion_ambiental")
  indice <- attr(certificacion, "indice")
  expect_identical(indice$TABLA[is.na(indice$CONTENIDO)], "certi_ambi")
  expect_identical(nrow(certificacion$certi_ambi), 4L)
  expect_error(pedir_cnge(2022, "medio_ambiente", "certificacion_ambiental", tabla = "certambi"), "no es una tabla del tema")
  # 2021: municipios sin la clave de su entidad. Tambien estan en la vineta
  sin_entidad <- function(tema, tabla) sum(is.na(pedir_cnge(2021, "medio_ambiente", tema, tabla = tabla)$ENTIDAD_A))
  expect_identical(c(sin_entidad("atmosfera", "munatmos"), sin_entidad("justicia_ambiental", "munjusam")), c(2L, 1L))
  # 2023: las tablas de justicia civica traen filas sin datos de las otras entidades
  juzgados <- pedir_cnge(2023, "justicia", "proced_admon_deter", tabla = "m5s3p27")
  expect_setequal(juzgados$ENTIDAD_A, sprintf("%02d", 1:32))
  propios <- pedir_cnge(2023, "justicia", "proced_admon_deter", tabla = "m5s3p27", estado = "Ciudad de M\u00e9xico")
  expect_identical(c(nrow(juzgados), nrow(propios)), c(141L, 79L))
})

test_that("EN VIVO: las claves de municipio y las coordenadas son texto, como dice la documentacion", {
  en_vivo()
  # Tabla, columna, filas, claves que son de un municipio, claves que terminan en 000,
  # 997, 998 o 999 y filas sin clave
  esperado <- list(
    list(2021, "administracion", "proteccion_civil", "m1s4p7", "UBICAGEO_C", 2497L, 2467L, 30L, 0L),
    list(2022, "proteccion_civil", "capac_difus", "m3s5p4", "UBICAGEO_E", 2535L, 2471L, 64L, 0L),
    list(2022, "catastro", "impuesto_predial", "m1s5p90cp9", "IDMUNICI", 393L, 374L, 19L, 0L),
    list(2023, "catastro", "impuesto_predial", "m7s1p90cp10", "MUNICVE1", 453L, 433L, 0L, 20L),
    list(2024, "catastro", "impuesto_predial", "m6s1p91cp10", "MUNICVE1", 522L, 502L, 20L, 0L)
  )
  for (caso in esperado) {
    claves <- pedir_cnge(caso[[1]], caso[[2]], caso[[3]], tabla = caso[[4]])[[caso[[5]]]]
    ancho <- if (startsWith(caso[[5]], "UBICAGEO")) 5 else 3
    expect_true(all(nchar(claves) == ancho | is.na(claves)), info = paste(caso[[1]], caso[[4]]))
    otras <- grepl("(000|997|998|999)$", claves)
    cuantas <- c(length(claves), sum(!otras & !is.na(claves)), sum(otras), sum(is.na(claves)))
    cat("[en vivo] ", caso[[1]], " ", caso[[4]], " ", caso[[5]], ": ", cuantas[1], " filas, ", cuantas[2], " municipios, ",
        cuantas[3], " con otras claves y ", cuantas[4], " con NA\n", sep = "")
    expect_identical(cuantas, unlist(caso[6:9]), info = paste(caso[[1]], caso[[4]]))
  }
  alojamientos <- pedir_cnge(2024, "administracion", "alojamientos", tabla = "m1s11p3")
  expect_type(alojamientos$LATITUD1, "character")
  # Con un cero a la izquierda, como las publica el INEGI
  expect_identical(sum(grepl("^-0[0-9]", alojamientos$LONGITU1)), 74L)
})

test_that("EN VIVO: los ejemplos de la ayuda y de la vineta dan lo que se documenta", {
  en_vivo()
  recursos <- pedir_cnge(year = 2025, modulo = "administracion", tema = "recursos humanos")
  expect_match(attr(recursos, "fuente"), "/programas/cnge/2025/")
  personal <- recursos$m1s1p8
  expect_identical(c(nrow(personal), sum(personal$SEXOSTT %in% "NSS")), c(2253L, 187L))
  dos <- pedir_cnge(2025, "administracion", "recursos humanos", estado = c("Jalisco", "Yucat\u00e1n"))
  expect_identical(names(dos), names(recursos))
  expect_identical(nrow(dos$m1s1p8), 147L)
  expect_setequal(dos$m1s1p8$CVEGEO, c("14", "31"))
  catalogos <- pedir_cnge(2025, "administracion", "recursos humanos", tabla = "catalogos")
  con_nombre <- merge(personal, catalogos$cve_ent, by = c("CVEGEO", "CVE_ENT"))
  expect_identical(nrow(con_nombre), 2253L)
  expect_false(anyNA(con_nombre$NOM_ENT))

  # La misma pregunta, en dos ediciones
  indice <- pedir_cnge(2024, "administracion", "recursos humanos", tabla = "indice")
  expect_identical(indice$TABLA[grepl("seg\u00fan sexo", indice$CONTENIDO)], c("m1s1p4", "m1s1p5"))
  expect_match(indice$CONTENIDO[indice$TABLA == "m1s1p8"], "seg\u00fan rango de edad")

  # El personal de las instituciones centralizadas y paraestatales
  instituciones <- pedir_cnge(2025, "administracion", "estructura organizacional", tabla = "m1s1p1a")
  unidas <- merge(personal, instituciones[, c("CVEGEO", "NUMERAL", "CLASADMI_A")], by = c("CVEGEO", "NUMERAL"))
  expect_identical(nrow(unidas), 2253L)
  total <- suppressWarnings(as.numeric(unidas$SEXOSTT))
  expect_equal(as.vector(tapply(total, unidas$CLASADMI_A, sum, na.rm = TRUE)), c(1321190, 913800))

  # Los municipios donde el gobierno estatal cobra el impuesto predial
  municipios <- pedir_cnge(2025, "catastro", "impuesto predial", tabla = "m7s1p91cp10")
  con_clave <- municipios[!is.na(municipios$MUNICVE1), ]
  expect_identical(c(nrow(municipios), nrow(con_clave)), c(584L, 565L))
  expect_true(all(grepl("^[0-9]{5}$", paste0(con_clave$CVE_ENT, con_clave$MUNICVE1))))
  cat("[en vivo] municipios donde el gobierno estatal cobra el impuesto predial: ", nrow(con_clave), " en ",
      length(unique(con_clave$CVE_ENT)), " entidades\n", sep = "")
})

test_that("EN VIVO: cnge() avisa de las claves que vienen con su total y con su desglose", {
  en_vivo()
  sumar <- function(tabla, columna) sum(suppressWarnings(as.numeric(tabla[[columna]])), na.rm = TRUE)
  # Tabla, columna de las claves, como terminan las que se suman, suma de la columna completa
  # y suma sin el desglose. Las de tramites tienen un nivel mas
  esperado <- list(
    list(2025, "justicia", "ejerc_func", "m5s5p32", "FALTCIVI_G", "00 o en 999", 78812, 73275),
    list(2021, "registro_publico", "tram_serv_inscri", "m1s14p32", "SERVTRAM_A", "0000", 4189712, 2325175),
    list(2022, "registro_publico", "tramites_servicios", "m1s14p28", "SERVTRAM_B", "0000", 5581602, 2746334)
  )
  for (caso in esperado) {
    mensajes <- avisos_en_vivo(tabla <- cnge(caso[[1]], caso[[2]], caso[[3]], tabla = caso[[4]]))
    expect_match(mensajes, paste0(
      "algunas claves de ", caso[[5]], " vienen con su total y con su desglose: .* usa solo las que terminan en ", caso[[6]], "[.]"
    ), all = FALSE)
    terminan <- paste0("(", sub(" o en ", "|", caso[[6]]), ")$")
    claves <- format(tabla[[caso[[5]]]], scientific = FALSE, trim = TRUE)
    cifras <- c(sumar(tabla, "TOTALCA1"), sumar(tabla[grepl(terminan, claves), ], "TOTALCA1"))
    cat("[en vivo] ", caso[[1]], " ", caso[[4]], ": ", cifras[1], " con el desglose y ", cifras[2], " sin el\n", sep = "")
    expect_equal(cifras, c(caso[[7]], caso[[8]]), info = paste(caso[[1]], caso[[4]]))
  }
})
