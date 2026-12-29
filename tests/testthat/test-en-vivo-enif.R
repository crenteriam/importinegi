# Pruebas en vivo de enif(): descargan del INEGI los cinco zip de la ENIF de 2012 a 2024
# (8 MB) y leen sus 17 tablas. Solo corren con IMPORTINEGI_EN_VIVO=true (ver
# .github/workflows/pruebas-en-vivo.yaml).
#
# Comprueban, con la funcion del paquete, lo que se leyo de esos archivos el 28 y el 29 de
# diciembre de 2026 desde un navegador: las filas y las columnas, las llaves, la suma de los
# factores de expansion y la correspondencia entre viviendas, hogares y personas. Tambien comprueban las cifras publicadas que cita la vineta y lo que
# afirman la ayuda y la vineta sobre los datos.

# Filas, columnas, factor de expansion de cada tabla y su suma. Hasta 2018, las columnas de
# la persona elegida son las de sus archivos unidos.
dimensiones_enif <- function() {
  utils::read.table(header = TRUE, stringsAsFactors = FALSE, text = "
    year tabla       filas columnas factor        suma
    2012 viviendas    6179       10 FAC_VIV   29714146
    2012 residentes  23985       13 FAC_VIV  114950670
    2012 modulo       6113      311 FAC_PER   70382459
    2015 viviendas    5879        9 FACTOR    31105347
    2015 residentes  22993       10 FACTOR   121168402
    2015 modulo       6039      542 FAC_PER   76157088
    2018 viviendas   12800       10 FAC_VIV   34498268
    2018 residentes  46226       13 FAC_HOG  124602770
    2018 modulo      12446      360 FAC_PER   79096971
    2021 viviendas   13352       17 FAC_VIV   35521072
    2021 hogares     13561        7 FAC_HOG   36134561
    2021 residentes  47045       14 FAC_HOG  127681211
    2021 modulo      13554      382 FAC_ELE   90328320
    2024 viviendas   13303       19 FAC_VIV   39038016
    2024 hogares     13508        9 FAC_HOG   39751127
    2024 residentes  44374       17 FAC_HOG  130253067
    2024 modulo      13502      398 FAC_PER   94221441
  ")
}

# Hogares de cada edicion, contados con los residentes, y la suma de sus factores; los que no
# tienen el renglon 01; los que tienen un factor distinto del de su vivienda; los que no
# tienen persona elegida, y cuantos de estos si tenian a alguien de la edad que pide la
# encuesta; y las personas elegidas de 71 años y mas, y las de edad no especificada.
hogares_enif <- function() {
  utils::read.table(header = TRUE, text = "
    year hogares     suma sin_renglon otro_factor sin_persona pudieron mayores sin_edad
    2012    6316 30426353          37           0         203        0       0        0
    2015    6057 32057906          31           0          18        8       0        0
    2018   13035 35166264          89        1011         589        0       0        0
    2021   13561 36134561          51        1599           7        0    1112       36
    2024   13508 39751127           0        1543           6        0    1113       10
  ")
}

test_that("el inventario de la prueba en vivo es el de las 17 tablas de la ENIF", {
  esperadas <- dimensiones_enif()
  tablas <- encuesta_tablas("enif")
  tablas <- tablas[tablas$year <= 2024, ]
  expect_identical(esperadas$year, tablas$year)
  expect_identical(esperadas$tabla, tablas$tabla)
  # 345,496 filas en los 21 archivos: las de la persona elegida, una vez por archivo
  expect_identical(sum(esperadas$filas * lengths(lapply(tablas$archivos, encuesta_partes))), 345496L)
})

# Comprueba una tabla y escribe un resumen.
revisar_tabla_enif <- function(etiqueta, datos, esperada, mensajes) {
  describir_tabla(etiqueta, datos)
  expect_identical(class(datos), "data.frame", info = etiqueta)
  expect_identical(dim(datos), c(esperada$filas, esperada$columnas), info = etiqueta)
  expect_identical(names(datos), toupper(names(datos)), info = etiqueta)
  expect_identical(anyDuplicated(names(datos)), 0L, info = etiqueta)
  expect_identical(.row_names_info(datos), -nrow(datos), info = etiqueta)
  revisar_columnas(etiqueta, datos, mensajes)
  revisar_texto(etiqueta, datos)
  # La llave identifica cada fila
  llave <- attr(datos, "llave")
  expect_false(anyNA(datos[llave]), info = paste(etiqueta, "llave en blanco"))
  expect_identical(anyDuplicated(enoe_clave(datos, llave)), 0L, info = paste(etiqueta, "llave repetida"))
  # El factor es un numero entero mayor que cero
  valores <- datos[[esperada$factor]]
  expect_true(is.numeric(valores), info = paste(etiqueta, "tipo del factor"))
  expect_true(all(valores > 0 & valores == round(valores)), info = paste(etiqueta, "factores"))
  expect_equal(sum(as.numeric(valores)), esperada$suma, info = etiqueta)
  # Todo lo demas es texto, menos el otro factor que traen tres tablas y el estrato de 2012
  numericas <- names(datos)[vapply(datos, is.numeric, logical(1))]
  otro <- switch(
    paste(esperada$year, esperada$tabla),
    "2012 residentes" = "FAC_PER", "2012 modulo" = "FAC_VIV", "2015 modulo" = "FACTOR"
  )
  expect_setequal(numericas, c(esperada$factor, otro, if (esperada$year == 2012) "ESTRATO"))
  # Las variables del diseño muestral estan en todas las tablas. La region y el tamaño de la
  # localidad, en todas menos en los hogares
  expect_true(all(c("EST_DIS", "UPM_DIS") %in% names(datos)), info = etiqueta)
  sin_hogares <- esperada$tabla != "hogares"
  expect_identical((if (esperada$year == 2012) "TL" else "TLOC") %in% names(datos), sin_hogares, info = etiqueta)
  expect_identical("REGION" %in% names(datos), sin_hogares && esperada$year >= 2018, info = etiqueta)
  invisible(NULL)
}

# Cada residente tiene su vivienda, cada persona elegida es una residente y en cada hogar
# hay una como maximo.
revisar_niveles_enif <- function(etiqueta, tablas, year) {
  llaves <- attr(tablas, "llave")
  del_hogar <- c(llaves$viviendas, "HOGAR")
  esperado <- hogares_enif()[hogares_enif()$year == year, ]
  clave <- function(nombre, columnas) enoe_clave(tablas[[nombre]], columnas)
  residentes <- tablas$residentes
  modulo <- tablas$modulo
  viviendas <- clave("viviendas", llaves$viviendas)
  hogar <- clave("residentes", del_hogar)
  primero <- !duplicated(hogar)
  expect_setequal(clave("residentes", llaves$viviendas), viviendas)
  expect_identical(sum(primero), esperado$hogares, info = etiqueta)
  factor <- residentes[[if (year >= 2018) "FAC_HOG" else if (year == 2015) "FACTOR" else "FAC_VIV"]]
  expect_equal(sum(factor[primero]), esperado$suma, info = etiqueta)
  expect_identical(sum(!hogar[primero] %in% hogar[residentes$N_REN == "01"]), esperado$sin_renglon, info = paste(etiqueta, "renglon 01"))
  # Desde 2018, el factor de un hogar no siempre es el de su vivienda
  de_la_vivienda <- tablas$viviendas[[if (year == 2015) "FACTOR" else "FAC_VIV"]][match(clave("residentes", llaves$viviendas), viviendas)]
  expect_identical(sum((factor != de_la_vivienda)[primero]), esperado$otro_factor, info = paste(etiqueta, "factor del hogar"))
  if (year >= 2021) {
    lugar <- match(clave("hogares", llaves$hogares), hogar)
    expect_identical(llaves$hogares, del_hogar, info = etiqueta)
    expect_setequal(clave("hogares", llaves$hogares), hogar)
    expect_equal(tablas$hogares$FAC_HOG, factor[lugar], info = etiqueta)
  }
  # La persona elegida
  persona <- match(clave("modulo", llaves$modulo), clave("residentes", llaves$residentes))
  expect_false(anyNA(persona), info = paste(etiqueta, "persona elegida que no es residente"))
  expect_identical(anyDuplicated(clave("modulo", del_hogar)), 0L, info = etiqueta)
  sin_persona <- !hogar %in% clave("modulo", del_hogar)
  expect_identical(sum(sin_persona & primero), esperado$sin_persona, info = paste(etiqueta, "hogares sin persona elegida"))
  edades <- as.integer(residentes$EDAD)
  en_edad <- edades >= 18 & edades <= if (year <= 2018) 70 else 98
  expect_identical(length(unique(hogar[sin_persona & en_edad])), esperado$pudieron, info = etiqueta)
  expect_identical(range(edades[persona]), c(18L, if (year <= 2018) 70L else 98L), info = etiqueta)
  # 97 es 97 años y mas, y 98, la edad no especificada de una persona de 18 años y mas
  expect_identical(sum(edades[persona] %in% 71:97), esperado$mayores, info = etiqueta)
  expect_identical(sum(edades[persona] == 98), esperado$sin_edad, info = etiqueta)
  # Su sexo y su edad: en 2012 no estan en su cuestionario
  if (year == 2012) {
    expect_false(any(c("SEXO", "EDAD") %in% names(modulo)))
  } else {
    expect_identical(modulo$SEXO, residentes$SEXO[persona], info = etiqueta)
    expect_identical(as.integer(modulo[[if (year == 2024) "EDAD_V" else "EDAD"]]), edades[persona], info = etiqueta)
  }
  # Desde 2021, la escolaridad de los residentes es solo la de la jefa o el jefe del hogar
  if (year >= 2021) {
    jefatura <- residentes[[if (year == 2021) "P2_3" else "PAREN"]] == "1"
    expect_identical(sum(jefatura), esperado$hogares, info = etiqueta)
    for (columna in c("NIV", "GRA")) {
      expect_identical(is.na(residentes[[columna]]), !jefatura, info = paste(etiqueta, columna))
    }
    expect_false(anyNA(modulo[if (year == 2021) c("P3_1_1", "P3_1_2") else c("NIV", "GRA")]), info = etiqueta)
  }
  # La vivienda dice cuantos hogares y cuantos residentes tiene
  cuantos <- function(cuales) as.integer(table(factor(cuales, levels = viviendas)))
  faltan <- cuantos(clave("residentes", llaves$viviendas)[primero]) != as.integer(ifelse(is.na(tablas$viviendas$P1_3), 1, tablas$viviendas$P1_3)) |
    cuantos(clave("residentes", llaves$viviendas)) != as.integer(tablas$viviendas$P1_1)
  expect_identical(sum(faltan), if (year == 2015) 4L else 0L, info = paste(etiqueta, "viviendas a las que les faltan residentes"))
}

# Los DBF, sin interpretarlos: registros declarados, leidos y borrados, y campos con
# decimales que no declaran.
revisar_archivos_enif <- function(etiqueta, year) {
  ediciones <- encuesta_ediciones("enif")
  carpeta <- inegi_descomprimir(ruta_cache(ediciones$url[ediciones$year == year]), anidados = FALSE)
  on.exit(unlink(carpeta, recursive = TRUE))
  archivos <- buscar_archivos(carpeta, extension = "dbf")
  expect_length(archivos, c("2012" = 4, "2015" = 5, "2018" = 4)[[as.character(year)]])
  for (archivo in archivos) {
    registros <- revisar_dbf(archivo)
    donde <- paste(etiqueta, basename(archivo))
    expect_identical(registros$leidos, registros$declarados, info = donde)
    expect_identical(registros$borrados, 0L, info = donde)
    expect_identical(registros$con_decimales, character(), info = donde)
  }
}

test_that("EN VIVO: enif() lee las 17 tablas de la ENIF", {
  en_vivo()
  years <- c(2012, 2015, 2018, 2021, 2024)
  expect_true(all(years %in% bases_importinegi("enif")$year))
  for (year in years) {
    etiqueta <- paste("ENIF", year)
    invisible(gc(reset = TRUE))
    inicio <- Sys.time()
    avisos <- testthat::capture_warnings(mensajes <- testthat::capture_messages(tablas <- enif(year)))
    segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
    memoria <- gc()
    pico <- sum(memoria[, max(which(colnames(memoria) == "(Mb)"))])
    cat("[en vivo] ", etiqueta, ": ", round(segundos, 1), " segundos; las tablas ocupan ",
        round(sum(vapply(tablas, utils::object.size, numeric(1))) / 1024^2, 1), " MB; pico de memoria de R: ", round(pico), " MB\n", sep = "")
    expect_identical(avisos, character(), info = etiqueta)
    # El aviso de que une los archivos del cuestionario (regla A-11)
    union <- grep("los une en una sola tabla", mensajes, value = TRUE)
    expect_length(union, if (year <= 2018) 1 else 0)
    cat("[en vivo] ", etiqueta, " avisos: ", if (length(union) > 0) union else "ninguno\n", sep = "")
    expect_match(attr(tablas, "descriptor"), paste0("/enif/", year, "/.*(fd_enif", year, "|enif_", year, "_fd)"), info = etiqueta)
    esperadas <- dimensiones_enif()
    esperadas <- esperadas[esperadas$year == year, ]
    expect_named(tablas, esperadas$tabla)
    for (nombre in names(tablas)) {
      revisar_tabla_enif(paste(etiqueta, nombre), tablas[[nombre]], esperadas[esperadas$tabla == nombre, ], mensajes)
    }
    revisar_niveles_enif(etiqueta, tablas, year)
    if (year <= 2018) {
      revisar_archivos_enif(etiqueta, year)
    }

    # `estado` elige filas en 2024; en las demas, el INEGI no publica la entidad
    mensajes <- testthat::capture_messages(propias <- enif(year, estado = c("Colima", "Jalisco")))
    expect_named(propias, names(tablas))
    if (year < 2024) {
      expect_false("ENT" %in% unlist(lapply(tablas, names)), info = etiqueta)
      expect_match(mensajes, "El INEGI no publica la entidad federativa en la ENIF", fixed = TRUE, all = FALSE)
      expect_identical(propias, tablas, info = etiqueta)
    } else {
      viviendas <- tablas$viviendas
      expect_setequal(viviendas$ENT, sprintf("%02d", 1:32))
      expect_setequal(propias$viviendas$ENT, c("06", "14"))
      cuales <- viviendas$LLAVEVIV[viviendas$ENT %in% c("06", "14")]
      for (nombre in names(tablas)) {
        completa <- tablas[[nombre]]$LLAVEVIV
        expect_identical(propias[[nombre]]$LLAVEVIV, completa[completa %in% cuales], info = paste(etiqueta, nombre))
      }
      # Las llaves en una sola columna son las mismas
      partes <- tablas$modulo
      expect_identical(partes$LLAVEMOD, paste0(partes$FOLIO, partes$VIV_SEL, partes$HOGAR, partes$N_REN))
    }
    cat("[en vivo] ", etiqueta, " Colima y Jalisco: ",
        paste(names(propias), vapply(propias, nrow, integer(1)), sep = "=", collapse = " "), "\n", sep = "")
  }
})

test_that("EN VIVO: las respuestas abiertas de la ENIF de 2015 conservan sus letras", {
  en_vivo()
  modulo <- suppressMessages(enif(2015, tabla = "modulo"))
  abiertas <- modulo[grep("^P.*A$", names(modulo))]
  # Dos vienen vacias
  expect_length(abiertas, 59)
  expect_identical(sum(!is.na(abiertas)), 8666L)
  # El descriptor la llama P6_8A
  expect_true("P6_8_A" %in% names(abiertas))
  expect_identical(sum(vapply(modulo, function(x) sum(grepl("[^ -~]", x)), integer(1))), 149L)
  # Las letras del español y dos que el INEGI escribio asi: una A con acento grave y un acento suelto
  letras <- unique(unlist(strsplit(gsub("[ -~]", "", textos_distintos(abiertas)), "")))
  expect_setequal(letras, c("\u00c1", "\u00c9", "\u00cd", "\u00d3", "\u00da", "\u00d1", "\u00c0", "\u00b4"))
})

# Con que variables se calcula quien tiene cada producto financiero: el cuadro de la vineta.
productos_enif <- function() {
  list(
    "2012" = list(cuenta = "P5_3", credito = "P6_4", seguro = "P7_1", retiro = "P8_1"),
    "2015" = list(cuenta = "P5_4", credito = "P6_4", seguro = "P7_1", retiro = "P8_1"),
    "2018" = list(cuenta = paste0("P5_9_", 1:8), credito = paste0("P6_8_", 1:8), seguro = c("P8_1", "P8_2"), retiro = "P9_1"),
    "2021" = list(cuenta = paste0("P5_4_", 1:9), credito = paste0("P6_2_", 1:9), seguro = c("P8_1", "P8_2"), retiro = "P9_1"),
    "2024" = list(cuenta = paste0("P5_4_", 1:9), credito = paste0("P6_2_", 1:9), seguro = "P8_1", retiro = "P9_1")
  )
}

test_that("EN VIVO: la ENIF da las cifras que publica el INEGI", {
  en_vivo()
  # Personas de 18 a 70 años con cada producto y con al menos uno. En 2012, la cifra
  # publicada cuenta a quienes tienen atencion medica de una institucion publica
  publicadas <- list(
    "2012" = c(35.5, 27.5, 22.0, NA, 56.0), "2015" = c(44.1, 29.1, 24.8, 41.2, 68.4), "2018" = c(47.1, 31.1, 25.4, 39.5, 68.3),
    "2021" = c(49.1, 32.7, 21.0, 39.1, 67.8), "2024" = c(63.0, 37.3, 22.9, 42.2, 76.5)
  )
  personas <- c("2018" = 54040320, "2021" = 56723851, "2024" = 66299953)
  for (year in names(publicadas)) {
    modulo <- suppressMessages(enif(as.integer(year), tabla = "modulo"))
    if (year >= "2021") {
      modulo <- modulo[as.integer(modulo[[if (year == "2024") "EDAD_V" else "EDAD"]]) <= 70, ]
    }
    factor <- modulo[[if (year == "2021") "FAC_ELE" else "FAC_PER"]]
    # 1 es si; 2, no, y 9, no sabe
    expect_true(all(unlist(modulo[unlist(productos_enif()[[year]])]) %in% c("1", "2", "9", NA)), info = year)
    tiene <- vapply(productos_enif()[[year]], function(variables) {
      rowSums(modulo[variables] == "1", na.rm = TRUE) > 0
    }, logical(nrow(modulo)))
    alguno <- rowSums(tiene) > 0
    calculadas <- 100 * c(colSums(tiene * factor), alguno = sum(factor[alguno])) / sum(factor)
    cat("[en vivo] ENIF ", year, ", 18 a 70 a\u00f1os: ", paste(names(calculadas), round(calculadas, 2), sep = "=", collapse = " "), "\n", sep = "")
    con_cifra <- !is.na(publicadas[[year]])
    expect_equal(round(unname(calculadas), 1)[con_cifra], publicadas[[year]][con_cifra], info = year)
    if (year %in% names(personas)) {
      expect_equal(sum(factor[alguno]), personas[[year]], info = year)
    }
  }

  # Hogares de 2018, con una fila de cada uno en los residentes
  residentes18 <- suppressMessages(enif(year = 2018, tabla = "residentes"))
  hogares18 <- residentes18[!duplicated(residentes18[, c("UPM", "VIV_SEL", "HOGAR")]), ]
  expect_equal(sum(hogares18$FAC_HOG), 35166264)
})

test_that("EN VIVO: los ejemplos de la ENIF dan las cifras de la vineta", {
  en_vivo()
  modulo21 <- suppressMessages(enif(year = 2021, tabla = "modulo"))
  tablas24 <- suppressMessages(enif(year = 2024))
  modulo24 <- tablas24$modulo
  modulo21 <- modulo21[as.numeric(modulo21$EDAD) <= 70, ]
  modulo24 <- modulo24[as.numeric(modulo24$EDAD_V) <= 70, ]
  cuentas <- paste0("P5_4_", 1:9)
  modulo21$CUENTA <- rowSums(modulo21[, cuentas] == "1", na.rm = TRUE) > 0
  modulo24$CUENTA <- rowSums(modulo24[, cuentas] == "1", na.rm = TRUE) > 0
  expect_equal(round(100 * weighted.mean(modulo21$CUENTA, modulo21$FAC_ELE), 1), 49.1)
  expect_equal(round(100 * weighted.mean(modulo24$CUENTA, modulo24$FAC_PER), 1), 63.0)
  region24 <- xtabs(FAC_PER ~ REGION + CUENTA, data = modulo24)
  por_region <- 100 * prop.table(region24, margin = 1)[, "TRUE"]
  cat("[en vivo] ENIF 2024, con cuenta por region: ", paste(round(por_region, 2), collapse = ", "), "\n", sep = "")
  expect_equal(round(por_region, 1), c("1" = 71.3, "2" = 69.6, "3" = 57.8, "4" = 69.9, "5" = 62.5, "6" = 55.5))

  # Las entidades de cada region, y las personas elegidas de cada entidad
  regiones <- list(
    "1" = c(2, 3, 8, 10, 25, 26), "2" = c(5, 19, 24, 28), "3" = c(1, 6, 11, 14, 16, 18, 22, 32), "4" = 9,
    "5" = c(13, 15, 17, 21, 29, 30), "6" = c(4, 7, 12, 20, 23, 27, 31)
  )
  viviendas <- tablas24$viviendas
  expect_identical(lapply(split(as.numeric(viviendas$ENT), viviendas$REGION), function(x) sort(unique(x))), regiones)
  entidad <- viviendas$ENT[match(tablas24$modulo$LLAVEVIV, viviendas$LLAVEVIV)]
  expect_identical(range(table(entidad)), c(315L, 952L))

  # El que une a la persona elegida de 2012 con los residentes
  tablas12 <- suppressMessages(enif(year = 2012, tabla = c("modulo", "residentes")))
  llaves12 <- attr(tablas12, "llave")
  personas12 <- merge(
    tablas12$modulo, tablas12$residentes[, c(llaves12$residentes, "SEXO")],
    by.x = llaves12$modulo, by.y = llaves12$residentes
  )
  expect_identical(nrow(personas12), nrow(tablas12$modulo))
  sexo12 <- xtabs(FAC_PER ~ SEXO + P5_3, data = personas12)
  expect_equal(round(100 * prop.table(sexo12, margin = 1)[, "1"], 1), c("1" = 41.7, "2" = 30.3))

  # El de la ayuda
  llave <- attr(viviendas, "llave")
  personas <- merge(tablas24$modulo, viviendas[, c(llave, "P0_4_2")], by = llave)
  expect_identical(nrow(personas), nrow(tablas24$modulo))
  expect_identical(ncol(personas), ncol(tablas24$modulo) + 1L)
  expect_true(all(personas$P0_4_2 %in% c("1", "2")))
})
