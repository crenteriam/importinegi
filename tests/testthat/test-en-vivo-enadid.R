# Pruebas en vivo de enadid(): descargan del INEGI los seis zip de la ENADID de 1992 a
# 2023 (136 MB) y leen sus 38 tablas. Solo corren con IMPORTINEGI_EN_VIVO=true (ver
# .github/workflows/pruebas-en-vivo.yaml).
#
# Comprueban, con la funcion del paquete, lo que se leyo de esos archivos el 28 de
# diciembre de 2026 desde un navegador, sin el paquete: las filas y las columnas, las
# llaves, la suma de los factores de expansion y la correspondencia entre viviendas,
# hogares, personas, mujeres y embarazos. Tambien comprueban las cifras publicadas que
# cita la vineta y lo que afirma la ayuda sobre los datos.

# Filas, columnas, factor de expansion de cada tabla y su suma. Las columnas de las
# mujeres son las de los dos archivos unidos.
dimensiones_enadid <- function() {
  utils::read.table(header = TRUE, stringsAsFactors = FALSE, text = "
    year tabla                filas columnas factor         suma
    1992 hogares              57901       39 FVIV       18086552
    1992 residentes          277552       53 FVIV       85966216
    1992 mujeres              69538       91 FMUJ       23497466
    1992 embarazos           201733       36 FMUJ       63721824
    1992 migrantes             7606       21 FVIV        2002722
    1992 defunciones           7528       16 FVIV        2396321
    1997 hogares              73412       31 FAC_VIV    21143071
    1997 residentes          325558       66 FAC_VIV    94016183
    1997 mujeres              88022      170 FAC_MUJ    26783514
    1997 embarazos           267902       34 FAC_MUJ    79657237
    1997 migrantes             8277       23 FAC_VIV     2125884
    1997 defunciones           8775       21 FAC_VIV     2595481
    1997 penultimo_embarazo   25158       90 FAC_MUJ     7364655
    1997 anticonceptivos      62920       24 FAC_MUJ    18401216
    1997 uniones               5444       20 FAC_MUJ     1511771
    2009 hogares              91217       56 FAC_VIV    29376187
    2009 residentes          343887       83 FAC_VIV   112665847
    2009 mujeres             100515      227 FAC_MUJER  33133123
    2009 embarazos           205562       25 FAC_MUJER  68432220
    2009 migrantes             4872       34 FAC_VIV     1639814
    2014 viviendas            91982       43 FAC_VIV    31396076
    2014 hogares              94422       28 FAC_VIV    32331591
    2014 residentes          348450       90 FAC_VIV   119990073
    2014 mujeres              98711      319 FAC_PER    35204085
    2014 embarazos           205819       47 FAC_PER    71749223
    2014 migrantes             2289       48 FAC_VIV      719242
    2018 viviendas           106997       42 FAC_VIV    34516900
    2018 hogares             109546       27 FAC_VIV    35316306
    2018 residentes          385978       93 FAC_VIV   124994566
    2018 mujeres             108439      355 FAC_PER    36410064
    2018 embarazos           214023       47 FAC_PER    70116246
    2018 migrantes             2611       55 FAC_VIV      760779
    2023 viviendas           106749       50 FAC_VIV    38058706
    2023 hogares             108894       26 FAC_VIV    38898144
    2023 residentes          359018      103 FAC_VIV   129477554
    2023 mujeres             103338      385 FAC_MOD    37964542
    2023 embarazos           189432       46 FAC_PER    68688052
    2023 migrantes             3660       52 FAC_HOG     1219710
  ")
}

# Tablas en que varias personas de un hogar llevan el mismo numero, y cuantas filas
# repiten uno que ya aparecio.
numeros_repetidos_enadid <- function() {
  data.frame(
    year = c(1992, 1992, 2009), tabla = c("migrantes", "defunciones", "migrantes"),
    numero = c("P7_2", "P8_2", "N_MIG"), repetidos = c(34L, 6L, 30L), stringsAsFactors = FALSE
  )
}

test_that("el inventario de la prueba en vivo es el de las 38 tablas de la ENADID", {
  esperadas <- dimensiones_enadid()
  tablas <- encuesta_tablas("enadid")
  tablas <- tablas[tablas$year <= 2023, ]
  expect_identical(esperadas$year, tablas$year)
  expect_identical(esperadas$tabla, tablas$tabla)
  # 5,442,300 filas en los 44 archivos: las de las mujeres se cuentan dos veces
  mujeres <- esperadas$tabla == "mujeres"
  expect_identical(sum(esperadas$filas) + sum(esperadas$filas[mujeres]), 5442300L)
})

# Comprueba una tabla y escribe un resumen.
revisar_tabla_enadid <- function(etiqueta, datos, esperada, mensajes) {
  describir_tabla(etiqueta, datos)
  expect_identical(class(datos), "data.frame", info = etiqueta)
  expect_identical(dim(datos), c(esperada$filas, esperada$columnas), info = etiqueta)
  expect_identical(names(datos), toupper(names(datos)), info = etiqueta)
  expect_identical(anyDuplicated(names(datos)), 0L, info = etiqueta)
  expect_identical(.row_names_info(datos), -nrow(datos), info = etiqueta)
  revisar_columnas(etiqueta, datos, mensajes)
  revisar_texto(etiqueta, datos)
  # La llave identifica cada fila, salvo en tres tablas, donde es la del hogar
  llave <- attr(datos, "llave")
  expect_false(anyNA(datos[llave]), info = paste(etiqueta, "llave en blanco"))
  casos <- numeros_repetidos_enadid()
  caso <- casos[casos$year == esperada$year & casos$tabla == esperada$tabla, ]
  if (nrow(caso) == 0) {
    expect_identical(anyDuplicated(enoe_clave(datos, llave)), 0L, info = paste(etiqueta, "llave repetida"))
  } else {
    expect_identical(llave[length(llave)], "HOGAR", info = etiqueta)
    con_numero <- enoe_clave(datos, c(llave, caso$numero))
    expect_identical(sum(duplicated(con_numero)), caso$repetidos, info = paste(etiqueta, "numeros repetidos"))
  }
  # El factor es un numero entero mayor que cero, y es el unico
  factores <- intersect(names(datos), c("FVIV", "FMUJ", "FAC_VIV", "FAC_MUJ", "FAC_MUJER", "FAC_PER", "FAC_MOD", "FAC_HOG"))
  expect_identical(factores, esperada$factor, info = etiqueta)
  valores <- datos[[esperada$factor]]
  expect_true(is.numeric(valores), info = paste(etiqueta, "tipo del factor"))
  expect_true(all(valores > 0 & valores == round(valores)), info = paste(etiqueta, "factores"))
  expect_equal(sum(as.numeric(valores)), esperada$suma, info = etiqueta)
  # Todo lo demas es texto, menos un indicador de las mujeres de 2009
  numericas <- names(datos)[vapply(datos, is.numeric, logical(1))]
  expect_setequal(numericas, c(esperada$factor, intersect(names(datos), "IND_MUJ_OK")))
  expect_identical("IND_MUJ_OK" %in% numericas, esperada$year == 2009 && esperada$tabla %in% c("mujeres", "embarazos"), info = etiqueta)
  # Las variables del diseño muestral que nombran la ayuda y la vineta
  diseno <- switch(
    as.character(esperada$year),
    "1992" = c("ZONA", "ESTRATO", "CONTROL"), "1997" = c("ZONA", "ESTRATO", "UPM"),
    "2009" = c("ESTDIS", "UPM_DIS"), c("EST_DIS", "UPM_DIS")
  )
  todas <- esperada$year != 2009 || esperada$tabla == "hogares"
  expect_identical(diseno %in% names(datos), rep(todas, length(diseno)), info = paste(etiqueta, "diseno"))
  invisible(NULL)
}

# Cada persona tiene su hogar, cada mujer es una residente y cada embarazo es de una mujer.
revisar_niveles_enadid <- function(etiqueta, tablas, year) {
  llaves <- attr(tablas, "llave")
  de_la_vivienda <- setdiff(llaves$hogares, "HOGAR")
  de_la_mujer <- llaves$mujeres
  clave <- function(nombre, columnas) enoe_clave(tablas[[nombre]], columnas)
  corresponden <- function(titulo, propias, ajenas) {
    expect_identical(sum(!propias %in% ajenas), 0L, info = paste(etiqueta, titulo))
  }
  hogares <- clave("hogares", llaves$hogares)
  viviendas <- clave("hogares", de_la_vivienda)
  if (year >= 2014) {
    expect_identical(llaves$viviendas, de_la_vivienda, info = etiqueta)
    expect_setequal(clave("viviendas", de_la_vivienda), viviendas)
  } else {
    # Los datos de la vivienda vienen solo en uno de sus hogares, el primero
    casos <- data.frame(year = c(1992, 1997, 2009), viviendas = c(57017L, 72043L, 89266L),
                        suma = c(17781461, 20768861, 28672271), sin_datos = c(885L, 1369L, 1951L))
    caso <- casos[casos$year == year, ]
    primero <- !duplicated(viviendas)
    expect_identical(sum(primero), caso$viviendas, info = etiqueta)
    expect_equal(sum(tablas$hogares[[if (year == 1992) "FVIV" else "FAC_VIV"]][primero]), caso$suma, info = etiqueta)
    con_datos <- rowSums(!is.na(tablas$hogares[grep("^P1_", names(tablas$hogares))])) > 0
    expect_identical(sum(!con_datos), caso$sin_datos, info = etiqueta)
    expect_identical(anyDuplicated(viviendas[con_datos]), 0L, info = etiqueta)
  }
  corresponden("residentes sin hogar", clave("residentes", llaves$hogares), hogares)
  corresponden("hogares sin residentes", hogares, clave("residentes", llaves$hogares))
  corresponden("migrantes sin hogar", clave("migrantes", llaves$hogares), hogares)
  corresponden("embarazos sin mujer", clave("embarazos", de_la_mujer), clave("mujeres", de_la_mujer))
  for (otra in intersect(names(tablas), "defunciones")) {
    corresponden(paste(otra, "sin hogar"), clave(otra, llaves$hogares), hogares)
  }
  for (otra in intersect(names(tablas), c("penultimo_embarazo", "anticonceptivos", "uniones"))) {
    corresponden(paste(otra, "sin mujer"), clave(otra, de_la_mujer), clave("mujeres", de_la_mujer))
  }
  # Las mujeres son residentes de 15 a 54 años. Su edad es la misma en las dos tablas
  # desde 2009
  persona <- match(clave("mujeres", de_la_mujer), clave("residentes", llaves$residentes))
  expect_false(anyNA(persona), info = paste(etiqueta, "mujeres que no son residentes"))
  sexo <- switch(as.character(year), "1992" = "P3_7", "1997" = "P3_4", "SEXO")
  expect_identical(unique(tablas$residentes[[sexo]][persona]), "2", info = etiqueta)
  edad <- as.integer(tablas$mujeres[[switch(as.character(year), "1992" = "P9_2", "1997" = "P9_2A", "2014" = "P5_2", "P5_2_1")]])
  expect_identical(range(edad), c(15L, 54L), info = etiqueta)
  otra <- as.integer(tablas$residentes[[switch(as.character(year), "1992" = "P3_8", "1997" = "P3_5", "EDAD")]][persona])
  expect_identical(sum(edad != otra), switch(as.character(year), "1992" = 8601L, "1997" = 8774L, 0L), info = paste(etiqueta, "edad"))
  # Los migrantes que ya regresaron son residentes del hogar
  if (year >= 2014) {
    regreso <- tablas$migrantes[[if (year == 2014) "LLAVE_MIGR" else "LLAVE_PER"]]
    regreso <- regreso[!is.na(regreso)]
    expect_length(regreso, c("2014" = 885, "2018" = 872, "2023" = 768)[[as.character(year)]])
    corresponden("migrantes de regreso que no son residentes", regreso, tablas$residentes$LLAVE_PER)
  }
  # En 1997, una fila por union anterior a la ultima
  if (year == 1997) {
    uniones <- table(clave("uniones", de_la_mujer))
    declaradas <- tablas$mujeres$P14_8[match(names(uniones), clave("mujeres", de_la_mujer))]
    expect_identical(as.integer(uniones), as.integer(declaradas), info = paste(etiqueta, "uniones"))
  }
}

# Los DBF, sin interpretarlos: registros declarados, leidos y borrados, y campos con
# decimales que no declaran.
revisar_archivos_enadid <- function(etiqueta, year) {
  ediciones <- encuesta_ediciones("enadid")
  carpeta <- inegi_descomprimir(ruta_cache(ediciones$url[ediciones$year == year]), anidados = FALSE)
  on.exit(unlink(carpeta, recursive = TRUE))
  archivos <- buscar_archivos(carpeta, extension = "dbf")
  expect_length(archivos, c("1992" = 7, "1997" = 10, "2009" = 6, "2014" = 7, "2018" = 7)[[as.character(year)]])
  for (archivo in archivos) {
    registros <- revisar_dbf(archivo)
    donde <- paste(etiqueta, basename(archivo))
    expect_identical(registros$leidos, registros$declarados, info = donde)
    expect_identical(registros$borrados, 0L, info = donde)
    expect_identical(registros$con_decimales, character(), info = donde)
  }
}

test_that("EN VIVO: enadid() lee las 38 tablas de la ENADID", {
  en_vivo()
  years <- c(1992, 1997, 2009, 2014, 2018, 2023)
  expect_true(all(years %in% bases_importinegi("enadid")$year))
  for (year in years) {
    etiqueta <- paste("ENADID", year)
    invisible(gc(reset = TRUE))
    inicio <- Sys.time()
    avisos <- testthat::capture_warnings(mensajes <- testthat::capture_messages(tablas <- enadid(year)))
    segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
    memoria <- gc()
    pico <- sum(memoria[, max(which(colnames(memoria) == "(Mb)"))])
    cat("[en vivo] ", etiqueta, ": ", round(segundos, 1), " segundos; las tablas ocupan ",
        round(as.numeric(utils::object.size(tablas)) / 1024^2), " MB (la mayor, ",
        round(max(vapply(tablas, utils::object.size, numeric(1))) / 1024^2), " MB); pico de memoria de R: ", round(pico),
        " MB\n", sep = "")
    expect_identical(avisos, character(), info = etiqueta)
    # El aviso de que une los dos archivos de las mujeres (regla A-11), y el de los jefes
    # del hogar que viven en otro lugar (regla A-9)
    union <- grep("los une en una sola tabla", mensajes, value = TRUE)
    expect_length(union, 1)
    jefes <- grep("viven en otro lugar", mensajes, value = TRUE)
    expect_length(jefes, if (year <= 1997) 1 else 0)
    if (year <= 1997) {
      expect_match(jefes, if (year == 1992) "incluye a 1,324 jefes" else "incluye a 1,223 jefes", fixed = TRUE)
    }
    cat("[en vivo] ", etiqueta, " avisos: ", union, jefes, sep = "")
    # La nota del INEGI sobre los archivos de 2023
    expect_identical(is.null(attr(tablas, "nota")), year != 2023, info = etiqueta)
    expect_match(attr(tablas, "descriptor"), paste0("/enadid/", year, "/.*fd_enadid", substr(year, 3, 4)), info = etiqueta)
    esperadas <- dimensiones_enadid()
    esperadas <- esperadas[esperadas$year == year, ]
    expect_named(tablas, esperadas$tabla)
    for (nombre in names(tablas)) {
      revisar_tabla_enadid(paste(etiqueta, nombre), tablas[[nombre]], esperadas[esperadas$tabla == nombre, ], mensajes)
    }
    revisar_niveles_enadid(etiqueta, tablas, year)
    if (year < 2023) {
      revisar_archivos_enadid(etiqueta, year)
    }

    # `estado` conserva las filas de las entidades, que estan en todas las tablas
    variable <- if (year == 1992) "IENT" else "ENT"
    propias <- suppressMessages(enadid(year, estado = c("Colima", "Jalisco")))
    expect_named(propias, names(tablas))
    for (nombre in names(tablas)) {
      claves <- tablas[[nombre]][[variable]]
      expect_setequal(claves, sprintf("%02d", 1:32))
      expect_setequal(propias[[nombre]][[variable]], c("06", "14"))
      expect_identical(nrow(propias[[nombre]]), sum(claves %in% c("06", "14")), info = paste(etiqueta, nombre))
    }
    cat("[en vivo] ", etiqueta, " Colima y Jalisco: ",
        paste(names(propias), vapply(propias, nrow, integer(1)), sep = "=", collapse = " "), "\n", sep = "")
    rm(tablas, propias)
    invisible(gc())
  }
})

test_that("EN VIVO: las respuestas abiertas de 1992 y 1997 conservan sus letras", {
  en_vivo()
  # Vienen en una pagina de codigos de DOS que los DBF no declaran
  for (caso in list(c(1992, 7, 915), c(1997, 4, 126))) {
    mujeres <- suppressMessages(enadid(caso[1], tabla = "mujeres"))
    con_letras <- vapply(mujeres, function(x) sum(grepl("[^ -~]", x)), integer(1))
    expect_length(con_letras[con_letras > 0], caso[2])
    expect_equal(sum(con_letras), caso[3], info = caso[1])
    textos <- textos_distintos(mujeres[names(con_letras)[con_letras > 0]])
    # Solo letras del español, comillas y acentos sueltos: ningun signo de otra pagina
    raros <- grep("[^ -~\u00c1\u00c9\u00cd\u00d3\u00da\u00dc\u00d1\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc\u00f1\u00b4\u00aa\u00ba\u00f2]", textos, value = TRUE)
    expect_identical(raros, character(), info = caso[1])
  }
})

# Tasa global de fecundidad de los tres años anteriores a la encuesta, con el codigo de
# la vineta, y las tasas de cada grupo de edad.
fecundidad_enadid <- function(year, factor) {
  tablas <- suppressMessages(enadid(year = year, tabla = c("mujeres", "embarazos")))
  mujeres <- tablas$mujeres
  embarazos <- tablas$embarazos
  periodo <- year - 3:1
  meses <- function(mes, year) 12 * as.numeric(year) + ifelse(mes == "99", 6, as.numeric(mes))
  mujeres$NACIO <- meses(mujeres$P5_1_1, mujeres$P5_1_2)
  nacidos <- embarazos[embarazos$RESEMB %in% c("1", "2") & embarazos$P5_17_2 %in% periodo, ]
  nacidos <- merge(nacidos, mujeres[, c("LLAVE_MUJ", "NACIO")], by = "LLAVE_MUJ")
  nacidos$EDAD_MADRE <- (meses(nacidos$P5_17_1, nacidos$P5_17_2) - nacidos$NACIO) %/% 12
  tasas <- vapply(seq(15, 45, by = 5), function(edad) {
    nacimientos <- sum(nacidos$FAC_PER[nacidos$EDAD_MADRE %in% edad:(edad + 4)])
    desde <- pmax(mujeres$NACIO + 12 * edad, meses("01", periodo[1]))
    hasta <- pmin(mujeres$NACIO + 12 * (edad + 5), meses("01", year))
    nacimientos / sum(mujeres[[factor]] * pmax(hasta - desde, 0) / 12)
  }, numeric(1))
  cat("[en vivo] ENADID ", year, ", tasa global de fecundidad de ", periodo[1], " a ", periodo[3], ": ",
      round(5 * sum(tasas), 4), "; por grupo de edad: ", paste(round(1000 * tasas, 2), collapse = ", "), "\n", sep = "")
  list(tgf = 5 * sum(tasas), tasas = 1000 * tasas, nacidos = nrow(nacidos))
}

test_that("EN VIVO: la ENADID da las cifras que publica el INEGI", {
  en_vivo()
  # Migrantes internacionales de 2023: 1.2 millones, 78.5 % hombres
  migrantes23 <- suppressMessages(enadid(year = 2023, tabla = "migrantes"))
  expect_equal(sum(migrantes23$FAC_HOG), 1219710)
  hombres <- 100 * weighted.mean(migrantes23$P4_6 == "1", migrantes23$FAC_HOG)
  cat("[en vivo] ENADID 2023, migrantes hombres: ", round(hombres, 3), " %\n", sep = "")
  expect_equal(round(hombres, 1), 78.5)

  # Fecundidad: 1.60 hijos por mujer de 2020 a 2022, 2.07 de 2015 a 2017 y 2.21 de 2011 a 2013
  reciente <- fecundidad_enadid(2023, "FAC_MOD")
  expect_equal(round(reciente$tgf, 2), 1.60)
  expect_equal(reciente$nacidos, 12974)
  # Las tasas publicadas; la de 15 a 19 años, 45.2, sale en 45.15
  expect_equal(reciente$tasas, c(45.2, 85.5, 84.3, 63.7, 32.4, 9.4, 0.5), tolerance = 0.002)
  expect_equal(round(fecundidad_enadid(2018, "FAC_PER")$tgf, 2), 2.07)
  expect_equal(round(fecundidad_enadid(2014, "FAC_PER")$tgf, 2), 2.21)

  # Poblacion de 1992 y 1997, sin los jefes que viven en otro lugar
  residentes92 <- suppressMessages(enadid(1992, tabla = "residentes"))
  residentes92 <- residentes92[!residentes92$P3_5 %in% c("1", "2"), ]
  expect_equal(sum(residentes92$FVIV), 85627971)
  expect_equal(sum(residentes92$FVIV[residentes92$P3_7 == "2"]), 43777195)
  tablas97 <- suppressMessages(enadid(year = 1997, tabla = c("residentes", "defunciones")))
  residentes97 <- tablas97$residentes
  residentes97 <- residentes97[!residentes97$P3_6 %in% c("1", "2"), ]
  expect_equal(sum(residentes97$FAC_VIV), 93716332)

  # Viviendas de 2009, con el primer hogar de cada una
  hogares09 <- suppressMessages(enadid(year = 2009, tabla = "hogares"))
  viviendas09 <- hogares09[hogares09$HOGAR == "1", ]
  expect_equal(sum(viviendas09$FAC_VIV), 28672271)
  # En 2009, `TAM_LOC` va de las localidades pequeñas a las grandes y `TLOC`, al reves
  expect_true(all(as.integer(hogares09$TAM_LOC) + as.integer(hogares09$TLOC) == 5))
})

test_that("EN VIVO: los ejemplos que unen tablas de la ENADID conservan todas las filas", {
  en_vivo()
  # El de la vineta
  tablas18 <- suppressMessages(enadid(year = 2018, tabla = c("hogares", "mujeres", "migrantes", "residentes")))
  hogares18 <- tablas18$hogares
  mujeres18 <- tablas18$mujeres
  llave18 <- attr(hogares18, "llave")
  expect_false("CLS_HOG" %in% names(mujeres18))
  unidas <- merge(mujeres18, hogares18[, c(llave18, "CLS_HOG")], by = llave18)
  expect_identical(nrow(unidas), nrow(mujeres18))
  expect_true(all(unidas$CLS_HOG %in% c(1:6, 9)))
  # Desde 2018, el 4 de `TAM_LOC` son las localidades mas pequeñas, las rurales
  localidades <- unique(tablas18$residentes[c("TAM_LOC", "T_LOC_UR")])
  expect_identical(localidades$TAM_LOC[localidades$T_LOC_UR == "2"], "4")
  # Los migrantes que ya regresaron, con sus datos de residente: es la misma persona
  regresaron <- merge(tablas18$migrantes, tablas18$residentes, by = "LLAVE_PER")
  expect_identical(nrow(regresaron), 872L)
  expect_identical(regresaron$P4_6, regresaron$SEXO)
  # El de la ayuda
  tablas <- suppressMessages(enadid(2023, tabla = c("hogares", "mujeres")))
  hogares <- tablas$hogares
  llave <- attr(hogares, "llave")
  mujeres <- merge(tablas$mujeres, hogares[, c(llave, "CLS_HOG")], by = llave)
  expect_identical(nrow(mujeres), nrow(tablas$mujeres))
  expect_false(anyNA(mujeres$CLS_HOG))
  # El CSV conserva los dos digitos que perdio el DBF de esta edicion
  expect_setequal(stats::na.omit(tablas$mujeres$P8_1_14C), c(14:21, 99))
})
