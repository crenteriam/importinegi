# Pruebas de cndhe(). Usa el motor de los censos de gobierno (R/gobierno.R), que
# se prueba tambien en test-cngmd.R, test-cndhf.R y test-cntaippdpf.R. Los
# archivos de muestra (fixtures/cndhe) son inventados y tienen la forma de los zip
# del INEGI; los genera data-raw/muestras_cndhe.R. El servidor de pruebas los
# entrega en las rutas del registro del paquete (helper-muestras.R).

quejas_2025 <- function(...) {
  suppressMessages(cndhe(2025, "proteccion", "solicitudes de queja", ...))
}

hechos_2021 <- function(...) {
  suppressMessages(cndhe(2021, "proteccion", "hechos violatorios", ...))
}

capacitacion_2020 <- function(...) {
  suppressMessages(cndhe(2020, "proteccion", "capacitaci\u00f3n", ...))
}

estructura_2017 <- function(...) {
  suppressMessages(cndhe(2017, "estructura", "Estructura organizacional", ...))
}

sin_conexion <- function(entorno = parent.frame()) {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", .local_envir = entorno)
}

# Mensajes de una llamada, sin los de las descargas
avisos <- function(expr) {
  mensajes <- character()
  withCallingHandlers(expr, message = function(m) {
    mensajes <<- c(mensajes, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  mensajes[!grepl("^Descargando ", mensajes)]
}

# Interfaz ------------------------------------------------------------------------

test_that("cndhe() tiene los argumentos de cngmd(), con `estado` antes de `tabla`", {
  expect_true("cndhe" %in% getNamespaceExports("importinegi"))
  expect_identical(names(formals(cndhe)), c("year", "modulo", "tema", "estado", "tabla"))
  expect_identical(formals(cndhe), formals(cngmd))
})

# Temas y modulos -----------------------------------------------------------------

test_that("el registro tiene los 174 temas del censo, en los modulos de cndhf()", {
  sin_conexion()
  temas <- gobierno_temas("cndhe")
  expect_identical(nrow(temas), 174L)
  expect_false(anyNA(temas))
  expect_identical(as.integer(table(temas$year)), c(20L, 21L, 20L, 18L, 18L, 17L, 17L, 21L, 22L))
  expect_identical(sort(unique(temas$year)), 2017:2025)
  por_modulo <- table(temas$year, temas$modulo)
  expect_identical(colnames(por_modulo), c("estructura", "proteccion"))
  expect_identical(as.integer(por_modulo[, "estructura"]), c(13L, 13L, 12L, 9L, 9L, 7L, 7L, 11L, 12L))
  expect_identical(as.integer(por_modulo[, "proteccion"]), c(7L, 8L, 8L, 9L, 9L, 10L, 10L, 10L, 10L))
  expect_identical(gobierno_modulos("cndhe"), gobierno_modulos("cndhf"))
  # Un tema no se repite dentro de una edicion
  expect_identical(anyDuplicated(temas[c("year", "modulo", "base")]), 0L)
  expect_identical(anyDuplicated(paste(temas$year, temas$modulo, normalizar_texto(temas$tema))), 0L)
  # Se leen los datos abiertos
  expect_true(all(temas$formato == "csv"))
  expect_true(all(grepl("/programas/cndhe/[0-9]{4}/datosabiertos/.*_csv[.]zip$", temas$url)))
  # Los temas de los otros censos no cambian
  expect_identical(nrow(gobierno_temas("cndhf")), 175L)
  expect_identical(nrow(gobierno_temas("cngmd")), 508L)
  expect_identical(nrow(gobierno_temas("cntaippdpf")), 186L)
})

test_that("cada tema se elige con su titulo y con el nombre de su archivo", {
  sin_conexion()
  temas <- gobierno_temas("cndhe")
  for (i in seq_len(nrow(temas))) {
    fila <- temas[i, ]
    for (texto in c(fila$tema, fila$base, fila$archivo)) {
      expect_identical(gobierno_elegir_tema("cndhe", fila$year, fila$modulo, texto)$url, fila$url,
                       info = paste(fila$year, texto))
    }
  }
  # Los de los ejemplos de la ayuda y de la vineta
  elegir <- function(year, modulo, tema) gobierno_elegir_tema("cndhe", year, modulo, tema)$base
  expect_identical(elegir(2025, "proteccion", "solicitudes de queja"), "solicitud_queja")
  expect_identical(elegir(2025, "estructura", "recursos presupuestales"), "rec_presup")
  expect_identical(elegir(2025, "estructura", "consejo consultivo"), "consejo_consultivo")
  expect_identical(elegir(2020, "proteccion", "capacitaci\u00f3n y difusi\u00f3n"), "capacitacion_difusion_forta_cultu_dh")
  expect_identical(
    gobierno_nombre_tabla(c("m2s3p1_cndhe2025.csv", "soliquej.csv", "DESCCONS.DBF", "m1s1p4_cndhf2025.csv"), "cndhe"),
    c("m2s3p1", "soliquej", "desccons", "m1s1p4_cndhf2025")
  )
})

test_that("los argumentos se validan antes de descargar", {
  sin_conexion()
  expect_error(cndhe(), "Falta indicar el a\u00f1o en `year`.*cndhe\\(\\): 2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024, 2025")
  expect_error(cndhe(2016, "estructura", "consejo"), "`year = 2016` no est\u00e1 disponible")
  expect_error(cndhe(2025), "Falta indicar el m\u00f3dulo en `modulo`.*\"estructura\", \"proteccion\"")
  expect_error(cndhe(2025, "sujetos", "consejo"), "`modulo = \"sujetos\"` no es una opci\u00f3n v\u00e1lida")
  expect_error(cndhe(2025, "proteccion"), "Falta indicar el tema en `tema`.*solicitud_queja: Solicitudes de queja")
  expect_error(cndhe(2025, "proteccion", "expedientes"), "coincide con 4 temas del m\u00f3dulo \"proteccion\" de 2025")
  expect_error(cndhe(2025, "proteccion", "queja", estado = "Jalisko"), "Jalisko")
  expect_error(cndhe(2025, "proteccion", "queja", estado = c("nacional", "Jalisco")), "ya incluye a todas las entidades")
  expect_error(cndhe(2025, "proteccion", "queja", tabla = 3), "`tabla` debe ser el nombre")
  expect_error(cndhe(2025, "proteccion", "queja", tabla = c("indice", "m2s3p1")), "se pide sola")
})

# Claves ----------------------------------------------------------------------------

test_that("la clave del organismo que informa se devuelve en 2 digitos, tambien en su catalogo", {
  for (nombre in c("entidad", "entidad_a", "cvegeo")) {
    datos <- stats::setNames(data.frame(c("1", "14"), c("3", "NSS")), c(nombre, "total"))
    expect_identical(gobierno_preparar(datos, "cndhe")[[1]], c("01", "14"), info = nombre)
    catalogo <- stats::setNames(data.frame(c("1", "99"), c("Aguascalientes", "No especificado")), c(nombre, "descrip"))
    expect_identical(gobierno_preparar(catalogo, "cndhe", catalogo = TRUE)[[1]], c("01", "99"), info = nombre)
    expect_identical(gobierno_columnas_clave(datos, "cndhe")$informante, nombre)
  }
  # Los DBF la traen como numero
  expect_identical(gobierno_preparar(data.frame(entidad = c(1L, 14L)), "cndhe")$entidad, c("01", "14"))
  # Una columna que solo empieza igual no es la clave
  expect_identical(gobierno_columnas_clave(data.frame(entidades = 1, entidad_b = 1), "cndhe")$informante, character())
  # Las claves de los otros censos no cambian
  expect_named(gobierno_claves("cndhe"), c("informante", "municipio", "entidad", "mun"))
  expect_named(gobierno_claves("cndhf"), c("municipio", "entidad", "mun"))
  expect_named(gobierno_claves("cngmd"), c("municipio", "entidad", "mun"))
})

test_that("las claves del lugar se dejan en 2, 3 y 5 digitos", {
  datos <- gobierno_preparar(data.frame(
    entidad_a = c("1", "5"), enticve1 = c("1", "05"), ubicageo_e = c("1001", "5030"), municve1 = c("1", "030"),
    stringsAsFactors = FALSE
  ), "cndhe")
  expect_identical(datos$enticve1, c("01", "05"))
  expect_identical(datos$ubicageo_e, c("01001", "05030"))
  expect_identical(datos$municve1, c("001", "030"))
  expect_identical(gobierno_preparar(data.frame(cve_ent = c("9", "15"), stringsAsFactors = FALSE), "cndhe")$cve_ent, c("09", "15"))
})

test_that("la clave del municipio pegada a la de su entidad queda en 3 digitos", {
  expect_identical(
    gobierno_solo_municipio(c("5001", "05030", "14039", "030", "5001", NA, "NSS", "14999"),
                            c("05", "05", "14", "05", "14", "05", "05", "14")),
    # "5001" en la entidad 14 no es una clave pegada: no cambia
    c("001", "030", "039", "030", "5001", NA, "NSS", "999")
  )
  # Solo en este censo
  datos <- data.frame(enticve1 = "05", municve1 = "5001", stringsAsFactors = FALSE)
  expect_identical(gobierno_preparar(datos, "cndhe")$municve1, "001")
  expect_identical(gobierno_preparar(datos, "cndhf")$municve1, "5001")
})

test_that("las coordenadas son texto y \"No aplicable\" pasa a ser NA", {
  datos <- gobierno_preparar(data.frame(
    latitud = c("21.88", "19.43"), longitud = c("-102.29", "-99.13"), latitud1 = c("19:307540", "20"),
    longitu1 = c("-099.186492", "-99"), total = c("12", "No aplicable"), stringsAsFactors = FALSE
  ), "cndhe")
  expect_identical(datos$latitud, c("21.88", "19.43"))
  expect_identical(datos$longitud, c("-102.29", "-99.13"))
  expect_identical(datos$latitud1, c("19:307540", "20"))
  expect_identical(datos$longitu1, c("-099.186492", "-99"))
  expect_identical(datos$total, c(12L, NA))
})

# Lectura de cada edicion --------------------------------------------------------------

test_that("se lee la edicion 2025, con su indice, sus catalogos y su diccionario", {
  censo_local()
  quejas <- quejas_2025()
  expect_named(quejas, c("m2s3p1", "m2s3p2"))
  expect_match(attr(quejas, "fuente"), "/cndhe/2025/datosabiertos/m2/conjunto_de_datos_solicitud_queja_cndhe2025_csv[.]zip$")
  forma <- quejas$m2s3p1
  expect_named(forma, c("CVEGEO", "CVE_ENT", "FRECEPTT", "FRECEP1", "FRECEP2", "FRECEP4"))
  expect_identical(forma$CVEGEO, c("01", "14", "19", "30"))
  expect_identical(forma$FRECEPTT, c(60L, 210L, 90L, 85L))
  # "NSS" se conserva y su columna queda como texto; "NA" pasa a ser NA
  expect_identical(forma$FRECEP2, c("10", "NSS", "0", "5"))
  expect_identical(forma$FRECEP4, c(0L, 10L, 0L, NA))
  expect_identical(suppressWarnings(as.numeric(forma$FRECEP2)), c(10, NA, 0, 5))
  expect_identical(nrow(quejas$m2s3p2), 8L)

  una <- quejas_2025(tabla = "M2S3P1_cndhe2025")
  expect_identical(una, forma)
  indice <- quejas_2025(tabla = "indice")
  expect_identical(indice$TABLA, c("m2s3p1", "m2s3p2"))
  expect_match(indice$CONTENIDO[1], "seg\u00fan forma de recepci\u00f3n")
  expect_identical(attr(quejas, "indice"), structure(indice, fuente = NULL))
  # El catalogo de entidades da el nombre de cada una; "No aplica" se conserva
  catalogos <- quejas_2025(tabla = "catalogos")
  expect_named(catalogos, c("cve_ent", "meingque_f"))
  expect_identical(
    merge(forma, catalogos$cve_ent, by = c("CVEGEO", "CVE_ENT"))$NOM_ENT,
    c("Aguascalientes", "Jalisco", "Nuevo Le\u00f3n", "Veracruz de Ignacio de la Llave")
  )
  expect_identical(catalogos$meingque_f$DESCRIP[1], "No aplica")
  diccionario <- quejas_2025(tabla = "diccionario")
  expect_identical(diccionario$COLUMNA[diccionario$TABLA == "m2s3p1"], names(forma))
  expect_error(quejas_2025(tabla = "m2s3p9"), "`tabla = \"m2s3p9\"` no es una tabla del tema \"Solicitudes de queja\" \\(2025\\)")
})

test_that("`estado` conserva las filas de los organismos de esas entidades", {
  censo_local()
  dos <- quejas_2025(estado = c("Jalisco", "Nuevo Le\u00f3n"))
  expect_identical(dos$m2s3p1$CVEGEO, c("14", "19"))
  expect_identical(rownames(dos$m2s3p1), c("1", "2"))
  expect_identical(dos$m2s3p2$CVEGEO, rep(c("14", "19"), each = 2))
  # El tipo de las columnas se decide con todo el pais: no depende de `estado`
  expect_identical(quejas_2025(estado = "jal", tabla = "m2s3p1")$FRECEP2, "NSS")
  expect_identical(quejas_2025(estado = 1, tabla = "m2s3p1")$FRECEP2, "10")
  expect_identical(quejas_2025(estado = "nacional"), quejas_2025())
  expect_match(
    avisos(cndhe(2025, "proteccion", "queja", estado = "Jalisco", tabla = "m2s3p1")),
    "El INEGI publica este tema en un solo archivo nacional: .* se conservan las filas de Jalisco"
  )
})

test_that("`estado` elige por quien informa y no por el lugar", {
  censo_local()
  archivos <- suppressMessages(cndhe(2025, "estructura", "administraci\u00f3n de archivos", estado = "Ciudad de M\u00e9xico", tabla = "m1s11p3"))
  # El segundo archivo del organismo de la entidad 09 esta en la 15
  expect_identical(archivos$CVEGEO, c("09", "09"))
  expect_identical(archivos$CVE_ENT, c("09", "15"))
  expect_identical(archivos$MUNICVE1, c("015", "033"))
  expect_identical(archivos$LONGITU1, c("-099.130000", "-099.050000"))
  mexico <- suppressMessages(cndhe(2025, "estructura", "administraci\u00f3n de archivos", estado = "mex", tabla = "m1s11p3"))
  expect_identical(mexico$MUNICIP1, "TOLUCA")
})

test_that("en 2023, las claves de m2s9p3 quedan como en las demas tablas", {
  censo_local()
  hechos <- suppressMessages(cndhe(2023, "proteccion", "hechos violatorios"))
  expect_identical(hechos$m2s9p1$MUNICVE1, c("001", "030", "035", "039"))
  expect_identical(hechos$m2s9p3$MUNICVE1, c("001", "999", "030", "035", "039", "999"))
  expect_identical(hechos$m2s9p3$ENTIDAD_A, c("01", "01", "05", "05", "14", "14"))
  unida <- merge(hechos$m2s9p1, hechos$m2s9p3, by = c("ENTIDAD_A", "MUNICVE1"))
  expect_identical(nrow(unida), 4L)
  # Esta edicion no une tablas: no hay aviso
  expect_identical(avisos(cndhe(2023, "proteccion", "hechos violatorios")), character())
})

test_that("en 2018 y 2019 se reparan las letras con acento danadas", {
  censo_local()
  funciones <- suppressMessages(cndhe(2019, "estructura", "funciones espec\u00edficas"))
  expect_identical(
    funciones$funcespe$NOMBRE1,
    c("COORDINACI\u00d3N DE COMUNICACI\u00d3N", "SECRETAR\u00cdA T\u00c9CNICA", "UNIDAD DE NI\u00d1EZ Y \u00c1REAS P\u00daBLICAS")
  )
  expect_identical(funciones$funcespe$EJERCFUN, c("1", "2", "NSS"))
  nombres <- c("Aguascalientes", "Ciudad de M\u00e9xico", "M\u00e9xico", "Michoac\u00e1n de Ocampo", "Nuevo Le\u00f3n",
               "Quer\u00e9taro", "San Luis Potos\u00ed")
  for (year in 2018:2019) {
    tema <- if (year == 2018) "Estructura organizacional" else "funciones espec\u00edficas"
    catalogos <- suppressMessages(cndhe(year, "estructura", tema, tabla = "catalogos"))
    expect_identical(catalogos$entidad$DESCRIP, nombres, info = year)
    expect_identical(catalogos$entidad$ENTIDAD, c("01", "09", "15", "16", "19", "22", "24"))
  }
  # Las coordenadas de 2018 quedan como las publica el INEGI
  oficinas <- suppressMessages(cndhe(2018, "estructura", "Estructura organizacional", tabla = "oficcent"))
  expect_identical(oficinas$LATITUD, c("21.880000", "19 21 15", "25\u00b040'30\""))
  expect_identical(oficinas$TOTALCA1, c(3L, 12L, 5L))
})

test_that("en 2017 se lee de los microdatos la tabla que no esta en los datos abiertos", {
  censo_local()
  temas <- estructura_2017()
  # La tabla del DBF va en su lugar, con las del CSV
  expect_named(temas, c("desccons", "oficfora", "unidadmi"))
  # El diccionario de los datos abiertos describe tambien la tabla que falta en ellos
  expect_identical(attr(temas, "indice"), data.frame(TABLA = names(temas), CONTENIDO = c("Muestra inventada", NA, NA)))
  consejeras <- temas$desccons
  expect_named(consejeras, c("ENTIDAD", "SEXO_NS", "NRANGEDA", "FECHAINI"))
  expect_identical(consejeras$ENTIDAD, c("01", "14", "14"))
  expect_identical(consejeras$SEXO_NS, c(2L, 1L, 9L))
  expect_identical(consejeras$NRANGEDA, c(5L, NA, 7L))
  expect_identical(consejeras$FECHAINI, c("01/2015", "NSS", "06/2016"))
  csv <- "/cndhe/2017/datosabiertos/m1/Estruc_organizacional_cndhe2017_csv[.]zip$"
  dbf <- "/cndhe/2017/microdatos/m1/Estruc_organizacional_cndhe2017_dbf[.]zip$"
  # La lista da las dos direcciones; cada tabla, la suya
  expect_length(attr(temas, "fuente"), 2)
  expect_match(attr(temas, "fuente")[1], csv)
  expect_match(attr(temas, "fuente")[2], dbf)
  expect_match(attr(consejeras, "fuente"), dbf)
  expect_match(attr(temas$unidadmi, "fuente"), csv)
  # Sola, con `estado` y con otra tabla
  expect_identical(estructura_2017(tabla = "desccons"), consejeras)
  expect_identical(estructura_2017(tabla = "desccons", estado = "Jalisco")$SEXO_NS, c(1L, 9L))
  expect_named(estructura_2017(tabla = c("unidadmi", "desccons")), c("unidadmi", "desccons"))
  # Los microdatos solo se descargan si se pide esa tabla
  descargas <- function(...) {
    mensajes <- character()
    withCallingHandlers(cndhe(2017, "estructura", "Estructura organizacional", ...), message = function(m) {
      mensajes <<- c(mensajes, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
    sum(grepl("^Descargando ", mensajes))
  }
  expect_identical(descargas(), 2L)
  expect_identical(descargas(tabla = "desccons"), 2L)
  expect_identical(descargas(tabla = "unidadmi"), 1L)
  expect_identical(descargas(tabla = "indice"), 1L)
  expect_identical(descargas(tabla = "catalogos"), 1L)
  # El catalogo de sus variables viene con los datos abiertos
  catalogos <- estructura_2017(tabla = "catalogos")
  expect_identical(merge(consejeras, catalogos$sexo_ns)$DESCRIP, c("Hombre", "Mujer", "No se sabe"))
  expect_error(estructura_2017(tabla = "diccionario"), "como tabla desde la edici\u00f3n 2020")
})

test_that("solo tres temas de 2017 tienen tablas que faltan en los datos abiertos", {
  sin_conexion()
  temas <- gobierno_temas("cndhe")
  solo <- Map(function(year, base) gobierno_solo_dbf("cndhe", year, base), temas$year, temas$base)
  expect_identical(sort(unlist(solo, use.names = FALSE)), c("desccons", "infoesta", "presfunc"))
  expect_identical(unique(temas$year[lengths(solo) > 0]), 2017L)
  # Cada uno tiene su archivo de microdatos, con el mismo nombre
  for (i in which(lengths(solo) > 0)) {
    dbf <- gobierno_tema_dbf("cndhe", temas[i, ])
    expect_identical(nrow(dbf), 1L)
    expect_identical(sub("_dbf[.]zip$", "", basename(dbf$url)), sub("_csv[.]zip$", "", basename(temas$url[i])))
  }
  expect_identical(gobierno_solo_dbf("cndhf", 2017, "estruc_organizacional"), character())
  expect_identical(nrow(gobierno_temas("cndhe", dbf = TRUE)), 20L)
})

test_that("si los microdatos no traen la tabla, el error lo dice", {
  censo_local()
  # El zip en DBF de la muestra no tiene la tabla que aqui se pide
  local_mocked_bindings(gobierno_solo_dbf = function(...) "infoesta")
  expect_error(estructura_2017(tabla = "infoesta"), "La tabla \"infoesta\" no est\u00e1 en Estruc_organizacional_cndhe2017_dbf[.]zip")
})

# Listas de municipios publicadas por partes -------------------------------------------------

test_that("en 2020 la lista de municipios se une, y la fila \"Resto\" se sustituye por su desglose", {
  censo_local()
  temas <- capacitacion_2020()
  expect_named(temas, c("m2p3", "m2p7"))
  eventos <- temas$m2p7
  expect_named(eventos, c("ENTIDAD_A", "UBICAGEO_B", "TOTALCA1", "SPPOSETT", "SPPOSE1"))
  expect_identical(eventos$UBICAGEO_B, c(
    "01001", "01002", "01997", "01999",
    "08001", "08002", "08019", "08037", "08997", "08999",
    "20001", "20002", "20039", "20067", "20570", "20997", "20999"
  ))
  expect_identical(eventos$ENTIDAD_A, substr(eventos$UBICAGEO_B, 1, 2))
  expect_identical(rownames(eventos), as.character(seq_len(17)))
  # Los totales son los de la tabla principal, sin contar dos veces la fila "Resto"
  expect_identical(sum(eventos$SPPOSETT, na.rm = TRUE), 900L + 150L + 200L + 90L + 1344L + 10L + 25L + 600L + 120L)
  # En la entidad 08, las cantidades del desglose estan en "no especificado" (997),
  # que en la tabla principal esta vacia; en la 20, vacia en las dos, queda una
  expect_identical(eventos$SPPOSETT[eventos$UBICAGEO_B == "08997"], 1344L)
  expect_identical(eventos$SPPOSETT[eventos$UBICAGEO_B == "20997"], NA_integer_)
  # El tipo se decide con todas las filas: la sigla solo esta en el desglose
  expect_type(eventos$SPPOSE1, "character")
  expect_type(eventos$SPPOSETT, "integer")
  # `estado` elige en la tabla ya unida
  oaxaca <- capacitacion_2020(tabla = "m2p7", estado = "Oaxaca")
  expect_identical(oaxaca$UBICAGEO_B, eventos$UBICAGEO_B[eventos$ENTIDAD_A == "20"])
  # El indice y el diccionario muestran la tabla unida
  expect_identical(attr(temas, "indice")$TABLA, c("m2p3", "m2p7"))
  expect_false(anyNA(attr(temas, "indice")$CONTENIDO))
  diccionario <- capacitacion_2020(tabla = "diccionario")
  expect_identical(unique(diccionario$TABLA), c("m2p3", "m2p7"))
  expect_identical(diccionario$COLUMNA[diccionario$TABLA == "m2p7"], names(eventos))
})

test_that("la lista de 2021 con las columnas repartidas queda en una sola tabla", {
  censo_local()
  hechos <- hechos_2021()
  expect_named(hechos, c("m2s9p1", "m2s9p2", "m2s9p3", "m2s9p4"))
  tabla <- hechos$m2s9p2
  # Las columnas de las tablas "a", "b" y "c", con sus nombres, y no con los de la "d"
  expect_named(tabla, c("ENTIDAD_A", "UBICAGEO_C", "MUNICIP1", "HVICRF1", "HVICRF2", "HVICOE1", "HVICOM1"))
  claves <- c("05001", "05005", "05030", "05035", "05999", "06001", "06002", "06999", "99997",
              "19001", "19039", "19048", "19999")
  # La clave "99997" va al final de su entidad
  expect_identical(tabla$UBICAGEO_C, claves)
  expect_identical(hechos$m2s9p1$UBICAGEO_C, claves)
  expect_identical(tabla$HVICRF1, c(2L, 0L, 1L, 0L, 0L, 0L, 0L, 0L, NA, 0L, 1L, 0L, 0L))
  expect_identical(tabla$HVICOE1, c(1L, 4L, 0L, 3L, 0L, 0L, 0L, 0L, NA, 1L, 0L, 0L, 0L))
  expect_identical(tabla$HVICOM1, c(0L, 0L, 0L, 0L, 0L, 1L, 0L, 0L, NA, 1L, 2L, 3L, 0L))
  # Las filas 998 y 999 repetidas en el desglose, sin datos, no entran
  expect_false(any(grepl("998$", tabla$UBICAGEO_C)))
  expect_identical(tabla$MUNICIP1[c(4, 13)], c("TORREON", "NO IDENTIFICADO"))
  # Indice: la descripcion de la tabla que trae todas las columnas
  indice <- attr(hechos, "indice")
  expect_identical(indice$TABLA, names(hechos))
  expect_match(indice$CONTENIDO[2], "seg\u00fan \u00e1mbito de gobierno")
  # Diccionario: una fila por columna, con sus nombres
  diccionario <- hechos_2021(tabla = "diccionario")
  expect_identical(unique(diccionario$TABLA), names(hechos))
  expect_identical(diccionario$COLUMNA[diccionario$TABLA == "m2s9p2"], names(tabla))
  expect_identical(anyDuplicated(diccionario[c("TABLA", "COLUMNA")]), 0L)
  # Los catalogos no cambian: el de municipios da el nombre de cada clave
  catalogos <- hechos_2021(tabla = "catalogos")
  expect_identical(catalogos$ubicageo_c$UBICAGEO_C, c("00000", "05030", "19039", "99997"))
  expect_identical(catalogos$ubicageo_c$DESCMPIO[1], "No aplica")
})

test_that("hay un aviso cuando se unen tablas, y solo entonces", {
  censo_local()
  aviso <- avisos(cndhe(2020, "proteccion", "capacitaci\u00f3n"))
  expect_length(aviso, 1)
  expect_match(aviso, paste0(
    "El INEGI publica una lista de municipios de este tema en varias tablas, y cndhe() las une: ",
    "\"m2p7\" y \"m2p7a\", en \"m2p7\". La fila \"Resto de los municipios\" se sustituye por los municipios que suma."
  ), fixed = TRUE)
  expect_identical(avisos(cndhe(2020, "proteccion", "capacitaci\u00f3n", tabla = "m2p7")), aviso)
  expect_identical(avisos(cndhe(2020, "proteccion", "capacitaci\u00f3n", tabla = "indice")), aviso)
  expect_identical(avisos(cndhe(2020, "proteccion", "capacitaci\u00f3n", tabla = "diccionario")), aviso)
  # Sin una lista en lo que se devuelve no hay aviso
  expect_identical(avisos(cndhe(2020, "proteccion", "capacitaci\u00f3n", tabla = "m2p3")), character())
  expect_identical(avisos(cndhe(2020, "proteccion", "capacitaci\u00f3n", tabla = "catalogos")), character())
  # Con varias listas, un solo aviso que nombra solo las que se devuelven
  varias <- avisos(cndhe(2021, "proteccion", "hechos violatorios"))
  expect_length(varias, 1)
  expect_match(varias, "publica cada lista de municipios de este tema en varias tablas, y cndhe() las une", fixed = TRUE)
  expect_match(varias, "\"m2s9p2a\", \"m2s9p2b\", \"m2s9p2c\" y \"m2s9p2d\", en \"m2s9p2\"; \"m2s9p3\" y", fixed = TRUE)
  una <- avisos(cndhe(2021, "proteccion", "hechos violatorios", tabla = c("m2s9p4", "m2s9p1")))
  expect_match(una, "\"m2s9p1\" y \"m2s9p1a\", en \"m2s9p1\". La fila", fixed = TRUE)
  expect_false(grepl("m2s9p2", una))
})

test_that("una parte de la lista no se pide aparte, y el error dice que tabla usar", {
  censo_local()
  expect_error(
    capacitacion_2020(tabla = "m2p7a_cndhe2020"),
    "`tabla = \"m2p7a\"` no se pide aparte: .* en \"m2p7\" y \"m2p7a\", y cndhe\\(\\) las une. Usa `tabla = \"m2p7\"`"
  )
  expect_error(hechos_2021(tabla = c("m2s9p4", "m2s9p2b", "m2s9p2d")),
               "`tabla = \"m2s9p2b\", \"m2s9p2d\"` no se pide aparte: .* Usa `tabla = \"m2s9p2\"`")
  # Otro nombre que no existe da el error de siempre, con los nombres que se pueden pedir
  expect_error(hechos_2021(tabla = "m2s9p8"),
               "no es una tabla del tema .* Tablas: \"m2s9p1\", \"m2s9p2\", \"m2s9p3\", \"m2s9p4\"")
})

test_that("las listas solo se unen si tienen la forma esperada", {
  principal <- data.frame(
    entidad_a = c("5", "5", "5", "6"), ubicageo_b = c("5030", "5998", "5999", "6001"),
    total = c("4", "3", "0", "1"), stringsAsFactors = FALSE
  )
  desglose <- data.frame(entidad_a = c("5", "5"), ubicageo_b = c("5001", "5002"), total = c("1", "2"), stringsAsFactors = FALSE)
  unir <- function(principal, desglose) gobierno_unir_lista(list(principal), desglose, "cndhe")
  unida <- unir(principal, desglose)
  expect_identical(unida$ubicageo_b, c("5001", "5002", "5030", "5999", "6001"))
  expect_identical(sum(as.integer(unida$total)), sum(as.integer(principal$total)))
  # La lista ya viene completa, sin la fila "Resto"
  expect_null(unir(principal[-2, ], desglose))
  # Un municipio esta en las dos tablas
  expect_null(unir(principal, transform(desglose, ubicageo_b = c("5001", "5030"))))
  # Una entidad con desglose no tiene fila "Resto"
  expect_null(unir(principal, transform(desglose, entidad_a = c("5", "6"), ubicageo_b = c("5001", "6002"))))
  # El desglose no trae municipios
  expect_null(unir(principal, transform(desglose, ubicageo_b = c("5997", "5999"))))
  # Las columnas no son las mismas
  expect_null(unir(principal, stats::setNames(desglose, c("entidad_a", "ubicageo_b", "otra"))))
  expect_null(unir(principal, cbind(desglose, otra = "1")))
  expect_null(unir(principal, desglose[c("entidad_a", "total", "ubicageo_b")]))
  expect_null(unir(principal[c("entidad_a", "total")], desglose[c("entidad_a", "total")]))
  # Las tablas que se reparten las columnas no tienen las mismas filas
  otra <- stats::setNames(principal, c("entidad_a", "ubicageo_b", "total2"))
  completo <- cbind(desglose, total2 = c("0", "3"))
  expect_named(gobierno_unir_lista(list(principal, otra), completo, "cndhe"), c("entidad_a", "ubicageo_b", "total", "total2"))
  expect_null(gobierno_unir_lista(list(principal, otra[-4, ]), completo, "cndhe"))
})

test_that("si falta una parte, las tablas se devuelven como las publica el INEGI", {
  leer <- function(nombre) stop("no se debe leer ninguna tabla")
  expect_identical(gobierno_unir_listas("cndhe", 2020, c("m2p3", "m2p7"), leer), list())
  # Una tabla del INEGI ya se llama como la que saldria de la union
  expect_identical(gobierno_unir_listas("cndhf", 2021, c("m2s9p2", paste0("m2s9p2", letters[1:4])), leer), list())
  # Otras ediciones y otros censos no tienen listas que unir
  for (year in setdiff(2017:2025, 2020:2021)) {
    expect_identical(gobierno_listas("cndhe", year), list())
  }
  expect_length(gobierno_listas("cndhe", 2020), 3)
  expect_identical(gobierno_listas("cndhe", 2021), gobierno_listas("cndhf", 2021))
  expect_identical(gobierno_listas("cndhf", 2020), list())
  expect_identical(gobierno_listas("cngmd", 2021), list())
  expect_identical(gobierno_listas("cntaippdpf", 2021), list())
  # Sin union, los nombres y el indice no cambian
  indice <- data.frame(TABLA = c("m1", "m2"), CONTENIDO = c("a", NA), stringsAsFactors = FALSE)
  expect_identical(gobierno_nombres_unidos(indice$TABLA, list()), indice$TABLA)
  expect_identical(gobierno_indice_unido(indice, list()), indice)
  expect_silent(gobierno_avisar_listas("cndhe", list()))
})

# Consulta --------------------------------------------------------------------------

test_that("bases_importinegi() lista los temas del censo antes que los del federal", {
  sin_conexion()
  temas <- bases_importinegi("cndhe")
  expect_identical(nrow(temas), 174L)
  expect_identical(unique(temas$proyecto), "cndhe")
  expect_identical(unique(temas$cobertura), "nacional")
  expect_identical(unique(temas$formato), "csv")
  expect_true(all(is.na(temas$tablas)))
  expect_true(all(temas$tamano_mb > 0 & temas$tamano_mb <= 7))
  y2025 <- bases_importinegi("cndhe", 2025)
  expect_identical(y2025$modulo, rep(c("estructura", "proteccion"), c(12L, 10L)))
  expect_identical(y2025$descripcion[y2025$base == "solicitud_queja"], "Solicitudes de queja")
  expect_identical(unique(bases_importinegi(c("cntaippdpf", "cndhf", "cndhe"))$proyecto), c("cndhe", "cndhf", "cntaippdpf"))
  expect_identical(utils::tail(bases_proyectos(), 4), c("cndhe", "cndhf", "cngmd", "cntaippdpf"))
  expect_error(bases_importinegi("cndh"), "Proyectos disponibles: .*\"cndhe\", \"cndhf\", \"cngmd\"")
})
