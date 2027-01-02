# Pruebas de cnije(). Usa el motor de los censos de gobierno (R/gobierno.R), que se prueba
# tambien en test-gobierno.R y en las pruebas de los otros censos. Los archivos de muestra
# (fixtures/cnije) son inventados y tienen la forma de los zip del INEGI; los genera
# data-raw/muestras_cnije.R. El servidor de pruebas los entrega en las rutas del registro del
# paquete (helper-muestras.R).

personal_2025 <- function(...) {
  suppressMessages(cnije(2025, "estructura", "recursos humanos", ...))
}

delitos_2021 <- function(...) {
  suppressMessages(cnije(2021, "penal", "caracter\u00edsticas geogr\u00e1ficas", ...))
}

sin_conexion <- function(entorno = parent.frame()) {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", .local_envir = entorno)
}

# Interfaz ------------------------------------------------------------------------

test_that("cnije() tiene los argumentos de los otros censos de gobierno con modulos", {
  expect_true("cnije" %in% getNamespaceExports("importinegi"))
  expect_identical(names(formals(cnije)), c("year", "modulo", "tema", "estado", "tabla"))
  expect_identical(formals(cnije), formals(cnge))
  expect_identical(formals(cnije), formals(cngspspe))
})

# Temas y modulos -----------------------------------------------------------------

test_that("el registro tiene los 888 temas del censo, en siete modulos", {
  sin_conexion()
  temas <- gobierno_temas("cnije")
  # De 2026 en adelante puede haber ediciones nuevas: se agregan con data-raw/armar.R
  temas <- temas[temas$year <= 2025, ]
  expect_identical(nrow(temas), 888L)
  expect_false(anyNA(temas))
  por_modulo <- table(temas$year, temas$modulo)
  expect_identical(rownames(por_modulo), as.character(2011:2025))
  cuantos <- list(
    estructura = c(6L, 8L, 10L, 10L, 11L, 13L, 19L, 21L, 19L, 16L, 23L, 12L, 11L, 11L, 11L),
    penal = c(1L, 5L, 5L, 5L, 5L, 6L, 12L, 11L, 17L, 16L, 18L, 18L, 18L, 18L, 18L),
    adolescentes = c(1L, 4L, 3L, 4L, 4L, 5L, 9L, 10L, 18L, 16L, 19L, 19L, 19L, 19L, 19L),
    civil = c(0L, 1L, 4L, 4L, 5L, 5L, 5L, 9L, 7L, 6L, 5L, 5L, 5L, 5L, 5L),
    alternativa = c(1L, 2L, 4L, 4L, 4L, 4L, 10L, 28L, 28L, 28L, 25L, 25L, 22L, 26L, 26L),
    periciales = rep(c(0L, 4L, 7L), c(11, 2, 2)), defensoria = rep(c(0L, 3L, 6L), c(12, 1, 2))
  )
  expect_identical(gobierno_modulos("cnije")$modulo, names(cuantos))
  for (modulo in names(cuantos)) {
    expect_identical(as.integer(por_modulo[, modulo]), cuantos[[modulo]], info = modulo)
  }
  # Ni el nombre del archivo ni el titulo se repiten dentro de un modulo
  expect_identical(anyDuplicated(temas[c("year", "modulo", "base")]), 0L)
  expect_identical(anyDuplicated(paste(temas$year, temas$modulo, normalizar_texto(temas$tema))), 0L)
  # Dos titulos del INEGI traen espacios duros
  expect_false(any(grepl("\u00a0|  |^ | $", temas$tema)))
  expect_false(any(grepl("[^a-z0-9_]|cnije|_ije", temas$base)))
})

test_that("en 2011, los temas que no dicen su modulo van en el de estructura", {
  sin_conexion()
  temas <- gobierno_temas("cnije", 2011)
  expect_identical(temas$modulo, rep(c("estructura", "penal", "adolescentes", "alternativa"), c(6, 1, 1, 1)))
  expect_identical(
    gobierno_elegir_tema("cnije", 2011, "estructura", "ejercicio de funciones")$base, "ejercicio_de_funciones_especificas"
  )
  for (tema in c("marco regulatorio", "tr\u00e1mites y servicios", "transparencia", "jurisdiccionales", "administrativos")) {
    expect_identical(nrow(gobierno_elegir_tema("cnije", 2011, "estructura", tema)), 1L, info = tema)
  }
})

test_that("las direcciones irregulares del INEGI quedan como las pide su sitio", {
  sin_conexion()
  filas <- registro_inegi()[registro_inegi()$proyecto == "cnije" & registro_inegi()$edicion <= 2025, ]
  expect_identical(nrow(filas), 1255L)
  expect_identical(as.vector(table(filas$formato)), c(888L, 367L))
  url <- registro_url(filas)
  # Los datos abiertos de 2011 estan en otra carpeta, y los archivos de 2012, en una que empieza
  # con mayuscula
  carpeta <- sub("^https?://[^/]+/contenidos/programas/([^/]+/[0-9]{4})/.*$", "\\1", url)
  expect_identical(unique(carpeta[filas$edicion == 2011 & filas$formato == "csv"]), "cng/2011")
  expect_identical(unique(carpeta[filas$edicion == 2011 & filas$formato == "dbf"]), "cnije/2011")
  expect_identical(unique(carpeta[filas$edicion == 2012]), "Cnije/2012")
  expect_identical(unique(carpeta[filas$edicion > 2012]), paste0("cnije/", 2013:2025))
  expect_true(all(grepl("/[A-Za-z0-9_./%-]+_(csv|dbf)[.]zip$", url)))
  expect_identical(sum(grepl("%20", url, fixed = TRUE)), 4L)
  # En 2014, el enlace del presupuesto de justicia alternativa es el de otro tema
  dobles <- filas[url %in% url[duplicated(url)], ]
  expect_identical(unique(dobles$edicion), 2014L)
  expect_identical(nrow(dobles), 4L)
})

test_that("cada tema se elige con su titulo y con el nombre de su archivo", {
  sin_conexion()
  temas <- gobierno_temas("cnije")
  for (i in seq_len(nrow(temas))) {
    fila <- temas[i, ]
    for (texto in c(fila$tema, fila$base, fila$archivo)) {
      expect_identical(
        gobierno_elegir_tema("cnije", fila$year, fila$modulo, texto)$url, fila$url, info = paste(fila$year, texto)
      )
    }
  }
  # Los de los ejemplos de la ayuda y de la vineta
  elegir <- function(year, modulo, tema) gobierno_elegir_tema("cnije", year, modulo, tema)$base
  expect_identical(elegir(2025, "estructura", "recursos humanos"), "rec_huma")
  expect_identical(elegir(2021, "penal", "caracter\u00edsticas geogr\u00e1ficas"), "caracteris_geografica_delito")
  expect_identical(elegir(2019, "penal", "actos procesales"), "actos_procesales_jcc")
  expect_identical(elegir(2016, "penal", "causas penales en existencia"), "cau_penales_existencia")
})

test_that("los microdatos de cada tema se encuentran aunque su archivo se escriba distinto", {
  sin_conexion()
  temas <- gobierno_temas("cnije")
  con_pareja <- temas[temas$year < 2020, ]
  expect_identical(nrow(con_pareja), 367L)
  parejas <- lapply(seq_len(nrow(con_pareja)), function(i) gobierno_tema_dbf("cnije", con_pareja[i, ]))
  expect_true(all(vapply(parejas, nrow, integer(1)) == 1))
  expect_true(all(vapply(parejas, function(pareja) pareja$formato, character(1)) == "dbf"))
  # Los que el paquete lee de ahi: dos tablas de un tema y cuatro catalogos
  por_tema <- function(funcion) lengths(lapply(seq_len(nrow(temas)), function(i) funcion("cnije", temas$year[i], temas$base[i])))
  tablas <- por_tema(gobierno_solo_dbf)
  expect_identical(temas$base[tablas > 0], "organos_jurisdiccionales")
  expect_identical(temas$year[tablas > 0], 2012L)
  expect_identical(sum(tablas), 2L)
  catalogos <- por_tema(gobierno_catalogos_dbf)
  expect_identical(temas$year[catalogos > 0], c(2012L, 2012L, 2015L, 2016L))
  expect_identical(sum(catalogos), 4L)
})

test_that("los argumentos se validan antes de descargar", {
  sin_conexion()
  expect_error(cnije(), "Falta indicar el a\u00f1o en `year`.*cnije\\(\\): 2011, 2012, .*2024, 2025")
  expect_error(cnije(2025), "Falta indicar el m\u00f3dulo en `modulo`.*\"estructura\", \"penal\", \"adolescentes\", .*\"defensoria\"[.]")
  expect_error(cnije(2010, "penal"), "^`year = 2010` no est\u00e1 disponible[.] A\u00f1os disponibles en cnije")
  expect_error(cnije(2025, "administracion"), "`modulo = \"administracion\"` no es una opci\u00f3n v\u00e1lida")
  # Los modulos se aceptan con acentos, espacios y mayusculas
  expect_error(cnije(2025, "Defensor\u00eda"), "Falta indicar el tema en `tema`")
  expect_error(cnije(2025, "penal", "inexistente"), "no coincide con ning\u00fan tema del m\u00f3dulo \"penal\" de 2025")
  expect_error(cnije(2025, "estructura", "recursos"), "coincide con [2-9] temas del m\u00f3dulo \"estructura\" de 2025.*rec_huma")
  expect_error(cnije(2025, "estructura", "recursos humanos", estado = "Jalisko"), "Jalisko")
  expect_error(cnije(2025, "estructura", "recursos humanos", estado = c("nacional", "Jalisco")), "ya incluye a todas las entidades")
  expect_error(cnije(2025, "estructura", "recursos humanos", tabla = c("indice", "m1s3p1")), "se pide sola")
})

test_that("el error de un modulo que no existe dice en cual esta lo que se busca", {
  sin_conexion()
  for (year in 2015:2021) {
    expect_error(cnije(year, "periciales"), paste0(
      "^El m\u00f3dulo \"periciales\" no existe en la edici\u00f3n ", year, "[.] De 2015 a 2021, los servicios periciales son parte del ",
      "m\u00f3dulo \"estructura\"[.] M\u00f3dulos de cnije\\(", year, "\\): \"estructura\", \"penal\""
    ))
  }
  for (year in 2016:2022) {
    expect_error(cnije(year, "defensoria"), paste0(
      "no existe en la edici\u00f3n ", year, "[.] De 2016 a 2022, la defensor\u00eda p\u00fablica es parte del m\u00f3dulo \"estructura\"[.]"
    ))
  }
  # En los otros, no hay nada que aclarar
  expect_error(cnije(2014, "periciales"), "no existe en la edici\u00f3n 2014[.] M\u00f3dulos de cnije\\(2014\\)")
  expect_error(cnije(2011, "civil"), "no existe en la edici\u00f3n 2011[.] M\u00f3dulos de cnije\\(2011\\): \"estructura\", \"penal\"")
})

# Claves y marcas --------------------------------------------------------------------

test_that("las claves se reconocen con los nombres que usa el INEGI en cada edicion", {
  preparar <- function(nombre, valores, year) {
    gobierno_preparar(stats::setNames(data.frame(valores), nombre), "cnije", year = year)[[1]]
  }
  for (nombre in c("entidad", "ENTIDAD", "entidad_a", "cvegeo", "enticve1", "cve_ent")) {
    expect_identical(preparar(nombre, c("1", "14"), 2024), c("01", "14"), info = nombre)
  }
  for (nombre in c("ubic_geo", "ubicageo_b", "ubicageo_c", "ubicageo_e")) {
    expect_identical(preparar(nombre, c("1001", "14039", "NSS"), 2019), c("01001", "14039", "NSS"), info = nombre)
  }
  expect_identical(preparar("municve1", c("1", "39", "997"), 2023), c("001", "039", "997"))
  # En 2011, ubic_geo es la clave de la entidad
  expect_identical(preparar("ubic_geo", c("1", "14"), 2011), c("01", "14"))
  expect_named(gobierno_claves("cnije", year = 2011), "informante")
  expect_identical(gobierno_entidad_fila(data.frame(ubic_geo = c("01", "14")), "cnije", year = 2011), c("01", "14"))
  expect_identical(gobierno_columnas_clave(data.frame(entidad = "01", ubic_geo = "01001"), "cnije", year = 2012)$informante, "entidad")
})

# Lectura de cada edicion --------------------------------------------------------------

test_that("se lee la edicion 2025, con su indice, sus catalogos y su diccionario", {
  censo_local()
  personal <- personal_2025()
  expect_named(personal, c("m1s3p1", "m1s3p2"))
  expect_match(attr(personal, "fuente"), "/cnije/2025/datosabiertos/conjunto_de_datos_rec_huma_cnije2025_csv[.]zip$")
  organos <- personal$m1s3p1
  expect_named(organos, c("CVEGEO", "CVE_ENT", "ORGANOS_R", "SEXOSTT", "SEXOS1", "SEXOS2", "SEXOSNE"))
  expect_identical(organos$CVEGEO, rep(c("01", "09", "14", "31"), each = 2))
  # "NSS" se conserva y su columna queda como texto
  expect_identical(organos$SEXOSTT, c("520", "210", "4100", "1900", "2300", "NSS", "640", "300"))
  expect_type(personal$m1s3p2$SEXOSTT, "integer")

  expect_identical(personal_2025(tabla = "M1S3P1_cnije2025"), organos)
  expect_named(personal_2025(tabla = c("m1s3p2", "m1s3p1")), c("m1s3p2", "m1s3p1"))
  indice <- personal_2025(tabla = "indice")
  expect_identical(indice$TABLA, c("m1s3p1", "m1s3p2"))
  expect_match(indice$CONTENIDO[1], "^Personal adscrito al Poder Judicial, seg\u00fan tipo de \u00f3rgano y sexo")
  expect_identical(attr(personal, "indice"), structure(indice, fuente = NULL))
  catalogos <- personal_2025(tabla = "catalogos")
  expect_named(catalogos, c("carfunde_f", "cve_ent", "organos_r"))
  expect_identical(catalogos$cve_ent$CVEGEO, c("01", "09", "14", "31"))
  expect_identical(catalogos$carfunde_f$DESCRIP[1], "No aplica")
  diccionario <- personal_2025(tabla = "diccionario")
  expect_identical(diccionario$COLUMNA[diccionario$TABLA == "m1s3p2"], names(personal$m1s3p2))
  expect_error(personal_2025(tabla = "m1s3p9"), "`tabla = \"m1s3p9\"` no es una tabla del tema \"Recursos humanos\" \\(2025\\)")
  # Nada que avisar en este tema
  expect_length(avisos(cnije(2025, "estructura", "recursos humanos")), 0)
})

test_that("`estado` conserva las filas de esas entidades", {
  censo_local()
  dos <- personal_2025(estado = c("Jalisco", "Yucat\u00e1n"))
  expect_identical(dos$m1s3p1$CVEGEO, rep(c("14", "31"), each = 2))
  # El tipo de las columnas se decide con todo el pais: no depende de `estado`
  expect_type(personal_2025(estado = "Yucat\u00e1n")$m1s3p1$SEXOSTT, "character")
  expect_identical(personal_2025(estado = "nacional"), personal_2025())
  expect_match(
    avisos(cnije(2025, "estructura", "recursos humanos", estado = "cdmx", tabla = "m1s3p1")),
    "El INEGI publica este tema en un solo archivo nacional: .* se conservan las filas de Ciudad de M\u00e9xico"
  )
  # En 2011, la entidad esta en ubic_geo
  funciones <- suppressMessages(cnije(2011, "estructura", "ejercicio de funciones", estado = "Jalisco"))
  expect_identical(funciones$ejfn_esp$UBIC_GEO, c("14", "14"))
})

test_that("las ediciones anteriores a 2020 no tienen el diccionario en una tabla", {
  censo_local()
  expect_error(
    suppressMessages(cnije(2019, "penal", "actos procesales", tabla = "diccionario")),
    "no es una tabla: el INEGI lo publica como tabla desde la edici\u00f3n 2020"
  )
})

# Indice -----------------------------------------------------------------------------

test_that("el indice describe las tablas que su diccionario no describe", {
  censo_local()
  # 2018: el diccionario de las tocas no se puede leer
  tocas <- suppressMessages(cnije(2018, "civil", "tocas", tabla = "indice"))
  expect_identical(tocas$TABLA, c("tocaingr", "toreapci"))
  expect_identical(tocas$CONTENIDO[1], paste(
    "Contiene variables que caracterizan a las entidades federativas de acuerdo con las tocas ingresadas en los \u00f3rganos",
    "jurisdiccionales de segunda instancia, en todas las materias (excepto materia penal), seg\u00fan materia y tipo de sistema,",
    "durante el a\u00f1o."
  ))
  # 2014: el de la estructura de justicia alternativa es un PDF
  estructura <- suppressMessages(cnije(2014, "alternativa", "recursos humanos", tabla = "indice"))
  expect_identical(estructura$TABLA, c("jus_altr", "org_rhum"))
  expect_match(estructura$CONTENIDO, "Justicia Alternativa y/o (de )?Mediaci\u00f3n y/o Conciliaci\u00f3n")
  # 2019: a una descripcion le falta el parentesis que la abre
  sentenciados <- suppressMessages(cnije(2019, "penal", "sentenc_durant_anio", tabla = "indice"))
  expect_match(sentenciados$CONTENIDO, "^Contiene variables que caracterizan a los sentenciados, seg\u00fan (tipo|grado)")
  # Una tabla que el diccionario no nombra queda con NA
  expect_identical(is.na(suppressMessages(cnije(2019, "penal", "actos procesales", tabla = "indice"))$CONTENIDO), c(TRUE, FALSE))
})

test_that("las descripciones que pone el paquete no dicen de que ano son", {
  tocas <- c("tocaingr", "toinasse", "toinasso", "tocaresu", "tocresse", "tocresso", "tocreasu", "toreasse", "toreasso", "toreapse",
             "toreapso", "toreapci", "toreapme", "toreapfa", "toreapot", "tocatram", "totraasu", "toamping", "toampate", "toamppen")
  textos <- gobierno_indice_judicial(tocas, 2018)
  expect_false(anyNA(textos))
  expect_identical(anyDuplicated(textos), 0L)
  expect_match(textos, "^Contiene variables que caracterizan a las entidades federativas de acuerdo con las tocas .*, (durante|al cierre del|durante el) ")
  expect_match(textos, " a\u00f1o[.]$")
  expect_false(any(grepl("[{}]|20[0-9]{2}", textos)))
  expect_identical(sum(grepl("al cierre del a\u00f1o[.]$", textos)), 3L)
  expect_identical(gobierno_indice_judicial(c("tocaingr", "otra"), 2017), c(NA_character_, NA_character_))
  expect_identical(gobierno_indice_judicial(c("jus_altr", "otra"), 2014)[2], NA_character_)
  # Dos tablas que el diccionario nombra de otra forma
  expect_identical(gobierno_otro_nombre("cnije", 2011), c(org_ju1 = "org_jur1"))
  expect_identical(gobierno_otro_nombre("cnije", 2012), c(oj_inf = "pj_inf"))
})

# Listas de municipios partidas ---------------------------------------------------------

test_that("las listas de municipios por delito se unen y sustituyen la fila Resto", {
  censo_local()
  mensajes <- avisos(delitos <- cnije(2021, "penal", "caracter\u00edsticas geogr\u00e1ficas", tabla = "m2s8p1"))
  expect_match(mensajes[1], paste0(
    "^El INEGI publica una lista de municipios de este tema en varias tablas, y cnije\\(\\) las une: \"m2s8p1\" y \"m2s8p1_a\", ",
    "en \"m2s8p1\"[.] La fila \"Resto de los municipios\" se sustituye por los municipios que suma[.]"
  ))
  # La segunda parte trae las columnas en otro orden
  expect_named(delitos, c("ENTIDAD_A", "TIPDELIT_D", "UBICAGEO_C", "TOTALCA1"))
  expect_identical(nrow(delitos), 42L)
  expect_identical(unique(delitos$UBICAGEO_C), c("01001", "01997", "05001", "05002", "05003", "05999", "20067"))
  expect_identical(anyDuplicated(delitos[c("UBICAGEO_C", "TIPDELIT_D")]), 0L)
  # Coahuila tiene los mismos delitos que en la primera tabla, con su fila Resto
  coahuila <- delitos[delitos$ENTIDAD_A == "05", ]
  expect_identical(as.vector(tapply(as.numeric(coahuila$TOTALCA1), coahuila$TIPDELIT_D, sum)), c(16, 6, 2, 3, 1, 16))
  # La segunda parte no se pide aparte, y el indice y el diccionario tampoco la traen
  expect_error(delitos_2021(tabla = "m2s8p1_a"), "`tabla = \"m2s8p1_a\"` no se pide aparte: .* cnije\\(\\) las une. Usa `tabla = \"m2s8p1\"`")
  expect_identical(delitos_2021(tabla = "indice")$TABLA, "m2s8p1")
  expect_identical(unique(delitos_2021(tabla = "diccionario")$TABLA), "m2s8p1")
  expect_identical(unique(delitos_2021(tabla = "m2s8p1", estado = "Coahuila")$ENTIDAD_A), "05")
})

test_that("un municipio sin identificar en las dos partes se suma, y uno repetido sin datos queda una vez", {
  censo_local()
  expect_length(avisos(delitos <- cnije(2019, "penal", "caracter\u00edsticas geogr\u00e1ficas")), 1)
  delitos <- delitos$caracgeo
  de <- function(municipio) delitos$TOTALCA1[delitos$UBIC_GEO == municipio]
  expect_identical(de("08000"), c(11L, 3L))
  expect_identical(de("08001"), c(0L, 0L))
  expect_length(de("08999"), 0)
  expect_type(delitos$TOTALCA1, "integer")
  # Chihuahua conserva su total. San Luis Potosi pierde uno, que su desglose no trae
  por_entidad <- function(datos) as.vector(tapply(as.numeric(datos[[4]]), datos[[1]], sum, na.rm = TRUE))
  expect_identical(por_entidad(delitos), c(75, 37))
  crudo <- test_path("fixtures", "cnije", "cnije2019_delitos.zip")
  contenido <- gobierno_contenido(crudo, "csv", "cnije")
  extraido <- gobierno_extraer(crudo, contenido[contenido$tabla == "caracgeo", ])
  withr::defer(unlink(extraido$carpeta, recursive = TRUE))
  principal <- gobierno_leer_tabla(extraido$archivos, "csv", "cnije")
  expect_identical(por_entidad(principal), c(75, 38))
})

test_that("en el CNGSPSPE, las filas de un municipio que esta en las dos partes se conservan", {
  principal <- data.frame(entidad = "05", ubic_geo = c("5002", "5004", "5999"), delitos = "10100", totalca1 = c("7", NA, "9"))
  desglose <- data.frame(entidad = "05", ubic_geo = c("5001", "5004"), delitos = "10100", totalca1 = c("9", "0"))
  expect_identical(gobierno_unir_delitos(principal, desglose, "999")$ubic_geo, c("5001", "5002", "5004", "5004"))
  expect_identical(gobierno_unir_delitos(principal, desglose, "999", "cnije")$ubic_geo, c("5001", "5002", "5004"))
  # Si alguna de las dos trae una cantidad, tambien en el CNIJE
  desglose$totalca1[2] <- "3"
  expect_identical(gobierno_unir_delitos(principal, desglose, "999", "cnije")$ubic_geo, c("5001", "5002", "5004", "5004"))
})

test_that("son diez listas, de 2017 a 2021", {
  nombres <- function(year) vapply(gobierno_listas("cnije", year), function(lista) paste(lista$partes, collapse = " "), character(1))
  expect_identical(nombres(2017), c("delitgeo degeocom", "condugeo concomge"))
  expect_identical(nombres(2018), nombres(2017))
  expect_identical(nombres(2019), c("caracgeo carageoa", "ocurrdel comocrde"))
  expect_identical(nombres(2020), c("m2p142 m2p142a", "m3p136 m3p136a"))
  expect_identical(nombres(2021), c("m2s8p1 m2s8p1_a", "m3s8p1 m3s8p1_a"))
  for (year in c(2016, 2022)) {
    expect_identical(gobierno_listas("cnije", year), list(), info = year)
  }
  # La columna del delito tiene tres nombres en las de adolescentes
  for (delito in c("cond_ant", "tipodeli", "tipdelit_e")) {
    principal <- stats::setNames(data.frame("05", c("5002", "5999"), "10100", c("7", "9")), c("entidad", "ubic_geo", delito, "totalca1"))
    desglose <- transform(principal, ubic_geo = c("5001", "5003"), totalca1 = c("4", "5"))
    expect_identical(gobierno_unir_delitos(principal, desglose, "999", "cnije")$ubic_geo, c("5001", "5002", "5003"), info = delito)
  }
})

# Claves con su total y con su desglose ---------------------------------------------------

test_that("se avisa cuando una tabla trae el total de un delito y su desglose", {
  censo_local()
  aviso <- avisos(cnije(2021, "penal", "caracter\u00edsticas geogr\u00e1ficas", tabla = "m2s8p1"))[2]
  expect_identical(aviso, paste0(
    "En \"m2s8p1\", algunas claves de TIPDELIT_D vienen con su total y con su desglose: 20600 es la suma de 20601 a 20699. ",
    "Para sumar, usa solo las que terminan en 00 o en 999.\n"
  ))
})

test_that("se avisa cuando las claves con desglose son de dos o tres cifras", {
  censo_local()
  aviso <- avisos(materiales <- cnije(2020, "estructura", "recursos materiales"))
  # m1p38 tiene claves parecidas, pero son categorias como las demas
  expect_identical(aviso, paste0(
    "En \"m1p45\" y \"m1p47\", algunas claves de ORGANISM_A vienen con su total y con su desglose: 10 es la suma de 11 a 19. ",
    "Para sumar, usa el total o sus partes.\n"
  ))
  equipos <- materiales$m1p47
  por_clave <- tapply(equipos$EQINFO1, equipos$ORGANISM_A, sum)
  expect_equal(por_clave[["10"]], sum(por_clave[c("11", "12", "19")]))
  # El total puede tener una sola parte
  expect_identical(avisos(cnije(2019, "penal", "actos procesales")), paste0(
    "En \"autovinc\", algunas claves de AUTOPROC vienen con su total y con su desglose: 200 incluye a 201. ",
    "Para sumar, usa el total o sus partes.\n"
  ))
  # Con `estado` sale el mismo aviso
  expect_match(avisos(cnije(2020, "estructura", "recursos materiales", tabla = "m1p45", estado = 14))[2], "10 es la suma de 11 a 19")
  expect_length(avisos(cnije(2020, "estructura", "recursos materiales", tabla = "m1p38")), 0)
})

test_that("gobierno_totales_catalogo() se guia por las descripciones del catalogo", {
  datos <- data.frame(ENTIDAD = "01", CLAVE = c(10L, 11L, 12L, 20L), TOTAL = c("9", "4", "5", "1"))
  catalogo <- function(textos) function(columna) data.frame(CLAVE = c(10, 11, 12, 20), DESCRIP = textos)
  con_partes <- catalogo(c("Incompetentes", "Incompetentes - Federal", "Incompetentes - Local", "Otros"))
  revisar <- function(datos, leer = con_partes) gobierno_totales_catalogo(datos, "CLAVE", "TOTAL", leer)
  expect_equal(revisar(datos)[c("total", "desde", "hasta", "partes")], data.frame(total = 10, desde = 11, hasta = 12, partes = 2))
  # Categorias distintas con claves parecidas
  expect_null(revisar(datos, catalogo(c("Robo", "Fraude", "Abuso", "Otros"))))
  # El desglose sin cantidades, o con las mismas del total
  expect_null(revisar(transform(datos, TOTAL = c("9", "0", "NSS", "1"))))
  expect_null(revisar(transform(datos, TOTAL = c("9", "9", "9", "1"))))
  # Sin catalogo, o sin filas
  expect_null(revisar(datos, function(columna) data.frame()))
  expect_null(revisar(datos[0, ]))
  # El aviso, con dos partes
  expect_match(avisos(gobierno_avisar_totales(list(t1 = revisar(datos)))), "^En \"t1\", .*: 10 es la suma de 11 y 12[.] Para sumar")
  expect_length(avisos(gobierno_avisar_totales(list())), 0)
})

test_that("desde 2022, el aviso de las tablas con un delito por columna", {
  censo_local()
  mensaje <- avisos(delitos <- cnije(2024, "penal", "caracter\u00edsticas geogr\u00e1ficas"))
  expect_identical(mensaje, paste0(
    "En \"m2pcp\", cada delito es una columna, y algunas son el desglose de otras: DELIT12 es la suma de DELIT13 a DELIT18. ",
    "Con tabla = \"diccionario\" se obtiene la descripci\u00f3n de cada una.\n"
  ))
  datos <- delitos$m2pcp
  expect_identical(datos$MUNICVE1, c("001", "997", "039"))
  expect_identical(datos$DELIT12, c(4L, 0L, 9L))
  diccionario <- suppressMessages(cnije(2024, "penal", "caracter\u00edsticas geogr\u00e1ficas", tabla = "diccionario"))
  expect_identical(diccionario$DESCRIPCION[diccionario$COLUMNA == "DELIT12"], "Secuestro")
  # Si dejan de sumar, o falta una columna, no se dice nada
  expect_false(gobierno_delitos_en_columnas(transform(datos, DELIT12 = 5L)))
  expect_false(gobierno_delitos_en_columnas(datos[names(datos) != "DELIT18"]))
  expect_false(gobierno_delitos_en_columnas(datos[0, ]))
})

# Errores de los datos abiertos --------------------------------------------------------

test_that("en 2011, once columnas con el nombre de otra quedan en su lugar, con aviso", {
  censo_local()
  mensaje <- avisos(funciones <- cnije(2011, "estructura", "ejercicio de funciones"))
  expect_identical(mensaje, paste0(
    "En los datos abiertos de 2011, 11 columnas de la tabla \"ejfn_esp\" llevan el nombre de otra. cnije() pone cada nombre en su ",
    "lugar, como en los microdatos de la misma edici\u00f3n.\n"
  ))
  datos <- funciones$ejfn_esp
  # En la muestra, cada columna tiene solo los valores de su funcion
  esperado <- list(
    EJER_FC = c(1L, 3L), INF_REGI = 2L, DES_FEG = 5L, EJER_PE = 10L, INF_AREA = 4L, SIS_INFR = 6L, ESTATUS = 0L, MT_NARCO = 7L,
    REG_ACT = 1L, ACT_EGEO = 2L, ATRB_DES = 1L
  )
  for (columna in names(esperado)) {
    expect_identical(datos[[columna]][!is.na(datos[[columna]])], esperado[[columna]], info = columna)
  }
  # Si el INEGI corrige el archivo, no se cambia nada
  corregida <- data.frame(lapply(datos, as.character))
  expect_identical(gobierno_nombres_cambiados(corregida, "cnije", 2011, "estructura", "ejfn_esp"), corregida)
})

test_that("en 2012, dos columnas intercambiadas quedan en su lugar, con aviso", {
  censo_local()
  mensaje <- avisos(consejo <- cnije(2012, "estructura", "consejo de la judicatura"))
  expect_identical(mensaje, paste0(
    "En los datos abiertos de 2012, los nombres ESTATUS y TT_COMI de la tabla \"comi_cj\" est\u00e1n intercambiados. ",
    "cnije() los pone en su lugar.\n"
  ))
  expect_identical(consejo$comi_cj$TT_COMI, c(3L, 1L, NA, 6L, 2L, 1L))
  expect_identical(consejo$comi_cj$ESTATUS, c(0L, 0L, 2L, 0L, 0L, 0L))
  # La otra tabla del tema no cambia
  expect_identical(consejo$conse_cj$TT_CONS, c(3L, 5L))
  corregida <- data.frame(ENTIDAD = "01", FUN_COMI = "1", ESTATUS = "0", TT_COMI = "6")
  expect_identical(gobierno_nombres_cambiados(corregida, "cnije", 2012, "estructura", "comi_cj"), corregida)
  expect_identical(
    names(gobierno_nombres_cambiados(transform(corregida, ESTATUS = "6", TT_COMI = "0"), "cnije", 2012, "estructura", "comi_cj")),
    c("ENTIDAD", "FUN_COMI", "TT_COMI", "ESTATUS")
  )
})

test_that("en 2012, una tabla sin sus claves y otra que falta se leen de los microdatos", {
  censo_local()
  mensajes <- avisos(organos <- cnije(2012, "estructura", "jurisdiccionales"))
  expect_identical(mensajes[1], paste0(
    "En los datos abiertos de 2012, la tabla \"rec_horg\" perdi\u00f3 las claves del sexo, el cargo, la edad, los estudios, los ",
    "ingresos y la capacitaci\u00f3n. cnije() la lee de los microdatos de la misma edici\u00f3n.\n"
  ))
  expect_match(mensajes[2], "Es el caso de \"rec_horg\"[.] La columna CLAS_PER dice a qu\u00e9 pregunta .* el cat\u00e1logo \"clas_per\" la describe")
  expect_named(organos, c("e_orga_j", "rec_horg", "rec_porg"))
  expect_identical(organos$rec_horg$SEXO, c(1L, 2L, NA, NA, NA, NA, 2L, NA, NA))
  expect_identical(organos$rec_porg$PPTO_E, c(5000L, 21000L))
  expect_match(attr(organos$rec_horg, "fuente"), "/Cnije/2012/microdatos/organos_jurisdiccionales_cnije2012_dbf[.]zip$")
  expect_match(attr(organos$e_orga_j, "fuente"), "/Cnije/2012/datosabiertos/organos_jurisdiccionales_cnije2012_csv[.]zip$")
  expect_match(attr(organos, "indice")$CONTENIDO[3], "^Contiene los recursos presupuestales de los \u00f3rganos jurisdiccionales")
  # El aviso solo sale si se pide esa tabla
  expect_length(avisos(cnije(2012, "estructura", "jurisdiccionales", tabla = "rec_porg")), 0)
  expect_length(avisos(cnije(2012, "estructura", "jurisdiccionales", tabla = "e_orga_j")), 0)
  # Un catalogo que falta
  catalogos <- suppressMessages(cnije(2012, "estructura", "jurisdiccionales", tabla = "catalogos"))
  expect_named(catalogos, c("clas_per", "entidad", "ran_edad", "sexo"))
  expect_identical(catalogos$ran_edad$RAN_EDAD, 1:2)
  # Si el INEGI corrige el archivo, se lee de los datos abiertos
  expect_true(gobierno_sin_sus_claves(data.frame(SEXO = c("1", "1")), "rec_horg"))
  expect_false(gobierno_sin_sus_claves(data.frame(SEXO = c("1", "2", NA)), "rec_horg"))
  expect_false(gobierno_sin_sus_claves(data.frame(SEXO = "1"), "org_rhum"))
})

test_that("en 2015, un catalogo vacio se lee de los microdatos", {
  censo_local()
  catalogos <- suppressMessages(cnije(2015, "alternativa", "recursos humanos", tabla = "catalogos"))
  expect_identical(catalogos$ran_edad$DESCRIP, c("De 18 a 24 a\u00f1os", "De 25 a 29 a\u00f1os"))
  expect_length(attr(catalogos, "fuente"), 2)
  # Los microdatos solo se descargan si se piden los catalogos
  centros <- suppressMessages(cnije(2015, "alternativa", "recursos humanos", tabla = "org_rhum"))
  expect_match(attr(centros, "fuente"), "_ije2015_csv[.]zip$")
  expect_identical(centros$TT_PERS, c(12L, 9L, 40L))
})

test_that("en 2014, cada tema de justicia alternativa da sus propias tablas", {
  censo_local()
  # El archivo de datos abiertos trae DBF
  estructura <- suppressMessages(cnije(2014, "alternativa", "recursos humanos"))
  expect_named(estructura, c("jus_altr", "org_rhum"))
  expect_match(attr(estructura, "fuente"), "/2014/datosabiertos/Estructura_org_rec_hum_alternativa_cnije2014_csv[.]zip$")
  # El presupuesto esta en el que la lista da como microdatos de la estructura
  presupuesto <- suppressMessages(cnije(2014, "alternativa", "recursos presupuestales"))
  expect_named(presupuesto, "r_presup")
  expect_identical(presupuesto$r_presup$TT_PRESU, c(800L, 2600L))
  expect_match(attr(presupuesto, "fuente"), "/2014/microdatos/Estructura_org_rec_hum_alternativa_cnije2014_dbf[.]zip$")
  temas <- gobierno_temas("cnije", 2014)
  expect_identical(temas$formato[temas$modulo == "alternativa"], c("csv", "dbf", "csv", "csv"))
  # Si el INEGI corrige el enlace, el presupuesto se lee de ahi
  todos <- gobierno_temas("cnije", 2014)
  lugar <- which(todos$modulo == "alternativa" & todos$base == "rec_pres")
  corregidos <- rbind(todos, transform(todos[todos$formato == "dbf", ], url = "otra"))
  corregidos$url[lugar] <- "nueva"
  corregidos$formato[todos$formato == "dbf"] <- "csv"
  expect_identical(gobierno_archivos_cambiados(corregidos)$url[lugar], "nueva")
})

# Errores que estan en los dos formatos ---------------------------------------------------

test_that("en 2016, se avisa de las filas que el INEGI publica dos veces", {
  censo_local()
  mensajes <- avisos(causas <- cnije(2016, "penal", "causas penales en existencia"))
  expect_identical(
    mensajes[1], "En 2016, el INEGI publica dos veces 6 filas de \"caup_pen\", de Michoac\u00e1n, Puebla y Tlaxcala. Qu\u00edtalas con unique() antes de sumar.\n"
  )
  expect_match(mensajes[2], "Es el caso de \"caup_pen\"[.] La columna ESTRUCTU")
  # Lo que recomienda: con unique(), las dos preguntas suman lo mismo
  causas <- causas$caup_pen
  expect_identical(nrow(causas), 22L)
  por_pregunta <- function(datos) as.vector(tapply(datos$TT_DELIT, datos$ESTRUCTU, sum))
  expect_identical(por_pregunta(causas), c(36L, 63L))
  expect_identical(por_pregunta(unique(causas)), c(36L, 36L))
  # Solo se dicen las entidades que se piden
  expect_match(avisos(cnije(2016, "penal", "causas penales en existencia", estado = "Puebla"))[2], "dos veces 2 filas de \"caup_pen\", de Puebla[.]")
  expect_false(any(grepl("dos veces", avisos(cnije(2016, "penal", "causas penales en existencia", estado = "Aguascalientes")))))
  # Otras tablas con filas iguales no se mencionan
  datos <- data.frame(ENTIDAD = c("01", "01"), TOTAL = 1L)
  expect_length(avisos(gobierno_avisar_repetidas("cnije", 2016, list(otra = datos))), 0)
  expect_length(avisos(gobierno_avisar_repetidas("cnije", 2015, list(caup_pen = datos))), 0)
  expect_match(avisos(gobierno_avisar_repetidas("cnije", 2016, list(re_hu_dp = datos))), "dos veces 1 fila de \"re_hu_dp\", de Aguascalientes[.]")
})

test_that("en 2017, se avisa de las dos tablas con el contenido cambiado", {
  censo_local()
  esperado <- paste0(
    "En 2017, el INEGI publica con el contenido cambiado las tablas \"preorjur\" y \"presuorg\". Los datos de \"presuorg\" son los de ",
    "los \u00f3rganos jurisdiccionales (clave 1) y administrativos (clave 2); los de \"preorjur\", los de primera (1) y segunda instancia (2).\n"
  )
  expect_identical(avisos(presupuesto <- cnije(2017, "estructura", "recursos presupuestales")), esperado)
  expect_named(presupuesto, c("preorjur", "presuadm", "presujur", "presuorg"))
  # Se devuelven como vienen: los totales de las otras dos tablas son los de presuorg
  suma <- function(tabla) as.vector(tapply(presupuesto[[tabla]]$TOTALPR1, presupuesto[[tabla]]$ENTIDAD, sum))
  organos <- presupuesto$presuorg
  expect_identical(organos$TOTALPR1[organos$TIPO_ORJ == 1], suma("presujur"))
  expect_identical(organos$TOTALPR1[organos$TIPO_ORJ == 2], suma("presuadm"))
  # Sale si se pide una de las dos, y no con las demas
  expect_identical(avisos(cnije(2017, "estructura", "recursos presupuestales", tabla = "preorjur")), esperado)
  expect_length(avisos(cnije(2017, "estructura", "recursos presupuestales", tabla = "presuadm")), 0)
  # Si el INEGI lo corrige, deja de salir
  leer <- function(nombre) data.frame(totalpr1 = if (nombre == "preorjur") "500" else "400")
  expect_length(avisos(gobierno_avisar_intercambio("cnije", 2017, "preorjur", leer)), 0)
  expect_length(avisos(gobierno_avisar_intercambio("cnije", 2018, "preorjur", leer)), 0)
})

# Varias preguntas en una tabla -----------------------------------------------------------

test_that("en 2012, el aviso nombra las columnas que distinguen las preguntas", {
  censo_local()
  expect_identical(avisos(ingresos <- cnije(2012, "penal", "ingresados")), paste0(
    "En la edici\u00f3n 2012, el INEGI re\u00fane varias preguntas del cuestionario en una sola tabla, y los totales pueden repetirse. ",
    "Es el caso de \"exp_ing\". Las columnas CLAS_DEL, CLAS_VIC y CLAS_PRO dicen a qu\u00e9 pregunta pertenece cada fila, y los ",
    "cat\u00e1logos \"clas_del\", \"clas_vic\" y \"clas_pro\" las describen. Elige una pregunta antes de sumar.\n"
  ))
  datos <- ingresos$exp_ing
  expect_identical(datos$TT_VICR[datos$CLAS_VIC %in% 19], c(45L, 170L))
  # Sin los catalogos, no los menciona; con varias tablas, dice las de cada una
  mensaje <- avisos(gobierno_avisar_preguntas("e_fun", 2012, "entidad", list(c("CLAS_EXP", "CLAS_DJA"))))
  expect_match(mensaje, "Las columnas CLAS_EXP y CLAS_DJA dicen a qu\u00e9 pregunta pertenece cada fila[.] Elige")
  mensaje <- avisos(gobierno_avisar_preguntas(c("org_rhum", "e_fun"), 2012, character(), list("CLAS_PER", c("CLAS_EXP", "CLAS_DJA"))))
  expect_match(mensaje, "pertenece cada fila: CLAS_PER en \"org_rhum\", CLAS_EXP y CLAS_DJA en \"e_fun\"[.] Elige")
})

test_that("de 2013 a 2016, el aviso es el de los otros censos", {
  censo_local()
  mensaje <- avisos(cnije(2014, "alternativa", "recursos humanos"))
  expect_match(mensaje, "En la edici\u00f3n 2014, .* La columna ESTRUCTU dice a qu\u00e9 pregunta pertenece cada fila, y el cat\u00e1logo \"estructu\" la describe")
  expect_identical(gobierno_columna_pregunta("cnije", 2012, "exp_ing"), c("CLAS_DEL", "CLAS_VIC", "CLAS_PRO"))
  expect_identical(gobierno_columna_pregunta("cnije", 2013, "exp_ing"), "ESTRUCTU")
  # Una sola pregunta, aunque haya filas sin ella
  expect_false(gobierno_varias_preguntas(data.frame(ESTRUCTU = c(207L, 207L, NA))))
  expect_true(gobierno_varias_preguntas(data.frame(A = c(5L, NA), B = c(NA, 19L)), c("A", "B")))
  expect_false(gobierno_varias_preguntas(data.frame(OTRA = 1:2)))
})

# Consulta --------------------------------------------------------------------------

test_that("bases_importinegi() lista los temas del censo", {
  sin_conexion()
  temas <- bases_importinegi("cnije")
  temas <- temas[temas$year <= 2025, ]
  expect_identical(nrow(temas), 888L)
  expect_identical(unique(temas$proyecto), "cnije")
  expect_identical(unique(temas$cobertura), "nacional")
  # En 2014, un tema de datos abiertos trae DBF
  expect_identical(as.vector(table(temas$formato)), c(887L, 1L))
  expect_identical(temas$year[temas$formato == "dbf"], 2014L)
  expect_true(all(is.na(temas$tablas)))
  expect_true(all(temas$tamano_mb > 0 & temas$tamano_mb <= 16))
  y2025 <- bases_importinegi("cnije", 2025)
  expect_identical(unique(y2025$modulo), gobierno_modulos("cnije")$modulo)
  expect_identical(unique(bases_importinegi(c("cntaippdpe", "cnije", "cngspspe"))$proyecto), c("cngspspe", "cnije", "cntaippdpe"))
})
