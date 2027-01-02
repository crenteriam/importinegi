# Pruebas de cngspspe(). Usa el motor de los censos de gobierno (R/gobierno.R), que se
# prueba tambien en test-gobierno.R y en las pruebas de los otros censos. Los
# archivos de muestra (fixtures/cngspspe) son inventados y tienen la forma de los zip
# del INEGI; los genera data-raw/muestras_cngspspe.R. El servidor de pruebas los
# entrega en las rutas del registro del paquete (helper-muestras.R).

recursos_2020 <- function(...) {
  suppressMessages(cngspspe(2020, "administracion", "recursos humanos", ...))
}

delitos_2020 <- function(...) {
  suppressMessages(cngspspe(2020, "seguridad", "presuntos delitos", ...))
}

sin_conexion <- function(entorno = parent.frame()) {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", .local_envir = entorno)
}

# Interfaz ------------------------------------------------------------------------

test_that("cngspspe() tiene los argumentos de cnge() y de cngmd()", {
  expect_true("cngspspe" %in% getNamespaceExports("importinegi"))
  expect_identical(names(formals(cngspspe)), c("year", "modulo", "tema", "estado", "tabla"))
  expect_identical(formals(cngspspe), formals(cnge))
  expect_identical(formals(cngspspe), formals(cngmd))
})

# Temas y modulos -----------------------------------------------------------------

test_that("el registro tiene los 468 temas del censo, en siete modulos", {
  sin_conexion()
  temas <- gobierno_temas("cngspspe")
  expect_identical(nrow(temas), 468L)
  expect_false(anyNA(temas))
  por_modulo <- table(temas$year, temas$modulo)
  expect_identical(rownames(por_modulo), as.character(2011:2020))
  cuantos <- list(
    administracion = c(7L, 7L, 7L, 7L, 12L, 12L, 27L, 30L, 19L, 16L), seguridad = c(3L, 3L, 3L, 4L, 4L, 5L, 5L, 9L, 8L, 15L),
    penitenciario = c(4L, 4L, 4L, 4L, 4L, 5L, 11L, 31L, 31L, 34L), justicia = c(3L, 3L, 3L, 3L, 3L, 3L, 4L, 4L, 4L, 4L),
    medio_ambiente = c(0L, 0L, 0L, 0L, 0L, 1L, 1L, 1L, 1L, 20L), catastro = c(0L, 0L, 0L, 0L, 0L, 16L, 6L, 6L, 6L, 6L),
    territorio = c(0L, 0L, 0L, 0L, 0L, 0L, 0L, 11L, 12L, 12L)
  )
  expect_identical(gobierno_modulos("cngspspe")$modulo, names(cuantos))
  for (modulo in names(cuantos)) {
    expect_identical(as.integer(por_modulo[, modulo]), cuantos[[modulo]], info = modulo)
  }
  # Los modulos que tambien tienen cnge() y cngmd() se llaman igual
  expect_setequal(
    intersect(names(cuantos), gobierno_modulos("cnge")$modulo),
    c("administracion", "justicia", "medio_ambiente", "catastro", "territorio")
  )
  expect_setequal(
    intersect(names(cuantos), gobierno_modulos("cngmd")$modulo),
    c("administracion", "seguridad", "justicia", "catastro", "territorio")
  )
  # Ni el nombre del archivo ni el titulo se repiten dentro de un modulo
  expect_identical(anyDuplicated(temas[c("year", "modulo", "base")]), 0L)
  expect_identical(anyDuplicated(paste(temas$year, temas$modulo, normalizar_texto(temas$tema))), 0L)
  # Once titulos del INEGI traen espacios duros
  expect_false(any(grepl("\u00a0|  |^ | $", temas$tema)))
  expect_true(any(grepl("\u00a0", registro_inegi()$titulo[registro_inegi()$proyecto == "cngspspe"])))
})

test_that("las direcciones irregulares del INEGI quedan como las pide su sitio", {
  sin_conexion()
  filas <- registro_inegi()[registro_inegi()$proyecto == "cngspspe", ]
  expect_identical(nrow(filas), 828L)
  expect_identical(as.vector(table(filas$formato)), c(467L, 361L))
  url <- registro_url(filas)
  # El listado trae 66 rutas con "\" en lugar de "/" y cuatro con un espacio
  expect_true(all(grepl("^https?://[^/]+/contenidos/programas/cngspspe/20[12][0-9]/[A-Za-z0-9_./%-]+_(csv|dbf)[.]zip$", url)))
  expect_identical(sum(grepl("%20", url, fixed = TRUE)), 4L)
  expect_identical(anyDuplicated(url), 0L)
  # El espacio no pasa al nombre corto, que es el que se escribe en `tema`
  temas <- gobierno_temas("cngspspe")
  expect_false(any(grepl("[^a-z0-9_]", temas$base)))
  expect_identical(gobierno_elegir_tema("cngspspe", 2012, "seguridad", "sp_infraestructura")$tema, "Infraestructura")
})

test_that("cada tema se elige con su titulo y con el nombre de su archivo", {
  sin_conexion()
  temas <- gobierno_temas("cngspspe")
  for (i in seq_len(nrow(temas))) {
    fila <- temas[i, ]
    for (texto in c(fila$tema, fila$base, fila$archivo)) {
      expect_identical(
        gobierno_elegir_tema("cngspspe", fila$year, fila$modulo, texto)$url, fila$url, info = paste(fila$year, texto)
      )
    }
  }
  # Los de los ejemplos de la ayuda y de la vineta
  elegir <- function(year, modulo, tema) gobierno_elegir_tema("cngspspe", year, modulo, tema)$base
  expect_identical(elegir(2020, "administracion", "recursos humanos"), "recursos_humanos")
  expect_identical(elegir(2020, "seguridad", "presuntos delitos"), "presunto_delito_interpolic")
  expect_identical(elegir(2018, "territorio", "movilidad"), "movilidad")
  expect_identical(elegir(2016, "administracion", "recursos humanos"), "recursos")
  # El unico tema de medio ambiente, hasta 2019, no hace falta escribirlo
  for (year in 2016:2019) {
    expect_identical(nrow(gobierno_elegir_tema("cngspspe", year, "medio_ambiente", NULL)), 1L, info = year)
  }
  expect_error(gobierno_elegir_tema("cngspspe", 2020, "medio_ambiente", NULL), "Falta indicar el tema en `tema`")
})

test_that("los microdatos de un tema se encuentran aunque su archivo se escriba distinto", {
  sin_conexion()
  temas <- gobierno_temas("cngspspe")
  con_pareja <- temas[temas$year < 2020 & !(temas$year == 2017 & temas$modulo == "medio_ambiente"), ]
  expect_identical(nrow(con_pareja), 360L)
  parejas <- lapply(seq_len(nrow(con_pareja)), function(i) gobierno_tema_dbf("cngspspe", con_pareja[i, ]))
  expect_true(all(vapply(parejas, nrow, integer(1)) == 1))
  expect_true(all(vapply(parejas, function(pareja) pareja$formato, character(1)) == "dbf"))
  # Los que el paquete lee de ahi
  for (tema in list(
    list(2018, "administracion", "estructura_rechuma"), list(2018, "administracion", "tramite_serv"),
    list(2018, "administracion", "recursos_mater"), list(2018, "administracion", "sist_arch_doc_elec"),
    list(2019, "penitenciario", "adolesce_trata_ext")
  )) {
    elegido <- gobierno_elegir_tema("cngspspe", tema[[1]], tema[[2]], tema[[3]])
    expect_length(gobierno_solo_dbf("cngspspe", elegido$year, elegido$base), 1)
    expect_identical(nrow(gobierno_tema_dbf("cngspspe", elegido)), 1L)
  }
  con_catalogos <- temas[vapply(seq_len(nrow(temas)), function(i) {
    length(gobierno_catalogos_dbf("cngspspe", temas$year[i], temas$base[i])) > 0
  }, logical(1)), ]
  expect_identical(nrow(con_catalogos), 14L)
  expect_identical(sum(vapply(seq_len(nrow(con_catalogos)), function(i) {
    length(gobierno_catalogos_dbf("cngspspe", con_catalogos$year[i], con_catalogos$base[i]))
  }, integer(1))), 15L)
  expect_identical(gobierno_catalogos_dbf("cnge", 2021, "recursos_humanos"), character())
})

test_that("los argumentos se validan antes de descargar", {
  sin_conexion()
  expect_error(cngspspe(), "Falta indicar el a\u00f1o en `year`.*cngspspe\\(\\): 2011, 2012, .*2019, 2020[.]")
  expect_error(cngspspe(2020), "Falta indicar el m\u00f3dulo en `modulo`.*\"administracion\", \"seguridad\", \"penitenciario\", .*\"territorio\"[.]")
  expect_error(cngspspe(2020, "defensoria"), "`modulo = \"defensoria\"` no es una opci\u00f3n v\u00e1lida")
  # Un modulo que no esta en la edicion
  expect_error(cngspspe(2015, "catastro"), "El m\u00f3dulo \"catastro\" no existe en la edici\u00f3n 2015. M\u00f3dulos de cngspspe\\(2015\\): \"administracion\"")
  expect_error(cngspspe(2017, "territorio"), "no existe en la edici\u00f3n 2017")
  # Los modulos se aceptan con acentos, espacios y mayusculas
  expect_error(cngspspe(2020, "Medio ambiente"), "Falta indicar el tema en `tema`.*atmosfera: ")
  expect_error(cngspspe(2020, "seguridad", "probables"), "coincide con 2 temas del m\u00f3dulo \"seguridad\" de 2020.*probable_victima_interpolic")
  expect_error(cngspspe(2018, "territorio", "biodiversidad"), "no coincide con ning\u00fan tema del m\u00f3dulo \"territorio\" de 2018")
  expect_error(cngspspe(2018, "territorio", "movilidad", estado = "Jalisko"), "Jalisko")
  expect_error(cngspspe(2018, "territorio", "movilidad", estado = c("nacional", "Jalisco")), "ya incluye a todas las entidades")
  expect_error(cngspspe(2018, "territorio", "movilidad", tabla = c("indice", "movilid")), "se pide sola")
})

test_that("desde 2021, el error de a\u00f1o remite a cnge()", {
  sin_conexion()
  for (year in c(2021, 2025)) {
    expect_error(
      cngspspe(year, "administracion"),
      paste0("^`year = ", year, "` no est\u00e1 disponible[.] Desde 2021, el INEGI levanta en su lugar tres censos[.] El de Gobiernos ",
             "Estatales \\(CNGE\\) se descarga con cnge\\(\\); los de Seguridad P\u00fablica Estatal \\(CNSPE\\) y de Sistema Penitenciario ",
             "Estatal \\(CNSIPEE\\), el paquete todav\u00eda no los descarga[.] A\u00f1os disponibles en cngspspe\\(\\): 2011, ")
    )
  }
  expect_error(cngspspe(2010, "administracion"), "^`year = 2010` no est\u00e1 disponible[.] A\u00f1os disponibles en cngspspe")
})

# Claves y marcas --------------------------------------------------------------------

test_that("las claves se reconocen con todos los nombres que usa el INEGI", {
  for (nombre in c("entidad", "ENTIDAD", "entidad_a", "entidad_b", "entidad_am", "entidad_ma", "entidadd", "ent", "ent_certif", "ento_otr_f")) {
    datos <- stats::setNames(data.frame(c("1", "14"), c("3", "NSS")), c(nombre, "total"))
    expect_identical(gobierno_preparar(datos, "cngspspe", year = 2019)[[1]], c("01", "14"), info = nombre)
    expect_identical(gobierno_columnas_clave(datos, "cngspspe", year = 2019)$informante, nombre)
  }
  for (nombre in c("idmunici", "cve_mun", "codigo_mun")) {
    datos <- stats::setNames(data.frame(c("1", "039", "997")), nombre)
    expect_identical(gobierno_preparar(datos, "cngspspe", year = 2017)[[1]], c("001", "039", "997"), info = nombre)
  }
  for (nombre in c("ubicageo_b", "ubic_geo")) {
    datos <- stats::setNames(data.frame(c("1001", "14039", "NSS")), nombre)
    expect_identical(gobierno_preparar(datos, "cngspspe", year = 2020)[[1]], c("01001", "14039", "NSS"), info = nombre)
  }
  expect_identical(gobierno_preparar(data.frame(cve_loc = c("1", "0123")), "cngspspe", year = 2018)[[1]], c("0001", "0123"))
  # En 2011, ubic_geo es la clave de la entidad
  datos <- data.frame(ubic_geo = c("1", "14"))
  expect_identical(gobierno_preparar(datos, "cngspspe", year = 2011)[[1]], c("01", "14"))
  expect_identical(gobierno_entidad_fila(data.frame(ubic_geo = c("01", "14")), "cngspspe", year = 2011), c("01", "14"))
  expect_named(gobierno_claves("cngspspe", year = 2011), "informante")
  # Desde 2012, la del municipio: la entidad son sus dos primeros digitos
  expect_identical(gobierno_entidad_fila(data.frame(ubic_geo = c("01001", "14039")), "cngspspe", year = 2012), c("01", "14"))
  # El numero de la fila no es una clave, y los nombres tampoco
  otras <- data.frame(id_mun = c("1", "2"), municipi = c("Abasolo", "Acu\u00f1a"), nom_mun = c("Abasolo", "Acu\u00f1a"))
  expect_true(all(lengths(gobierno_columnas_clave(otras, "cngspspe", year = 2018)) == 0))
})

test_that("las coordenadas son texto y las marcas de no aplica pasan a ser NA", {
  datos <- gobierno_preparar(data.frame(
    latitud = c("21.88", "19 21 15"), longitud = c("-102.29", "99 10 30"), tot_tel = c("120", "300"), est_tel = c("", "2"),
    total = c("12", "No aplicable"), otro = c("Na", "NSS"), marca = c("NO SE SABE", "ND")
  ), "cngspspe", year = 2018)
  expect_identical(datos$latitud, c("21.88", "19 21 15"))
  expect_type(gobierno_preparar(data.frame(latitud = "21.88"), "cngspspe", year = 2018)$latitud, "character")
  # Cuantas lineas telefonicas hay es una cantidad, no un telefono
  expect_identical(datos$tot_tel, c(120L, 300L))
  expect_identical(datos$est_tel, c(NA, 2L))
  expect_identical(datos$total, c(12L, NA))
  expect_identical(datos$otro, c(NA, "NSS"))
  expect_identical(datos$marca, c("NO SE SABE", "ND"))
  # "Na" solo es una marca en este censo
  expect_identical(gobierno_preparar(data.frame(otro = c("Na", "NSS")), "cnge")$otro, c("Na", "NSS"))
})

# Lectura de cada edicion --------------------------------------------------------------

test_that("se lee la edicion 2020, con su indice, sus catalogos y su diccionario", {
  censo_local()
  recursos <- recursos_2020()
  expect_named(recursos, c("m1s1p2", "m1s1p9"))
  expect_match(attr(recursos, "fuente"), "/cngspspe/2020/datosabiertos/m1/recursos_humanos_cngspspe2020_csv[.]zip$")
  personal <- recursos$m1s1p9
  expect_named(personal, c("ENTIDAD_A", "NUMERAL", "NOMBRE1", "SEXOSTT", "SEXOS1", "SEXOS2", "CLASADMI_A"))
  expect_identical(personal$ENTIDAD_A, rep(c("01", "09", "14", "31"), each = 2))
  # "NSS" se conserva y su columna queda como texto
  expect_identical(personal$SEXOSTT, c("120", "300", "NSS", "450", "510", "80", "60", "200"))
  expect_type(personal$CLASADMI_A, "integer")

  expect_identical(recursos_2020(tabla = "M1S1P9_cngspspe2020"), personal)
  expect_named(recursos_2020(tabla = c("m1s1p9", "m1s1p2")), c("m1s1p9", "m1s1p2"))
  indice <- recursos_2020(tabla = "indice")
  expect_identical(indice$TABLA, c("m1s1p2", "m1s1p9"))
  expect_match(indice$CONTENIDO[2], "^Personal de las instituciones de la Administraci\u00f3n P\u00fablica, seg\u00fan instituci\u00f3n y sexo")
  expect_identical(attr(recursos, "indice"), structure(indice, fuente = NULL))
  catalogos <- recursos_2020(tabla = "catalogos")
  expect_named(catalogos, c("clasadmi_a", "entidad_a", "sexo_a"))
  expect_identical(catalogos$entidad_a$ENTIDAD_A, c("01", "09", "14", "31"))
  expect_identical(catalogos$sexo_a$DESCRIP[1], "No aplica")
  diccionario <- recursos_2020(tabla = "diccionario")
  expect_identical(diccionario$COLUMNA[diccionario$TABLA == "m1s1p2"], c("ENTIDAD_A", "NUMERAL", "SEXO_A"))
  expect_error(recursos_2020(tabla = "m1s1p1"), "`tabla = \"m1s1p1\"` no es una tabla del tema \"Recursos humanos\" \\(2020\\)")
  # Nada que avisar en este tema
  expect_length(avisos(cngspspe(2020, "administracion", "recursos humanos")), 0)
})

test_that("`estado` conserva las filas de esas entidades", {
  censo_local()
  dos <- recursos_2020(estado = c("Jalisco", "Yucat\u00e1n"))
  expect_identical(dos$m1s1p9$ENTIDAD_A, rep(c("14", "31"), each = 2))
  # El tipo de las columnas se decide con todo el pais: no depende de `estado`
  expect_type(dos$m1s1p9$SEXOSTT, "character")
  expect_identical(recursos_2020(estado = "nacional"), recursos_2020())
  expect_match(
    avisos(cngspspe(2020, "administracion", "recursos humanos", estado = "cdmx", tabla = "m1s1p9")),
    "El INEGI publica este tema en un solo archivo nacional: .* se conservan las filas de Ciudad de M\u00e9xico"
  )
})

test_that("las ediciones anteriores a 2020 no tienen el diccionario en una tabla", {
  censo_local()
  expect_error(
    suppressMessages(cngspspe(2018, "territorio", "movilidad", tabla = "diccionario")),
    "no es una tabla: el INEGI lo publica como tabla desde la edici\u00f3n 2020"
  )
})

# Listas de municipios partidas ---------------------------------------------------------

test_that("las listas de municipios por delito se unen y sustituyen la fila Resto", {
  censo_local()
  mensajes <- avisos(delitos <- cngspspe(2020, "seguridad", "presuntos delitos", tabla = "m2p68"))
  expect_match(mensajes[1], paste0(
    "^El INEGI publica una lista de municipios de este tema en varias tablas, y cngspspe\\(\\) las une: \"m2p68\" y \"m2p68a\", ",
    "en \"m2p68\"[.] La fila \"Resto de los municipios\" se sustituye por los municipios que suma[.]"
  ))
  expect_identical(nrow(delitos), 48L)
  expect_identical(unique(delitos$UBICAGEO_B), c("01001", "01002", "01997", "05001", "05002", "05003", "05997", "20067"))
  expect_identical(anyDuplicated(delitos[c("UBICAGEO_B", "TIPDELIT_B")]), 0L)
  # La clave de no especificado estaba en las dos: queda la fila que trae datos
  de <- function(municipio) suppressWarnings(as.numeric(delitos$TOTALCA1[delitos$UBICAGEO_B == municipio]))
  expect_identical(de("05997"), c(0, 0, 0, 0, 0, 2))
  expect_identical(de("05001"), c(4, 5, 2, 3, 0, 10))
  # Coahuila tiene los mismos delitos que en la tabla principal, con su fila Resto
  coahuila <- delitos[delitos$ENTIDAD_A == "05", ]
  suma <- tapply(as.numeric(coahuila$TOTALCA1), coahuila$TIPDELIT_B, sum)
  expect_identical(as.vector(suma), c(16, 6, 2, 3, 1, 16))
  # La segunda parte no se pide aparte, y el indice y el diccionario tampoco la traen
  expect_error(delitos_2020(tabla = "m2p68a"), "`tabla = \"m2p68a\"` no se pide aparte: .* cngspspe\\(\\) las une. Usa `tabla = \"m2p68\"`")
  expect_identical(delitos_2020(tabla = "indice")$TABLA, c("m2p68", "m2prin8"))
  expect_identical(unique(delitos_2020(tabla = "diccionario")$TABLA), c("m2p68", "m2prin8"))
  expect_named(delitos_2020(), c("m2p68", "m2prin8"))
  # Si solo se pide otra tabla, no se une nada ni se avisa
  expect_length(avisos(cngspspe(2020, "seguridad", "presuntos delitos", tabla = "m2prin8")), 0)
  expect_identical(unique(delitos_2020(tabla = "m2p68", estado = "Coahuila")$ENTIDAD_A), "05")
})

test_that("la lista que no trae la fila Resto se une sin mencionarla", {
  censo_local()
  mensajes <- avisos(mando <- cngspspe(2020, "seguridad", "asociaci\u00f3n interinstitucional"))
  expect_length(mensajes, 1)
  expect_match(mensajes, "cngspspe\\(\\) las une: \"m2p103\" y \"m2p103a\", en \"m2p103\"[.]\n$")
  expect_named(mando, c("m2p97", "m2p103"))
  expect_identical(mando$m2p103$UBICAGEO_B, c("01001", "01002", "05001", "05002", "05003", "05004"))
  expect_identical(mando$m2p103$TOTALCA1, c("779", "17", "19", "30", "NSS", "56"))
})

test_that("en 2017, la columna del delito se llama distinto en cada parte", {
  censo_local()
  delitos <- suppressMessages(cngspspe(2017, "seguridad", "presuntas infracciones", tabla = "delitofc"))
  # Queda el nombre de la primera
  expect_named(delitos, c("ENTIDAD", "UBIC_GEO", "TE_DELIT", "TOTALCA1"))
  # Una fila Resto sin desglose se queda, para no perder esos delitos
  resto <- delitos[delitos$UBIC_GEO == "08999", ]
  expect_identical(resto$TE_DELIT, 60102L)
  expect_identical(resto$TOTALCA1, 7L)
  expect_false(any(delitos$UBIC_GEO == "20999"))
  # Un municipio que esta en las dos partes conserva sus filas
  expect_identical(delitos$TOTALCA1[delitos$UBIC_GEO == "20244"], c(3L, 4L, 0L, 4L))
  expect_identical(sum(delitos$TOTALCA1[delitos$ENTIDAD == "08"], na.rm = TRUE), 86L)
  expect_identical(sum(delitos$TOTALCA1[delitos$ENTIDAD == "20"]), 23L)
})

test_that("las listas se devuelven como las publica el INEGI si cambian de forma", {
  principal <- data.frame(entidad = "05", ubic_geo = c("5002", "5999"), delitos = "10100", totalca1 = c("7", "9"))
  desglose <- data.frame(entidad = "05", ubic_geo = c("5001", "5003"), delitos = "10100", totalca1 = c("4", "5"))
  unida <- gobierno_unir_delitos(principal, desglose, "999")
  expect_identical(unida$ubic_geo, c("5001", "5002", "5003"))
  # Si el desglose no trae datos, la fila Resto se queda solo cuando trae una cantidad
  con_resto <- function(valor) {
    unida <- gobierno_unir_delitos(transform(principal, totalca1 = c("7", valor)), transform(desglose, totalca1 = "NA"), "999")
    "5999" %in% unida$ubic_geo
  }
  expect_true(con_resto("9"))
  expect_false(con_resto("0") || con_resto("NSS") || con_resto("NA"))
  # Las columnas en otro orden no cambian el resultado (le pasa a cuatro listas del CNIJE)
  expect_identical(gobierno_unir_delitos(principal, desglose[c(1, 2, 4, 3)], "999"), unida)
  # Otra columna o una entidad sin su fila Resto
  expect_null(gobierno_unir_delitos(principal, cbind(desglose, auto_com = "1"), "999"))
  expect_null(gobierno_unir_delitos(principal, transform(desglose, entidad = "06"), "999"))
  expect_null(gobierno_unir_delitos(principal[1, ], desglose, "999"))
  expect_null(gobierno_unir_delitos(principal[c("entidad", "totalca1")], desglose[c("entidad", "totalca1")], "999"))
  # Las tres listas de Mando Unico no se unen: a la segunda le falta una columna
  nombres <- function(year) vapply(gobierno_listas("cngspspe", year), function(lista) lista$nombre, character(1))
  expect_identical(nombres(2017), c("delitofc", "delitoff"))
  expect_identical(nombres(2018), c("delfcubi", "delffubi"))
  expect_identical(nombres(2019), c("delitubi", "delfocur"))
  expect_identical(nombres(2020), c("m2p68", "m2p71", "m2p103", "m2p114", "m2p118", "m2p122"))
  expect_identical(gobierno_listas("cngspspe", 2016), list())
})

test_that("solo se unen las listas de las tablas que se piden", {
  leidas <- character()
  leer <- function(nombre) {
    leidas <<- c(leidas, nombre)
    claves <- if (nombre %in% c("deltcomp", "deltfcop")) c("5001", "5003") else c("5002", "5999")
    data.frame(entidad = "05", ubic_geo = claves, tipodeli = "10100", totalca1 = c("7", "9"))
  }
  tablas <- c("delitubi", "deltcomp", "delfocur", "deltfcop", "vehiculo")
  unir <- function(...) {
    leidas <<- character()
    names(gobierno_unir_listas("cngspspe", 2019, tablas, leer, ...))
  }
  expect_identical(unir(), c("delitubi", "delfocur"))
  expect_identical(leidas, tablas[1:4])
  expect_identical(unir("delfocur"), "delfocur")
  expect_identical(leidas, c("delfocur", "deltfcop"))
  # Tambien si se pide la segunda parte, para decir con que nombre se obtiene
  expect_identical(unir(c("deltcomp", "vehiculo")), "delitubi")
  expect_length(unir("vehiculo"), 0)
  expect_identical(leidas, character())
})

# Claves con su total y con su desglose ---------------------------------------------------

test_that("se avisa cuando una tabla trae el total de un delito y su desglose", {
  censo_local()
  aviso <- avisos(delitos <- cngspspe(2020, "seguridad", "presuntos delitos", tabla = "m2p68"))[2]
  expect_match(aviso, paste0(
    "^En \"m2p68\", algunas claves de TIPDELIT_B vienen con su total y con su desglose: 20600 es la suma de 20601 a 20699[.] ",
    "Para sumar, usa solo las que terminan en 00 o en 999[.]"
  ))
  # Con `estado` sale el mismo aviso
  expect_match(avisos(cngspspe(2020, "seguridad", "presuntos delitos", tabla = "m2p68", estado = "Oaxaca"))[3], "20600 es la suma de 20601 a 20699")
  # La suma que recomienda es el total de la tabla principal del tema
  delitos$TOTAL <- suppressWarnings(as.numeric(delitos$TOTALCA1))
  sin_desglose <- delitos[grepl("(00|999)$", delitos$TIPDELIT_B), ]
  por_entidad <- tapply(sin_desglose$TOTAL, sin_desglose$ENTIDAD_A, sum, na.rm = TRUE)
  totales <- delitos_2020(tabla = "m2prin8")
  expect_identical(as.vector(por_entidad)[1:2], as.numeric(totales$TOTALCA1[1:2]))
})

# Errores de los datos abiertos --------------------------------------------------------

test_that("las tablas que repiten cada fila se devuelven sin la copia, con aviso", {
  censo_local()
  mensajes <- avisos(movilidad <- cngspspe(2018, "territorio", "movilidad"))
  expect_identical(mensajes, paste0(
    "En los datos abiertos de 2018, el INEGI repite cada fila de \"habimovi\" y \"movilid\". cngspspe() la devuelve una sola vez, ",
    "como en los microdatos de la misma edici\u00f3n.\n"
  ))
  expect_named(movilidad, c("habimovi", "movilid", "polimovi"))
  expect_identical(movilidad$movilid$ENTIDAD, c("01", "09", "14", "31"))
  expect_identical(rownames(movilidad$movilid), as.character(1:4))
  # Dos filas iguales que si son dos se quedan
  expect_identical(movilidad$habimovi$APRAHA, c(1L, 1L, 3L))
  # Una tabla que no viene doble no cambia, ni se menciona
  expect_identical(movilidad$polimovi$POMOIM, c(1L, 2L, 5L))
  expect_length(avisos(cngspspe(2018, "territorio", "movilidad", tabla = "polimovi")), 0)
  # En 2014, las copias vienen mezcladas
  mensajes <- avisos(infraestructura <- cngspspe(2014, "seguridad", "infraestructura", tabla = "spinfrae"))
  expect_match(mensajes[1], "^En los datos abiertos de 2014, el INEGI repite cada fila de \"spinfrae\"")
  expect_match(mensajes[2], "Es el caso de \"spinfrae\"[.] La columna ESTRUCTU")
  expect_identical(nrow(infraestructura), 6L)
  expect_identical(sum(infraestructura$TT_COMAN[infraestructura$ESTRUCTU == 2282]), 52L)
})

test_that("gobierno_sin_copias() solo cambia una tabla que viene doble completa", {
  datos <- data.frame(a = c("1", "1", "2", NA), b = c("x", "x", NA, "y"))
  expect_identical(gobierno_sin_copias(rbind(datos, datos)), datos)
  expect_identical(gobierno_sin_copias(datos), datos)
  expect_identical(gobierno_sin_copias(rbind(datos, datos[-1, ])), rbind(datos, datos[-1, ]))
  expect_identical(gobierno_sin_copias(datos[0, ]), datos[0, ])
  dobles <- function(year, modulo, tabla) gobierno_viene_doble("cngspspe", year, modulo, tabla)
  expect_true(dobles(2018, "territorio", "movilid") && dobles(2014, "seguridad", "spinfrae"))
  expect_false(dobles(2019, "territorio", "movilid") || dobles(2018, "administracion", "percontr") || dobles(2012, "seguridad", "spinfrae"))
})

test_that("en 2012, dos columnas intercambiadas quedan en su lugar, con aviso", {
  censo_local()
  mensajes <- avisos(ejercicio <- cngspspe(2012, "seguridad", "ejercicio"))
  expect_identical(mensajes[1], paste0(
    "En los datos abiertos de 2012, los nombres TT_VICTI y TT_PREDE de la tabla \"ejer_fnc\" est\u00e1n intercambiados. ",
    "cngspspe() los pone en su lugar.\n"
  ))
  datos <- ejercicio$ejer_fnc
  expect_identical(datos$TT_PREDE, c(35L, 90L, NA, NA))
  expect_identical(datos$TT_VICTI, c(NA, NA, 20L, 41L))
  # car_gdel no trae la entidad: la dicen los dos primeros digitos del municipio
  jalisco <- suppressMessages(cngspspe(2012, "seguridad", "ejercicio", estado = "Jalisco", tabla = "car_gdel"))
  expect_identical(jalisco$UBIC_GEO, "14039")
  # Si el INEGI corrige el archivo, no se cambia nada
  corregida <- data.frame(ESTRUCTU = c("207", "210"), TT_VICTI = c(NA, "20"), TT_PREDE = c("35", NA))
  expect_identical(gobierno_nombres_cambiados(corregida, "cngspspe", 2012, "seguridad", "ejer_fnc"), corregida)
  mal <- stats::setNames(corregida, c("ESTRUCTU", "TT_PREDE", "TT_VICTI"))
  expect_identical(gobierno_nombres_cambiados(mal, "cngspspe", 2012, "seguridad", "ejer_fnc"), corregida)
  expect_identical(gobierno_nombres_cambiados(mal, "cngspspe", 2013, "seguridad", "ejer_fnc"), mal)
  # Un catalogo cuyo nombre viene en la pagina de codigos de DOS
  catalogos <- suppressMessages(cngspspe(2012, "seguridad", "ejercicio", tabla = "catalogos"))
  expect_named(catalogos, c("entidad", "estructu", "etp_a_o"))
})

test_that("las tablas que faltan o vienen vacias se leen de los microdatos", {
  censo_local()
  expect_length(avisos(estructura <- cngspspe(2018, "administracion", "estructura organizacional")), 0)
  expect_named(estructura, c("datoinst", "percontr"))
  expect_identical(estructura$datoinst$ENTIDAD, c("01", "14", "14"))
  expect_identical(estructura$datoinst$LATITUD, c("21.88", "20 40 12", NA))
  expect_match(attr(estructura$datoinst, "fuente"), "/2018/microdatos/m1/Estructura_rechuma_cngspspe2018_dbf[.]zip$")
  expect_match(attr(estructura$percontr, "fuente"), "/2018/datosabiertos/m1/estructura_rechuma_cngspspe2018_csv[.]zip$")
  expect_length(attr(estructura, "fuente"), 2)
  expect_identical(attr(estructura, "indice")$TABLA, c("datoinst", "percontr"))
  expect_match(attr(estructura, "indice")$CONTENIDO[1], "^Contiene los datos de las instituciones")
  una <- suppressMessages(cngspspe(2018, "administracion", "estructura organizacional", tabla = "datoinst", estado = 14))
  expect_identical(una$SEXOSTT, c("NSS", "14"))

  adolescentes <- suppressMessages(cngspspe(2019, "penitenciario", "tratamiento externo"))
  expect_named(adolescentes, c("trataext", "tratasex"))
  expect_identical(adolescentes$tratasex$TOTALCA1, c(12L, 35L, 3L))
  expect_identical(adolescentes$tratasex$SEXO, c(1L, 1L, 2L))
  # La otra tabla sigue saliendo de los datos abiertos
  expect_identical(nrow(adolescentes$trataext), 4L)
})

test_that("un catalogo equivocado se lee de los microdatos", {
  censo_local()
  catalogos <- suppressMessages(cngspspe(2015, "administracion", "transparencia", tabla = "catalogos"))
  expect_named(catalogos, c("entidad", "estruct", "temas"))
  expect_identical(catalogos$temas$DESCRIP, c("Acceso a la informaci\u00f3n", "Protecci\u00f3n de datos personales"))
  expect_identical(catalogos$temas$TEMAS, 1:2)
  expect_match(attr(catalogos, "fuente"), c("_csv[.]zip$|_dbf[.]zip$"))
  expect_length(attr(catalogos, "fuente"), 2)
  # Los microdatos solo se descargan si se piden los catalogos
  capacitacion <- suppressMessages(cngspspe(2015, "administracion", "transparencia", tabla = "capa_tra"))
  expect_match(attr(capacitacion, "fuente"), "_csv[.]zip$")
})

# Medio ambiente, de 2016 a 2019 ----------------------------------------------------------

test_that("en 2019 se arreglan los nombres de las columnas y el texto danado", {
  censo_local()
  ambiente <- suppressMessages(cngspspe(2019, "medio ambiente"))
  expect_named(ambiente, c("tr_spe19m4_p3_1_a_16_1", "tr_spe19m4_p3_a_16_mun_c", "tr_spe19m4_p5_2_1"))
  expect_named(ambiente[[1]], c("IDP2_5_101", "ENTIDAD_MA", "NUM_PROGRA", "NOMB_PROGR", "MNTO_RECUR"))
  expect_identical(ambiente[[1]]$NOMB_PROGR, c("PROGRAMA DE ADMINISTRACI\u00d3N DEL AGUA", "PROTECCI\u00d3N DE \u00c1REAS"))
  # La columna vacia y sin nombre no se devuelve
  expect_named(ambiente[[2]], c("ID_P2_5101", "ENTIDAD_MA", "NUM_PROGRA", "NOM_PROGRA", "CODIGO_MUN", "SECCIONFIN", "N_PREGCIAB"))
  expect_identical(ambiente[[2]]$CODIGO_MUN, c("001", "039"))
  expect_identical(ambiente[[3]]$ESPEC_OTRO, c("R\u00cdO INVENTADO", NA))
  jalisco <- suppressMessages(cngspspe(2019, "medio_ambiente", estado = "Jalisco"))
  expect_identical(vapply(jalisco, nrow, integer(1), USE.NAMES = FALSE), c(1L, 1L, 0L))
  # Una columna sin nombre que trae datos se conserva
  datos <- stats::setNames(data.frame("1", "x", NA), c("entidad,C,254", "", NA))
  expect_length(gobierno_nombrar_columnas(datos), 2)
  expect_identical(names(gobierno_nombrar_columnas(datos))[1], "entidad")
})

test_that("en 2017 se leen los CSV del zip que el INEGI lista entre los DBF", {
  censo_local()
  expect_identical(bases_importinegi("cngspspe", 2017)$formato, rep("csv", 54))
  ambiente <- suppressMessages(cngspspe(2017, "medio_ambiente"))
  expect_named(ambiente, c("tr_spe17m4_p2_5_a_38_mun_c", "tr_spe17m4_p4"))
  expect_identical(ambiente[[1]]$CODIGO_MUN, c("001", "002", "039"))
  # Una fila vacia del archivo se conserva; la sigla "Na" pasa a ser NA
  expect_identical(ambiente$tr_spe17m4_p4$ENTIDAD, c("01", "14", NA))
  expect_true(all(is.na(ambiente$tr_spe17m4_p4$NO_APLICA)))
  expect_named(suppressMessages(cngspspe(2017, "medio_ambiente", tabla = "catalogos")), "tc_entidad")
  # Su diccionario es un PDF: el indice usa las descripciones del de 2018, sin el año
  indice <- attr(ambiente, "indice")
  expect_match(indice$CONTENIDO[1], "de acuerdo a los municipios de aplicaci\u00f3n de programas o acciones")
  expect_match(indice$CONTENIDO[2], "de acuerdo al nombre y el objetivo de los proyectos o acciones")
  expect_false(any(grepl("20[0-9]{2}", indice$CONTENIDO)))
})

test_that("en 2016, el indice dice la seccion del cuestionario de cada tabla", {
  censo_local()
  ambiente <- suppressMessages(cngspspe(2016, "medio_ambiente"))
  expect_named(ambiente, c("secc_i_1_01", "secc_iii_2_05", "secc_xx_1_01"))
  expect_identical(
    attr(ambiente, "indice")$CONTENIDO,
    c("Planeaci\u00f3n estatal de medio ambiente", "Agua potable y saneamiento", "Transporte y movilidad urbana")
  )
  # Cada seccion trae sus catalogos
  expect_named(
    suppressMessages(cngspspe(2016, "medio_ambiente", tabla = "catalogos")),
    c("secc_i_tc_si_no", "secc_iii_tc_si_no", "secc_xx_tc_si_no")
  )
  contenido <- gobierno_indice_ambiente(c("secc_xiv_1_01", "secc_xxi_1_01", "otra"), "cngspspe", 2016)
  expect_identical(contenido, c("Administraci\u00f3n p\u00fablica sostenible", NA, NA))
  expect_identical(gobierno_indice_ambiente("secc_i_1_01", "cngspspe", 2018), NA_character_)
  expect_identical(gobierno_indice_ambiente("secc_i_1_01", "cngmd", 2016), NA_character_)
})

# Varias preguntas en una tabla -----------------------------------------------------------

test_that("en 2011, el aviso nombra la columna de cada tabla", {
  censo_local()
  mensaje <- avisos(recursos <- cngspspe(2011, "administracion", "recursos"))
  expect_identical(mensaje, paste0(
    "En la edici\u00f3n 2011, el INEGI re\u00fane varias preguntas del cuestionario en una sola tabla, y los totales pueden repetirse. ",
    "Es el caso de \"rec_hum\" y \"rec_mat\". En cada una, una columna dice a qu\u00e9 pregunta pertenece cada fila: ",
    "C_TOT_PE en \"rec_hum\", CTRL_TOT en \"rec_mat\". Las describen los cat\u00e1logos que se llaman igual. ",
    "Elige una pregunta antes de sumar.\n"
  ))
  expect_identical(recursos$rec_hum$UBIC_GEO, rep(c("01", "14"), each = 3))
  expect_type(recursos$rec_mat$TOT_TEL, "integer")
  una <- avisos(cngspspe(2011, "administracion", "recursos", tabla = "rec_mat"))
  expect_match(una, "La columna CTRL_TOT dice a qu\u00e9 pregunta pertenece cada fila, y el cat\u00e1logo \"ctrl_tot\" la describe")
  expect_length(avisos(cngspspe(2011, "administracion", "recursos", tabla = "pro_comp")), 0)
  jalisco <- suppressMessages(cngspspe(2011, "administracion", "recursos", estado = "Jalisco"))
  expect_identical(vapply(jalisco, nrow, integer(1), USE.NAMES = FALSE), c(1L, 3L, 1L))
})

test_that("de 2012 a 2016, el aviso es el de los otros censos", {
  censo_local()
  mensaje <- avisos(cngspspe(2015, "administracion", "transparencia"))
  expect_match(mensaje, "En la edici\u00f3n 2015, .* La columna ESTRUCTU dice a qu\u00e9 pregunta pertenece cada fila, y el cat\u00e1logo \"estruct\" la describe")
  expect_identical(gobierno_columna_pregunta("cngspspe", 2011, "rec_hum"), "C_TOT_PE")
  expect_identical(gobierno_columna_pregunta("cngspspe", 2011, "profesi"), "ESTRUCTU")
  expect_identical(gobierno_columna_pregunta("cngspspe", 2012, "rec_hum"), "ESTRUCTU")
  expect_identical(gobierno_columna_pregunta("cngmd", 2011, "rec_hum"), "ESTRUCTU")
})

# Ejemplos ----------------------------------------------------------------------------

test_that("los ejemplos de la ayuda funcionan con la forma de los archivos", {
  censo_local()
  recursos <- recursos_2020()
  personal <- recursos$m1s1p9
  catalogos <- recursos_2020(tabla = "catalogos")
  personal <- merge(personal, catalogos$entidad_a, by = "ENTIDAD_A")
  expect_identical(personal$DESCRIP, rep(c("Aguascalientes", "Ciudad de M\u00e9xico", "Jalisco", "Yucat\u00e1n"), each = 2))
  expect_identical(attr(recursos, "fuente"), attr(recursos$m1s1p9, "fuente"))
  delitos <- delitos_2020(tabla = "m2p68")
  delitos <- delitos[grepl("(00|999)$", delitos$TIPDELIT_B), ]
  expect_identical(sum(suppressWarnings(as.numeric(delitos$TOTALCA1)), na.rm = TRUE), 96)
})

# Consulta --------------------------------------------------------------------------

test_that("bases_importinegi() lista los temas del censo despues de los del municipal", {
  sin_conexion()
  temas <- bases_importinegi("cngspspe")
  expect_identical(nrow(temas), 468L)
  expect_identical(unique(temas$proyecto), "cngspspe")
  expect_identical(unique(temas$cobertura), "nacional")
  expect_identical(unique(temas$formato), "csv")
  expect_true(all(is.na(temas$tablas)))
  expect_true(all(temas$tamano_mb > 0 & temas$tamano_mb <= 9))
  y2020 <- bases_importinegi("cngspspe", 2020)
  expect_identical(unique(y2020$modulo), gobierno_modulos("cngspspe")$modulo)
  expect_identical(y2020$descripcion[y2020$base == "recursos_humanos" & y2020$modulo == "administracion"], "Recursos humanos")
  expect_identical(unique(bases_importinegi(c("cntaippdpe", "cngspspe", "cngmd"))$proyecto), c("cngmd", "cngspspe", "cntaippdpe"))
})
