# Pruebas de cntaippdpe(). Usa el motor de los censos de gobierno (R/gobierno.R),
# que se prueba tambien en test-gobierno.R, test-cngmd.R, test-cndhe.R,
# test-cndhf.R y test-cntaippdpf.R. Los archivos de muestra (fixtures/cntaippdpe)
# son inventados y tienen la forma de los zip del INEGI; los genera
# data-raw/muestras_cntaippdpe.R. El servidor de pruebas los entrega en las rutas
# del registro del paquete (helper-muestras.R).

medios_2023 <- function(...) {
  suppressMessages(cntaippdpe(2023, "garantia", "medios de impugnaci\u00f3n", ...))
}

sin_conexion <- function(entorno = parent.frame()) {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", .local_envir = entorno)
}

# Interfaz ------------------------------------------------------------------------

test_that("cntaippdpe() tiene los argumentos de cndhe(), con `estado` antes de `tabla`", {
  expect_true("cntaippdpe" %in% getNamespaceExports("importinegi"))
  expect_identical(names(formals(cntaippdpe)), c("year", "modulo", "tema", "estado", "tabla"))
  expect_identical(formals(cntaippdpe), formals(cndhe))
})

# Temas y modulos -----------------------------------------------------------------

test_that("el registro tiene los 186 temas del censo, en los modulos del federal", {
  sin_conexion()
  temas <- gobierno_temas("cntaippdpe")
  expect_identical(nrow(temas), 186L)
  expect_false(anyNA(temas))
  por_modulo <- table(temas$year, temas$modulo)
  expect_identical(rownames(por_modulo), c("2016", "2017", "2019", "2020", "2021", "2023"))
  expect_identical(as.integer(por_modulo[, "estructura"]), c(16L, 24L, 12L, 8L, 9L, 7L))
  expect_identical(as.integer(por_modulo[, "garantia"]), c(9L, 9L, 8L, 7L, 7L, 7L))
  expect_identical(as.integer(por_modulo[, "sujetos"]), c(8L, 12L, 6L, 13L, 13L, 11L))
  # Los tres primeros modulos de cntaippdpf(): el registro de datos estadisticos es
  # solo del federal
  expect_identical(gobierno_modulos("cntaippdpe"), gobierno_modulos("cntaippdpf")[1:3, ])
  # El INEGI lista las ediciones 2016 y 2017 en la pagina de 2016: la edicion sale
  # del titulo, y coincide con la carpeta de cada archivo
  registro <- registro_inegi()
  expect_identical(sort(unique(registro$edicion[registro$proyecto == "cntaippdpe"])), c(2016L, 2019L, 2020L, 2021L, 2023L))
  expect_identical(sub("^.*/programas/cntaippdpe/([0-9]{4})/datosabiertos/.*_csv[.]zip$", "\\1", temas$url), as.character(temas$year))
  # Un tema no se repite dentro de un modulo; entre modulos de una edicion, si
  expect_identical(anyDuplicated(temas[c("year", "modulo", "base")]), 0L)
  expect_identical(anyDuplicated(paste(temas$year, temas$modulo, normalizar_texto(temas$tema))), 0L)
  repetido <- temas[temas$year == 2023 & temas$tema == "Protecci\u00f3n de datos personales", ]
  expect_identical(repetido$modulo, c("garantia", "sujetos"))
})

test_that("cada tema se elige con su titulo y con el nombre de su archivo", {
  sin_conexion()
  temas <- gobierno_temas("cntaippdpe")
  for (i in seq_len(nrow(temas))) {
    fila <- temas[i, ]
    for (texto in c(fila$tema, fila$base, fila$archivo)) {
      expect_identical(gobierno_elegir_tema("cntaippdpe", fila$year, fila$modulo, texto)$url, fila$url,
                       info = paste(fila$year, texto))
    }
  }
  # Los de los ejemplos de la ayuda y de la vineta
  elegir <- function(year, modulo, tema) gobierno_elegir_tema("cntaippdpe", year, modulo, tema)$base
  expect_identical(elegir(2023, "garantia", "medios de impugnaci\u00f3n"), "medio_impugna")
  expect_identical(elegir(2023, "sujetos", "sujetos obligados"), "sujeto_oblig")
  expect_identical(elegir(2023, "sujetos", "unidad de transparencia"), "unidad_transp")
  expect_identical(elegir(2023, "estructura", "estructura organizacional"), "estruc_orga_rec")
  # Los recursos de revision estan en otro tema hasta 2019
  for (year in c(2016, 2017, 2019)) {
    expect_identical(elegir(year, "garantia", "recursos de revisi\u00f3n"), "rec_rev_acc_prot", info = year)
  }
  expect_identical(elegir(2020, "garantia", "medios de impugnaci\u00f3n"), "medios_impugacion")
  expect_identical(elegir(2017, "estructura", "recursos humanos"), "recursos_humanos")
  expect_identical(elegir(2016, "estructura", "recursos humanos"), "recursos_humanos")
  expect_identical(
    gobierno_nombre_tabla(c("m2s3p1_cntaippdpe2023.csv", "suje_obl.csv", "PERSO_OG.DBF", "m1s1p2_cntaippdpf2023.csv"), "cntaippdpe"),
    c("m2s3p1", "suje_obl", "perso_og", "m1s1p2_cntaippdpf2023")
  )
})

test_that("los argumentos se validan antes de descargar", {
  sin_conexion()
  expect_error(cntaippdpe(), "Falta indicar el a\u00f1o en `year`.*cntaippdpe\\(\\): 2016, 2017, 2019, 2020, 2021, 2023[.]")
  expect_error(cntaippdpe(2018, "estructura", "pleno"), "`year = 2018` no est\u00e1 disponible")
  expect_error(cntaippdpe(2023), "Falta indicar el m\u00f3dulo en `modulo`.*\"estructura\", \"garantia\", \"sujetos\"[.]")
  # El cuarto modulo es solo del censo federal
  expect_error(cntaippdpe(2023, "registro"), "`modulo = \"registro\"` no es una opci\u00f3n v\u00e1lida.*\"estructura\", \"garantia\", \"sujetos\"")
  expect_error(cntaippdpe(2023, "Garant\u00eda"), "Falta indicar el tema en `tema`.*medio_impugna: Medios de impugnaci\u00f3n")
  expect_error(cntaippdpe(2023, "sujetos", "transparencia"), "coincide con 4 temas del m\u00f3dulo \"sujetos\" de 2023")
  expect_error(cntaippdpe(2017, "garantia", "medios de impugnaci\u00f3n"), "no coincide con ning\u00fan tema del m\u00f3dulo \"garantia\" de 2017")
  expect_error(cntaippdpe(2023, "garantia", "medios", estado = "Jalisko"), "Jalisko")
  expect_error(cntaippdpe(2023, "garantia", "medios", estado = c("nacional", "Jalisco")), "ya incluye a todas las entidades")
  expect_error(cntaippdpe(2023, "garantia", "medios", tabla = c("indice", "m2s3p1")), "se pide sola")
})

# Claves y marcas --------------------------------------------------------------------

test_that("las claves se reconocen con todos los nombres que usa el INEGI", {
  for (nombre in c("entidad", "entidad_a", "cvegeo")) {
    datos <- stats::setNames(data.frame(c("1", "14"), c("3", "NSS")), c(nombre, "total"))
    expect_identical(gobierno_preparar(datos, "cntaippdpe")[[1]], c("01", "14"), info = nombre)
    expect_identical(gobierno_columnas_clave(datos, "cntaippdpe")$informante, nombre)
  }
  datos <- data.frame(entidad_a = c("1", "9"), enticve1 = c("01", "9"), cve_ent = c("1", "09"), municve1 = c("1", "015"))
  propios <- gobierno_preparar(datos, "cntaippdpe")
  expect_identical(propios$enticve1, c("01", "09"))
  expect_identical(propios$cve_ent, c("01", "09"))
  expect_identical(propios$municve1, c("001", "015"))
  # La clave del informante manda sobre la del lugar
  expect_identical(gobierno_entidad_fila(data.frame(entidad_a = "09", enticve1 = "15"), "cntaippdpe"), "09")
  expect_named(gobierno_claves("cntaippdpe"), c("informante", "entidad", "mun"))
})

test_that("las coordenadas son texto y las marcas de no aplica pasan a ser NA", {
  datos <- gobierno_preparar(data.frame(
    latitud1 = c("21:001000", "19.43"), longitu1 = c("-102:180090", "-090.511142"), total = c("12", "No aplicable"),
    otro = c("NO APLICA", "NSS")
  ), "cntaippdpe")
  expect_identical(datos$latitud1, c("21:001000", "19.43"))
  expect_identical(datos$longitu1, c("-102:180090", "-090.511142"))
  expect_identical(datos$total, c(12L, NA))
  expect_identical(datos$otro, c(NA, "NSS"))
})

# Lectura de cada edicion --------------------------------------------------------------

test_that("se lee la edicion 2023, con su indice, sus catalogos y su diccionario", {
  censo_local()
  medios <- medios_2023()
  expect_named(medios, c("m2s3p1", "m2s3p3"))
  expect_match(attr(medios, "fuente"), "/cntaippdpe/2023/datosabiertos/m2/medio_impugna_cntaippdpe2023_csv[.]zip$")
  recibidos <- medios$m2s3p1
  expect_named(recibidos, c("ENTIDAD_A", "ENTICVE1", "MATERIAS_V", "TINGRETT", "TINGRE1"))
  # Las dos claves de la entidad quedan iguales, en 2 digitos
  expect_identical(recibidos$ENTIDAD_A, rep(c("01", "09", "14", "19"), each = 2))
  expect_identical(recibidos$ENTICVE1, recibidos$ENTIDAD_A)
  expect_identical(sum(recibidos$TINGRETT), 6670L)
  # "NSS" se conserva y su columna queda como texto; "NA" pasa a ser NA
  expect_identical(medios$m2s3p3$TOTALCA1, c("12", NA, "30", "16", "25", "40", "NSS", "9"))
  expect_identical(medios$m2s3p3$NOAPLICA, c(NA, 1L, rep(NA, 6)))

  expect_identical(medios_2023(tabla = "M2S3P1_cntaippdpe2023"), recibidos)
  indice <- medios_2023(tabla = "indice")
  expect_identical(indice$TABLA, c("m2s3p1", "m2s3p3"))
  expect_match(indice$CONTENIDO[1], "^Recursos de revisi\u00f3n recibidos por el organismo garante")
  expect_identical(attr(medios, "indice"), structure(indice, fuente = NULL))
  catalogos <- medios_2023(tabla = "catalogos")
  expect_named(catalogos, c("entidad_a", "materias_v", "sujobli_a"))
  expect_identical(catalogos$entidad_a$ENTIDAD_A, c("01", "09", "14", "19", "99"))
  expect_identical(catalogos$materias_v$DESCRIP[1], "No aplica")
  diccionario <- medios_2023(tabla = "diccionario")
  expect_identical(diccionario$COLUMNA[diccionario$TABLA == "m2s3p1"], names(recibidos))
  expect_error(medios_2023(tabla = "m2s3p9"), "`tabla = \"m2s3p9\"` no es una tabla del tema \"Medios de impugnaci\u00f3n\" \\(2023\\)")
})

test_that("`estado` conserva las filas de los organismos de esas entidades", {
  censo_local()
  dos <- medios_2023(estado = c("Jalisco", "Nuevo Le\u00f3n"))
  expect_identical(dos$m2s3p1$ENTIDAD_A, rep(c("14", "19"), each = 2))
  expect_identical(rownames(dos$m2s3p1), as.character(1:4))
  # El tipo de las columnas se decide con todo el pais: no depende de `estado`
  expect_identical(medios_2023(estado = 1, tabla = "m2s3p3")$TOTALCA1, c("12", NA))
  expect_identical(medios_2023(estado = "nacional"), medios_2023())
  expect_match(
    avisos(cntaippdpe(2023, "garantia", "medios", estado = "cdmx", tabla = "m2s3p1")),
    "El INEGI publica este tema en un solo archivo nacional: .* se conservan las filas de Ciudad de M\u00e9xico"
  )
})

test_that("en 2023, la ubicacion trae la clave del municipio y las coordenadas como texto", {
  censo_local()
  recursos <- suppressMessages(cntaippdpe(2023, "estructura", "estructura organizacional"))
  expect_named(recursos, c("m1s3p1cp1", "m1s3p3", "m1s3p16"))
  ubicacion <- recursos$m1s3p1cp1
  expect_identical(ubicacion$MUNICVE1, c("001", "015", "039", "039"))
  expect_identical(ubicacion$LATITUD1, c("21.88", "19.43", "20.67", NA))
  expect_identical(ubicacion$LONGITU1, c("-102.29", "-099.15", "-103.35", NA))
  expect_identical(recursos$m1s3p16$PRESUP3, c(890L, 8700L, 6800L, 4900L))
  expect_type(recursos$m1s3p16$PRESUP1, "character")
  # Los nombres de las entidades se agregan con su catalogo
  catalogos <- suppressMessages(cntaippdpe(2023, "estructura", "estructura organizacional", tabla = "catalogos"))
  con_nombre <- merge(recursos$m1s3p16, catalogos$entidad_a, by = "ENTIDAD_A")
  expect_identical(con_nombre$DESCRIP, c("Aguascalientes", "Ciudad de M\u00e9xico", "Jalisco", "Nuevo Le\u00f3n"))
})

test_that("en 2023, las listas de sujetos obligados se unen por la entidad y su clave", {
  censo_local()
  sujetos <- suppressMessages(cntaippdpe(2023, "sujetos", "sujetos obligados", tabla = "m3s1p1a"))
  unidades <- suppressMessages(cntaippdpe(2023, "sujetos", "unidad de transparencia", tabla = "m3s4p1cp"))
  # La clave que da cada organismo se repite entre entidades y conserva sus ceros
  expect_identical(sujetos$INTEGRA1, c("001", "002", "001", "002", "003"))
  unidas <- merge(sujetos, unidades, by = c("ENTIDAD_A", "INTEGRA1"))
  expect_identical(nrow(unidas), 5L)
  expect_identical(unidas$NOMBRE1.x, unidas$NOMBRE1.y)
  # El consecutivo de cada lista no es el mismo
  por_numero <- merge(sujetos, unidades, by.x = c("ENTIDAD_A", "NUMERAL"), by.y = c("ENTIDAD_A", "IDENTIFI"))
  expect_false(all(por_numero$NOMBRE1.x == por_numero$NOMBRE1.y))
})

test_that("en 2020, las coordenadas quedan como las publica el INEGI", {
  censo_local()
  archivos <- suppressMessages(cntaippdpe(2020, "estructura", "administraci\u00f3n de archivos", tabla = "m1p107", estado = c("ags", "nl")))
  expect_identical(archivos$ENTIDAD_A, c("01", "01", "19", "19"))
  expect_identical(archivos$LATITUD1, c("21:880000", NA, "25:680000", NA))
  expect_identical(archivos$LONGITU1, c("-102:290000", NA, "-100:310000", NA))
})

test_that("en 2019 y 2017 el indice sale del diccionario, y las tablas tienen nombres cortos", {
  censo_local()
  recursos <- NULL
  # Una fila de total entre las categorias se explica en la ayuda: no hay aviso
  expect_length(avisos(recursos <- cntaippdpe(2019, "estructura", "recursos humanos")), 0)
  expect_named(recursos, c("percapte", "perso_og"))
  personal <- recursos$perso_og
  expect_identical(personal$ENTIDAD, rep(c("01", "09", "14", "19"), each = 4))
  expect_identical(sum(personal$TOTALCA1[personal$SEXO == 3]), 315L)
  expect_identical(sum(personal$TOTALCA1[personal$SEXO != 3], na.rm = TRUE), 315L)
  expect_identical(attr(recursos, "indice")$CONTENIDO, c("Contiene el personal capacitado.",
                                                         "Contiene el personal, seg\u00fan sexo, al cierre del a\u00f1o 2018."))
  expect_error(
    suppressMessages(cntaippdpe(2019, "estructura", "recursos humanos", tabla = "diccionario")),
    "no es una tabla: el INEGI lo publica como tabla desde la edici\u00f3n 2020"
  )

  sujetos <- suppressMessages(cntaippdpe(2017, "sujetos", "sujetos obligados"))
  expect_match(attr(sujetos, "fuente"), "/cntaippdpe/2017/datosabiertos/m3/Sujetos_obligado_cntaippdpe2017_csv[.]zip$")
  expect_named(sujetos, c("ressujob", "suje_obl"))
  expect_identical(sujetos$suje_obl$ENTIDAD, c("01", "01", "14"))
  expect_type(sujetos$ressujob$TOTALCA1, "character")
  indice <- suppressMessages(cntaippdpe(2017, "sujetos", "sujetos obligados", tabla = "indice"))
  expect_identical(indice$CONTENIDO, c("Contiene los sujetos obligados, seg\u00fan tipo.", "Contiene la lista de los sujetos obligados."))
})

test_that("en 2016 se avisa que una tabla reune varias preguntas y repite sus totales", {
  censo_local()
  recursos <- NULL
  mensajes <- avisos(recursos <- cntaippdpe(2016, "estructura", "recursos humanos"))
  expect_length(mensajes, 1)
  expect_match(mensajes, "^En la edici\u00f3n 2016, .* Es el caso de \"rec_hum\"[.] .* el cat\u00e1logo \"estructu\" la describe")
  personal <- recursos$rec_hum
  expect_identical(nrow(personal), 28L)
  # Las mismas personas estan en dos preguntas: hay que elegir una
  expect_identical(sum(personal$TT_PERSO, na.rm = TRUE), 160L)
  por_sexo <- personal[personal$ESTRUCTU == 10200800, ]
  expect_identical(sum(por_sexo$TT_PERSO), 80L)
  # Las cantidades que faltan vienen vacias, y otra columna dice por que
  expect_identical(recursos$cap_prda$TT_PERCA, c(4L, 9L, NA, NA))
  expect_identical(recursos$cap_prda$EST_PERC, c(NA, NA, 0L, 2L))
  # Con `estado` se avisa igual
  mensajes <- avisos(jalisco <- cntaippdpe(2016, "estructura", "recursos humanos", tabla = "rec_hum", estado = "Jalisco"))
  expect_length(mensajes, 2)
  expect_identical(unique(jalisco$ENTIDAD), "14")
  expect_length(avisos(cntaippdpe(2016, "estructura", "recursos humanos", tabla = "cap_prda")), 0)
  # El catalogo de 2016 llama a la entidad 09 por su nombre de entonces
  catalogos <- suppressMessages(cntaippdpe(2016, "estructura", "recursos humanos", tabla = "catalogos"))
  expect_identical(catalogos$entidad$DESCRIP[catalogos$entidad$ENTIDAD == "09"], "Distrito Federal")
})

test_that("el indice de 2016 reconoce la tabla que el diccionario llama de otra forma", {
  expect_identical(gobierno_otro_nombre("cntaippdpe", 2016), c(medaprem = "med_apre"))
  expect_length(gobierno_otro_nombre("cntaippdpe", 2017), 0)
})

# Consulta --------------------------------------------------------------------------

test_that("bases_importinegi() lista los temas del censo antes que los del federal", {
  sin_conexion()
  temas <- bases_importinegi("cntaippdpe")
  expect_identical(nrow(temas), 186L)
  expect_identical(unique(temas$proyecto), "cntaippdpe")
  expect_identical(unique(temas$cobertura), "nacional")
  expect_identical(unique(temas$formato), "csv")
  expect_true(all(is.na(temas$tablas)))
  expect_true(all(temas$tamano_mb > 0 & temas$tamano_mb <= 15))
  y2023 <- bases_importinegi("cntaippdpe", 2023)
  expect_identical(y2023$modulo, rep(c("estructura", "garantia", "sujetos"), c(7L, 7L, 11L)))
  expect_identical(y2023$descripcion[y2023$base == "medio_impugna"], "Medios de impugnaci\u00f3n")
  expect_identical(unique(bases_importinegi(c("cntaippdpf", "cntaippdpe"))$proyecto), c("cntaippdpe", "cntaippdpf"))
  expect_error(bases_importinegi("cntaip"), "Proyectos disponibles: .*\"cngspspe\", \"cnije\", \"cntaippdpe\", \"cntaippdpf\"")
})
