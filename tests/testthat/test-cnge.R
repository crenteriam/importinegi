# Pruebas de cnge(). Usa el motor de los censos de gobierno (R/gobierno.R), que se
# prueba tambien en test-gobierno.R y en las pruebas de los otros censos. Los
# archivos de muestra (fixtures/cnge) son inventados y tienen la forma de los zip
# del INEGI; los genera data-raw/muestras_cnge.R. El servidor de pruebas los
# entrega en las rutas del registro del paquete (helper-muestras.R).

recursos_2025 <- function(...) {
  suppressMessages(cnge(2025, "administracion", "recursos humanos", ...))
}

predial_2025 <- function(...) {
  suppressMessages(cnge(2025, "catastro", "impuesto predial", ...))
}

sin_conexion <- function(entorno = parent.frame()) {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", .local_envir = entorno)
}

# Interfaz ------------------------------------------------------------------------

test_that("cnge() tiene los argumentos de cngmd(), con `estado` antes de `tabla`", {
  expect_true("cnge" %in% getNamespaceExports("importinegi"))
  expect_identical(names(formals(cnge)), c("year", "modulo", "tema", "estado", "tabla"))
  expect_identical(formals(cnge), formals(cngmd))
})

# Temas y modulos -----------------------------------------------------------------

test_that("el registro tiene los 408 temas del censo, en nueve modulos", {
  sin_conexion()
  temas <- gobierno_temas("cnge")
  expect_identical(nrow(temas), 408L)
  expect_false(anyNA(temas))
  por_modulo <- table(temas$year, temas$modulo)
  expect_identical(rownames(por_modulo), as.character(2021:2025))
  cuantos <- list(
    administracion = c(20L, 17L, 18L, 18L, 19L), proteccion_civil = c(0L, 9L, 9L, 10L, 13L), periciales = c(0L, 4L, 4L, 7L, 7L),
    defensoria = c(0L, 0L, 3L, 6L, 6L), justicia = c(5L, 0L, 9L, 0L, 6L), medio_ambiente = c(20L, 19L, 19L, 19L, 19L),
    catastro = c(6L, 10L, 10L, 10L, 10L), registro_publico = c(8L, 9L, 8L, 8L, 8L), territorio = rep(7L, 5)
  )
  expect_identical(gobierno_modulos("cnge")$modulo, names(cuantos))
  for (modulo in names(cuantos)) {
    expect_identical(as.integer(por_modulo[, modulo]), cuantos[[modulo]], info = modulo)
  }
  # Los modulos que tambien tiene cngmd() se llaman igual
  expect_setequal(
    intersect(names(cuantos), gobierno_modulos("cngmd")$modulo),
    c("administracion", "proteccion_civil", "justicia", "catastro", "territorio")
  )
  expect_identical(sub("^.*/programas/cnge/([0-9]{4})/datosabiertos/.*_csv[.]zip$", "\\1", temas$url), as.character(temas$year))
  # Ni el nombre del archivo ni el titulo se repiten dentro de un modulo
  expect_identical(anyDuplicated(temas[c("year", "modulo", "base")]), 0L)
  expect_identical(anyDuplicated(paste(temas$year, temas$modulo, normalizar_texto(temas$tema))), 0L)
  # Entre modulos de una edicion, si: en 2025, dos archivos distintos se llaman igual
  repetido <- temas[temas$year == 2025 & temas$base == "estruc_orga_infra", ]
  expect_setequal(repetido$modulo, c("administracion", "defensoria"))
  expect_identical(anyDuplicated(repetido$url), 0L)
})

test_that("cada tema se elige con su titulo y con el nombre de su archivo", {
  sin_conexion()
  temas <- gobierno_temas("cnge")
  for (i in seq_len(nrow(temas))) {
    fila <- temas[i, ]
    for (texto in c(fila$tema, fila$base, fila$archivo)) {
      expect_identical(gobierno_elegir_tema("cnge", fila$year, fila$modulo, texto)$url, fila$url, info = paste(fila$year, texto))
    }
  }
  # Los de los ejemplos de la ayuda y de la vineta
  elegir <- function(year, modulo, tema) gobierno_elegir_tema("cnge", year, modulo, tema)$base
  for (year in 2021:2025) {
    expect_identical(elegir(year, "administracion", "recursos humanos"), "rec_huma", info = year)
  }
  expect_identical(elegir(2025, "administracion", "estructura organizacional"), "estruc_orga_infra")
  expect_identical(elegir(2025, "catastro", "impuesto predial"), "impuesto_predial")
  # En 2025, algunos archivos empiezan con el nombre de la carpeta, que no es del tema
  archivos <- basename(gobierno_temas("cnge", 2025)$url)
  expect_true(any(grepl("^conjunto_de_datos_", archivos)))
  expect_false(any(grepl("conjunto_de_datos", gobierno_temas("cnge", 2025)$base)))
  # Los nombres de las tablas, sin las siglas del censo: una de 2023 lleva un guion de mas
  expect_identical(
    gobierno_nombre_tabla(c("m1s1p8_cnge2025.csv", "prospmai_cnge_2023.csv", "munclima_cnge2024.csv", "m1s1p3_cngmd2025.csv"), "cnge"),
    c("m1s1p8", "prospmai", "munclima", "m1s1p3_cngmd2025")
  )
})

test_that("los argumentos se validan antes de descargar", {
  sin_conexion()
  expect_error(cnge(), "Falta indicar el a\u00f1o en `year`.*cnge\\(\\): 2021, 2022, 2023, 2024, 2025[.]")
  expect_error(cnge(2025), "Falta indicar el m\u00f3dulo en `modulo`.*\"administracion\", \"proteccion_civil\", .*\"territorio\"[.]")
  expect_error(cnge(2025, "seguridad"), "`modulo = \"seguridad\"` no es una opci\u00f3n v\u00e1lida")
  # Un modulo que no esta en la edicion
  expect_error(cnge(2024, "justicia"), "El m\u00f3dulo \"justicia\" no existe en la edici\u00f3n 2024. M\u00f3dulos de cnge\\(2024\\): \"administracion\"")
  expect_error(cnge(2021, "proteccion_civil"), "no existe en la edici\u00f3n 2021")
  # Los modulos se aceptan con acentos, espacios y mayusculas
  expect_error(cnge(2025, "Protecci\u00f3n civil"), "Falta indicar el tema en `tema`.*atlas_riesgo: Atlas de riesgos")
  expect_error(cnge(2025, "administracion", "recursos"), "coincide con 2 temas del m\u00f3dulo \"administracion\" de 2025.*rec_huma.*rec_presu")
  expect_error(cnge(2025, "catastro", "biodiversidad"), "no coincide con ning\u00fan tema del m\u00f3dulo \"catastro\" de 2025")
  expect_error(cnge(2025, "catastro", "impuesto predial", estado = "Jalisko"), "Jalisko")
  expect_error(cnge(2025, "catastro", "impuesto predial", estado = c("nacional", "Jalisco")), "ya incluye a todas las entidades")
  expect_error(cnge(2025, "catastro", "impuesto predial", tabla = c("indice", "m7s1p89")), "se pide sola")
})

test_that("de 2011 a 2020, el error de a\u00f1o remite a cngspspe()", {
  sin_conexion()
  for (year in c(2011, 2019, 2020)) {
    expect_error(
      cnge(year, "administracion"),
      paste0("^`year = ", year, "` no est\u00e1 disponible[.] De 2011 a 2020, el INEGI levant\u00f3 en su lugar el Censo Nacional de ",
             "Gobierno, Seguridad P\u00fablica y Sistema Penitenciario Estatales \\(CNGSPSPE\\), que se descarga con ",
             "cngspspe\\(\\)[.] A\u00f1os disponibles en cnge\\(\\): 2021, ")
    )
  }
  for (year in c(2010, 2099)) {
    expect_error(cnge(year, "administracion"), paste0("^`year = ", year, "` no est\u00e1 disponible[.] A\u00f1os disponibles en cnge"))
  }
  # Los demas censos no llevan esa aclaracion
  expect_error(cndhe(2016, "estructura"), "^`year = 2016` no est\u00e1 disponible[.] A\u00f1os disponibles en cndhe")
  expect_identical(gobierno_nota_year("cngmd", 2020), "")
})

# Claves y marcas --------------------------------------------------------------------

test_that("las claves se reconocen con todos los nombres que usa el INEGI", {
  for (nombre in c("entidad_a", "entidad_b", "cvegeo", "CVEGEO")) {
    datos <- stats::setNames(data.frame(c("1", "14"), c("3", "NSS")), c(nombre, "total"))
    expect_identical(gobierno_preparar(datos, "cnge")[[1]], c("01", "14"), info = nombre)
    expect_identical(gobierno_columnas_clave(datos, "cnge")$informante, nombre)
  }
  for (nombre in c("enticve1", "cve_ent", "cve_entidad")) {
    datos <- stats::setNames(data.frame(c("1", "14")), nombre)
    expect_identical(gobierno_preparar(datos, "cnge")[[1]], c("01", "14"), info = nombre)
  }
  for (nombre in c("municve1", "idmunici", "cve_mun", "ag_cve_mpi", "re_cve_mpi")) {
    datos <- stats::setNames(data.frame(c("1", "039", "NO IDENTIFICADO", "997")), nombre)
    expect_identical(gobierno_preparar(datos, "cnge")[[1]], c("001", "039", "NO IDENTIFICADO", "997"), info = nombre)
  }
  for (nombre in c("ubicageo_c", "ubicageo_e")) {
    datos <- stats::setNames(data.frame(c("1001", "14039", "NSS")), nombre)
    expect_identical(gobierno_preparar(datos, "cnge")[[1]], c("01001", "14039", "NSS"), info = nombre)
  }
  # El numero de la fila y el del programa no son claves
  numeros <- data.frame(id_mpio = c("1", "2"), id_prog = c("41", "42"), numeral = c("1", "2"))
  expect_true(all(vapply(gobierno_preparar(numeros, "cnge"), is.integer, logical(1))))
  # La clave de quien informa manda sobre la del lugar, aunque no sea la primera columna
  datos <- data.frame(id_mpio = 1L, cve_ent = "15", entidad_a = "09")
  expect_identical(gobierno_entidad_fila(datos, "cnge"), "09")
})

test_that("las coordenadas son texto y las marcas de no aplica pasan a ser NA", {
  datos <- gobierno_preparar(data.frame(
    latitud1 = c("21.001000", "19.43"), longitu1 = c("-102.180090", "-099.186492"), total = c("12", "No aplicable"),
    otro = c("NO APLICA", "NSS"), marca = c("NO SE SABE", "ND")
  ), "cnge")
  expect_identical(datos$latitud1, c("21.001000", "19.43"))
  expect_identical(datos$longitu1, c("-102.180090", "-099.186492"))
  expect_identical(datos$total, c(12L, NA))
  expect_identical(datos$otro, c(NA, "NSS"))
  expect_identical(datos$marca, c("NO SE SABE", "ND"))
})

# Lectura de cada edicion --------------------------------------------------------------

test_that("se lee la edicion 2025, con su indice, sus catalogos y su diccionario", {
  censo_local()
  recursos <- recursos_2025()
  # El orden es el de la pregunta, no el del alfabeto
  expect_named(recursos, c("m1s1p7", "m1s1p8", "m1s1p19"))
  expect_match(attr(recursos, "fuente"), "/cnge/2025/datosabiertos/m1/conjunto_de_datos_rec_huma_cnge2025_csv[.]zip$")
  personal <- recursos$m1s1p8
  expect_named(personal, c("CVEGEO", "CVE_ENT", "NUMERAL", "NOMBRE1", "SEXOSTT", "SEXOS1", "SEXOS2"))
  expect_identical(personal$CVEGEO, rep(c("01", "09", "14", "31"), each = 2))
  expect_identical(personal$CVE_ENT, personal$CVEGEO)
  expect_identical(personal$NUMERAL, rep(1:2, 4))
  # "NSS" se conserva y su columna queda como texto; "NO APLICA" pasa a ser NA
  expect_identical(personal$SEXOSTT, c("120", "300", "NSS", "450", "510", "80", "60", "200"))
  expect_identical(recursos$m1s1p7$SEXOSTT, c(12L, 30L, 38L, 45L, 51L, 8L, 6L, 20L))
  expect_identical(recursos$m1s1p19$NOMBRE1, c("DIRECCI\u00d3N INVENTADA", NA, NA, NA))

  expect_identical(recursos_2025(tabla = "M1S1P8_cnge2025"), personal)
  expect_named(recursos_2025(tabla = c("m1s1p8", "m1s1p7")), c("m1s1p8", "m1s1p7"))
  indice <- recursos_2025(tabla = "indice")
  expect_identical(indice$TABLA, c("m1s1p7", "m1s1p8", "m1s1p19"))
  expect_match(indice$CONTENIDO[2], "^Personal adscrito a las instituciones de la Administraci\u00f3n P\u00fablica, seg\u00fan sexo")
  expect_identical(attr(recursos, "indice"), structure(indice, fuente = NULL))
  catalogos <- recursos_2025(tabla = "catalogos")
  expect_named(catalogos, c("cve_ent", "rnspni1"))
  expect_identical(catalogos$cve_ent$CVEGEO, c("01", "09", "14", "31", "99"))
  expect_identical(catalogos$rnspni1$DESCRIP[1], "No aplica")
  diccionario <- recursos_2025(tabla = "diccionario")
  expect_identical(diccionario$COLUMNA[diccionario$TABLA == "m1s1p7"], c("CVEGEO", "SEXOSTT"))
  expect_error(recursos_2025(tabla = "m1s1p9"), "`tabla = \"m1s1p9\"` no es una tabla del tema \"Recursos humanos\" \\(2025\\)")
})

test_that("`estado` conserva las filas de las instituciones de esas entidades", {
  censo_local()
  dos <- recursos_2025(estado = c("Jalisco", "Yucat\u00e1n"))
  expect_identical(dos$m1s1p8$CVEGEO, rep(c("14", "31"), each = 2))
  expect_identical(rownames(dos$m1s1p8), as.character(1:4))
  # El tipo de las columnas se decide con todo el pais: no depende de `estado`
  expect_type(dos$m1s1p8$SEXOSTT, "character")
  expect_type(dos$m1s1p7$SEXOSTT, "integer")
  expect_identical(recursos_2025(estado = "nacional"), recursos_2025())
  expect_match(
    avisos(cnge(2025, "administracion", "recursos humanos", estado = "cdmx", tabla = "m1s1p8")),
    "El INEGI publica este tema en un solo archivo nacional: .* se conservan las filas de Ciudad de M\u00e9xico"
  )
})

test_that("las tablas de las instituciones se unen por la entidad y NUMERAL", {
  censo_local()
  estructura <- suppressMessages(cnge(2025, "administracion", "estructura organizacional"))
  # El otro archivo con el mismo nombre es de la defensoria
  expect_match(attr(estructura, "fuente"), "/m1/conjunto_de_datos_estruc_orga_infra_cnge2025_csv[.]zip$")
  instituciones <- estructura$m1s1p1a
  personal <- recursos_2025(tabla = "m1s1p7")
  unidas <- merge(personal, instituciones[, c("CVEGEO", "NUMERAL", "CLASADMI_A")], by = c("CVEGEO", "NUMERAL"))
  expect_identical(nrow(unidas), 8L)
  expect_identical(aggregate(SEXOSTT ~ CLASADMI_A, unidas, sum)$SEXOSTT, c(107L, 103L))
  # El numero no basta: se repite en cada entidad
  expect_identical(nrow(merge(personal, instituciones, by = "NUMERAL")), 32L)
})

test_that("la lista de inmuebles repite cada uno por cada institucion de su entidad", {
  censo_local()
  inmuebles <- suppressMessages(cnge(2025, "administracion", "estructura organizacional", tabla = "m1s1p2cp1"))
  expect_identical(nrow(inmuebles), 10L)
  expect_identical(sum(!duplicated(inmuebles[, c("CVEGEO", "REFERE_A")])), 4L)
  # Una entidad que no sabe quien ocupa el inmueble trae NSS: la columna es texto
  expect_identical(sort(unique(inmuebles$SIAPLICA)), c("1", "NSS"))
  expect_identical(sum(inmuebles$SIAPLICA %in% 1), 4L)
  expect_identical(unique(inmuebles$MUNICVE1), c("001", "005", "039", "050"))
  expect_type(inmuebles$LATITUD1, "character")
})

test_that("en las preguntas de opcion multiple, SIAPLICA dice que opciones aplican", {
  censo_local()
  aplica <- function(tabla) {
    valor <- suppressWarnings(as.numeric(tabla$SIAPLICA))
    tabla[!is.na(valor) & valor != 0, ]
  }
  # Casi siempre vale 1, y NA si la opcion no aplica
  cobro <- predial_2025(tabla = "m7s1p89")
  expect_identical(nrow(cobro), 12L)
  expect_identical(sort(unique(cobro$SIAPLICA)), 1L)
  expect_identical(nrow(aplica(cobro)), 5L)
  expect_identical(aplica(cobro), cobro[cobro$SIAPLICA %in% 1, ])
  # En algunas tablas de catastro lleva el codigo de la opcion y 0 si no aplica; con
  # NSS, la columna es texto
  sistema <- suppressMessages(cnge(2022, "catastro", "resguardo", tabla = "m1s5p31"))
  expect_type(sistema$SIAPLICA, "character")
  expect_identical(aplica(sistema)$CARACSGC_A, c(1L, 2L, 3L, 1L, 3L))
  expect_identical(unique(aplica(sistema)$ENTIDAD_A), c("01", "14"))
})

test_that("las listas de municipios traen su clave en 3 digitos", {
  censo_local()
  predial <- predial_2025()
  expect_named(predial, c("m7s1p89", "m7s1p91cp10"))
  municipios <- predial$m7s1p91cp10
  # Donde la entidad no cobra el impuesto, no hay municipio
  expect_identical(municipios$MUNICVE1, c(NA, "015", "001", "039", NA))
  expect_identical(predial_2025(tabla = "m7s1p91cp10", estado = 14)$MUNICIP1, c("ACATIC", "GUADALAJARA"))
})

test_that("en 2024, la entidad viene en ENTIDAD_A y las coordenadas quedan como texto", {
  censo_local()
  alojamientos <- suppressMessages(cnge(2024, "administracion", "alojamientos", tabla = "m1s11p3"))
  expect_identical(alojamientos$ENTIDAD_A, c("01", "09", "14", "31"))
  expect_identical(alojamientos$ENTICVE1, alojamientos$ENTIDAD_A)
  expect_identical(alojamientos$MUNICVE1, c("001", "015", "039", "050"))
  expect_identical(alojamientos$LATITUD1, c("21.880000", "19.430000", "20.670000", NA))
  expect_identical(alojamientos$LONGITU1[2], "-099.150000")
})

test_that("las tablas de medio ambiente tienen nombres cortos, y la entidad no es su primera columna", {
  censo_local()
  clima <- suppressMessages(cnge(2024, "medio ambiente", "cambio clim\u00e1tico"))
  expect_named(clima, c("climatic", "munclima"))
  municipios <- clima$munclima
  expect_named(municipios, c("ID_MPIO", "ID_PROG", "ENTIDAD_A", "AG_CVE_MPI", "AG_NOM_MPI"))
  expect_identical(municipios$AG_CVE_MPI, c("001", "011", "050"))
  expect_type(municipios$ID_MPIO, "integer")
  yucatan <- suppressMessages(cnge(2024, "medio_ambiente", "cambio climatico", estado = "yuc"))
  expect_identical(yucatan$munclima$AG_NOM_MPI, "M\u00c9RIDA")
  # El diccionario llama muclima a esa tabla: se devuelve con el nombre de la tabla
  diccionario <- suppressMessages(cnge(2024, "medio_ambiente", "cambio climatico", tabla = "diccionario"))
  expect_identical(unique(diccionario$TABLA), c("climatic", "munclima"))
  expect_identical(diccionario$COLUMNA[diccionario$TABLA == "munclima"], names(municipios))
})

test_that("en 2023 se leen la tabla separada con tabuladores y la que lleva un guion de mas", {
  censo_local()
  otros <- NULL
  expect_length(avisos(otros <- cnge(2023, "medio_ambiente", "otros temas")), 0)
  expect_named(otros, c("munotros", "prootros"))
  programas <- otros$prootros
  expect_named(programas, c("ID_PROG", "ENTIDAD_A", "NOM_PRO", "RUBOTROS", "ESP_RUBRO", "MNTO_FTO", "MPIOS"))
  expect_identical(programas$ENTIDAD_A, c("01", "14", "31"))
  # La coma que va dentro de un texto no separa columnas
  expect_identical(programas$NOM_PRO[2], "PROGRAMA DE PREVENCI\u00d3N, CONTROL Y COMBATE")
  expect_identical(programas$MNTO_FTO, c(350000L, 2647000L, NA))
  # Los textos se devuelven sin los tabuladores ni los saltos de linea del final
  expect_identical(otros$munotros$AG_NOM_MPI, c("AGUASCALIENTES", "GUADALAJARA"))
  jalisco <- suppressMessages(cnge(2023, "medio_ambiente", "otros temas", estado = "Jalisco"))
  expect_identical(jalisco$prootros$ID_PROG, 12609L)

  productivo <- suppressMessages(cnge(2023, "medio_ambiente", "sector productivo"))
  expect_named(productivo, c("gobmasep", "prospmai"))
  expect_match(attr(productivo, "indice")$CONTENIDO[2], "^Informaci\u00f3n de los programas")
  expect_identical(productivo$prospmai$ENTIDAD_A, c("01", "14"))
})

test_that("en 2022 se leen los zip con \"\\\\\" y el catalogo de municipios", {
  censo_local()
  resguardo <- suppressMessages(cnge(2022, "catastro", "resguardo"))
  expect_named(resguardo, c("m1s5p31", "m1s5p32"))
  expect_identical(resguardo$m1s5p32$RENSNN1, c("1", "0", "2", "NSS"))
  catalogos <- suppressMessages(cnge(2022, "catastro", "resguardo", tabla = "catalogos"))
  expect_identical(catalogos$ubicageo_e$UBICAGEO_E, c("00000", "01001", "31050"))
  expect_identical(catalogos$ubicageo_e$MUNICIPI, catalogos$ubicageo_e$UBICAGEO_E)
})

test_that("en 2022, un tema trae un catalogo en el lugar de una tabla", {
  censo_local()
  mensajes <- avisos(certificacion <- cnge(2022, "medio_ambiente", "certificaci\u00f3n ambiental", estado = "Jalisco"))
  expect_named(certificacion, c("certi_ambi", "insceamb"))
  # El catalogo no tiene clave de la entidad: se devuelve completo, y se avisa
  expect_identical(nrow(certificacion$certi_ambi), 4L)
  expect_identical(certificacion$insceamb$ENTIDAD_A, "14")
  expect_match(mensajes[2], "Sin clave geogr\u00e1fica, se devuelve completa: \"certi_ambi\"")
  # El indice describe la tabla que falta, y no se le atribuye al catalogo
  indice <- suppressMessages(cnge(2022, "medio_ambiente", "certificaci\u00f3n ambiental", tabla = "indice"))
  expect_identical(indice$TABLA, c("certi_ambi", "insceamb"))
  expect_identical(is.na(indice$CONTENIDO), c(TRUE, FALSE))
  expect_error(
    suppressMessages(cnge(2022, "medio_ambiente", "certificaci\u00f3n ambiental", tabla = "certambi")),
    "`tabla = \"certambi\"` no es una tabla del tema"
  )
})

test_that("en 2021 se leen la justicia civica y las filas sin entidad", {
  censo_local()
  juzgados <- suppressMessages(cnge(2021, "justicia", "recursos humanos", tabla = "m3s2p1"))
  expect_identical(juzgados$ENTIDAD_B, c("09", "09"))
  expect_identical(nrow(suppressMessages(cnge(2021, "justicia", "recursos humanos", tabla = "m3s2p1", estado = "Jalisco"))), 0L)
  atmosfera <- suppressMessages(cnge(2021, "medio_ambiente", "atm\u00f3sfera"))
  expect_named(atmosfera, c("atmosfer", "munatmos", "proatmos"))
  # Un municipio viene sin su entidad: no se completa, y `estado` no lo devuelve
  expect_identical(atmosfera$munatmos$ENTIDAD_A, c("31", NA))
  yucatan <- suppressMessages(cnge(2021, "medio_ambiente", "atm\u00f3sfera", tabla = "munatmos", estado = "Yucat\u00e1n"))
  expect_identical(yucatan$AG_CVE_MPI, "050")
})

test_that("se avisa que las faltas civicas vienen con su total y con su desglose", {
  censo_local()
  mensajes <- avisos(faltas <- cnge(2021, "justicia", "procedimientos administrativos iniciados"))
  # La otra tabla trae las mismas claves con respuestas de si o no: no hay nada que sumar
  expect_identical(mensajes, paste0(
    "En \"m3s3p8\", algunas claves de FALTCIVI_C vienen con su total y con su desglose: 10300 es la suma de 10301 y 10302. ",
    "Para sumar, usa solo las que terminan en 00 o en 999.\n"
  ))
  expect_named(faltas, c("m1s14p30", "m3s3p8"))
  tabla <- faltas$m3s3p8
  expect_identical(sum(tabla$TOTALCA1[grepl("(00|999)$", tabla$FALTCIVI_C)]), 2943L)
  expect_length(avisos(cnge(2021, "justicia", "procedimientos administrativos iniciados", tabla = "m1s14p30")), 0)
})

test_that("en los tramites del registro publico, las claves tienen un nivel mas y se suman con otra regla", {
  censo_local()
  mensajes <- avisos(tramites <- cnge(2021, "registro_publico", "tram_serv_inscri", tabla = "m1s14p32"))
  expect_identical(mensajes, paste0(
    "En \"m1s14p32\", algunas claves de SERVTRAM_A vienen con su total y con su desglose: 10000 es la suma de 10100 a 19900. ",
    "Para sumar, usa solo las que terminan en 0000.\n"
  ))
  expect_identical(nrow(tramites), 28L)
  cantidades <- suppressWarnings(as.numeric(tramites$TOTALCA1))
  sumar <- function(terminan) sum(cantidades[grepl(terminan, tramites$SERVTRAM_A)], na.rm = TRUE)
  # Aguascalientes, 37, y Yucatan, 21. Con las que terminan en 00 se contarian dos veces
  expect_identical(c(sumar("0000$"), sumar("00$"), sumar("$")), c(58, 109, 124))
  # Con el filtro de una entidad, el aviso es el mismo
  filtrados <- avisos(yucatan <- cnge(2021, "registro_publico", "tram_serv_inscri", tabla = "m1s14p32", estado = "Yucat\u00e1n"))
  expect_identical(utils::tail(filtrados, 1), mensajes)
  expect_identical(nrow(yucatan), 14L)
})

# Ejemplos ----------------------------------------------------------------------------

test_that("los ejemplos de la ayuda funcionan con la forma de los archivos", {
  censo_local()
  recursos <- recursos_2025()
  personal <- recursos$m1s1p8
  predial <- predial_2025(tabla = "m7s1p89")
  predial <- predial[predial$SIAPLICA %in% 1, ]
  expect_identical(predial$COBROIMP_B, c(2L, 1L, 1L, 2L, 2L))
  catalogos <- recursos_2025(tabla = "catalogos")
  personal <- merge(personal, catalogos$cve_ent, by = c("CVEGEO", "CVE_ENT"))
  expect_identical(personal$NOM_ENT, rep(c("Aguascalientes", "Ciudad de M\u00e9xico", "Jalisco", "Yucat\u00e1n"), each = 2))
  mujeres <- suppressWarnings(as.numeric(personal$SEXOS2))
  expect_identical(sum(is.na(mujeres)), 1L)
  expect_identical(attr(recursos, "fuente"), attr(recursos$m1s1p8, "fuente"))
})

# Consulta --------------------------------------------------------------------------

test_that("bases_importinegi() lista los temas del censo antes que los del municipal", {
  sin_conexion()
  temas <- bases_importinegi("cnge")
  expect_identical(nrow(temas), 408L)
  expect_identical(unique(temas$proyecto), "cnge")
  expect_identical(unique(temas$cobertura), "nacional")
  expect_identical(unique(temas$formato), "csv")
  expect_true(all(is.na(temas$tablas)))
  expect_true(all(temas$tamano_mb > 0 & temas$tamano_mb <= 7))
  y2025 <- bases_importinegi("cnge", 2025)
  expect_identical(unique(y2025$modulo), gobierno_modulos("cnge")$modulo)
  expect_identical(y2025$descripcion[y2025$base == "impuesto_predial"], "Impuesto predial")
  expect_identical(unique(bases_importinegi(c("cngmd", "cnge", "cndhf"))$proyecto), c("cndhf", "cnge", "cngmd"))
  expect_error(bases_importinegi("cng"), "Proyectos disponibles: .*\"cndhf\", \"cnge\", \"cngf\", \"cngmd\"")
})
