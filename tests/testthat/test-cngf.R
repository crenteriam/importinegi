# Pruebas de cngf(). Usa el motor de los censos de gobierno (R/gobierno.R), que se prueba
# tambien en test-gobierno.R y en las pruebas de los otros censos. Los archivos de muestra
# (fixtures/cngf) son inventados y tienen la forma de los zip del INEGI; los genera
# data-raw/muestras_cngf.R. El servidor de pruebas los entrega en las rutas del registro del
# paquete (helper-muestras.R).

personal_2025 <- function(...) {
  suppressMessages(cngf(2025, "administracion", "recursos humanos", ...))
}

pemex_2025 <- function(...) {
  suppressMessages(cngf(2025, "empresas", "recursos humanos de petr\u00f3leos", ...))
}

sin_conexion <- function(entorno = parent.frame()) {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", .local_envir = entorno)
}

# Interfaz ------------------------------------------------------------------------

test_that("cngf() tiene los argumentos de los otros censos federales, sin `estado`", {
  expect_true("cngf" %in% getNamespaceExports("importinegi"))
  expect_identical(names(formals(cngf)), c("year", "modulo", "tema", "tabla"))
  expect_identical(formals(cngf), formals(cndhf))
  expect_identical(formals(cngf), formals(cntaippdpf))
})

# Temas y modulos -----------------------------------------------------------------

test_that("el registro tiene los 148 temas del censo, en cuatro modulos", {
  sin_conexion()
  temas <- gobierno_temas("cngf")
  expect_identical(nrow(temas), 148L)
  expect_false(anyNA(temas))
  por_modulo <- table(temas$year, temas$modulo)
  expect_identical(rownames(por_modulo), as.character(2017:2025))
  cuantos <- list(
    administracion = c(10L, 10L, 8L, 8L, 9L, 7L, 8L, 8L, 11L), empresas = c(0L, 0L, 0L, 6L, 6L, 10L, 12L, 14L, 16L),
    programas_sociales = c(0L, 0L, 0L, 0L, 0L, 0L, 1L, 1L, 0L), contrataciones = c(0L, 0L, 0L, 0L, 0L, 0L, 1L, 1L, 1L)
  )
  expect_identical(gobierno_modulos("cngf")$modulo, names(cuantos))
  for (modulo in names(cuantos)) {
    expect_identical(as.integer(por_modulo[, modulo]), cuantos[[modulo]], info = modulo)
  }
  expect_identical(sub("^.*/programas/cngf/([0-9]{4})/datosabiertos/.*_csv[.]zip$", "\\1", temas$url), as.character(temas$year))
  # Ni el nombre del archivo ni el titulo se repiten dentro de un modulo, tambien donde
  # "administracion" reune tres o cuatro modulos del INEGI
  expect_identical(anyDuplicated(temas[c("year", "modulo", "base")]), 0L)
  expect_identical(anyDuplicated(paste(temas$year, temas$modulo, normalizar_texto(temas$tema))), 0L)
  propios <- registro_inegi()[registro_inegi()$proyecto == "cngf", ]
  de_la_apf <- propios$edicion == 2021 & !grepl("^Empresas", propios$titulo)
  expect_length(unique(sub("[|].*$", "", propios$titulo[de_la_apf])), 4)
  # Los cinco temas que estan en todas las ediciones se piden igual
  for (tema in c("estructura organizacional", "recursos humanos", "control interno y anticorrupci\u00f3n", "recursos presupuestales",
                 "tr\u00e1mites y servicios")) {
    for (year in 2017:2025) {
      elegido <- gobierno_elegir_tema("cngf", year, "administracion", tema)
      expect_identical(normalizar_texto(elegido$tema), normalizar_texto(tema), info = paste(year, tema))
    }
  }
})

test_that("cada tema se elige con su titulo y con el nombre de su archivo", {
  sin_conexion()
  temas <- gobierno_temas("cngf")
  for (i in seq_len(nrow(temas))) {
    fila <- temas[i, ]
    for (texto in c(fila$tema, fila$base, fila$archivo)) {
      expect_identical(gobierno_elegir_tema("cngf", fila$year, fila$modulo, texto)$url, fila$url, info = paste(fila$year, texto))
    }
  }
  # Los de los ejemplos de la ayuda y de la vineta
  elegir <- function(year, modulo, tema) gobierno_elegir_tema("cngf", year, modulo, tema)$base
  expect_identical(elegir(2025, "empresas", "recursos humanos de petr\u00f3leos"), "rec_huma_petromex")
  expect_identical(elegir(2025, "empresas", "incidentes en petr\u00f3leos"), "incidentes_petromex")
  expect_identical(elegir(2025, "administracion", "bienes inmuebles"), "bien_inmueble")
  # Los registros tienen un solo tema: no hace falta escribirlo
  expect_identical(elegir(2024, "programas_sociales", NULL), "reg_datos_est_prog_sociales")
  for (year in 2023:2025) {
    expect_match(elegir(year, "contrataciones", NULL), "contratacion_pub$", info = year)
  }
  # Los nombres de las tablas, sin las siglas del censo ni las de los registros. Los archivos
  # de 2017 no las llevan
  expect_identical(
    gobierno_nombre_tabla(
      c("persinst.csv", "m1s2p3_cngf2025.csv", "prog_sociales_rdeps_cngf2024.csv", "contrataciones_publicas_rdecp_cngf2025.csv",
        "m1s1p3_cngmd2025.csv"), "cngf"
    ),
    c("persinst", "m1s2p3", "prog_sociales", "contrataciones_publicas", "m1s1p3_cngmd2025")
  )
})

test_that("los argumentos se validan antes de descargar", {
  sin_conexion()
  expect_error(cngf(), "Falta indicar el a\u00f1o en `year`.*cngf\\(\\): 2017, 2018, .*, 2025[.]")
  expect_error(cngf(2016, "administracion"), "`year = 2016` no est\u00e1 disponible[.] A\u00f1os disponibles en cngf\\(\\): 2017")
  expect_error(cngf(2025), "Falta indicar el m\u00f3dulo en `modulo`.*\"administracion\", \"empresas\", \"contrataciones\"[.]")
  expect_error(cngf(2024, "estructura"), "`modulo = \"estructura\"` no es una opci\u00f3n v\u00e1lida.*\"programas_sociales\", \"contrataciones\"[.]")
  # Los modulos se aceptan con acentos, espacios y mayusculas
  expect_error(cngf(2025, "Administraci\u00f3n"), "Falta indicar el tema en `tema`.*bien_inmueble: Bienes inmuebles")
  expect_error(cngf(2025, "programas sociales"), "El m\u00f3dulo \"programas_sociales\" no existe en la edici\u00f3n 2025[.] M\u00f3dulos de cngf\\(2025\\): ")
  expect_error(
    cngf(2025, "empresas", "recursos humanos"),
    "coincide con 2 temas del m\u00f3dulo \"empresas\" de 2025.*rec_huma_cfe: .*rec_huma_petromex: "
  )
  expect_error(cngf(2025, "empresas", "tr\u00e1mites"), "no coincide con ning\u00fan tema del m\u00f3dulo \"empresas\" de 2025")
  expect_error(cngf(2025, "administracion", "recursos humanos", tabla = c("indice", "m1s2p3")), "se pide sola")
})

test_that("de 2017 a 2019, el error del modulo \"empresas\" dice donde estan Pemex y la CFE", {
  sin_conexion()
  for (year in 2017:2019) {
    expect_error(
      cngf(year, "empresas"),
      paste0(
        "^El m\u00f3dulo \"empresas\" no existe en la edici\u00f3n ", year, "[.] De 2017 a 2019, Petr\u00f3leos Mexicanos y la Comisi\u00f3n ",
        "Federal de Electricidad est\u00e1n en las mismas tablas que las dem\u00e1s instituciones, en el m\u00f3dulo \"administracion\"[.] ",
        "M\u00f3dulos de cngf\\(", year, "\\): \"administracion\"[.]"
      )
    )
  }
  expect_error(cngf(2019, "contrataciones"), "no existe en la edici\u00f3n 2019[.] M\u00f3dulos de cngf")
  expect_identical(gobierno_nota_modulo("cngf", 2020, "empresas"), "")
  expect_identical(gobierno_nota_modulo("cnge", 2019, "empresas"), "")
})

# Claves, marcas y cantidades ----------------------------------------------------------

test_that("las claves de un lugar son texto, en la tabla y en su catalogo", {
  datos <- gobierno_preparar(data.frame(enticve1 = c("9", "14", "NO APLICA"), municve1 = c("3", "039", "999")), "cngf", "empresas")
  expect_identical(datos, data.frame(enticve1 = c("09", "14", NA), municve1 = c("003", "039", "999")))
  datos <- gobierno_preparar(data.frame(id_municipio = c("1001", "14039", "99999")), "cngf", "programas_sociales")
  expect_identical(datos$id_municipio, c("01001", "14039", "99999"))
  for (catalogo in c(TRUE, FALSE)) {
    datos <- gobierno_preparar(data.frame(entidad_federativa = c("1", "31", "99")), "cngf", "contrataciones", catalogo = catalogo)
    expect_identical(datos$entidad_federativa, c("01", "31", "99"))
  }
  # Un inmueble en el extranjero trae el municipio junto con la entidad
  datos <- gobierno_preparar(data.frame(enticve1 = c("34", "9", "01"), municve1 = c("34999", "9003", "001")), "cngf", "administracion")
  expect_identical(datos$municve1, c("999", "003", "001"))
  # Donde la columna trae el nombre de la entidad, no cambia nada
  datos <- gobierno_preparar(data.frame(entifed1 = "9", enticve1 = "CIUDAD DE M\u00c9XICO", municve1 = "15"), "cngf", "empresas")
  expect_identical(datos, data.frame(entifed1 = 9L, enticve1 = "CIUDAD DE M\u00c9XICO", municve1 = "015"))
})

test_that("las cantidades con signo de pesos o con comas pasan a ser numeros, solo en los registros", {
  montos <- c("$36,570.00", "36570", "$1,234,567.80", "$980.00", "12.5", "$ 1,000", " 7 ")
  datos <- gobierno_preparar(data.frame(monto_contrato = montos, titulo_contrato = montos), "cngf", "contrataciones")
  expect_equal(datos$monto_contrato, c(36570, 36570, 1234567.8, 980, 12.5, 1000, 7))
  expect_identical(datos$titulo_contrato[1:3], montos[1:3])
  # Lo que no es una cantidad se queda, y la columna, como texto
  datos <- gobierno_preparar(data.frame(monto_contrato = c("$1,500.50", "No identificado", "12,34", "NA")), "cngf", "contrataciones")
  expect_identical(datos$monto_contrato, c("1500.50", "No identificado", "12,34", NA))
  columnas <- c(
    "presupuesto_ejercido", "total_poblacion", "poblacion_atendida_personas", "poblacion_atendida_institucion",
    "poblacion_atendida_pers_moral", "poblacion_atendida_territorial", "poblacion_atendida_otro_tipo", "poblacion_atendida_no_identifi"
  )
  for (columna in columnas) {
    datos <- stats::setNames(data.frame(c("1,765", "20", "NA")), columna)
    expect_identical(gobierno_preparar(datos, "cngf", "programas_sociales")[[1]], c(1765L, 20L, NA), info = columna)
  }
  # En los demas modulos y censos no se toca nada
  datos <- data.frame(monto_contrato = c("1,765", "20"), presupuesto_ejercido = c("1,765", "20"))
  expect_identical(gobierno_preparar(datos, "cngf", "administracion"), datos)
  expect_identical(gobierno_preparar(datos, "cnge", "administracion"), datos)
})

test_that("las colonias recuperan su letra en las tres ediciones que la perdieron", {
  colonias <- c("PE?ASCO", "LA MONTA?A", "HIST?RICO", "OBREG?N", "\u00bfCU\u00c1L?", NA)
  preparar <- function(year, columna = "colonia1") {
    gobierno_preparar(stats::setNames(data.frame(colonias), columna), "cngf", "administracion", year = year)[[1]]
  }
  for (year in c(2020, 2021, 2023)) {
    expect_identical(preparar(year), c("PE\u00d1ASCO", "LA MONTA\u00d1A", colonias[3:6]), info = year)
  }
  expect_identical(preparar(2025), colonias)
  expect_identical(preparar(NULL), colonias)
  # Solo en las colonias
  expect_identical(preparar(2023, "nombre1"), colonias)
})

# Lectura de cada edicion --------------------------------------------------------------

test_that("se lee la edicion 2025, con su indice, sus catalogos y su diccionario", {
  censo_local()
  mensajes <- avisos(personal <- cngf(2025, "administracion", "recursos humanos"))
  # Solo la descarga: la tabla no trae a Pemex ni a la CFE
  expect_false(any(grepl("consolidado", mensajes)))
  # El orden es el de la pregunta, no el del alfabeto
  expect_named(personal, c("m1s2p2", "m1s2p3", "m1s2p14"))
  expect_match(attr(personal, "fuente"), "/cngf/2025/datosabiertos/m1/conjunto_de_datos_rec_huma_cngf2025_csv[.]zip$")
  expect_named(personal$m1s2p3, c("INSTADMI_J", "SEXOSTT", "SEXOS1", "SEXOS2"))
  expect_identical(personal$m1s2p3$SEXOSTT, c(150L, 4200L, 830L))
  # "NSS" se conserva y su columna queda como texto; "NO APLICA" pasa a ser NA
  expect_identical(personal$m1s2p2$SEXOSTT, c("15", "NSS", "80"))
  expect_identical(personal$m1s2p14$NOMBRE1, c("UNIDAD A", NA, "UNIDAD C"))

  expect_identical(personal_2025(tabla = "M1S2P3_cngf2025"), personal$m1s2p3)
  expect_named(personal_2025(tabla = c("m1s2p3", "m1s2p2")), c("m1s2p3", "m1s2p2"))
  indice <- personal_2025(tabla = "indice")
  expect_identical(indice$TABLA, c("m1s2p2", "m1s2p3", "m1s2p14"))
  expect_match(indice$CONTENIDO[2], "^Personal adscrito a las instituciones, seg\u00fan sexo")
  expect_identical(attr(personal, "indice"), structure(indice, fuente = NULL))
  catalogos <- personal_2025(tabla = "catalogos")
  expect_named(catalogos, c("instadmi_j", "rnspni1"))
  expect_identical(catalogos$rnspni1$DESCRIP[1], "No aplica")
  diccionario <- personal_2025(tabla = "diccionario")
  expect_identical(diccionario$COLUMNA[diccionario$TABLA == "m1s2p3"], names(personal$m1s2p3))
  expect_error(personal_2025(tabla = "m1s2p9"), "`tabla = \"m1s2p9\"` no es una tabla del tema \"Recursos humanos\" \\(2025\\)")
})

test_that("la lista de inmuebles trae sus claves y sus coordenadas como texto", {
  censo_local()
  inmuebles <- suppressMessages(cngf(2025, "administracion", "bienes inmuebles", tabla = "m1s9p1cp"))
  expect_identical(inmuebles$ENTICVE1, c("09", "01", "34"))
  expect_identical(inmuebles$MUNICVE1, c("003", "001", "999"))
  expect_identical(inmuebles$LATITUD1, c("19.3500", "21.88", NA))
  expect_identical(inmuebles$LONGITU1[1], "-099.1600")
  antes <- suppressMessages(cngf(2023, "administracion", "recursos materiales", tabla = "m2bs2p4cp"))
  expect_identical(antes$COLONIA1, c("PUERTO PE\u00d1ASCO", "OBREG?N", "LA CA\u00d1ADA", NA))
  expect_identical(antes$INTEGRA1[4], "\u00bfINMUEBLE D?")
  expect_identical(antes$MUNICVE1, c("048", "010", "104", NA))
})

test_that("en 2019 no se devuelven la bitacora de cambios ni el diccionario de otro tema", {
  censo_local()
  personal <- suppressMessages(cngf(2019, "administracion", "recursos humanos"))
  expect_named(personal, c("dt_titul", "persinst"))
  # El indice sale del diccionario, que en estos a\u00f1os es un documento
  indice <- attr(personal, "indice")
  expect_match(indice$CONTENIDO[2], "^Contiene variables que caracterizan al personal de las instituciones")
  expect_false(anyNA(indice$CONTENIDO))
  expect_error(suppressMessages(cngf(2019, "administracion", "recursos humanos", tabla = "diccionario")), "desde la edici\u00f3n 2020")
  expect_error(
    suppressMessages(cngf(2019, "administracion", "recursos humanos", tabla = "dt_titul_bitcambios")), "no es una tabla del tema"
  )
  estructura <- suppressMessages(cngf(2019, "administracion", "estructura organizacional", tabla = "catalogos"))
  expect_named(estructura, "afp_inst")
})

test_that("en 2017 se leen los archivos sin las siglas del censo", {
  censo_local()
  personal <- suppressMessages(cngf(2017, "administracion", "recursos humanos"))
  expect_named(personal, "persinst")
  expect_identical(personal$persinst$INST_APF, c(100L, 23700L, 23701L, 23702L, 23799L, 30600L))
  expect_match(attr(personal, "indice")$CONTENIDO, "al cierre del a\u00f1o 2016")
  catalogos <- suppressMessages(cngf(2017, "administracion", "recursos humanos", tabla = "catalogos"))
  expect_named(catalogos, c("inst_apf", "per_cadm"))
})

# Claves consolidadas ------------------------------------------------------------------

test_that("se avisa donde el consolidado y sus empresas se cuentan dos veces", {
  censo_local()
  mensajes <- avisos(personal <- cngf(2025, "empresas", "recursos humanos de petr\u00f3leos"))
  # Ni las edades de las personas titulares ni las respuestas de si o no son cantidades
  expect_identical(utils::tail(mensajes, 1), paste0(
    "En \"m2s1p6\" y \"m2s1p7\", la clave 278 de INSPEMEX_D es el consolidado de Petr\u00f3leos Mexicanos: la suma de sus empresas, ",
    "que tambi\u00e9n est\u00e1n en esas tablas. Quita sus filas antes de sumar.\n"
  ))
  expect_identical(sum(grepl("consolidado", mensajes)), 1L)
  # La tabla se devuelve como la publica el INEGI
  tabla <- personal$m2s1p7
  expect_identical(tabla$INSPEMEX_D, c(278L, 279L, 280L, 281L, 282L, 2789L))
  expect_identical(sum(tabla$SEXOSTT), 2000L)
  expect_identical(sum(tabla$SEXOSTT[tabla$INSPEMEX_D != 278]), 1000L)

  una <- avisos(cngf(2025, "empresas", "recursos humanos de petr\u00f3leos", tabla = "m2s1p7"))
  expect_match(utils::tail(una, 1), "^En \"m2s1p7\", la clave 278 .* que tambi\u00e9n est\u00e1n en la tabla[.] Quita sus filas antes de sumar")
  for (tabla in c("m2s1p5", "m2s1p18", "m2s1p19")) {
    expect_false(any(grepl("consolidado", avisos(pemex_2025(tabla = tabla)))), info = tabla)
    expect_length(avisos(cngf(2025, "empresas", "recursos humanos de petr\u00f3leos", tabla = tabla)), length(una) - 1)
  }
  for (especial in c("indice", "catalogos", "diccionario")) {
    expect_false(any(grepl("consolidado", avisos(cngf(2025, "empresas", "rec_huma_petromex", tabla = especial)))), info = especial)
  }
})

test_that("el aviso nombra a las dos empresas cuando estan en la misma tabla", {
  censo_local()
  mensajes <- avisos(cngf(2025, "administracion", "bienes inmuebles"))
  expect_identical(utils::tail(mensajes, 1), paste0(
    "En \"m1s9p1\", las claves 278 y 283 de INSTADMI_L son los consolidados de Petr\u00f3leos Mexicanos y de la Comisi\u00f3n Federal de ",
    "Electricidad: la suma de sus empresas, que tambi\u00e9n est\u00e1n en la tabla. Quita sus filas antes de sumar.\n"
  ))
  mensajes <- avisos(cngf(2019, "administracion", "recursos humanos", tabla = "persinst"))
  expect_match(
    utils::tail(mensajes, 1),
    "^En \"persinst\", las claves 5700 y 17400 de AFP_INST son los consolidados de la Comisi\u00f3n Federal de Electricidad y de Petr\u00f3leos Mexicanos: "
  )
  # Hasta 2019, las empresas son las del mismo centenar: Pemex Refinaci\u00f3n (30600) no
  mensajes <- avisos(personal <- cngf(2017, "administracion", "recursos humanos", tabla = "persinst"))
  expect_match(utils::tail(mensajes, 1), "la clave 23700 de INST_APF es el consolidado de Petr\u00f3leos Mexicanos: ")
  expect_identical(sum(personal$SEXOSTT[personal$INST_APF != 23700]), 4970L)
})

test_that("los consolidados se reconocen por su catalogo, y no por el numero ni por el nombre de la columna", {
  catalogo <- data.frame(
    CLAVE = c(1, 50, 51, 52, 60, 61, 99),
    DESCRIP = c("SECRETARIA A", "PEMEX CONSOLIDADO", "PEMEX LOGISTICA", "Pemex No especificado", "Comisi\u00f3n Federal de Electricidad (CFE Consolidado)",
                "CFE TRANSMISION", "No especificado"),
    stringsAsFactors = FALSE
  )
  datos <- data.frame(INSTNUEVA = catalogo$CLAVE, TOTAL = c(7, 30, 20, 10, 12, 12, 5), TIPO = 1:7)
  buscar <- function(datos, catalogos = list(instnueva = catalogo)) gobierno_consolidados(datos, catalogos)
  expect_identical(buscar(datos)$clave, c(50, 60))
  expect_identical(buscar(datos)$empresa, c("pemex", "cfe"))
  expect_identical(unique(buscar(datos)$columna), "INSTNUEVA")
  # Sin el catalogo de la columna no hay como saberlo
  expect_identical(nrow(buscar(datos, list(otro = catalogo))), 0L)
  expect_identical(nrow(buscar(datos, list())), 0L)
  # Una columna con catalogo no es una cantidad, aunque sus codigos sumen lo mismo
  expect_identical(nrow(buscar(datos, list(instnueva = catalogo, total = data.frame(TOTAL = 1, DESCRIP = "a")))), 0L)
  # Solo el consolidado, o solo las empresas
  expect_identical(nrow(buscar(datos[c(1, 2, 7), ])), 0L)
  expect_identical(nrow(buscar(datos[c(1, 3, 4, 6), ])), 0L)
  # Si una empresa no dio el dato, el consolidado queda un poco arriba de la suma
  datos$TOTAL[2] <- 32
  expect_identical(buscar(datos)$clave, c(50, 60))
  datos$TOTAL[2] <- 60
  expect_identical(buscar(datos)$clave, 60)
  # Con siglas, la columna es texto
  datos$TOTAL <- c("7", "30", "20", "10", "12", "NSS", "5")
  expect_identical(buscar(datos)$clave, 50)
  # Lo que solo menciona a la empresa no es una institucion
  expect_identical(
    gobierno_empresa(c("Persona titular de Petr\u00f3leos Mexicanos Consolidado", "Petr\u00f3leos Mexicanos", "PETROLEOS MEXICANOS CONSOLIDADO",
                       "CFE Distribuci\u00f3n", "Comision Federal de Electricidad", "Comisi\u00f3n Federal de Mejora Regulatoria", "", NA)),
    c("", "pemex", "pemex", "cfe", "cfe", "", "", "")
  )
})

test_that("las cantidades se distinguen de las respuestas de si o no", {
  es <- function(total, partes, ...) {
    cantidades <- c(list(as.numeric(c(total, partes))), list(...))
    gobierno_es_consolidado(cantidades, 1L, 1L + seq_along(partes))
  }
  expect_true(es(100, c(60, 40)))
  expect_true(es(3, c(2, 1)))
  expect_false(es(1, c(1, 1, 1)))
  expect_false(es(60, c(55, 48, 61)))
  expect_false(es(500, c(NA, NA)))
  expect_false(es(NA, c(60, 40)))
  # Una columna de cantidades entre varias de si o no (los medios para recibir denuncias)
  expect_true(es(1, c(1, 1), c(45, 40, 5), c(1, 1, 1)))
  # Un 1 que coincide por casualidad no basta
  expect_false(es(1, c(1, 1), c(1, 1, NA), c(1, 1, 1)))
  expect_false(gobierno_es_consolidado(list(1:3), integer(), 1:3))
  expect_false(gobierno_es_consolidado(list(1:3), 1L, integer()))
})

# Registros ------------------------------------------------------------------------------

test_that("se lee el registro de programas sociales y se avisa del cero que no es una medicion", {
  censo_local()
  mensajes <- avisos(programas <- cngf(2024, "programas_sociales"))
  expect_named(programas, c("poblacion_atend_mpio", "prog_sociales"))
  expect_identical(utils::tail(mensajes, 1), paste0(
    "En \"poblacion_atend_mpio\", el 0 no siempre quiere decir que no se atendi\u00f3 a nadie: en 2 de los 3 programas, el INEGI no tiene ",
    "la poblaci\u00f3n por municipio. La que tiene est\u00e1 en las claves que terminan en 999 (no identificado).\n"
  ))
  poblacion <- programas$poblacion_atend_mpio
  expect_identical(poblacion$ID_MUNICIPIO[1:6], c("01001", "01002", "01999", "02001", "02999", "99999"))
  # El 0 se conserva
  expect_identical(poblacion$TOTAL_POBLACION[1:9], c(1500L, 200L, 0L, 0L, 65L, 0L, 0L, 0L, 120L))
  expect_identical(programas$prog_sociales$PRESUPUESTO_EJERCIDO, c(1250300, 985, 12000.5))
  expect_identical(programas$prog_sociales$POBLACION_ATENDIDA_PERSONAS, c(1765L, 320L, NA))
  # La otra tabla, sola, no lleva el aviso
  expect_false(any(grepl("el 0 no siempre", avisos(cngf(2024, "programas_sociales", tabla = "prog_sociales")))))
})

test_that("no se avisa del cero si los municipios vienen vacios o si todos los programas los tienen", {
  base <- data.frame(ID_PROGRAMA_SOCIAL = rep(1:2, each = 3), ID_MUNICIPIO = rep(c("01001", "01002", "01999"), 2))
  aviso <- function(poblacion) avisos(gobierno_avisar_ceros(list(poblacion_atend_mpio = cbind(base, TOTAL_POBLACION = poblacion))))
  expect_length(aviso(c(5, 0, 0, NA, NA, 80)), 0)
  expect_length(aviso(c(5, 0, 0, 0, 3, 80)), 0)
  expect_match(aviso(c(5, 0, 0, 0, 0, 80)), "en 1 de los 2 programas")
  expect_match(aviso(c("5", "0", "0", "0", "0", "NSS")), "en 1 de los 2 programas")
  expect_length(avisos(gobierno_avisar_ceros(list(otra = data.frame(A = 0)))), 0)
})

test_that("se leen los contratos: el monto es un numero y los identificadores, texto", {
  censo_local()
  contratos <- suppressMessages(cngf(2024, "contrataciones"))
  expect_named(contratos, "contrataciones_publicas")
  contratos <- contratos$contrataciones_publicas
  expect_equal(contratos$MONTO_CONTRATO, c(36570, 36570, 1250000.5, 980, 2000))
  for (columna in c("ID_CONTRATO", "CODIGO_EXPEDIENTE", "NUMERO_PROCEDIMIENTO")) {
    expect_type(contratos[[columna]], "character")
  }
  expect_identical(contratos$ENTIDAD_FEDERATIVA, c("09", "01", "31", "99", "14"))
  # El signo que es parte del nombre de un proveedor se queda, tambien donde sustituye a una letra
  expect_identical(contratos$RAZON_SOCIAL_PROVEDOR_CONTRATI[1:2], c("COMPA&IA UNO", "M&M"))
  expect_identical(contratos$FECHA_FALLO[2:4], c(NA, "10/01/2023", "NO IDENTIFICADA"))
  catalogos <- suppressMessages(cngf(2024, "contrataciones", tabla = "catalogos"))
  unidos <- merge(contratos, catalogos$entidad_federativa, by = "ENTIDAD_FEDERATIVA")
  expect_identical(nrow(unidos), 5L)

  antes <- suppressMessages(cngf(2023, "contrataciones", tabla = "contrataciones_publicas"))
  expect_identical(antes$MONTO_CONTRATO, c("1500.5", "No identificado", "820"))
  expect_identical(antes$RAMO, c("2", "6", "6"))
  expect_identical(antes$UNIDAD_RESPONSABLE, c("000", "100", "G1C"))
  catalogo <- suppressMessages(cngf(2023, "contrataciones", tabla = "catalogos"))$id_institucion
  expect_named(catalogo, c("ID_INSTITUCION", "ID", "RAMO", "UNIDAD_RESPONSABLE", "NOMBRE_INSTITUCION"))
  expect_identical(catalogo$UNIDAD_RESPONSABLE, c("000", "100"))
})

# Consulta --------------------------------------------------------------------------

test_that("bases_importinegi() lista los temas del censo entre los estatales y los municipales", {
  sin_conexion()
  temas <- bases_importinegi("cngf")
  expect_identical(nrow(temas), 148L)
  expect_identical(unique(temas$proyecto), "cngf")
  expect_identical(unique(temas$formato), "csv")
  expect_true(all(is.na(temas$tablas)))
  # Cinco temas de 2018 pesan menos de 50 KB, y no aparecen con cero
  expect_true(all(temas$tamano_mb > 0 & temas$tamano_mb < 12))
  expect_identical(sum(temas$tamano_mb < 0.1), 5L)
  expect_identical(unique(bases_importinegi("cngf", 2024)$modulo), gobierno_modulos("cngf")$modulo)
  expect_identical(unique(bases_importinegi(c("cngmd", "cngf", "cnge"))$proyecto), c("cnge", "cngf", "cngmd"))
})
