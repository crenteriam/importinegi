# Pruebas de cntaippdpf(). Usa el motor de los censos de gobierno
# (R/gobierno.R), que se prueba tambien en test-cngmd.R y en test-cndhf.R. Los
# archivos de muestra (fixtures/cntaippdpf) son inventados y tienen la forma de
# los zip del INEGI; los genera data-raw/muestras_cntaippdpf.R. El servidor de
# pruebas los entrega en las rutas de filas_muestra() (helper-muestras.R).
#
# Las pruebas de lectura no dependen de las filas que el registro del paquete
# tenga de este censo: las sustituyen por las de filas_muestra(), inventadas
# con la forma de las del INEGI. Las filas reales del registro (186 temas) se
# prueban aparte, en el primer bloque.

instituto <- paste(
  "del Instituto Nacional de Transparencia, Acceso a la Informaci\u00f3n y",
  "Protecci\u00f3n de Datos Personales"
)
estructura <- "Estructura organizacional y recursos"
garantia <- "Garant\u00eda del acceso a la informaci\u00f3n y protecci\u00f3n de datos personales"

# Filas del registro para las muestras: edicion (la de la pagina del INEGI),
# titulo y ruta de cada archivo. Las ediciones 2016 y 2017 estan en la misma
# pagina y su titulo empieza con el año.
filas_muestra <- function() {
  data.frame(
    edicion = c(2023L, 2023L, 2023L, 2023L, 2019L, 2017L, 2017L),
    titulo = c(
      paste0(estructura, "|Administraci\u00f3n de archivos y gesti\u00f3n documental"),
      paste0(garantia, "|Protecci\u00f3n de datos personales"),
      "Informaci\u00f3n de los sujetos obligados|Protecci\u00f3n de datos personales",
      paste(
        "Registro de datos estad\u00edsticos de los sujetos obligados en materia de transparencia,",
        "acceso a la informaci\u00f3n p\u00fablica y protecci\u00f3n de datos personales del \u00e1mbito federal"
      ),
      paste0(estructura, " ", instituto, "|Pleno del Instituto"),
      paste0("2017|", garantia, " ", instituto, "|Denuncias por actos u omisiones"),
      paste0("2016|Informaci\u00f3n de sujetos obligados ", instituto, "|Sujetos obligados")
    ),
    ruta = paste0("/programas/cntaippdpf/", c(
      "2023/datosabiertos/m1/conjunto_de_datos_admon_archivos_cntaippdpf2023",
      "2023/datosabiertos/m2/conjunto_de_datos_proteccion_datos_cntaippdpf2023",
      "2023/datosabiertos/m3/conjunto_de_datos_proteccion_datos_so_cntaippdpf2023",
      "2023/datosabiertos/conjunto_de_datos_rdesotaf_cntaippdpf2023",
      "2019/datosabiertos/m1/pleno_cntaippdpf2019",
      "2017/datosabiertos/m2/Denuncias_cntaippdpf2017",
      "2016/datosabiertos/m3/Sujetos_obligados_cntaippdpf2016"
    )),
    stringsAsFactors = FALSE
  )
}

# Registro del paquete con las filas de las muestras
registro_muestra <- function() {
  muestras <- filas_muestra()
  filas <- registro_paquete()$archivos[registro_paquete()$archivos$proyecto == "cndhf", ][seq_len(nrow(muestras)), ]
  filas$proyecto <- "cntaippdpf"
  filas$edicion <- muestras$edicion
  filas$titulo <- muestras$titulo
  filas$ruta <- muestras$ruta
  filas$url <- paste0("https://www.inegi.org.mx/contenidos", muestras$ruta, filas$sufijo)
  # Sin las filas del censo que ya tenga el registro: las muestras no dependen de ellas
  registro <- rbind(registro_paquete()$archivos[registro_paquete()$archivos$proyecto != "cntaippdpf", ], filas)
  rownames(registro) <- NULL
  attr(registro, "generado") <- attr(registro_paquete(), "generado")
  registro
}

con_muestras <- function(entorno = parent.frame()) {
  withr::local_options(
    importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = registro_muestra(),
    .local_envir = entorno
  )
}

transparencia_local <- function(entorno = parent.frame()) {
  servidor <- censo_local(entorno)
  withr::local_options(importinegi.registro_archivos = registro_muestra(), .local_envir = entorno)
  servidor
}

archivos_2023 <- function(...) {
  suppressMessages(cntaippdpf(2023, "estructura", "administracion de archivos", ...))
}

registro_2023 <- function(...) {
  suppressMessages(cntaippdpf(2023, "registro", ...))
}

# Registro del paquete ----------------------------------------------------------------

test_that("el registro tiene los 186 temas del censo, por edicion y modulo", {
  temas <- gobierno_temas("cntaippdpf")
  expect_identical(nrow(temas), 186L)
  expect_false(anyNA(temas))
  expect_true(all(temas$formato == "csv"))
  # Temas por modulo en las ediciones 2016, 2017, 2019, 2020, 2021 y 2023
  modulos <- gobierno_modulos("cntaippdpf")$modulo
  por_modulo <- table(temas$year, factor(temas$modulo, levels = modulos))
  expect_identical(rownames(por_modulo), c("2016", "2017", "2019", "2020", "2021", "2023"))
  expect_identical(as.integer(por_modulo[, "estructura"]), c(16L, 25L, 12L, 9L, 9L, 7L))
  expect_identical(as.integer(por_modulo[, "garantia"]), c(9L, 9L, 8L, 7L, 7L, 5L))
  expect_identical(as.integer(por_modulo[, "sujetos"]), c(8L, 12L, 6L, 13L, 13L, 10L))
  expect_identical(as.integer(por_modulo[, "registro"]), c(0L, 0L, 0L, 0L, 0L, 1L))
  # El INEGI lista las ediciones 2016 y 2017 en la pagina de 2017: la edicion
  # sale del titulo, y coincide con la carpeta de cada archivo
  registro <- registro_inegi()
  expect_identical(sort(unique(registro$edicion[registro$proyecto == "cntaippdpf"])), c(2017L, 2019L, 2020L, 2021L, 2023L))
  expect_identical(sub("^.*/programas/cntaippdpf/([0-9]{4})/.*$", "\\1", temas$url), as.character(temas$year))
  # Un tema no se repite dentro de un modulo; entre modulos de una edicion, si
  expect_identical(anyDuplicated(temas[c("year", "modulo", "base")]), 0L)
  expect_identical(anyDuplicated(paste(temas$year, temas$modulo, normalizar_texto(temas$tema))), 0L)
  y2023 <- temas[temas$year == 2023 & normalizar_texto(temas$tema) == "proteccion de datos personales", ]
  expect_identical(y2023$modulo, c("garantia", "sujetos"))
  # El titulo del modulo, con o sin el nombre del instituto, no queda en el tema
  expect_false(any(grepl("Instituto Nacional de Transparencia", temas$tema)))
  # El registro de datos estadisticos de 2023
  registro_2023 <- temas[temas$modulo == "registro", ]
  expect_identical(registro_2023$base, "reg_datos_est_so_taipd")
  expect_match(registro_2023$url, "/2023/datosabiertos/rdesotaf/reg_datos_est_so_taipd_rdesotaf_cntaippdpf2023_csv[.]zip$")
  # Los temas de los ejemplos de la ayuda y de la vineta
  elegir <- function(modulo, tema) gobierno_elegir_tema("cntaippdpf", 2023, modulo, tema)$base
  expect_identical(elegir("estructura", "consejo consultivo"), "consejo_consultivo")
  expect_identical(elegir("sujetos", "unidad de transparencia"), "unidad_transp")
  expect_identical(elegir("estructura", "estructura organizacional"), "estruc_orga_rec")
  expect_identical(elegir("registro", NULL), "reg_datos_est_so_taipd")
  # Ningun tema aparece con cero megabytes (el mas pequeno pesa 44.7 KB)
  bases <- suppressMessages(bases_importinegi("cntaippdpf"))
  expect_identical(nrow(bases), 186L)
  expect_identical(min(bases$tamano_mb), 0.04)
  expect_identical(gobierno_megabytes(c(45773, 1048576, 104858, NA)), c(0.04, 1, 0.1, NA))
})

# Interfaz ------------------------------------------------------------------------

test_that("cntaippdpf() tiene los argumentos de cndhf()", {
  expect_true("cntaippdpf" %in% getNamespaceExports("importinegi"))
  argumentos <- formals(cntaippdpf)
  expect_identical(names(argumentos), c("year", "modulo", "tema", "tabla"))
  expect_identical(names(argumentos), names(formals(cndhf)))
  expect_null(argumentos$tema)
  expect_null(argumentos$tabla)
})

# Temas y modulos -----------------------------------------------------------------

test_that("los cuatro modulos se reconocen en los titulos, con o sin el nombre del instituto", {
  con_muestras()
  temas <- gobierno_temas("cntaippdpf")
  expect_identical(nrow(temas), 7L)
  expect_false(anyNA(temas))
  expect_identical(
    temas$modulo[order(temas$year, temas$base)],
    c("sujetos", "garantia", "estructura", "estructura", "garantia", "sujetos", "registro")
  )
  expect_identical(gobierno_modulos("cntaippdpf")$modulo, c("estructura", "garantia", "sujetos", "registro"))
  # El titulo del modulo no forma parte del tema
  expect_identical(temas$tema[temas$year == 2019], "Pleno del Instituto")
  expect_identical(temas$tema[temas$year == 2017], "Denuncias por actos u omisiones")
  # El registro de 2023 no tiene "Modulo|Tema": su titulo es el del modulo
  expect_match(temas$tema[temas$modulo == "registro"], "^Registro de datos estad.sticos")
  # Los temas de los otros censos no cambian
  expect_identical(nrow(gobierno_temas("cngmd")), 508L)
  expect_identical(nrow(gobierno_temas("cndhf")), 175L)
  expect_identical(sort(unique(gobierno_temas("cndhf")$year)), 2017:2025)
})

test_that("el a\u00f1o con que empieza un titulo es la edicion del tema", {
  con_muestras()
  temas <- gobierno_temas("cntaippdpf")
  # El INEGI lista las ediciones 2016 y 2017 en la pagina de 2017
  expect_identical(sort(unique(temas$year)), c(2016L, 2017L, 2019L, 2023L))
  y2016 <- gobierno_temas("cntaippdpf", 2016)
  expect_identical(nrow(y2016), 1L)
  expect_identical(y2016$tema, "Sujetos obligados")
  expect_identical(y2016$modulo, "sujetos")
  expect_identical(y2016$base, "sujetos_obligados")
  expect_match(y2016$url, "/programas/cntaippdpf/2016/datosabiertos/m3/Sujetos_obligados_cntaippdpf2016_csv[.]zip$")
  expect_identical(gobierno_temas("cntaippdpf", 2017)$tema, "Denuncias por actos u omisiones")
  expect_identical(gobierno_validar_year("cntaippdpf", 2016), 2016L)
  # Un titulo de dos partes no se toma como edicion aunque empiece con un numero
  registro <- registro_muestra()
  registro$titulo[registro$proyecto == "cntaippdpf" & registro$edicion == 2019] <-
    paste0("2018|", estructura)
  withr::local_options(importinegi.registro_archivos = registro)
  expect_false(2018L %in% gobierno_temas("cntaippdpf")$year)
})

test_that("los nombres de los archivos y de las tablas se abrevian con las siglas del censo", {
  expect_identical(
    gobierno_identificador(c("conjunto_de_datos_admon_archivos_cntaippdpf2023", "Denuncias_cntaippdpf2017",
                             "tranasparencia_proactiva_cntaippdpf2020", "conjunto_de_datos_rdesotaf_cntaippdpf2023"),
                           "cntaippdpf"),
    c("admon_archivos", "denuncias", "tranasparencia_proactiva", "rdesotaf")
  )
  expect_identical(
    gobierno_nombre_tabla(c("m3s4p1cp_cntaippdpf2023.csv", "den_acom.csv", "EDS1_8_RDESOTAF_CNTAIPPDPF2023.CSV",
                            "eds1_so_rdesotaf_cntaippdpf2023", "0_indice_rdesotaf_cntaippdpf2023.csv"), "cntaippdpf"),
    c("m3s4p1cp", "den_acom", "eds1_8", "eds1_so", "0_indice")
  )
  # Cada censo quita solo sus siglas
  expect_identical(gobierno_nombre_tabla("m1s1p4_cndhf2025.csv", "cntaippdpf"), "m1s1p4_cndhf2025")
  expect_identical(gobierno_nombre_tabla("eds1_8_rdesotaf_cntaippdpf2023.csv", "cndhf"), "eds1_8_rdesotaf_cntaippdpf2023")
  expect_identical(gobierno_validar_tabla(c("EDS1_8", "eds1_8_rdesotaf_cntaippdpf2023"), "cntaippdpf"), "eds1_8")
})

test_that("el tema se busca solo en el modulo indicado", {
  con_muestras()
  elegir <- function(year, modulo, tema) gobierno_elegir_tema("cntaippdpf", year, modulo, tema)$base
  # El mismo titulo esta en dos modulos de la edicion 2023
  expect_identical(elegir(2023, "garantia", "Protecci\u00f3n de datos personales"), "proteccion_datos")
  expect_identical(elegir(2023, "sujetos", "proteccion de datos personales"), "proteccion_datos_so")
  expect_identical(elegir(2023, "estructura", "ARCHIVOS"), "admon_archivos")
  # El registro tiene un solo tema: no hace falta indicarlo
  expect_identical(elegir(2023, "registro", NULL), "rdesotaf")
  expect_identical(elegir(2023, "registro", "registro de datos"), "rdesotaf")
  expect_error(elegir(2023, "sujetos", "denuncias"), "no coincide con ning.n tema del m.dulo \"sujetos\" de 2023")
})

test_that("los errores de los argumentos dicen las opciones de este censo", {
  con_muestras()
  expect_error(cntaippdpf(), "Falta indicar el a.o en `year`.*A.os disponibles en cntaippdpf\\(\\): 2016, 2017, 2019.{1,4}2023")
  expect_error(cntaippdpf(2018, "estructura"), "`year = 2018` no est. disponible. A.os disponibles en cntaippdpf\\(\\)")
  expect_error(cntaippdpf(2023), "Falta indicar el m.dulo en `modulo`.*\"estructura\", \"garantia\", \"sujetos\".{1,4}\"registro\"")
  expect_error(cntaippdpf(2023, "proteccion"), "`modulo = \"proteccion\"` no es una opci.n v.lida")
  # El registro solo existe en la edicion 2023
  expect_error(cntaippdpf(2017, "registro"), "El m.dulo \"registro\" no existe en la edici.n 2017.*bases_importinegi\\(\"cntaippdpf\"\\)")
  expect_identical(gobierno_validar_modulo("cntaippdpf", 2023, "Garant\u00eda"), "garantia")
  expect_error(cntaippdpf(2023, "estructura", "archivos", tabla = c("indice", "m1s7p1")), "se pide sola")
})

# Contenido de los zip ---------------------------------------------------------------

test_that("se reconocen las tablas, los catalogos y el diccionario de cada forma de zip", {
  contenido <- function(nombre) gobierno_contenido(muestra(file.path("cntaippdpf", nombre)), "csv", "cntaippdpf")
  # 2023: "\" y "/" como separadores en el mismo zip, y un readme.txt en la raiz
  y2023 <- contenido("cntaippdpf2023_archivos.zip")
  expect_identical(sum(grepl("\\", y2023$original, fixed = TRUE)), 4L)
  expect_false(any(grepl("\\", y2023$ruta, fixed = TRUE)))
  expect_setequal(y2023$tabla[y2023$tipo == "datos"], c("m1s7p1", "m1s7p3", "m1s7p3cp3"))
  expect_identical(y2023$tabla[y2023$tipo == "indice"], "0_indice")
  expect_identical(y2023$tabla[y2023$tipo == "catalogo"], "tiparch1")
  expect_identical(sum(y2023$tipo == "diccionario"), 2L)
  expect_identical(y2023$tipo[y2023$ruta == "readme.txt"], "otro")
  # Registro de 2023: todos los archivos llevan las siglas del registro y las del censo
  registro <- contenido("cntaippdpf2023_registro.zip")
  expect_setequal(registro$tabla[registro$tipo == "datos"], c("eds1_3", "eds1_8", "eds1_so"))
  expect_identical(registro$tabla[registro$tipo == "indice"], "0_indice")
  expect_identical(registro$tabla[registro$tipo == "catalogo"], "materia")
  # 2017: tablas sin sufijo y una entrada "metadatos\" que es una carpeta
  y2017 <- contenido("cntaippdpf2017_denuncias.zip")
  expect_setequal(y2017$tabla[y2017$tipo == "datos"], c("den_acom", "den_sanc"))
  expect_identical(y2017$tipo[y2017$original == "metadatos\\"], "carpeta")
  expect_false("indice" %in% y2017$tipo)
})

# Lectura -------------------------------------------------------------------------------

test_that("las claves se devuelven como texto con ceros y las coordenadas, como las publica el INEGI", {
  transparencia_local()
  tablas <- archivos_2023()
  expect_named(tablas, c("m1s7p1", "m1s7p3", "m1s7p3cp3"))
  ubicacion <- tablas$m1s7p3
  expect_s3_class(ubicacion, "data.frame")
  expect_named(ubicacion, c("TIPARCH1", "ENTICVE1", "ENTIFED1", "MUNICVE1", "MUNICIP1", "COLONIA1", "LATITUD1",
                            "LONGITU1", "TOTALCA1"))
  expect_identical(rownames(ubicacion), c("1", "2"))
  # La frase "NO APLICA" y la sigla "NA" pasan a ser NA
  expect_identical(ubicacion$ENTICVE1, c("09", NA))
  expect_identical(ubicacion$MUNICVE1, c("003", NA))
  expect_identical(ubicacion$ENTIFED1, c("CIUDAD DE M\u00c9XICO", NA))
  expect_identical(ubicacion$MUNICIP1, c("COYOAC\u00c1N", NA))
  expect_identical(ubicacion$LATITUD1, c("19.307624", NA))
  expect_identical(ubicacion$LONGITU1, c("-099.186492", NA))
  expect_identical(ubicacion$TOTALCA1, c(3250L, NA))
  expect_identical(ubicacion$TIPARCH1, 1:2)
  # Las claves que llegan sin ceros se completan; las coordenadas no se
  # convierten a numero aunque solo tengan numeros
  otra <- tablas$m1s7p3cp3
  expect_identical(otra$ENTICVE1, c("09", "15"))
  expect_identical(otra$MUNICVE1, c("003", "104"))
  expect_identical(otra$LATITUD1, c("19.307624", "19.5375"))
  expect_identical(otra$LONGITU1, c("-99.186492", "-99.2012"))
  expect_identical(otra$NUMERAL, 1:2)
  # Las siglas que no significan "no aplica" se conservan
  expect_identical(tablas$m1s7p1$TOTALCA1, 12L)
  expect_identical(tablas$m1s7p1$TOTALCA2, "NP")
  expect_match(attr(tablas, "fuente"), "conjunto_de_datos_admon_archivos_cntaippdpf2023_csv[.]zip$")
  expect_identical(attr(tablas$m1s7p3, "fuente"), attr(tablas, "fuente"))
  indice <- attr(tablas, "indice")
  expect_named(indice, c("TABLA", "CONTENIDO"))
  expect_identical(indice$TABLA, c("m1s7p1", "m1s7p3", "m1s7p3cp3"))
  expect_false(anyNA(indice$CONTENIDO))
})

test_that("una tabla, varias tablas y la documentacion del tema", {
  transparencia_local()
  una <- archivos_2023(tabla = "M1S7P3CP3")
  expect_s3_class(una, "data.frame")
  expect_identical(nrow(una), 2L)
  varias <- archivos_2023(tabla = c("m1s7p3", "m1s7p1"))
  expect_named(varias, c("m1s7p3", "m1s7p1"))
  expect_identical(archivos_2023(tabla = "indice")$TABLA, c("m1s7p1", "m1s7p3", "m1s7p3cp3"))
  catalogos <- archivos_2023(tabla = "catalogos")
  expect_named(catalogos, "tiparch1")
  expect_named(catalogos$tiparch1, c("TIPARCH1", "DESCRIP"))
  diccionario <- archivos_2023(tabla = "diccionario")
  expect_identical(names(diccionario)[1:3], c("TABLA", "COLUMNA", "DESCRIPCION"))
  expect_identical(unique(diccionario$TABLA), c("m1s7p1", "m1s7p3"))
  expect_true("ENTICVE1" %in% diccionario$COLUMNA)
  expect_error(archivos_2023(tabla = "m9s9p9"), "no es una tabla del tema")
})

test_that("el registro de 2023 se pide sin tema y sus identificadores son siempre texto", {
  transparencia_local()
  registro <- registro_2023()
  expect_named(registro, c("eds1_3", "eds1_8", "eds1_so"))
  expect_match(attr(registro, "fuente"), "conjunto_de_datos_rdesotaf_cntaippdpf2023_csv[.]zip$")
  for (tabla in names(registro)) {
    expect_type(registro[[tabla]]$ID_SUJETO_OBLIGADO, "character")
  }
  expect_identical(registro$eds1_so$ID_SUJETO_OBLIGADO, c("00004", "00015", "10001", "10002"))
  # En eds1_8 ningun identificador tiene ceros a la izquierda: sin la regla
  # serian numeros y no se unirian con los de las otras tablas
  solicitudes <- registro$eds1_8
  expect_identical(solicitudes$ID_SUJETO_OBLIGADO, c("10001", "10001", "10002", "10002"))
  expect_identical(solicitudes$RAMO, c("12", "12", "20", "20"))
  expect_identical(solicitudes$UNIDAD_RESPONSABLE, c("100", "100", "311", "311"))
  expect_identical(solicitudes$FOLIO_SOLICITUD[c(1, 4)], c("330026222000037", "3300310220005"))
  expect_identical(solicitudes$FECHA_RECEPCION, c("28/06/22", "29/06/22", "03/01/22", "04/01/22"))
  expect_identical(solicitudes$MATERIA, c(1L, 1L, 2L, 1L))
  expect_identical(solicitudes$TIPO_SUJETO_OB, c(19L, 19L, 11L, 11L))
  expect_true(all(is.na(solicitudes$OBSERVACIONES)))
  recursos <- registro$eds1_3
  expect_identical(recursos$FOLIO_SOLICITUD_IMPUGNADA, c("330026222000037", "0673800012322", "INEXISTENTE"))
  expect_identical(recursos$ID_EXP_REC_REVISION, c("RRA 10147/22", "RRA 10149/22", "RRD 10401/22"))
  expect_identical(recursos$RAMO, c("06", "12", "12"))
  expect_identical(recursos$UNIDAD_RESPONSABLE, c("004", "100", "100"))
  # El ejemplo de la ayuda: las tablas se unen por el identificador del sujeto
  # obligado; el nombre del sujeto obligado ya viene en la tabla de solicitudes
  tipos <- registro$eds1_so[, c("ID_SUJETO_OBLIGADO", "NOMBRE_TIPO_SUJETO_OBLIGADO")]
  unidas <- merge(solicitudes, tipos, by = "ID_SUJETO_OBLIGADO")
  expect_identical(nrow(unidas), 4L)
  expect_identical(unique(unidas$NOMBRE_TIPO_SUJETO_OBLIGADO), c("Sindicatos", "Fideicomisos y fondos p\u00fablicos"))
  expect_true("NOMBRE_SUJETO_OBLIGADO" %in% names(solicitudes))
  # Los recursos de revision y las solicitudes se relacionan por el folio
  expect_identical(sum(recursos$FOLIO_SOLICITUD_IMPUGNADA %in% solicitudes$FOLIO_SOLICITUD), 1L)

  dos <- registro_2023(tabla = c("eds1_so", "eds1_8"))
  expect_named(dos, c("eds1_so", "eds1_8"))
  indice <- registro_2023(tabla = "indice")
  expect_identical(indice$TABLA, c("eds1_3", "eds1_8", "eds1_so"))
  expect_match(indice$CONTENIDO[3], "^Sujetos obligados del .mbito federal")
  # El codigo 0 conserva su descripcion: en un catalogo, "No aplica" no es un
  # dato que falta
  catalogos <- registro_2023(tabla = "catalogos")
  expect_named(catalogos, "materia")
  expect_identical(catalogos$materia$MATERIA, 0:2)
  expect_identical(catalogos$materia$DESCRIP[1], "No aplica")
  # Los diccionarios del registro no tienen la columna ORIGEN
  diccionario <- registro_2023(tabla = "diccionario")
  expect_identical(unique(diccionario$TABLA), c("eds1_8", "eds1_so"))
  expect_false("ORIGEN" %in% names(diccionario))
  expect_true(all(c("ID_SUJETO_OBLIGADO", "FOLIO_SOLICITUD") %in% diccionario$COLUMNA))
})

test_that("las ediciones 2016 y 2017 se leen de la pagina de 2017", {
  transparencia_local()
  denuncias <- suppressMessages(cntaippdpf(2017, "garantia", "denuncias"))
  expect_named(denuncias, c("den_acom", "den_sanc"))
  expect_match(attr(denuncias, "fuente"), "/cntaippdpf/2017/datosabiertos/m2/Denuncias_cntaippdpf2017_csv[.]zip$")
  expect_identical(denuncias$den_acom$TOTALDEN, c("14", "NSS", "0"))
  # "Ninguna" se conserva; la celda de solo espacios y "NO APLICA" pasan a ser NA
  expect_identical(denuncias$den_acom$OBSERVA, c("Ninguna", NA, NA))
  expect_identical(denuncias$den_sanc$TOTALSAN, c(2L, NA))
  # Sin indice en el zip, el contenido de las tablas sale del diccionario, que no
  # describe la segunda
  expect_identical(attr(denuncias, "indice")$CONTENIDO, c("Muestra inventada", NA))
  # Hasta 2019 el diccionario es un documento
  expect_error(
    suppressMessages(cntaippdpf(2017, "garantia", "denuncias", tabla = "diccionario")),
    "no es una tabla: el INEGI lo publica como tabla desde la edici.n 2020"
  )
  sujetos <- suppressMessages(cntaippdpf(2016, "sujetos", "sujetos obligados", tabla = "sujeobli"))
  expect_match(attr(sujetos, "fuente"), "/cntaippdpf/2016/datosabiertos/m3/Sujetos_obligados_cntaippdpf2016_csv[.]zip$")
  expect_named(sujetos, c("NOM_SUJE", "SUJEOBLF"))
  expect_identical(sujetos$NOM_SUJE, c("Secretar\u00eda A", "Instituto B"))
})

test_that("en 2016 se avisa que tablas reunen varias preguntas y repiten sus totales", {
  censo_local()
  recursos <- NULL
  mensajes <- avisos(recursos <- cntaippdpf(2016, "estructura", "recursos humanos"))
  expect_length(mensajes, 1)
  # Solo nombra la tabla que tiene mas de una pregunta
  expect_match(mensajes, "^En la edici\u00f3n 2016, .* Es el caso de \"rec_hum\"[.] La columna ESTRUCTU dice")
  expect_match(mensajes, "el cat\u00e1logo \"estructu\" la describe[.] Elige una pregunta antes de sumar[.]")
  # Cada pregunta trae las mismas personas
  personal <- recursos$rec_hum
  expect_identical(sum(personal$TT_PERSO, na.rm = TRUE), 60L)
  expect_identical(sum(personal$TT_PERSO[personal$ESTRUCTU == 10200800]), 30L)
  expect_identical(sum(personal$TT_PERSO[personal$ESTRUCTU == 10200900]), 30L)
  # Las cantidades que faltan vienen vacias
  expect_identical(recursos$cap_prda$TT_PERCA, c(4L, NA))
  expect_identical(attr(recursos, "indice")$CONTENIDO, c("Muestra inventada", "Muestra inventada"))
  expect_length(avisos(cntaippdpf(2016, "estructura", "recursos humanos", tabla = "cap_prda")), 0)
})

test_that("\"No aplicable\" pasa a ser NA, como las demas marcas de no aplica", {
  datos <- data.frame(
    total = c("12", "No aplicable", "NO APLICA", " NO APLICABLE "), nota = c("NO APLICABLE EN 2020", "n/a", "x", "NSS"),
    stringsAsFactors = FALSE
  )
  propios <- gobierno_preparar(datos, "cntaippdpf", "estructura")
  expect_identical(propios$total, c(12L, NA, NA, NA))
  # Solo cuenta la celda completa
  expect_identical(propios$nota, c("NO APLICABLE EN 2020", NA, "x", "NSS"))
  # En cngmd() y en cndhf() no cambia
  for (programa in c("cngmd", "cndhf")) {
    expect_identical(gobierno_preparar(datos, programa)$total, c("12", "No aplicable", NA, " NO APLICABLE "), info = programa)
  }
})

test_that("las columnas que se protegen como texto son solo las de este censo", {
  # Los telefonos, en todos los censos (ver test-gobierno.R)
  expect_length(gobierno_texto("cngmd"), 1)
  expect_identical(gobierno_texto("cndhf", "estructura"), gobierno_texto("cngmd"))
  expect_length(gobierno_texto("cntaippdpf", "estructura"), 2)
  expect_length(gobierno_texto("cntaippdpf", "registro"), 3)
  datos <- data.frame(
    latitud1 = c("19.5", "20.1"), ramo = c("12", "20"), folio_solicitud = c("330026222000037", "330026222000038"),
    stringsAsFactors = FALSE
  )
  # Los identificadores solo se protegen en el registro; las coordenadas, en todos los modulos
  sujetos <- gobierno_preparar(datos, "cntaippdpf", "sujetos")
  expect_type(sujetos$latitud1, "character")
  expect_type(sujetos$ramo, "integer")
  registro <- gobierno_preparar(datos, "cntaippdpf", "registro")
  expect_identical(registro$ramo, c("12", "20"))
  expect_identical(registro$folio_solicitud, datos$folio_solicitud)
  # En los otros censos nada cambia
  expect_type(gobierno_preparar(datos, "cndhf", "estructura")$latitud1, "double")
  expect_named(gobierno_claves("cntaippdpf"), c("entidad", "mun"))
})

# Consulta --------------------------------------------------------------------------

test_that("bases_importinegi() lista los temas del censo despues de los del CNGMD", {
  con_muestras()
  temas <- bases_importinegi("cntaippdpf")
  expect_identical(nrow(temas), 7L)
  expect_identical(unique(temas$proyecto), "cntaippdpf")
  expect_identical(sort(unique(temas$year)), c(2016L, 2017L, 2019L, 2023L))
  expect_identical(temas$modulo[temas$year == 2023], c("estructura", "garantia", "sujetos", "registro"))
  expect_identical(unique(temas$cobertura), "nacional")
  expect_identical(nrow(bases_importinegi("cntaippdpf", 2016)), 1L)
  gobierno <- bases_importinegi(c("cntaippdpf", "cngmd", "cndhf"))
  expect_identical(unique(gobierno$proyecto), c("cndhf", "cngmd", "cntaippdpf"))
  expect_identical(
    tail(bases_proyectos(), 9),
    c("cndhe", "cndhf", "cnge", "cngf", "cngmd", "cngspspe", "cnije", "cntaippdpe", "cntaippdpf")
  )
})
