# Pruebas de cngmd() y del motor de los censos de gobierno (R/gobierno.R).
# Los archivos de muestra (fixtures/gobierno) son inventados y tienen la forma
# de los zip del INEGI; los genera data-raw/muestras_gobierno.R. El servidor
# local los entrega en las rutas reales del registro del paquete.

ayuntamientos_2025 <- function(...) {
  suppressMessages(cngmd(2025, "ayuntamiento", "ayuntamientos", ...))
}

# Temas del registro ---------------------------------------------------------------

test_that("el registro tiene los temas de las ocho ediciones del censo municipal", {
  withr::local_options(importinegi.registro_archivos = NULL)
  temas <- gobierno_temas("cngmd")
  expect_identical(sort(unique(temas$year)), as.integer(seq(2011, 2025, by = 2)))
  expect_identical(as.integer(table(temas$year)), c(17L, 28L, 46L, 72L, 56L, 72L, 87L, 130L))
  expect_false(anyNA(temas))
  expect_true(all(temas$modulo %in% gobierno_modulos("cngmd")$modulo))
  # Un tema se elige dentro de un modulo: ahi no se repiten titulos ni archivos
  expect_identical(anyDuplicated(temas[c("year", "modulo", "base")]), 0L)
  expect_identical(anyDuplicated(paste(temas$year, temas$modulo, normalizar_texto(temas$tema))), 0L)
  # Se leen los datos abiertos (CSV); el DBF solo donde el INEGI no publica CSV
  dbf <- temas[temas$formato == "dbf", ]
  expect_identical(paste(dbf$year, dbf$modulo, dbf$base), c("2011 agua agua", "2011 residuos residuos"))
  expect_true(all(grepl("_csv[.]zip$", temas$url[temas$formato == "csv"])))
  # Todos los archivos del proyecto en el registro pertenecen a un modulo
  registro <- registro_inegi()
  titulos <- registro$titulo[registro$proyecto == "cngmd"]
  claves <- sub("^[0-9]+ ", "", normalizar_texto(sub("[|].*$", "", titulos)))
  patron <- paste(gobierno_modulos("cngmd")$patron, collapse = "|")
  expect_identical(length(titulos), 725L)
  expect_true(all(grepl(patron, claves)))
})

test_that("los modulos de cada edicion son los documentados", {
  withr::local_options(importinegi.registro_archivos = NULL)
  temas <- gobierno_temas("cngmd")
  primera <- tapply(temas$year, temas$modulo, min)
  expect_identical(
    as.list(primera[gobierno_modulos("cngmd")$modulo]),
    list(ayuntamiento = 2011L, administracion = 2011L, catastro = 2015L, territorio = 2017L,
         seguridad = 2011L, proteccion_civil = 2023L, justicia = 2011L, agua = 2011L, residuos = 2011L)
  )
  # Una vez que aparece, el modulo sigue en todas las ediciones
  for (modulo in names(primera)) {
    ediciones <- sort(unique(temas$year[temas$modulo == modulo]))
    expect_identical(ediciones, as.integer(seq(primera[[modulo]], 2025, by = 2)), info = modulo)
  }
})

test_that("los nombres de los archivos y de las tablas se abrevian", {
  expect_identical(
    gobierno_identificador(c("ayu_comisiones_cngmd2011", "conjunto_de_datos_ayuntamientos_cngmd2025",
                             "Integrantes_ayuntami_cngmd2017", "Prog_moderni_catastral_cngmd207")),
    c("ayu_comisiones", "ayuntamientos", "integrantes_ayuntami", "prog_moderni_catastral")
  )
  expect_identical(
    gobierno_nombre_tabla(c("m1s1p3_cngmd2025.csv", "ACT_AYUN.DBF", "cabildos_cngmd2019.csv", "m1s1p12a")),
    c("m1s1p3", "act_ayun", "cabildos", "m1s1p12a")
  )
  expect_identical(c("m1s1p12a", "m1s1p3", "m1s1p1", "0_x")[gobierno_orden_natural(c("m1s1p12a", "m1s1p3", "m1s1p1", "0_x"))],
                   c("0_x", "m1s1p1", "m1s1p3", "m1s1p12a"))
  expect_identical(c("ini_ayun", "in_teasu")[gobierno_orden_natural(c("ini_ayun", "in_teasu"))],
                   c("in_teasu", "ini_ayun"))
})

# Argumentos -----------------------------------------------------------------------

test_that("el tema se elige con el titulo o con el nombre del archivo", {
  withr::local_options(importinegi.registro_archivos = NULL)
  elegir <- function(year, modulo, tema) gobierno_elegir_tema("cngmd", year, modulo, tema)$base
  # Parte del titulo, sin distinguir mayusculas ni acentos
  expect_identical(elegir(2011, "ayuntamiento", "estructura"), "ayu_estructura")
  expect_identical(elegir(2011, "ayuntamiento", "comision"), "ayu_comisiones")
  expect_identical(elegir(2011, "ayuntamiento", "COMISIONES E INICIATIVAS"), "ayu_comisiones")
  expect_identical(elegir(2011, "administracion", "tr\u00e1mites"), "apmd_tramites")
  # Nombre del archivo, completo o en parte
  expect_identical(elegir(2011, "ayuntamiento", "ayu_comisiones"), "ayu_comisiones")
  expect_identical(elegir(2011, "ayuntamiento", "ayu_comisiones_cngmd2011"), "ayu_comisiones")
  expect_identical(elegir(2017, "ayuntamiento", "integrantes_ayuntami"), "integrantes_ayuntami")
  expect_identical(elegir(2017, "ayuntamiento", "integrantes"), "integrantes_ayuntami")
  # El texto igual al titulo gana a las coincidencias parciales
  expect_identical(elegir(2025, "ayuntamiento", "ayuntamientos"), "ayuntamientos")
  expect_identical(elegir(2017, "administracion", "Transparencia"), "transparencia")
  # Un modulo con un solo tema no necesita `tema`
  expect_identical(elegir(2011, "agua", NULL), "agua")
  expect_identical(elegir(2011, "residuos", NULL), "residuos")
})

test_that("un tema ambiguo o inexistente se explica con los temas del modulo", {
  withr::local_options(importinegi.registro_archivos = NULL)
  expect_error(
    cngmd(2017, "administracion", "recursos"),
    "coincide con 5 temas del m\u00f3dulo \"administracion\" de 2017.*rec_materiales: Recursos materiales"
  )
  expect_error(
    cngmd(2011, "justicia", "catastro"),
    "no coincide con ning\u00fan tema del m\u00f3dulo \"justicia\" de 2011.*jm_recursos: Recursos humanos"
  )
  expect_error(cngmd(2011, "justicia"), "Falta indicar el tema en `tema`.*jm_ejercicio: Ejercicio")
  expect_error(cngmd(2011, "justicia", c("a", "b")), "`tema` debe ser un texto")
  expect_error(cngmd(2011, "justicia", ""), "`tema` debe ser un texto")
})

test_that("el a\u00f1o y el modulo se validan", {
  withr::local_options(importinegi.registro_archivos = NULL)
  expect_error(cngmd(), "Falta indicar el a\u00f1o en `year`.*2011, 2013, 2015, 2017, 2019, 2021, 2023, 2025")
  expect_error(cngmd(2012, "agua"), "`year = 2012` no est\u00e1 disponible")
  expect_error(cngmd("dos mil", "agua"), "no es un a\u00f1o")
  expect_error(cngmd(2025), "Falta indicar el m\u00f3dulo en `modulo`.*\"proteccion_civil\"")
  # Un valor que no es texto no es un modulo que falta
  expect_error(cngmd(2025, modulo = 1), "`modulo = 1` no es una opci\u00f3n v\u00e1lida. M\u00f3dulos de cngmd\\(2025\\)")
  expect_error(cngmd(2025, modulo = TRUE), "`modulo = TRUE` no es una opci\u00f3n v\u00e1lida")
  expect_error(cngmd(2025, "salud", "x"), "`modulo = \"salud\"` no es una opci\u00f3n v\u00e1lida")
  expect_error(
    cngmd(2015, "proteccion_civil", "x"),
    "El m\u00f3dulo \"proteccion_civil\" no existe en la edici\u00f3n 2015.*bases_importinegi"
  )
  # El modulo acepta mayusculas, acentos y espacios
  expect_identical(gobierno_validar_modulo("cngmd", 2025, "Protecci\u00f3n Civil"), "proteccion_civil")
  expect_identical(gobierno_validar_modulo("cngmd", 2011, " AGUA "), "agua")
})

test_that("`tabla` y `estado` se validan antes de descargar", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  expect_error(cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = 3), "`tabla` debe ser el nombre")
  expect_error(
    cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = c("indice", "m1s1p3")),
    "`tabla = \"indice\"` se pide sola"
  )
  expect_error(cngmd(2025, "ayuntamiento", "ayuntamientos", estado = "Atlantida"), "No se reconoce la entidad")
  expect_identical(gobierno_validar_tabla(c("M1S1P3", "m1s1p3_cngmd2025")), "m1s1p3")
  expect_identical(gobierno_validar_tabla("Cat\u00e1logos"), "catalogos")
  expect_identical(gobierno_validar_tabla("\u00cdndice"), "indice")
  expect_null(gobierno_entidades(NULL))
  expect_error(gobierno_entidades(c("Jalisco", "nacional")), "`estado = \"nacional\"` ya incluye a todas las entidades y no se combina con otras")
  expect_error(
    cngmd(2025, "ayuntamiento", "ayuntamientos", estado = c("nacional", "Colima")),
    "`estado = \"nacional\"` ya incluye a todas las entidades y no se combina con otras. Usa `estado = \"nacional\"` para todo el pa\u00eds, o indica solo las entidades que necesitas."
  )
  expect_error(cngmd(2025, "ayuntamiento", "ayuntamientos", estado = "todas"),
               "`estado = \"todas\"` no es una entidad. Para todo el pa\u00eds usa `estado = \"nacional\"`")
  expect_error(cngmd(2025, "ayuntamiento", "ayuntamientos", estado = NA), "`estado` debe ser una o varias entidades")
  expect_identical(gobierno_entidades(c("jal", 6, "Jalisco")), c("14", "06"))
})

# Contenido de los zip ---------------------------------------------------------------

test_that("se reconocen las tablas, los catalogos y el diccionario de cada forma de zip", {
  tipos <- function(nombre, formato = "csv") {
    contenido <- gobierno_contenido(muestra(file.path("gobierno", nombre)), formato)
    split(contenido$tabla, contenido$tipo)
  }
  y2025 <- tipos("cngmd2025_ayuntamientos.zip")
  expect_setequal(y2025$datos, c("m1s1p1", "m1s1p3", "m1s1p12a"))
  expect_identical(y2025$indice, "0_indice")
  expect_setequal(y2025$catalogo, c("cvegeo", "recono_i", "sexo_i"))
  expect_length(y2025$diccionario, 2)
  # Rutas con "\" como separador
  y2021 <- gobierno_contenido(muestra("gobierno/cngmd2021_alcaldias.zip"), "csv")
  expect_true(all(grepl("\\", y2021$original, fixed = TRUE)))
  expect_false(any(grepl("\\", y2021$ruta, fixed = TRUE)))
  expect_setequal(y2021$tabla[y2021$tipo == "datos"], c("m1s2p1", "m1s2p9"))
  expect_identical(y2021$tabla[y2021$tipo == "catalogo"], "sexo_i")
  # Carpeta "conjunto_de datos" y carpeta de datos dentro de otra
  expect_setequal(tipos("cngmd2019_actividad.zip")$datos, c("cabildos", "iniciati"))
  y2015 <- tipos("cngmd2015_estructura.zip")
  expect_identical(y2015$datos, "ayuntami")
  expect_identical(y2015$catalogo, "entidad")
  # Los catalogos de un tema de 2015 estan en la carpeta "catalogo"
  y2015 <- tipos("cngmd2015_estadistica.zip")
  expect_identical(y2015$datos, "esta_geo")
  expect_setequal(y2015$catalogo, c("estructu", "ubic_geo"))
  # DBF
  dbf <- tipos("cngmd2011_agua.zip", "dbf")
  expect_setequal(dbf$datos, c("secc_i_td_m5_2011_admn_aps", "secc_i_tr_m5_2011", "secc_iii_td_m5_2011_agua_bloq"))
  expect_identical(dbf$catalogo, "cat_prest")
})

test_that("las claves se completan con ceros y las marcas de no aplica pasan a ser NA", {
  cruda <- data.frame(
    ubicageo_c = c("1001", "14039", "NA"), cve_ent = c("1", "14", "9"), cve_mun = c("1", "39", "15"),
    cantidad = c("5", "NA", "12"), con_sigla = c("5", "NSS", "NA"), texto = c("a", "ND", "NP"),
    stringsAsFactors = FALSE
  )
  lista <- gobierno_preparar(cruda)
  expect_identical(lista$ubicageo_c, c("01001", "14039", NA))
  expect_identical(lista$cve_ent, c("01", "14", "09"))
  expect_identical(lista$cve_mun, c("001", "039", "015"))
  expect_identical(lista$cantidad, c(5L, NA, 12L))
  expect_identical(lista$con_sigla, c("5", "NSS", NA))
  expect_identical(lista$texto, c("a", "ND", "NP"))
  # "N/A" y "NO APLICA" significan lo mismo que "NA"; una celda de solo espacios
  # es una celda vacia. Las demas siglas y marcas se conservan
  marcas <- gobierno_preparar(data.frame(
    cantidad = c("7", "N/A", " NO APLICA ", "No aplica", "n/a"), nota = c("   ", "NS", "NO SE SABE", "NO APLICA EN 2020", "x"),
    stringsAsFactors = FALSE
  ))
  expect_identical(marcas$cantidad, c(7L, NA, NA, NA, NA))
  expect_identical(marcas$nota, c(NA, "NS", "NO SE SABE", "NO APLICA EN 2020", "x"))
  # En un catalogo, "No aplica" es la descripcion de un codigo y se conserva;
  # solo las celdas sin texto pasan a ser NA
  catalogo <- gobierno_preparar(data.frame(
    sexo_i = c("0", "1", "2", "3"), descrip = c("No aplica", "Hombre", "N/A", "  "),
    stringsAsFactors = FALSE
  ), catalogo = TRUE)
  expect_identical(catalogo$sexo_i, 0:3)
  expect_identical(catalogo$descrip, c("No aplica", "Hombre", "N/A", NA))
  # Las claves numericas de los DBF tambien quedan como texto
  expect_identical(gobierno_preparar(data.frame(UBIC_GEO = c(1001, 14039)))$UBIC_GEO, c("01001", "14039"))
  expect_identical(gobierno_rellenar(c("Jalisco", "7", NA), 2), c("Jalisco", "07", NA))
  expect_identical(gobierno_entidad_fila(lista), c("01", "14", NA))
  expect_null(gobierno_entidad_fila(data.frame(tema = 1)))
  # La clave del municipio tiene varios nombres segun la edicion y la tabla
  nombres <- c("ubic_geo", "UBI_GEO", "ub_geo", "ubicageo_c", "ubicageo_f", "cvegeo", "UBIC_GEO", "geologia", "ubicacion")
  cruda <- as.data.frame(stats::setNames(rep(list("1001"), length(nombres)), nombres), stringsAsFactors = FALSE)
  expect_identical(gobierno_columnas_clave(cruda)$municipio, nombres[1:7])
})

test_that("el diccionario se reconoce aunque sus encabezados lleven acentos", {
  carpeta <- withr::local_tempdir()
  archivo <- file.path(carpeta, "diccionario_de_datos_m1s1p3_cngmd2025.csv")
  writeLines(enc2utf8(c("COLUMNA,DESCRIPCI\u00d3N,ORIGEN,TIPO_DATO,LONGITUD,C\u00d3DIGO V\u00c1LIDO",
                        "cvegeo,Clave geoestad\u00edstica concatenada,Presentaci\u00f3n,Car\u00e1cter,5,01001 al 32058")),
             archivo, useBytes = TRUE)
  diccionario <- gobierno_diccionario(archivo, c("m1s1p1", "m1s1p3"))
  expect_named(diccionario, c("TABLA", "COLUMNA", "DESCRIPCION", "ORIGEN", "TIPO_DATO", "LONGITUD", "CODIGO_VALIDO"))
  expect_identical(diccionario$TABLA, "m1s1p3")
  expect_identical(diccionario$TIPO_DATO, "Car\u00e1cter")
  # Encabezado con los acentos mal codificados, como en algunos temas de 2025
  writeLines(enc2utf8(c("COLUMNA,DESCRIPCI\u00c3\u201cN,ORIGEN,TIPO_DATO,LONGITUD,C\u00c3\u201cDIGO V\u00c3\u0081LIDO",
                        "cvegeo,Clave,Presentaci\u00f3n,Texto,5,01001 al 32058")), archivo, useBytes = TRUE)
  expect_named(gobierno_diccionario(archivo, "m1s1p3"),
               c("TABLA", "COLUMNA", "DESCRIPCION", "ORIGEN", "TIPO_DATO", "LONGITUD", "CODIGO_VALIDO"))
})

test_that("un DBF que declara mas registros de los que contiene se lee sin filas vacias", {
  carpeta <- withr::local_tempdir()
  utils::unzip(muestra("gobierno/cngmd2011_agua.zip"), exdir = carpeta)
  original <- list.files(carpeta, pattern = "SECC_I_TR_M5_2011[.]DBF$", recursive = TRUE, full.names = TRUE)
  expect_identical(gobierno_reparar_dbf(original), original)
  # Como los DBF de agua potable de 2011: el encabezado dice 50,122 registros
  inflado <- file.path(carpeta, "inflado.dbf")
  file.copy(original, inflado)
  conexion <- file(inflado, open = "r+b")
  seek(conexion, where = 4, rw = "write")
  writeBin(50122L, conexion, size = 4, endian = "little")
  close(conexion)
  reparado <- gobierno_reparar_dbf(inflado)
  expect_false(identical(reparado, inflado))
  tabla <- gobierno_leer_tabla(inflado, "dbf", "cngmd", "agua")
  expect_identical(tabla, gobierno_leer_tabla(original, "dbf", "cngmd", "agua"))
  expect_identical(tabla$FOLIOMN_AP, c("01001", "06002", "14039"))
})

test_that("en agua y residuos, la clave del municipio se reconoce por sus otros nombres", {
  nombres <- c("folio", "FOLIO", "folio_pres", "foliont_po", "folio15075", "folioad", "aps_folio", "sdfn_rsur_folio", "mnpio",
               "ubic_geo", "cvegeo", "sdfn_rsur_recib_cve_folio_01", "cve_geo", "id_folio2", "portafolio")
  cruda <- as.data.frame(stats::setNames(rep(list("1001"), length(nombres)), nombres), stringsAsFactors = FALSE)
  for (modulo in c("agua", "residuos")) {
    expect_identical(gobierno_columnas_clave(cruda, "cngmd", modulo)$municipio, nombres[1:11])
  }
  # En los demas modulos, y en el otro censo, esos nombres no son claves
  expect_identical(gobierno_columnas_clave(cruda, "cngmd", "ayuntamiento")$municipio, c("ubic_geo", "cvegeo"))
  expect_identical(gobierno_columnas_clave(cruda)$municipio, c("ubic_geo", "cvegeo"))
  expect_identical(gobierno_columnas_clave(cruda, "cndhf", "estructura")$municipio, character())
  # La clave queda como texto de 5 digitos, venga como numero o como texto
  agua <- gobierno_preparar(data.frame(folio = c(1001L, 14039L), tomas = c("5", "8"), stringsAsFactors = FALSE), "cngmd", "agua")
  expect_identical(agua$folio, c("01001", "14039"))
  expect_identical(agua$tomas, c(5L, 8L))
  expect_identical(gobierno_preparar(data.frame(mnpio = c("8011", "01001"), stringsAsFactors = FALSE), "cngmd", "residuos")$mnpio, c("08011", "01001"))
  expect_identical(gobierno_preparar(data.frame(folio = c(1001L, 14039L)), "cngmd", "seguridad")$folio, c(1001L, 14039L))
  expect_identical(gobierno_entidad_fila(agua, "cngmd", "agua"), c("01", "14"))
  expect_null(gobierno_entidad_fila(agua, "cngmd", "seguridad"))
  # En 2013, la clave de 3 digitos del municipio se llama "municipio" y viene como numero
  y2013 <- gobierno_preparar(data.frame(folio = c(1001L, 14039L), entidad = c(1L, 14L), municipio = c(1L, 39L)), "cngmd", "agua")
  expect_identical(y2013$municipio, c("001", "039"))
  expect_identical(y2013$entidad, c("01", "14"))
  expect_identical(gobierno_preparar(data.frame(municipio1 = c("001", "039"), stringsAsFactors = FALSE), "cngmd", "residuos")$municipio1, c("001", "039"))
  # En los demas modulos, una columna "municipio" no es una clave
  expect_identical(gobierno_preparar(data.frame(municipio = c(1L, 39L)), "cngmd", "ayuntamiento")$municipio, c(1L, 39L))
})

test_that("los numeros sin parte entera o con el punto al final son numeros", {
  cruda <- data.frame(
    a = c(".5", "1", NA), b = c("1176000.", "3", "4"), c = c("-.25", "0.5", "7"),
    clave = c("01", "2", "3"), punto = c(".", "1", "2"), dos = c("1.2.3", "1", "2"),
    stringsAsFactors = FALSE
  )
  lista <- convertir_numericas(cruda)
  expect_identical(lista$a, c(0.5, 1, NA))
  expect_identical(lista$b, c(1176000, 3, 4))
  expect_identical(lista$c, c(-0.25, 0.5, 7))
  expect_identical(lista$clave, cruda$clave)
  expect_identical(lista$punto, cruda$punto)
  expect_identical(lista$dos, cruda$dos)
})

test_that("la coma decimal se convierte solo en las columnas de numeros", {
  cruda <- data.frame(
    latitud = c("20,69639", "18", NA), interior = c("29,800", "SN", "3"), miles = c("8,362.00", "5", "6"),
    entero = c("1", "2", "3"), stringsAsFactors = FALSE
  )
  lista <- gobierno_coma_decimal(cruda)
  expect_identical(lista$latitud, c("20.69639", "18", NA))
  expect_identical(lista[c("interior", "miles", "entero")], cruda[c("interior", "miles", "entero")])
  expect_identical(gobierno_coma_decimal(cruda, excepto = "latitud"), cruda)
  preparada <- gobierno_preparar(cruda, "cngmd", "residuos", coma = TRUE)
  expect_identical(preparada$latitud, c(20.69639, 18, NA))
  expect_identical(gobierno_preparar(cruda, "cngmd", "residuos")$latitud, cruda$latitud)
  expect_length(gobierno_tablas_coma(), 7)
})

test_that("un CSV cortado a la mitad de un registro da una advertencia en espa\u00f1ol", {
  archivo <- withr::local_tempfile(fileext = ".csv")
  lineas <- c("ubic_geo,rango,total", sprintf("\"0100%d\",%d,\"0\"", 1:8, 1:8), "\"01009\",9,\"0")
  conexion <- file(archivo, open = "wb")
  writeBin(charToRaw(paste(lineas, collapse = "\r\n")), conexion)
  close(conexion)
  expect_true(comillas_sin_cerrar(archivo))
  expect_warning(
    tabla <- gobierno_leer_csv(archivo, "fallpoed"),
    "El archivo de la tabla \"fallpoed\" termina con un registro incompleto: as\u00ed lo publica el INEGI"
  )
  expect_identical(nrow(tabla), 9L)
  expect_identical(tabla$ubic_geo[9], "01009")
  # Un archivo completo no da ninguna advertencia
  completo <- withr::local_tempfile(fileext = ".csv")
  writeLines(c(lineas[1:9], "\"01009\",9,\"0\""), completo)
  expect_false(comillas_sin_cerrar(completo))
  expect_no_warning(gobierno_leer_csv(completo, "fallpoed"))
})

# Descargas contra el servidor local ---------------------------------------------------

test_that("sin `tabla`, cngmd() devuelve una lista con todas las tablas del tema", {
  censo_local()
  tablas <- ayuntamientos_2025()
  expect_type(tablas, "list")
  expect_named(tablas, c("m1s1p1", "m1s1p3", "m1s1p12a"))
  expect_true(all(vapply(tablas, is.data.frame, logical(1))))
  expect_match(attr(tablas, "fuente"), "/cngmd/2025/datosabiertos/conjunto_de_datos_ayuntamientos_cngmd2025_csv[.]zip$")
  indice <- attr(tablas, "indice")
  expect_identical(indice$TABLA, names(tablas))
  expect_match(indice$CONTENIDO[2], "^Personas s\u00edndicas que integraban el Ayuntamiento")

  sindicas <- tablas$m1s1p3
  # Los nombres de las columnas son los del INEGI, en mayusculas
  expect_identical(names(sindicas), c("CVEGEO", "CVE_ENT", "CVE_MUN", "NUMERAL", "NOMBRE1", "SEXO_I",
                                      "EDADES", "TOTALCA1", "INGRESO"))
  # La clave del municipio conserva el nombre del INEGI y es texto de 5 digitos
  expect_identical(sindicas$CVEGEO, c("01001", "06002", "06002", "14039", "14120"))
  expect_identical(sindicas$CVE_ENT, c("01", "06", "06", "14", "14"))
  expect_identical(sindicas$CVE_MUN, c("001", "002", "002", "039", "120"))
  # Los codigos y las cantidades son numeros
  expect_identical(sindicas$NUMERAL, c(1L, 1L, 2L, 1L, 1L))
  expect_identical(sindicas$SEXO_I, c(2L, 1L, 2L, 9L, 1L))
  expect_equal(sindicas$INGRESO, c(35000.5, NA, 28000, 0, 41250.75))
  # Solo "NA" pasa a ser NA; NSS, ND y NP se conservan y la columna queda como texto
  expect_identical(sindicas$EDADES, c("45", "NSS", "38", NA, "52"))
  expect_identical(sindicas$TOTALCA1, c("2", "NP", "ND", NA, "1"))
  expect_identical(sindicas$NOMBRE1, c("Mar\u00eda", "Jos\u00e9", "Luc\u00eda", "NP", "\u00c1ngel"))
  expect_equal(tablas$m1s1p12a$PRESUPUE, c(1234567.5, NA, 0, 250000))
})

test_that("`tabla` elige una o varias tablas", {
  censo_local()
  una <- ayuntamientos_2025(tabla = "m1s1p3")
  expect_s3_class(una, "data.frame")
  expect_identical(nrow(una), 5L)
  expect_match(attr(una, "fuente"), "ayuntamientos_cngmd2025_csv[.]zip$")
  expect_identical(ayuntamientos_2025(tabla = "M1S1P3_cngmd2025"), una)
  varias <- ayuntamientos_2025(tabla = c("m1s1p12a", "m1s1p1"))
  expect_named(varias, c("m1s1p12a", "m1s1p1"))
  expect_identical(attr(varias, "indice")$TABLA, c("m1s1p12a", "m1s1p1"))
  expect_error(
    ayuntamientos_2025(tabla = "m1s1p99"),
    "`tabla = \"m1s1p99\"` no es una tabla del tema \"Ayuntamientos\" \\(2025\\). Tablas: \"m1s1p1\", \"m1s1p3\", \"m1s1p12a\""
  )
})

test_that("`tabla` da acceso al indice, a los catalogos y al diccionario", {
  censo_local()
  indice <- ayuntamientos_2025(tabla = "indice")
  expect_named(indice, c("TABLA", "CONTENIDO"))
  expect_identical(indice$TABLA, c("m1s1p1", "m1s1p3", "m1s1p12a"))
  expect_match(indice$CONTENIDO[3], "^Presupuesto ejercido")
  expect_match(attr(indice, "fuente"), "ayuntamientos_cngmd2025_csv[.]zip$")

  catalogos <- ayuntamientos_2025(tabla = "catalogos")
  expect_named(catalogos, c("cvegeo", "recono_i", "sexo_i"))
  # Los catalogos conservan su nombre en minusculas; sus columnas van en mayusculas
  expect_identical(catalogos$sexo_i, data.frame(SEXO_I = c(1L, 2L, 9L),
                                                DESCRIP = c("Hombre", "Mujer", "No identificado")))
  # El catalogo usa la misma clave que las tablas, asi que se pueden unir
  expect_identical(catalogos$cvegeo$CVEGEO, c("01001", "06002", "14039", "14120"))
  unida <- merge(ayuntamientos_2025(tabla = "m1s1p1"), catalogos$cvegeo, by = "CVEGEO")
  expect_identical(unida$DESCRIP, c("Aguascalientes", "Colima", "Guadalajara", "Zapopan"))

  diccionario <- ayuntamientos_2025(tabla = "Diccionario")
  expect_identical(names(diccionario)[1:3], c("TABLA", "COLUMNA", "DESCRIPCION"))
  expect_identical(diccionario$TABLA, rep(c("m1s1p1", "m1s1p3"), c(2, 3)))
  # Los nombres de las variables van en mayusculas, como las columnas de las tablas
  expect_identical(diccionario$COLUMNA[3:5], c("CVEGEO", "SEXO_I", "EDADES"))
})

test_that("`estado` conserva las filas de las entidades pedidas", {
  censo_local()
  jalisco <- ayuntamientos_2025(tabla = "m1s1p3", estado = "Jalisco")
  expect_identical(jalisco$CVEGEO, c("14039", "14120"))
  expect_identical(rownames(jalisco), c("1", "2"))
  expect_identical(ayuntamientos_2025(tabla = "m1s1p3", estado = c("col", 1))$CVEGEO, c("01001", "06002", "06002"))
  expect_identical(nrow(ayuntamientos_2025(tabla = "m1s1p3", estado = "nacional")), 5L)
  expect_identical(nrow(ayuntamientos_2025(tabla = "m1s1p3", estado = "Yucat\u00e1n")), 0L)
  todas <- ayuntamientos_2025(estado = "ags")
  expect_identical(vapply(todas, nrow, integer(1)), c(m1s1p1 = 1L, m1s1p3 = 1L, m1s1p12a = 1L))
})

test_that("cngmd() avisa que descarga el archivo nacional para conservar las entidades pedidas", {
  censo_local()
  expect_message(
    cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = "m1s1p3", estado = c("col", 1)),
    "El INEGI publica este tema en un solo archivo nacional: se descarga ese archivo \\([0-9.]+ [KMG]B\\) y se conservan las filas de Colima, Aguascalientes\\."
  )
  # Sin `estado` y con "nacional" no hay nada que avisar
  mensajes <- testthat::capture_messages(cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = "m1s1p3"))
  expect_false(any(grepl("archivo nacional", mensajes)))
  mensajes <- testthat::capture_messages(
    cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = "m1s1p3", estado = "nacional")
  )
  expect_false(any(grepl("archivo nacional", mensajes)))
})

test_that("se leen los zip con \"\\\" como separador y la clave numerica de 2021", {
  censo_local()
  alcaldias <- suppressMessages(cngmd(2021, "ayuntamiento", "alcaldias"))
  expect_named(alcaldias, c("m1s2p1", "m1s2p9"))
  expect_identical(alcaldias$m1s2p1$UBICAGEO_C, c("09002", "09003", "09017"))
  expect_identical(alcaldias$m1s2p1$TOTAL, c(1L, NA, 3L))
  expect_match(attr(alcaldias, "indice")$CONTENIDO[1], "^Personas titulares de las alcald\u00edas")
  expect_named(suppressMessages(cngmd(2021, "ayuntamiento", "alcaldias", tabla = "catalogos")), "sexo_i")
  # Sin diccionario en forma de tabla
  expect_error(
    suppressMessages(cngmd(2021, "ayuntamiento", "alcaldias", tabla = "diccionario")),
    "El diccionario de datos del tema .* no es una tabla"
  )
  # Una tabla sin clave geografica se devuelve completa, con un aviso
  expect_message(
    cdmx <- cngmd(2021, "ayuntamiento", "alcaldias", estado = "cdmx"),
    "Sin clave geogr\u00e1fica, se devuelve completa: \"m1s2p9\""
  )
  expect_identical(nrow(cdmx$m1s2p1), 3L)
  expect_identical(nrow(cdmx$m1s2p9), 2L)
  jalisco <- suppressMessages(cngmd(2021, "ayuntamiento", "alcaldias", estado = "Jalisco"))
  expect_identical(vapply(jalisco, nrow, integer(1)), c(m1s2p1 = 0L, m1s2p9 = 2L))
})

test_that("se leen las carpetas con otros nombres (2015 y 2019)", {
  censo_local()
  actividad <- suppressMessages(cngmd(2019, "ayuntamiento", "actividades"))
  expect_named(actividad, c("cabildos", "iniciati"))
  expect_identical(actividad$cabildos$SESIONES, c(24L, 18L))
  # Antes de 2021 no hay indice, y este zip tampoco trae diccionario: el contenido
  # queda vacio
  expect_identical(attr(actividad, "indice"), data.frame(TABLA = c("cabildos", "iniciati"),
                                                         CONTENIDO = NA_character_))
  expect_error(
    suppressMessages(cngmd(2019, "ayuntamiento", "actividades", tabla = "catalogos")),
    "no incluye cat\u00e1logos"
  )
  estructura <- suppressMessages(cngmd(2015, "ayuntamiento", "estructura"))
  expect_named(estructura, "ayuntami")
  expect_identical(estructura$ayuntami$UBIC_GEO, c("01001", "06002", "14039"))
  expect_identical(estructura$ayuntami$ENTIDAD, c("01", "06", "14"))
  expect_identical(estructura$ayuntami$REGIDOR, c(14L, 11L, 19L))
  expect_identical(
    suppressMessages(cngmd(2015, "ayuntamiento", "estructura", tabla = "catalogos"))$entidad$ENTIDAD,
    c("01", "06", "14")
  )
  expect_error(
    suppressMessages(cngmd(2015, "ayuntamiento", "estructura", tabla = "diccionario")),
    "no es una tabla: el INEGI lo publica como tabla desde la edici\u00f3n 2021"
  )
})

test_that("el indice de 2013 sale del diccionario, que esta en la pagina de codigos de Windows", {
  censo_local()
  indice <- suppressMessages(cngmd(2013, "administracion", "recursos", tabla = "indice"))
  expect_identical(indice$TABLA, c("rec_huma", "rec_mate", "sis_oper"))
  expect_identical(
    indice$CONTENIDO,
    c(paste("Contiene variables que caracterizan a los municipios de acuerdo con el personal de las administraciones",
            "p\u00fablicas municipales, seg\u00fan sexo y r\u00e9gimen de contrataci\u00f3n, al cierre del a\u00f1o 2012",
            "(muestra inventada)."),
      NA, "Contiene los sistemas operativos.")
  )
  expect_match(attr(indice, "fuente"), "/cngmd/2013/datosabiertos/recursos_cngmd2013_csv[.]zip$")
  expect_error(
    suppressMessages(cngmd(2013, "administracion", "recursos", tabla = "diccionario")),
    "no es una tabla: el INEGI lo publica como tabla desde la edici\u00f3n 2021"
  )
})

test_that("en 2013 se avisa que tablas reunen varias preguntas y repiten sus totales", {
  censo_local()
  recursos <- NULL
  mensajes <- avisos(recursos <- cngmd(2013, "administracion", "recursos"))
  expect_length(mensajes, 1)
  expect_identical(mensajes, paste0(
    "En la edici\u00f3n 2013, el INEGI re\u00fane varias preguntas del cuestionario en una sola tabla, y los totales pueden ",
    "repetirse. Es el caso de \"rec_huma\" y \"rec_mate\". La columna ESTRUCTU dice a qu\u00e9 pregunta pertenece cada fila, ",
    "y el cat\u00e1logo \"estructu\" la describe. Elige una pregunta antes de sumar.\n"
  ))
  # La tabla se devuelve como la publica el INEGI, con las mismas personas dos veces
  personal <- recursos$rec_huma
  expect_identical(nrow(personal), 12L)
  expect_identical(tapply(personal$TT_PERSO, personal$ESTRUCTU, sum), c(`2050` = 76L, `2060` = 66L), ignore_attr = TRUE)
  # Solo nombra las tablas que se devuelven, y no sale si ninguna tiene mas de una pregunta
  pedir <- function(...) avisos(cngmd(2013, "administracion", "recursos", ...))
  expect_match(pedir(tabla = "rec_huma"), "Es el caso de \"rec_huma\"[.] La columna")
  expect_length(pedir(tabla = "sis_oper"), 0)
  for (documentacion in c("indice", "catalogos")) {
    expect_length(pedir(tabla = documentacion), 0)
  }
  # Con `estado` se avisa igual: lo que se dice es de la tabla, no de sus filas
  expect_match(pedir(tabla = "rec_huma", estado = "Jalisco"), "Es el caso de \"rec_huma\"", all = FALSE)
})

test_that("en 2015, la tabla que repite cada fila se devuelve sin la copia, con aviso", {
  # Hasta la version 2.0.0 se devolvia como viene (cambio incompatible)
  censo_local()
  mensajes <- avisos(tabla <- cngmd(2015, "administracion", "estad\u00edsticas", tabla = "esta_geo"))
  expect_identical(mensajes[1], paste0(
    "En los datos abiertos de 2015, el INEGI repite cada fila de \"esta_geo\". cngmd() la devuelve una sola vez, como en los ",
    "microdatos de la misma edici\u00f3n.\n"
  ))
  expect_match(mensajes[2], "Es el caso de \"esta_geo\"[.] La columna ESTRUCTU .*, y el cat\u00e1logo \"estructu\" la describe")
  expect_identical(tabla$UBIC_GEO, c("14039", "01001", "01001", "31050"))
  expect_identical(tabla$TT_PERIN, c(12L, NA, 4L, NA))
  jalisco <- suppressMessages(cngmd(2015, "administracion", "estad\u00edsticas", estado = "Jalisco"))
  expect_identical(nrow(jalisco$esta_geo), 1L)
  # Los catalogos de ese tema no se encontraban: su carpeta se llama "catalogo"
  catalogos <- suppressMessages(cngmd(2015, "administracion", "estad\u00edsticas", tabla = "catalogos"))
  expect_named(catalogos, c("estructu", "ubic_geo"))
  expect_false(gobierno_viene_doble("cngmd", 2015, "administracion", "rec_huma"))
  expect_false(gobierno_viene_doble("cngmd", 2017, "administracion", "esta_geo"))
})

test_that("desde 2017 se avisa que delitos y faltas civicas vienen con su total y con su desglose", {
  censo_local()
  mensajes <- avisos(tablas <- cngmd(2021, "seguridad", "puestas a disposici\u00f3n"))
  expect_identical(mensajes, paste0(
    "En \"m3s2p11\" y \"m3s2p13\", algunas claves de FALTCIVI_C y TIPDELIT_E vienen con su total y con su desglose: ",
    "10300 es la suma de 10301 y 10302. Para sumar, usa solo las que terminan en 00 o en 999.\n"
  ))
  # Las tablas se devuelven como las publica el INEGI
  expect_identical(vapply(tablas, nrow, integer(1), USE.NAMES = FALSE), c(2L, 10L, 12L))
  delitos <- tablas$m3s2p13
  expect_identical(sum(delitos$TOTALCA1), 151L)
  expect_identical(sum(delitos$TOTALCA1[grepl("(00|999)$", delitos$TIPDELIT_E)]), 141L)
  # De una tabla que no las trae no se dice nada
  expect_length(avisos(cngmd(2021, "seguridad", "puestas a disposici\u00f3n", tabla = "m3s2p10")), 0)
  expect_match(
    avisos(cngmd(2021, "seguridad", "puestas a disposici\u00f3n", tabla = "m3s2p13")),
    "^En \"m3s2p13\", algunas claves de TIPDELIT_E vienen .* 20600 es la suma de 20601 a 20699[.]"
  )
})

test_that("se leen los temas de 2011 en CSV y en DBF", {
  censo_local()
  comision <- suppressMessages(cngmd(year = 2011, modulo = "ayuntamiento", tema = "comision"))
  expect_named(comision, c("act_ayun", "com_ayun", "com_tasu", "in_teasu", "ini_ayun"))
  expect_identical(comision[[1]], comision$act_ayun)
  expect_identical(comision$act_ayun$UBIC_GEO, c("01001", "06002", "14039"))
  expect_identical(comision$act_ayun$SES_CAB, c(3L, 5L, 8L))
  catalogos <- suppressMessages(cngmd(2011, "ayuntamiento", "comision", tabla = "catalogos"))
  expect_identical(catalogos$ubi_geo$UBIC_GEO, c("01001", "06002", "14039"))

  # Agua potable de 2011 solo se publica en DBF; es el unico tema de su modulo
  agua <- suppressMessages(cngmd(2011, "agua"))
  expect_named(agua, c("secc_i_td_m5_2011_admn_aps", "secc_i_tr_m5_2011", "secc_iii_td_m5_2011_agua_bloq"))
  expect_match(attr(agua, "fuente"), "/cngmd/2011/microdatos/agua_cngmd2011_dbf[.]zip$")
  expect_identical(names(agua$secc_i_tr_m5_2011), c("FOLIOMN_AP", "MUN_AGUAES", "TOM_UNIHAB", "PRESTA_MUN"))
  expect_identical(agua$secc_i_tr_m5_2011$FOLIOMN_AP, c("01001", "06002", "14039"))
  expect_equal(agua$secc_i_tr_m5_2011$TOM_UNIHAB, c(250000, 48000, 510000))
  expect_named(suppressMessages(cngmd(2011, "agua", tabla = "catalogos")), "cat_prest")
})

test_that("en el agua de 2011, la clave se llama folio y los acentos se reparan", {
  censo_local()
  agua <- suppressMessages(cngmd(2011, "agua"))
  # La clave guardada como numero queda como texto de 5 digitos
  expect_identical(agua$secc_iii_td_m5_2011_agua_bloq$FOLIOAGBLO, c("01001", "14039"))
  expect_identical(agua$secc_i_td_m5_2011_admn_aps$FOLIO_PRES, c("01001", "01001", "06002", "14039", "14039", "14120"))
  expect_identical(
    agua$secc_i_td_m5_2011_admn_aps$PRE_NOMBRE,
    c("COMISI\u00d3N DE AGUA POTABLE", "R\u00cdO L\u00c1ZARO C\u00c1RDENAS", "SISTEMA DE AGUA DE LA CA\u00d1ADA",
      "POZO VI\u00d1EDOS 21\u00b024\u00b410\u00b4\u00b4", "BOCA DEL T\u00daNEL", "CONCIENTIZACI\u00d3N")
  )
  # Sin otra palabra danada en su columna, una minuscula con acento no se toca
  expect_identical(agua$secc_i_td_m5_2011_admn_aps$PRE_RAZSOC[1], "COMIT\u00e9 DE AGUA")
  # `estado` filtra las tres tablas, sin mensaje de tablas sin clave
  expect_no_message(
    jalisco <- cngmd(2011, "agua", estado = "Jalisco"),
    message = "Sin clave"
  )
  expect_identical(vapply(jalisco, nrow, integer(1), USE.NAMES = FALSE), c(3L, 1L, 1L))
  expect_identical(jalisco$secc_i_td_m5_2011_admn_aps$FOLIO_PRES, c("14039", "14039", "14120"))
})

test_that("en el agua de 2021 y de 2023, `estado` filtra y la clave queda como texto", {
  censo_local()
  agua <- suppressMessages(cngmd(2021, "agua", "administracion_cngmd2021"))
  expect_named(agua, c("admncion", "admnlocs", "cuotafij"))
  expect_identical(agua$admncion$FOLIO, c("01001", "01002", "14039", "14120"))
  expect_identical(agua$cuotafij$FOLIO, c("29058", "29058", "14039"))
  # Marcas de no aplica, celda de solo espacios y numeros sin parte entera
  expect_identical(agua$admncion$TOM_MUN, c(5L, 1350L, NA, NA))
  expect_identical(agua$admncion$CON_EX_P, c(306.26, 0.5, 2468.87, 1176000))
  expect_identical(agua$admncion$C_FIJA_E, c(NA, NA, "CUOTA UNICA", NA))
  expect_identical(agua$admncion$TOTL_TOM, c("329552", "14473", "NSS", "510000"))
  # La tabla sin clave se devuelve completa, y el mensaje solo la nombra a ella
  expect_message(
    jalisco <- cngmd(2021, "agua", "administracion_cngmd2021", estado = "Jalisco"),
    "Sin clave geogr\u00e1fica, se devuelve completa: \"admnlocs\"[.] `estado`"
  )
  expect_identical(vapply(jalisco, nrow, integer(1), USE.NAMES = FALSE), c(2L, 2L, 1L))
  expect_identical(jalisco$admncion$FOLIO, c("14039", "14120"))

  expect_no_message(
    dos <- cngmd(2023, "agua", "administracion_cngmd2023", estado = c("Aguascalientes", "Chihuahua")),
    message = "Sin clave"
  )
  expect_identical(dos$admncion$MNPIO, c("01001", "01002"))
  expect_identical(dos$cuotafij$MNPIO, "08011")
})

test_that("las tablas de residuos de 2019 con coma decimal se leen como numeros", {
  censo_local()
  sitios <- suppressMessages(cngmd(2019, "residuos", "disp_final_rsu_cngmd2019", tabla = "secc_iii_td_m6_2019_sdfn_rsur"))
  expect_identical(sitios$LATITUD, c(21.85, 19.05, 20.69639))
  expect_identical(sitios$LONGITUD, c(-102.29, -104.31, -103.35))
  expect_identical(sitios$CTRL_KWH, c(0, 225236.74, 24000))
  expect_identical(sitios$VIDA_UTI, c(25, 3.5, 30))
  # Una columna de texto con un valor con coma no cambia
  expect_identical(sitios$SD_N_IN, c("SN", "29,800", "S/N"))
  expect_identical(sitios$FOLIO, c("01001", "06002", "14039"))
  # El diccionario del tema dice que contiene cada tabla
  indice <- suppressMessages(cngmd(2019, "residuos", "disp_final_rsu_cngmd2019", tabla = "indice"))
  expect_identical(indice$TABLA, c("secc_iii_td_m6_2019_orgn_rsur", "secc_iii_td_m6_2019_sdfn_rsur", "secc_iii_tr_m6_2019"))
  expect_identical(indice$CONTENIDO, c("Origen de los residuos", "Sitios de disposici\u00f3n final", "Principal"))
  # En la tabla del origen de los residuos, `estado` elige por el municipio
  # que informa (folio), no por la entidad de origen (cve_ent)
  origen <- suppressMessages(cngmd(2019, "residuos", "disp_final_rsu_cngmd2019", tabla = "secc_iii_td_m6_2019_orgn_rsur", estado = "01"))
  expect_identical(origen$FOLIO, c("01001", "01001"))
  expect_identical(origen$CVE_ENT, c("01", "32"))
})

test_that("un tema que el servidor no tiene se reporta como archivo no publicado", {
  censo_local()
  expect_error(
    suppressMessages(cngmd(2025, "ayuntamiento", "alcaldias")),
    "El INEGI no tiene publicado el archivo"
  )
})

# bases_importinegi() ---------------------------------------------------------------------

test_that("bases_importinegi() lista los temas del censo municipal", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  temas <- bases_importinegi("cngmd")
  expect_identical(nrow(temas), 508L)
  expect_identical(unique(temas$proyecto), "cngmd")
  expect_identical(unique(temas$cobertura), "nacional")
  y2025 <- bases_importinegi(proyecto = "cngmd", year = 2025)
  expect_identical(nrow(y2025), 130L)
  fila <- y2025[y2025$modulo == "ayuntamiento" & y2025$base == "ayuntamientos", ]
  expect_identical(fila$descripcion, "Ayuntamientos")
  expect_identical(fila$formato, "csv")
  expect_equal(fila$tamano_mb, 4.8)
  # `modulo`, `base` y `descripcion` son los valores que acepta cngmd()
  expect_identical(
    gobierno_elegir_tema("cngmd", 2025, fila$modulo, fila$base)$url,
    gobierno_elegir_tema("cngmd", 2025, fila$modulo, fila$descripcion)$url
  )
  # Los demas proyectos no cambian y no tienen modulo
  expect_identical(nrow(bases_importinegi("cpv_censo", 2020)), 5L)
  # La lista completa se comprueba en test-bases_importinegi.R
  expect_identical(unique(bases_importinegi()$proyecto), bases_proyectos())
  expect_error(bases_importinegi("censo_municipal"), "Proyectos disponibles: .*\"cngmd\"")
})
