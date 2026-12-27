# Las direcciones salen del registro real del paquete. Los archivos son las
# muestras de fixtures/censo (datos inventados con la forma de los archivos del
# INEGI; ver data-raw/muestras_censo.R), que el servidor local entrega para
# Colima (06), Nayarit (18) y el archivo nacional.

# ITER ---------------------------------------------------------------------------

test_that("cpv_censo() descarga el ITER de una entidad y devuelve solo localidades", {
  censo_local()
  expect_message(iter <- cpv_censo(2010, estado = "Colima"), "Descargando 06_colima_2010_iter_dbf.zip")
  expect_s3_class(iter, "data.frame")
  expect_identical(iter$LOC, c("0001", "0015", "0020", "0001"))
  expect_identical(iter$MUN, c("001", "001", "001", "002"))
  expect_identical(unique(iter$ENTIDAD), "06")
  expect_identical(rownames(iter), as.character(1:4))
  expect_match(attr(iter, "fuente"), "/contenidos/programas/ccpv/2010/microdatos/iter/06_colima_2010_iter_dbf\\.zip$")
})

test_that("cpv_censo() convierte los indicadores a numero y los datos reservados a NA", {
  censo_local()
  iter <- suppressMessages(cpv_censo(2010, estado = "Colima"))
  expect_type(iter$POBTOT, "integer")
  expect_identical(iter$POBTOT, c(240L, 3L, 7L, 400L))
  expect_identical(iter$POBMAS, c(119L, NA, NA, 195L))
  expect_type(iter$PROM_OCUP, "double")
  expect_identical(iter$PROM_OCUP, c(3.48, NA, NA, 3.70))
  # Las claves y los valores con ceros a la izquierda quedan como texto
  expect_type(iter$ENTIDAD, "character")
  expect_identical(iter$ALTITUD, c(20L, 15L, 40L, 490L))
  # Las coordenadas se conservan como texto
  expect_identical(iter$LONGITUD, c("1035752", "1035800", "1035910", "1034330"))
  # El texto de los DBF se entrega en UTF-8
  expect_identical(iter$NOM_LOC[1:3], c("Ciudad de Armer\u00eda", "El Para\u00edso", "Rinc\u00f3n de L\u00f3pez"))
  # La suma de las localidades es el total de la entidad: los agregados de
  # localidades de una y dos viviendas (9998 y 9999) no se cuentan dos veces
  expect_identical(sum(iter$POBTOT), 650L)
})

test_that("cpv_censo() filtra los niveles de agregacion del ITER", {
  censo_local()
  todos <- suppressMessages(cpv_censo(2010, estado = "Colima", nivel = "todos"))
  expect_identical(nrow(todos), 11L)
  expect_true(all(c("9998", "9999") %in% todos$LOC))

  entidad <- suppressMessages(cpv_censo(2010, estado = "Colima", nivel = "entidad"))
  expect_identical(entidad[, c("MUN", "LOC", "POBTOT")],
                   data.frame(MUN = "000", LOC = "0000", POBTOT = 650L))

  totales <- suppressMessages(cpv_censo(2010, estado = "Colima", nivel = c("municipio", "Entidad")))
  expect_identical(totales$MUN, c("000", "001", "002"))
  expect_identical(totales$POBTOT, c(650L, 250L, 400L))
})

test_that("cpv_censo() usa el archivo nacional por omision", {
  servidor <- censo_local()
  expect_message(iter <- cpv_censo(2010), "Descargando 00_nacional_2010_iter_dbf.zip \\(")
  expect_identical(descargas_censo(servidor), 1L)
  expect_identical(iter$ENTIDAD, c("06", "06", "06", "06", "18"))
  expect_identical(sum(iter$POBTOT), 750L)

  nacional <- suppressMessages(cpv_censo(2010, nivel = "nacional"))
  expect_identical(nacional[, c("ENTIDAD", "MUN", "LOC", "POBTOT")],
                   data.frame(ENTIDAD = "00", MUN = "000", LOC = "0000", POBTOT = 750L))
  entidades <- suppressMessages(cpv_censo(2010, estado = "nacional", nivel = "entidad"))
  expect_identical(entidades$ENTIDAD, c("06", "18"))
})

test_that("cpv_censo() combina varias entidades en una sola tabla", {
  servidor <- censo_local()
  mensajes <- testthat::capture_messages(iter <- cpv_censo(2010, estado = c("Nayarit", "col")))
  expect_match(mensajes[1], "Se descargar\u00e1n 2 archivos del INEGI \\([0-9.]+ [KM]B en total\\)")
  # Las dos descargas y, al final, un solo aviso de las filas que se quitaron de las dos
  expect_length(mensajes, 4)
  expect_match(mensajes[4], "^No indicaste `nivel`: se devuelven solo las localidades. Se quitaron 9 filas")
  expect_identical(descargas_censo(servidor), 2L)
  expect_identical(iter$ENTIDAD, c("18", "06", "06", "06", "06"))
  expect_length(attr(iter, "fuente"), 2)
  # Una entidad repetida se descarga una sola vez
  repetida <- suppressMessages(cpv_censo(2010, estado = c("Colima", "06", 6)))
  expect_identical(nrow(repetida), 4L)
  expect_identical(descargas_censo(servidor), 3L)
})

test_that("cpv_censo() avisa que filas quita cuando no se indica `nivel`", {
  censo_local()
  avisos <- function(...) {
    mensajes <- testthat::capture_messages(cpv_censo(...))
    sub("\n$", "", mensajes[grepl("`nivel`", mensajes)])
  }
  # El ITER de Colima tiene 11 filas: 4 localidades y 7 totales
  de_colima <- paste0(
    "No indicaste `nivel`: se devuelven solo las localidades. Se quitaron 7 filas que el INEGI publica en la base ",
    "\"iter\" de 2010: los totales por entidad, por municipio y de las localidades de una y de dos viviendas. ",
    "Para conservarlas usa nivel = \"todos\"."
  )
  expect_identical(avisos(2010, estado = "Colima"), de_colima)
  # El archivo nacional trae ademas el total del pais
  expect_match(avisos(2010), "los totales del pa\u00eds, por entidad, por municipio y de las localidades", fixed = TRUE)
  expect_identical(avisos(2010, "ageb", estado = "Colima"), paste0(
    "No indicaste `nivel`: se devuelven solo las manzanas. Se quitaron 5 filas que el INEGI publica en la base \"ageb\" ",
    "de 2010: los totales por entidad, por municipio, por localidad y por AGEB. Para conservarlas usa nivel = \"todos\"."
  ))
  # Con `nivel` no hay aviso, aunque sea el mismo que por omision
  for (nivel in list("localidad", "todos", c("entidad", "municipio"))) {
    expect_identical(avisos(2010, estado = "Colima", nivel = nivel), character(), info = nivel)
  }
  sin_aviso <- suppressMessages(cpv_censo(2010, estado = "Colima", nivel = "localidad"))
  expect_identical(suppressMessages(cpv_censo(2010, estado = "Colima")), sin_aviso)
  # Ni en las bases que no mezclan totales con detalle
  for (base in c("localidades", "entorno", "muestra")) {
    expect_identical(avisos(2010, base, estado = "Colima"), character(), info = base)
  }
})

test_that("cpv_censo() acepta el a\u00f1o como texto y otros censos", {
  censo_local()
  iter <- suppressMessages(cpv_censo("2000", estado = 18))
  expect_identical(iter$ENTIDAD, "18")
  expect_match(attr(iter, "fuente"), "/ccpv/2000/microdatos/iter/18_nayarit_2000_iter_dbf\\.zip$")
  iter <- suppressMessages(cpv_censo(1990, base = "ITER", estado = "NAY"))
  expect_match(attr(iter, "fuente"), "/ccpv/1990/microdatos/iter/18_nayarit_1990_iter_dbf\\.zip$")
})

# AGEB y manzana -----------------------------------------------------------------

test_that("cpv_censo() descarga los resultados por AGEB y manzana", {
  censo_local()
  manzanas <- suppressMessages(cpv_censo(2010, "ageb", estado = "Colima"))
  expect_identical(manzanas$AGEB, c("0012", "0012", "003A"))
  expect_identical(manzanas$MZA, c("001", "002", "001"))
  expect_identical(manzanas$POBTOT, c(150L, 100L, 150L))
  expect_identical(manzanas$POBMAS, c(72L, NA, 75L))
  # La ruta de Colima en el registro del INEGI trae una diagonal doble
  expect_match(attr(manzanas, "fuente"), "ageb_manzana//06_colima_2010_ageb_manzana_urbana_dbf\\.zip$")

  agebs <- suppressMessages(cpv_censo(2010, "ageb", estado = "Colima", nivel = "ageb"))
  expect_identical(agebs$AGEB, c("0012", "003A"))
  expect_identical(agebs$POBTOT, c(250L, 150L))
  niveles <- suppressMessages(cpv_censo(2010, "ageb", estado = "Colima", nivel = c("entidad", "municipio", "localidad")))
  expect_identical(niveles$POBTOT, c(640L, 400L, 400L))
  expect_identical(nrow(suppressMessages(cpv_censo(2010, "ageb", estado = "Colima", nivel = "todos"))), 8L)

  dos <- suppressMessages(cpv_censo(2010, "ageb", estado = c("Colima", "Nayarit")))
  expect_identical(dos$ENTIDAD, c("06", "06", "06", "18"))
  expect_identical(dos$AGEB[4], "0105")
})

test_that("cpv_censo() descarga Aguascalientes por omision en las bases sin archivo nacional y lo avisa", {
  servidor <- censo_local()
  mensajes <- testthat::capture_messages(manzanas <- cpv_censo(2010, "ageb"))
  expect_match(
    mensajes[1],
    "No indicaste `estado`: se descargan los datos de Aguascalientes. Para todo el pa\u00eds usa estado = \"nacional\" \\(32 archivos, 264 MB en total\\)."
  )
  expect_identical(descargas_censo(servidor), 1L)
  expect_identical(manzanas$ENTIDAD, "01")
  expect_identical(manzanas$MZA, "004")
  expect_match(attr(manzanas, "fuente"), "01_aguascalientes_2010_ageb_manzana_urbana_dbf\\.zip$")

  mensajes <- testthat::capture_messages(muestra <- cpv_censo(2010, "muestra"))
  expect_match(mensajes[1], "No indicaste `estado`: se descarga la muestra de Aguascalientes.*\\(32 archivos, 345 MB en total\\)")
  expect_identical(muestra$ENT, c("01", "01"))
  mensajes <- testthat::capture_messages(entorno <- cpv_censo(2010, "entorno"))
  expect_match(mensajes[1], "se descargan los datos de Aguascalientes")
  expect_identical(entorno$AGEB, "0230")

  # Las bases con archivo nacional lo descargan sin aviso
  mensajes <- testthat::capture_messages(cpv_censo(2010, "localidades"))
  expect_false(any(grepl("No indicaste", mensajes)))
})

test_that("con estado = \"nacional\", cpv_censo() combina las entidades si no hay archivo nacional", {
  servidor <- censo_local()
  registro <- registro_paquete()$archivos
  archivos <- poblacion_archivos("censo", 2010L, "ageb")
  registro <- registro[!registro_url(registro) %in% archivos$url[!archivos$clave %in% c("06", "18")], ]
  attr(registro, "generado") <- registro_generado()
  withr::local_options(importinegi.registro_archivos = registro)
  mensajes <- testthat::capture_messages(nacional <- cpv_censo(2010, "ageb", estado = "nacional"))
  expect_match(mensajes[1], "Se descargar\u00e1n 2 archivos del INEGI")
  expect_false(any(grepl("No indicaste `estado`", mensajes, fixed = TRUE)))
  expect_identical(descargas_censo(servidor), 2L)
  expect_identical(nacional$ENTIDAD, c("06", "06", "06", "18"))
  expect_identical(nacional, suppressMessages(cpv_censo(2010, "ageb", estado = c("Colima", "Nayarit"))))
})

# Muestra ------------------------------------------------------------------------

test_that("cpv_censo() descarga cada tabla de la muestra de 2010", {
  censo_local()
  personas <- suppressMessages(cpv_censo(2010, "muestra", estado = "Colima"))
  expect_named(personas, c("ENT", "MUN", "ID_VIV", "NUMPER", "SEXO", "EDAD", "ESCOLARI", "FACTOR"))
  expect_identical(nrow(personas), 3L)
  expect_identical(personas$ENT, rep("06", 3))
  expect_identical(personas$MUN, c("001", "002", "003"))
  # En la muestra, las respuestas con ceros a la izquierda pasan a numero;
  # los identificadores y las claves se conservan como texto
  expect_identical(personas$ESCOLARI, c(9L, 2L, 0L))
  expect_identical(personas$ID_VIV, c("06000000001", "06000000002", "06000000003"))
  expect_identical(personas$SEXO, c(1L, 3L, 1L))
  expect_identical(personas$FACTOR, c(12L, 12L, 9L))
  expect_identical(suppressMessages(cpv_censo(2010, "muestra", estado = "Colima", tabla = "Personas")), personas)

  viviendas <- suppressMessages(cpv_censo(2010, "muestra", estado = "Colima", tabla = "viviendas"))
  expect_named(viviendas, c("ENT", "MUN", "ID_VIV", "PISOS", "NUMPERS", "FACTOR"))
  expect_identical(nrow(viviendas), 2L)
  migrantes <- suppressMessages(cpv_censo(2010, "muestra", estado = "Colima", tabla = "migrantes"))
  expect_identical(migrantes$MPAIS, 221L)

  dos <- suppressMessages(cpv_censo(2010, "muestra", estado = c("Colima", "Nayarit"), tabla = "viviendas"))
  expect_identical(dos$ENT, c("06", "06", "18"))
})

test_that("cpv_censo() devuelve varias tablas de la muestra en una lista, con una descarga por entidad", {
  servidor <- censo_local()
  mensajes <- testthat::capture_messages(
    tablas <- cpv_censo(2010, "muestra", estado = "Colima", tabla = c("viviendas", "personas", "migrantes"))
  )
  expect_identical(descargas_censo(servidor), 1L)
  expect_identical(sum(grepl("^Descargando ", mensajes)), 1L)
  expect_false(any(grepl("Usando la copia local", mensajes)))
  expect_type(tablas, "list")
  expect_false(is.data.frame(tablas))
  expect_named(tablas, c("viviendas", "personas", "migrantes"))
  # Cada tabla es la misma que al pedirla sola
  for (nombre in names(tablas)) {
    sola <- suppressMessages(cpv_censo(2010, "muestra", estado = "Colima", tabla = nombre))
    expect_identical(tablas[[nombre]], sola, info = nombre)
  }
  expect_match(attr(tablas, "fuente"), "/ccpv/2010/microdatos/")
  expect_identical(attr(tablas$personas, "fuente"), attr(tablas, "fuente"))
  expect_false(any(file.exists(ruta_reintento(attr(tablas, "fuente")))))
  # Las tablas se unen con el identificador de la vivienda
  expect_true(all(tablas$viviendas$ID_VIV %in% tablas$personas$ID_VIV))

  # Varias entidades y varias tablas: una descarga por entidad
  antes <- descargas_censo(servidor)
  dos <- suppressMessages(cpv_censo(2010, "muestra", estado = c("Colima", "Nayarit"), tabla = c("viviendas", "personas")))
  expect_identical(descargas_censo(servidor) - antes, 2L)
  expect_identical(dos$viviendas$ENT, c("06", "06", "18"))
  expect_identical(unique(dos$personas$ENT), c("06", "18"))
  expect_length(attr(dos, "fuente"), 2L)
})

test_that("sin `tabla`, cpv_censo() descarga la primera tabla y avisa cuales son las demas", {
  censo_local()
  expect_message(
    personas <- cpv_censo(2010, "muestra", estado = "Colima"),
    "No indicaste `tabla`: se descarga \"personas\". Otras tablas de la base \"muestra\" de 2010: \"viviendas\", \"migrantes\".",
    fixed = TRUE
  )
  expect_s3_class(personas, "data.frame")
  expect_message(
    cpv_censo(2020, "entorno", estado = "Colima"),
    "No indicaste `tabla`: se descarga \"manzanas\". Otras tablas de la base \"entorno\" de 2020: \"vialidades\".",
    fixed = TRUE
  )
  # Con `tabla`, y en las bases de una sola tabla, no hay aviso
  mensajes <- testthat::capture_messages(cpv_censo(2010, "muestra", estado = "Colima", tabla = "personas"))
  expect_false(any(grepl("No indicaste", mensajes)))
  mensajes <- testthat::capture_messages(cpv_censo(1990, "muestra", estado = "Colima"))
  expect_false(any(grepl("No indicaste", mensajes)))
  mensajes <- testthat::capture_messages(cpv_censo(2010, "entorno", estado = "Colima"))
  expect_false(any(grepl("No indicaste", mensajes)))
  # Sin `estado` ni `tabla`: primero el aviso de la entidad y despues el de la tabla
  withr::local_options(importinegi.registro_archivos = registro_reducido("censo", 2010L, "muestra", c("01", "06")))
  mensajes <- testthat::capture_messages(try(cpv_censo(2010, "muestra"), silent = TRUE))
  expect_match(mensajes[1], "No indicaste `estado`: se descarga la muestra de Aguascalientes")
  expect_match(mensajes[2], "No indicaste `tabla`: se descarga \"personas\"")
})

test_that("cpv_censo() devuelve las dos tablas del entorno urbano 2020 en una lista", {
  servidor <- censo_local()
  entorno <- suppressMessages(cpv_censo(2020, "entorno", estado = "Colima", tabla = c("manzanas", "vialidades")))
  expect_identical(descargas_censo(servidor), 1L)
  expect_named(entorno, c("manzanas", "vialidades"))
  expect_identical(entorno$manzanas$MZA, c("001", "002"))
  expect_identical(entorno$vialidades$CVEVIAL, c("00012", "00013", "00099"))
})

test_that("si falla una tabla de varias, el archivo descargado se conserva para repetir la llamada", {
  servidor <- censo_local()
  local_mocked_bindings(poblacion_elegir_tabla = function(carpeta, formato, patron = NULL, tabla = NA_character_, archivo = NULL) {
    if (identical(tabla, "migrantes")) {
      detener("No se encontr\u00f3 la tabla \"migrantes\" en el archivo descargado.")
    }
    encontrados <- buscar_archivos(carpeta, extension = formato, exigir = TRUE)
    encontrados[grepl(patron, basename(encontrados), ignore.case = TRUE)][1]
  })
  error <- tryCatch(
    suppressMessages(cpv_censo(2010, "muestra", estado = "Colima", tabla = c("personas", "migrantes"))),
    error = conditionMessage
  )
  expect_match(error, "No se encontr\u00f3 la tabla \"migrantes\"")
  expect_match(error, "El archivo que ya se descarg\u00f3 se conserva durante esta sesi\u00f3n de R")
  expect_identical(descargas_censo(servidor), 1L)
  archivos <- poblacion_archivos("censo", 2010L, "muestra")
  guardado <- ruta_reintento(archivos$url[archivos$clave == "06"])
  expect_true(file.exists(guardado))
  # Al repetir, no se descarga de nuevo y el archivo se borra al terminar bien
  mensajes <- testthat::capture_messages(dos <- cpv_censo(2010, "muestra", estado = "Colima", tabla = c("personas", "viviendas")))
  expect_identical(descargas_censo(servidor), 1L)
  expect_true(any(grepl("Usando la copia local", mensajes)))
  expect_named(dos, c("personas", "viviendas"))
  expect_false(file.exists(guardado))
})

test_that("cpv_censo() reconoce las tablas de la muestra de 2000 y la tabla unica de 1990", {
  censo_local()
  personas <- suppressMessages(cpv_censo(2000, "muestra", estado = "Colima"))
  expect_identical(nrow(personas), 3L)
  expect_true("EDAD" %in% names(personas))
  viviendas <- suppressMessages(cpv_censo(2000, "muestra", estado = "Colima", tabla = "viviendas"))
  expect_true("PISOS" %in% names(viviendas))
  migrantes <- suppressMessages(cpv_censo(2000, "muestra", estado = "Colima", tabla = "migrantes"))
  expect_true("MPAIS" %in% names(migrantes))

  muestra <- suppressMessages(cpv_censo(1990, "muestra", estado = "Colima"))
  expect_identical(nrow(muestra), 3L)
  # Las claves que llegan como numero se completan con ceros
  expect_identical(muestra$ENT, rep("06", 3))
  expect_identical(muestra$MUN, c("001", "001", "010"))
  expect_error(cpv_censo(1990, "muestra", estado = "Colima", tabla = "personas"),
               "La base \"muestra\" de 1990 se publica en una sola tabla")
})

test_that("cpv_censo() valida los argumentos de la muestra", {
  censo_local()
  expect_error(cpv_censo(2010, "muestra", estado = "Colima", tabla = "hogares"),
               "`tabla = \"hogares\"` no es una opci\u00f3n v\u00e1lida.*\"personas\", \"viviendas\", \"migrantes\"")
  expect_error(cpv_censo(2010, "muestra", estado = "Colima", tabla = c("personas", "hogares")),
               "`tabla = \"hogares\"` no es una opci\u00f3n v\u00e1lida.*\"personas\", \"viviendas\", \"migrantes\"")
  expect_error(cpv_censo(2010, "muestra", estado = "Colima", tabla = character()),
               "`tabla` debe ser una o varias de estas opciones: \"personas\", \"viviendas\", \"migrantes\"")
  expect_error(cpv_censo(2010, "muestra", estado = "Colima", tabla = c("personas", NA)),
               "`tabla` debe ser una o varias de estas opciones")
  expect_error(cpv_censo(2010, "muestra", estado = "Colima", tabla = 2), "`tabla` debe ser una o varias de estas opciones")
  # En una base de una sola tabla, tampoco se aceptan varias
  expect_error(cpv_censo(2010, "iter", estado = "Colima", tabla = c("personas", "viviendas")),
               "`tabla` solo se usa con las bases \"muestra\" y \"entorno\"")
  expect_error(cpv_censo(2010, "muestra", estado = "Colima", nivel = "municipio"),
               "`nivel` solo se usa con las bases \"iter\" y \"ageb\"")
  expect_error(cpv_censo(2010, "iter", estado = "Colima", tabla = "personas"),
               "`tabla` solo se usa con las bases \"muestra\" y \"entorno\"; la base \"iter\" tiene una sola tabla")
  expect_error(cpv_censo(2010, "entorno", estado = "Colima", tabla = "vialidades"),
               "La base \"entorno\" de 2010 se publica en una sola tabla")
})

# Localidades y entorno urbano ---------------------------------------------------

test_that("cpv_censo() descarga los resultados sobre localidades", {
  censo_local()
  nacional <- suppressMessages(cpv_censo(2010, "localidades"))
  expect_identical(nacional$ENTIDAD, c("06", "06", "18"))
  expect_identical(nacional$NOM_LOC[3], "El Resbal\u00f3n")
  expect_identical(nacional$DIST_CAB, c(12L, NA, 8L))
  expect_identical(nacional$TIENDA, c(2L, NA, 1L))
  expect_match(attr(nacional, "fuente"), "cinco_mil_menos/resloc_nal_2010_dbf\\.zip$")

  # El archivo de Colima declara la pagina de codigos 850
  colima <- suppressMessages(cpv_censo(2010, "localidades", estado = "Colima"))
  expect_identical(colima$NOM_LOC, c("El Para\u00edso", "Rinc\u00f3n de L\u00f3pez"))
  expect_identical(colima$LOC, c("0015", "0020"))
})

test_that("cpv_censo() descarga los resultados sobre el entorno urbano", {
  censo_local()
  entorno <- suppressMessages(cpv_censo(2010, "entorno", estado = "Colima"))
  expect_named(entorno, c("ENT", "MUN", "LOC", "AGEB", "MZA", "CONJHAB", "RECUCALL_", "ALUMPUB_"))
  expect_identical(entorno$AGEB, c("0012", "0012", "003A"))
  expect_identical(entorno$MZA, c("001", "002", "001"))
  expect_identical(entorno$CONJHAB, c(3L, 3L, 1L))
})

# Validacion y errores -----------------------------------------------------------

test_that("cpv_censo() exige el a\u00f1o y distingue censos, conteos y encuestas", {
  expect_error(cpv_censo(), "Falta indicar el a\u00f1o en `year`.*1990, 2000, 2010, 2020")
  expect_error(cpv_censo(NULL), "Falta indicar el a\u00f1o")
  expect_error(cpv_censo(c(2000, 2010)), "Falta indicar el a\u00f1o en `year` \\(un solo valor\\)")
  expect_error(cpv_censo(1995), "`year = 1995` corresponde al Conteo de Poblaci\u00f3n y Vivienda, no al Censo")
  expect_error(cpv_censo(2005), "corresponde al Conteo")
  expect_error(cpv_censo(2015), "corresponde a la Encuesta Intercensal")
  expect_error(cpv_censo(1980), "`year = 1980` no est\u00e1 disponible")
  expect_error(cpv_censo("dos mil"), "no es un a\u00f1o")
  expect_error(cpv_censo(2010.5), "no es un a\u00f1o")
})

test_that("cpv_censo() valida la base y dice para que a\u00f1os existe", {
  expect_error(cpv_censo(2000, "ageb"), "La base \"ageb\" no existe para 2000.*2010.*Bases de 2000: \"iter\", \"muestra\"")
  expect_error(cpv_censo(1990, "entorno"), "La base \"entorno\" no existe para 1990")
  expect_error(cpv_censo(2010, "enoe"), "`base = \"enoe\"` no es una opci\u00f3n v\u00e1lida")
  expect_error(cpv_censo(2010, c("iter", "ageb")), "`base` debe ser el nombre de una base")
  expect_error(cpv_censo(2010, NA), "`base` debe ser el nombre de una base")
})

test_that("cpv_censo() valida la entidad y el nivel antes de descargar", {
  servidor <- censo_local()
  expect_error(cpv_censo(2010, estado = "Colimaa"), "No se reconoce la entidad.*Colima")
  expect_error(cpv_censo(2010, estado = 40), "no es una clave de entidad v\u00e1lida")
  expect_error(cpv_censo(2010, estado = c("nacional", "Colima")), "`estado = \"nacional\"` ya incluye a todas las entidades y no se combina con otras")
  expect_error(cpv_censo(2010, estado = character()),
               "`estado` debe ser una o varias entidades \\(nombre, abreviatura o clave\\) o \"nacional\"")
  expect_error(cpv_censo(2010, estado = "todas"),
               "`estado = \"todas\"` no es una entidad. Para todo el pa\u00eds usa `estado = \"nacional\"`")
  expect_error(cpv_censo(2010, estado = "Colima", nivel = "nacional"), "solo est\u00e1 en el archivo nacional")
  expect_error(cpv_censo(2010, estado = "Colima", nivel = "manzana"), "no es una opci\u00f3n v\u00e1lida para la base \"iter\"")
  expect_error(cpv_censo(2010, estado = "Colima", nivel = c("todos", "entidad")), "no es una opci\u00f3n v\u00e1lida")
  expect_error(cpv_censo(2010, estado = "Colima", nivel = 1), "`nivel` debe ser")
  expect_identical(descargas_censo(servidor), 0L)
})

test_that("cpv_censo() avisa cuando el INEGI no tiene el archivo o cambio su contenido", {
  censo_local()
  # Zacatecas: el servidor responde con la pagina de "no encontrado"
  expect_error(suppressMessages(cpv_censo(2010, estado = "Zacatecas")),
               "El INEGI no tiene publicado el archivo .*32_zacatecas_2010_iter_dbf\\.zip")
  # Aguascalientes: el zip trae dos tablas donde se espera una
  expect_error(suppressMessages(cpv_censo(2010, estado = "Aguascalientes")),
               "m\u00e1s de un archivo para la tabla de datos.*ITER_01DBF10")
  # Si una entidad falla, no se devuelve una tabla incompleta
  expect_error(suppressMessages(cpv_censo(2010, estado = c("Colima", "Zacatecas"))),
               "El INEGI no tiene publicado el archivo")
})

test_that("si falla una descarga de varios archivos, los ya descargados se conservan para repetirla", {
  servidor <- censo_local()
  expect_error(
    suppressMessages(cpv_censo(2010, estado = c("Colima", "Zacatecas"))),
    "El INEGI no tiene publicado el archivo .*32_zacatecas.* El archivo que ya se descarg\u00f3 se conserva durante esta sesi\u00f3n de R: si repites la llamada, solo se descargar\u00e1n los que faltan\\."
  )
  expect_identical(descargas_censo(servidor), 2L)
  conservado <- ruta_reintento(poblacion_archivos("censo", 2010L, "iter")$url[poblacion_archivos("censo", 2010L, "iter")$clave == "06"])
  expect_true(file.exists(conservado))

  # La siguiente llamada usa el archivo de Colima que ya estaba y, si termina
  # bien, borra los archivos de la carpeta temporal
  mensajes <- testthat::capture_messages(dos <- cpv_censo(2010, estado = c("Colima", "Nayarit")))
  expect_true(any(grepl("Usando la copia local de 06_colima_2010_iter_dbf.zip", mensajes)))
  expect_identical(descargas_censo(servidor), 3L)
  expect_identical(dos$ENTIDAD, c("06", "06", "06", "06", "18"))
  expect_false(file.exists(conservado))
  expect_false(any(file.exists(ruta_reintento(attr(dos, "fuente")))))

  # Con una sola entidad no se usa la carpeta temporal
  error <- tryCatch(suppressMessages(cpv_censo(2010, estado = "Zacatecas")), error = conditionMessage)
  expect_match(error, "El INEGI no tiene publicado el archivo")
  expect_false(grepl("se conserva", error))
})

test_that("cpv_censo() no deja archivos temporales y respeta la copia local", {
  censo_local()
  antes <- list.files(tempdir(), pattern = "^importinegi_")
  suppressMessages(cpv_censo(2010, estado = "Colima"))
  expect_identical(list.files(tempdir(), pattern = "^importinegi_"), antes)

  servidor <- censo_local()
  copia <- withr::local_tempdir()
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = copia)
  primera <- suppressMessages(cpv_censo(2010, estado = "Colima"))
  expect_message(segunda <- cpv_censo(2010, estado = "Colima"), "Usando la copia local")
  expect_identical(primera, segunda)
  expect_identical(descargas_censo(servidor), 1L)
  expect_true(file.exists(file.path(copia, "contenidos/programas/ccpv/2010/microdatos/iter/06_colima_2010_iter_dbf.zip")))
})

# Registro -----------------------------------------------------------------------

test_that("las reglas de cada base encuentran sus archivos en el registro del paquete", {
  esperado <- list(
    c(1990, "iter", 33), c(1990, "muestra", 32),
    c(2000, "iter", 33), c(2000, "muestra", 32),
    c(2010, "iter", 33), c(2010, "ageb", 32), c(2010, "muestra", 32),
    c(2010, "localidades", 33), c(2010, "entorno", 32),
    c(2020, "iter", 33), c(2020, "ageb", 32), c(2020, "muestra", 32),
    c(2020, "localidades", 33), c(2020, "entorno", 33)
  )
  for (caso in esperado) {
    archivos <- poblacion_archivos("censo", as.integer(caso[1]), caso[2])
    etiqueta <- paste(caso[1], caso[2])
    expect_identical(nrow(archivos), as.integer(caso[3]), info = etiqueta)
    expect_identical(setdiff(sprintf("%02d", 1:32), archivos$clave), character(), info = etiqueta)
    expect_identical("00" %in% archivos$clave, caso[3] == "33", info = etiqueta)
    expect_identical(anyDuplicated(archivos$url), 0L, info = etiqueta)
    formato <- if (caso[1] == "2020") "csv" else "dbf"
    expect_identical(unique(archivos$formato), formato, info = etiqueta)
    expect_true(all(grepl(paste0("/contenidos/programas/ccpv/", caso[1], "/microdatos/.+_", formato, "\\.zip$"), archivos$url)),
                info = etiqueta)
  }
  # Las bases de ejemplo del cuestionario basico (datos ficticios) no entran
  todas <- unlist(lapply(esperado, function(caso) poblacion_archivos("censo", as.integer(caso[1]), caso[2])$url))
  expect_false(any(grepl("ejemplo|dummy", todas, ignore.case = TRUE)))
  # Los archivos del Censo de Alojamientos de Asistencia Social, que el INEGI
  # publica junto con los del Censo 2020, son de otro proyecto y no entran en
  # ninguna base
  expect_false(any(grepl("/caas/", todas)))
})

test_that("cpv_censo() descarga el Censo 2020 en CSV desde las rutas del registro", {
  censo_local()
  iter <- suppressMessages(cpv_censo(2020, estado = "Colima"))
  expect_match(attr(iter, "fuente"), "/ccpv/2020/microdatos/iter/ITER_06_2020_csv\\.zip$")
  expect_identical(iter$LOC, c("0001", "0015", "0020", "0001"))
  expect_identical(iter$POBTOT, c(240L, 3L, 7L, 400L))
  expect_identical(iter$NOM_LOC[1], "Ciudad de Armer\u00eda")
  expect_identical(names(iter)[1], "ENTIDAD")
  nacional <- suppressMessages(cpv_censo(2020, nivel = "nacional"))
  expect_match(attr(nacional, "fuente"), "/ITER_NAL_2020_csv\\.zip$")
  expect_identical(nacional[, c("ENTIDAD", "MUN", "LOC", "POBTOT")],
                   data.frame(ENTIDAD = "00", MUN = "000", LOC = "0000", POBTOT = 750L))
})

test_that("cpv_censo() descarga las dos tablas del entorno urbano 2020", {
  censo_local()
  manzanas <- suppressMessages(cpv_censo(2020, "entorno", estado = "Colima"))
  expect_match(attr(manzanas, "fuente"), "/ccpv/2020/microdatos/ceu/Censo2020_CEU_col_csv\\.zip$")
  expect_identical(manzanas$MZA, c("001", "002"))
  expect_identical(manzanas$RECUCALL_, c(1L, 2L))
  expect_identical(suppressMessages(cpv_censo(2020, "entorno", estado = "Colima", tabla = "manzanas")), manzanas)
  vialidades <- suppressMessages(cpv_censo(2020, "entorno", estado = "Colima", tabla = "vialidades"))
  expect_named(vialidades, c("ENT", "MUN", "LOC", "AGEB", "MZA", "CVEVIAL", "TIPOVIAL", "BANQUETA"))
  expect_identical(vialidades$CVEVIAL, c("00012", "00013", "00099"))
  expect_error(cpv_censo(2020, "entorno", estado = "Colima", tabla = "personas"),
               "`tabla = \"personas\"` no es una opci\u00f3n v\u00e1lida.*\"manzanas\", \"vialidades\"")
})

# Bases de 2020 con la forma real de sus archivos (H-43): las muestras imitan
# lo que imprimio data-raw/fidelidad.R (familia poblacion_forma) con los
# archivos del INEGI.

test_that("cpv_censo() lee el AGEB de 2020: CSV con marca de UTF-8 y fin de linea de Windows", {
  censo_local()
  manzanas <- suppressMessages(cpv_censo(2020, "ageb", estado = "Colima"))
  expect_match(attr(manzanas, "fuente"), "/ccpv/2020/microdatos/ageb_manzana/RESAGEBURB_06_2020_csv\\.zip$")
  # La marca de UTF-8 no queda en el primer nombre ni el fin de linea en la ultima columna
  expect_named(manzanas, c("ENTIDAD", "NOM_ENT", "MUN", "NOM_MUN", "LOC", "NOM_LOC", "AGEB", "MZA",
                           "POBTOT", "POBFEM", "POBMAS", "REL_H_M", "PROM_HNV", "VIVTOT"))
  expect_identical(manzanas$VIVTOT, c(57L, 12L, 1L))
  # Por omision, solo las manzanas; las claves, como texto
  expect_identical(manzanas$MZA, c("001", "002", "003"))
  expect_identical(unique(manzanas$AGEB), "0123")
  expect_identical(unique(manzanas$ENTIDAD), "06")
  expect_identical(manzanas$NOM_LOC[1], "Ciudad de Armer\u00eda")
  # Datos reservados (*), no disponibles (N/D) y no aplicables (N/A): NA, y la columna es numero
  expect_identical(manzanas$POBFEM, c(101L, 20L, NA))
  expect_identical(manzanas$REL_H_M, c(98.02, 100, NA))
  expect_identical(manzanas$PROM_HNV, c(2.25, NA, NA))
  todos <- suppressMessages(cpv_censo(2020, "ageb", estado = "Colima", nivel = "todos"))
  expect_identical(nrow(todos), 7L)
  expect_identical(todos$POBTOT[1], 650L)
  ageb <- suppressMessages(cpv_censo(2020, "ageb", estado = "Colima", nivel = "ageb"))
  expect_identical(ageb$AGEB, "0123")
  expect_identical(ageb$MZA, "000")
  expect_identical(ageb$POBTOT, 242L)
})

test_that("cpv_censo() lee las tres tablas de la muestra de 2020", {
  servidor <- censo_local()
  mensajes <- testthat::capture_messages(personas <- cpv_censo(2020, "muestra", estado = "Colima"))
  expect_match(mensajes[1], "No indicaste `tabla`: se descarga \"personas\". Otras tablas de la base \"muestra\" de 2020: \"viviendas\", \"migrantes\".",
               fixed = TRUE)
  expect_match(attr(personas, "fuente"), "/ccpv/2020/microdatos/Censo2020_CA_col_csv\\.zip$")
  expect_identical(nrow(personas), 4L)
  # Los identificadores y las claves conservan sus ceros; el factor es numero
  expect_identical(personas$ID_VIV, c("060010000001", "060010000001", "060010000002", "060010000002"))
  expect_identical(personas$ID_PERSONA[1:2], c("06001000000100001", "06001000000100002"))
  expect_identical(unique(personas$ENT), "06")
  expect_identical(unique(personas$LOC50K), "0000")
  expect_identical(unique(personas$ESTRATO), "06-001-0000-06")
  expect_identical(unique(personas$UPM), "00001")
  expect_identical(personas$FACTOR, 3:6)
  expect_identical(personas$DIS_VER, c(1L, NA, NA, NA))
  # Las tres tablas de dos entidades, con una descarga por entidad
  antes <- descargas_censo(servidor)
  tablas <- suppressMessages(cpv_censo(2020, "muestra", estado = c("Colima", "Nayarit"),
                                       tabla = c("viviendas", "personas", "migrantes")))
  expect_equal(descargas_censo(servidor) - antes, 2)
  expect_named(tablas, c("viviendas", "personas", "migrantes"))
  expect_identical(vapply(tablas, nrow, integer(1)), c(viviendas = 3L, personas = 6L, migrantes = 2L))
  expect_identical(unique(tablas$personas$ENT), c("06", "18"))
  expect_true(all(tablas$personas$ID_VIV %in% tablas$viviendas$ID_VIV))
  expect_identical(tablas$migrantes$ID_MII, c("06001000000101", "18001000000101"))
  expect_true(all(is.na(tablas$migrantes$MFECRETA)))
  expect_length(attr(tablas, "fuente"), 2L)
})

test_that("cpv_censo() lee las localidades de 2020, de una entidad y de todo el pais", {
  censo_local()
  colima <- suppressMessages(cpv_censo(2020, "localidades", estado = "Colima"))
  expect_match(attr(colima, "fuente"), "/ccpv/2020/microdatos/cl/Censo2020_CL_col_csv\\.zip$")
  expect_named(colima, c("ENT", "MUN", "LOC", "TIPOLOC", "OTROTIPO_C", "DIS_TRANS", "AUTO", "ABASTECIM", "DRENAJE", "INTERNET"))
  expect_identical(colima$ENT, rep("06", 3))
  expect_identical(colima$MUN, rep("001", 3))
  expect_identical(colima$LOC, c("0003", "0005", "0015"))
  expect_identical(colima$TIPOLOC, c(99L, 1L, 1L))
  expect_identical(colima$AUTO, c(NA, 1L, 1L))
  expect_true(all(is.na(colima$OTROTIPO_C)))
  # Sin `estado`, el archivo nacional
  pais <- suppressMessages(cpv_censo(2020, "localidades"))
  expect_match(attr(pais, "fuente"), "/ccpv/2020/microdatos/cl/Censo2020_CL_eum_csv\\.zip$")
  expect_identical(pais$ENT, c("06", "06", "06", "18", "18"))
  expect_identical(pais$LOC, c("0003", "0005", "0015", "0002", "0007"))
})

test_that("cpv_censo() explica cuando el registro no incluye una base", {
  registro <- registro_paquete()$archivos[!(registro_paquete()$archivos$proyecto == "ccpv" & registro_paquete()$archivos$edicion %in% 2020L), ]
  attr(registro, "generado") <- "2026-11-11"
  withr::local_options(importinegi.registro_archivos = registro)
  expect_error(cpv_censo(2020), "El registro de bases de datos \\(2026-11-11\\) no incluye los archivos de los principales resultados por localidad \\(ITER\\) de 2020")
  expect_error(cpv_censo(2020, "muestra", estado = "Colima"), "no incluye los archivos de la muestra de 2020")
})

test_that("cpv_censo() lee archivos CSV de datos abiertos cuando el registro los incluye", {
  # Registro de prueba con una fila para el ITER 2020 de Colima. La forma del
  # archivo (carpetas conjunto_de_datos, diccionario_de_datos, catalogos y
  # metadatos) es la que describen otros usuarios; se confirmara con el INEGI.
  censo_local()
  registro <- registro_paquete()$archivos[0, ]
  registro[1:2, ] <- NA
  registro$proyecto <- "ccpv"
  registro$edicion <- 2020L
  registro$titulo <- "Bases de datos|Colima"
  registro$descripcion <- "Principales resultados por localidad (ITER)"
  registro$formato <- c("csv", "xlsx")
  registro$sufijo <- c("_csv.zip", ".xlsx")
  registro$tamano <- "1 KB"
  registro$bytes <- 1024
  registro$ruta <- "/programas/ccpv/2020/datosabiertos/iter/iter_06_cpv2020"
  attr(registro, "generado") <- "2099-01-01"
  withr::local_options(importinegi.registro_archivos = registro)

  iter <- suppressMessages(cpv_censo(2020, estado = "Colima"))
  expect_match(attr(iter, "fuente"), "/ccpv/2020/datosabiertos/iter/iter_06_cpv2020_csv\\.zip$")
  expect_named(iter, c("ENTIDAD", "NOM_ENT", "MUN", "NOM_MUN", "LOC", "NOM_LOC", "LONGITUD",
                       "ALTITUD", "POBTOT", "POBMAS", "PROM_OCUP", "VIVTOT"))
  expect_identical(iter$LOC, c("0001", "0015", "0020", "0001"))
  expect_identical(iter$POBTOT, c(240L, 3L, 7L, 400L))
  expect_identical(iter$POBMAS, c(119L, NA, NA, 195L))
  expect_identical(iter$NOM_LOC[1], "Ciudad de Armer\u00eda")
  expect_error(cpv_censo(2020, estado = "Nayarit"), "El registro de bases de datos no tiene el archivo de .* para: \"Nayarit\"")
  # Sin archivo nacional en el registro, "nacional" combina las entidades que
  # tiene (aqui, solo Colima) y, sin `estado`, se pide Aguascalientes
  expect_identical(suppressMessages(cpv_censo(2020, estado = "nacional")), iter)
  expect_error(suppressMessages(cpv_censo(2020)), "no tiene el archivo de .* para: \"Aguascalientes\"")
})

test_that("cpv_censo() descarga Aguascalientes por omision en el entorno urbano de 2020", {
  pedidos <- NULL
  local_mocked_bindings(poblacion_leer_entidades = function(seleccion, patron, tabla, ...) {
    pedidos <<- seleccion
    lapply(seleccion$clave, function(clave) data.frame(ENT = clave, MUN = "001", stringsAsFactors = FALSE))
  })
  mensajes <- testthat::capture_messages(entorno <- cpv_censo(2020, "entorno"))
  expect_identical(pedidos$clave, "01")
  expect_true(any(grepl(
    "No indicaste `estado`: se descargan los datos de Aguascalientes. Para todo el pa\u00eds usa estado = \"nacional\" (archivo nacional de 129 MB).",
    mensajes, fixed = TRUE
  )))
  expect_false(any(grepl("memoria", mensajes)))
  # todo el pais se pide con estado = "nacional", y entonces se avisa de la memoria
  mensajes <- testthat::capture_messages(entorno <- cpv_censo(2020, "entorno", estado = "nacional", tabla = "vialidades"))
  expect_identical(pedidos$clave, "00")
  expect_true(any(grepl(
    "Leer el entorno urbano de todo el pa\u00eds (129 MB comprimidos) puede requerir m\u00e1s memoria de la que tienen muchas computadoras",
    mensajes, fixed = TRUE
  )))
  expect_false(any(grepl("No indicaste `estado`", mensajes)))
  mensajes <- testthat::capture_messages(entorno <- cpv_censo(2020, "entorno", estado = c("Colima", "Nayarit")))
  expect_identical(pedidos$clave, c("06", "18"))
  expect_identical(entorno$ENT, c("06", "18"))
  expect_false(any(grepl("memoria", mensajes)))
})

test_that("la muestra nacional del Censo 2020 se arma con los archivos de las 32 entidades", {
  # El INEGI comprimio el archivo nacional con Deflate64, que utils::unzip() no
  # abre. El registro lo conserva, pero la funcion no lo usa.
  expect_identical(poblacion_zip_ilegibles(), "Censo2020_CA_eum_csv.zip")
  registro <- registro_inegi()
  expect_true(all(poblacion_zip_ilegibles() %in% basename(registro_url(registro))))
  archivos <- poblacion_archivos("censo", 2020L, "muestra")
  expect_identical(archivos$clave, sprintf("%02d", 1:32))
  expect_false(any(basename(archivos$url) %in% poblacion_zip_ilegibles()))
  expect_identical(poblacion_claves("nacional", archivos, "la muestra de 2020"), sprintf("%02d", 1:32))
  # Las demas bases con archivo nacional lo conservan
  expect_true("00" %in% poblacion_archivos("censo", 2020L, "iter")$clave)
  expect_true("00" %in% poblacion_archivos("censo", 2020L, "entorno")$clave)
  expect_true("00" %in% poblacion_archivos("intercensal", 2025L, "muestra")$clave)

  pedidos <- NULL
  local_mocked_bindings(poblacion_leer_entidades = function(seleccion, patron, tabla, ...) {
    pedidos <<- seleccion
    lapply(seleccion$clave, function(clave) data.frame(ENT = clave, FACTOR = "5", stringsAsFactors = FALSE))
  })
  mensajes <- testthat::capture_messages(pais <- cpv_censo(2020, "muestra", estado = "nacional", tabla = "migrantes"))
  expect_identical(pedidos$clave, sprintf("%02d", 1:32))
  expect_identical(pais$ENT, sprintf("%02d", 1:32))
  expect_identical(attr(pais, "fuente"), archivos$url)
  expect_true(any(grepl("Se descargar\u00e1n 32 archivos del INEGI (466 MB en total).", mensajes, fixed = TRUE)))
  expect_true(any(grepl("Leer esta muestra (466 MB comprimidos) puede requerir m\u00e1s memoria de la que tienen muchas computadoras.", mensajes, fixed = TRUE)))
  expect_false(any(grepl("Deflate64", mensajes)))
  # Con algunas entidades no hay aviso de memoria
  mensajes <- testthat::capture_messages(dos <- cpv_censo(2020, "muestra", estado = c("Colima", "Oaxaca"), tabla = "migrantes"))
  expect_identical(pedidos$clave, c("06", "20"))
  expect_false(any(grepl("memoria", mensajes)))
})

test_that("un zip en Deflate64 se reconoce antes de descomprimir y el error nombra el archivo del INEGI", {
  zip <- muestra("sig/capa_deflate64.zip")
  error <- tryCatch(poblacion_descomprimir(zip, "dbf", nombre = "Censo2020_CA_eum_csv.zip"), error = function(e) e)
  expect_s3_class(error, "importinegi_metodo_zip")
  expect_match(
    conditionMessage(error),
    "R no puede descomprimir \"2025_1_00_FM.dbf\" de Censo2020_CA_eum_csv.zip: el INEGI lo comprimi\u00f3 con Deflate64, un m\u00e9todo que utils::unzip\\(\\) no maneja\\."
  )
  # Solo se revisa lo que se va a extraer; un zip en Deflate pasa
  expect_true(poblacion_exigir_metodos(zip, posiciones = integer()))
  expect_error(poblacion_exigir_metodos(zip, posiciones = 2L, nombre = "x.zip"), class = "importinegi_metodo_zip")
  expect_true(poblacion_exigir_metodos(muestra("censo/iter2020_06.zip")))
  expect_true(poblacion_exigir_metodos(tempfile(fileext = ".zip")))
})

test_that("si el archivo nacional no se puede descomprimir, se leen los archivos por entidad", {
  metodo <- function() {
    stop(structure(
      class = c("importinegi_metodo_zip", "error", "condition"),
      list(message = "R no puede descomprimir \"Personas00.CSV\" de nacional.zip: el INEGI lo comprimi\u00f3 con Deflate64, un m\u00e9todo que utils::unzip() no maneja.", call = NULL)
    ))
  }
  pedidos <- list()
  local_mocked_bindings(poblacion_leer_entidades = function(seleccion, patron, tabla, ...) {
    pedidos[[length(pedidos) + 1]] <<- seleccion$clave
    if ("00" %in% seleccion$clave) {
      metodo()
    }
    lapply(seleccion$clave, function(clave) data.frame(CVE_ENT = clave, FACTOR = "5", stringsAsFactors = FALSE))
  })
  # La muestra de la Encuesta Intercensal 2025 tiene archivo nacional y por entidad
  mensajes <- testthat::capture_messages(pais <- cpv_intercensal(2025, estado = "nacional"))
  expect_identical(pedidos[[1]], "00")
  expect_identical(pedidos[[2]], sprintf("%02d", 1:32))
  expect_identical(pais$CVE_ENT, sprintf("%02d", 1:32))
  expect_length(attr(pais, "fuente"), 32)
  expect_true(any(grepl(
    "comprimi\u00f3 con Deflate64, un m\u00e9todo que utils::unzip() no maneja. En su lugar se descargan los 32 archivos por entidad (727 MB en total), que traen los mismos datos.",
    mensajes, fixed = TRUE
  )))
  # Sin archivos por entidad no hay con que sustituirlo: error que dice la causa.
  # La base "resultados" se lee con readxl, un paquete opcional: sin el, la
  # funcion se detiene antes, al pedirlo.
  if (requireNamespace("readxl", quietly = TRUE)) {
    expect_error(
      suppressMessages(cpv_intercensal(2025, "resultados")),
      "comprimi\u00f3 con Deflate64, un m\u00e9todo que utils::unzip\\(\\) no maneja\\. Puedes descomprimir el archivo con otro programa"
    )
  }
  # Con una entidad, el error es del archivo de esa entidad
  local_mocked_bindings(poblacion_leer_entidades = function(seleccion, patron, tabla, ...) metodo())
  expect_error(suppressMessages(cpv_censo(2020, "muestra", estado = "Colima")), "Puedes descomprimir el archivo con otro programa")
})
