# Nueva serie de la ENIGH: catalogo de tablas, validacion y lectura con el
# servidor local y las muestras de fixtures/enigh (ns*). Las muestras se
# generan con data-raw/muestras_enigh.R.

ediciones_ns <- c(2016L, 2018L, 2020L, 2022L, 2024L)
doce_tablas <- c("concentrado", "viviendas", "hogares", "poblacion", "trabajos", "ingresos", "gastohogar",
                 "gastopersona", "gastotarjetas", "erogaciones", "agro", "noagro")
diecisiete_tablas <- c(doce_tablas[1:6], "ingresos_jcf", doce_tablas[7:12], "agroproductos", "agroconsumo",
                       "agrogasto", "noagroimportes")

# Catalogo de tablas -----------------------------------------------------------

test_that("cada tabla de la Nueva serie esta en un archivo del registro, una por archivo", {
  archivos <- enigh_archivos("enigh_ns")
  expect_identical(sort(unique(archivos$year)), ediciones_ns)
  # Doce tablas en 2016 y 2018, y 17 desde 2020: 75 en total
  expect_identical(as.integer(table(archivos$year)), c(12L, 12L, 17L, 17L, 17L))
  expect_identical(nrow(archivos), 75L)
  expect_false(any(duplicated(archivos[c("year", "tabla")])))
  expect_identical(anyDuplicated(archivos$url), 0L)
  expect_true(all(archivos$formato == "dbf"))
  # El INEGI publica la serie en la carpeta de la Nueva construccion
  expect_identical(
    sub("^https?://[^/]+", "", archivos$url),
    paste0("/contenidos/programas/enigh/nc/", archivos$year, "/microdatos/enigh", archivos$year, "_ns_",
           archivos$nombre, "_dbf.zip")
  )
  # La tabla dentro del zip se llama como el archivo
  for (i in seq_len(nrow(archivos))) {
    expect_true(grepl(archivos$patron[i], archivos$nombre[i]), info = archivos$url[i])
  }
  # Ningun DBF del registro se queda sin tabla
  registro <- registro_inegi()
  dbf <- registro$proyecto == "enigh_ns" & registro$formato == "dbf"
  expect_identical(sum(dbf), 75L)
  expect_setequal(registro_url(registro)[dbf], archivos$url)
})

test_that("las tablas se llaman igual que en las otras series, aunque el INEGI renombro tres archivos", {
  archivos <- enigh_archivos("enigh_ns")
  for (year in c(2016, 2018)) {
    expect_identical(archivos$tabla[archivos$year == year], doce_tablas, info = year)
  }
  for (year in c(2020, 2022, 2024)) {
    expect_identical(archivos$tabla[archivos$year == year], diecisiete_tablas, info = year)
  }
  # Las doce primeras son las de la Nueva construccion de 2012 y 2014, en el mismo orden
  expect_identical(doce_tablas, enigh_archivos("enigh_nc", 2012)$tabla)
  expect_identical(doce_tablas, enigh_archivos("enigh_nc", 2014)$tabla)
  # Solo tres tablas no se llaman como el archivo del INEGI
  distintas <- unique(archivos[archivos$tabla != archivos$nombre, c("tabla", "nombre")])
  expect_identical(distintas$tabla, c("concentrado", "gastohogar", "gastopersona"))
  expect_identical(distintas$nombre, c("concentradohogar", "gastoshogar", "gastospersona"))
  expect_identical(enigh_nombres_inegi(), stats::setNames(distintas$tabla, distintas$nombre))
  # Ningun nombre del INEGI es tambien el nombre de una tabla del paquete
  expect_false(any(names(enigh_nombres_inegi()) %in% archivos$tabla))
})

test_that("el nombre corto de un archivo no lleva el prefijo de la serie", {
  expect_identical(
    enigh_nombre_archivo(c(
      "/programas/enigh/nc/2024/microdatos/enigh2024_ns_concentradohogar",
      "/programas/enigh/nc/2020/microdatos/enigh2020_ns_ingresos_jcf",
      "/programas/enigh/nc/2014/microdatos/NCV_Concentrado_2014_concil_2010",
      "/programas/enigh/tradicional/2006/microdatos/Tra_Hogares_2006_concil_2010"
    )),
    c("concentradohogar", "ingresos_jcf", "concentrado", "hogares")
  )
})

test_that("solo la tabla de gastos del hogar de la Nueva serie pasa del umbral de tabla grande", {
  umbral <- 30 * 1024^2
  archivos <- enigh_archivos("enigh_ns")
  expect_identical(archivos$tabla[archivos$bytes > umbral], rep("gastohogar", 5))
  expect_identical(archivos$year[archivos$bytes > umbral], ediciones_ns)
  # La que le sigue en tamaño, el concentrado, queda lejos del umbral
  expect_lt(max(archivos$bytes[archivos$tabla != "gastohogar"]), umbral * 0.6)
  expect_false(any(enigh_archivos("enigh_nc")$bytes > umbral))
  expect_false(any(enigh_archivos("enigh_tradicional")$bytes > umbral))
})

test_that("el descriptor de archivos de cada edicion se encuentra por su titulo", {
  withr::local_options(importinegi.base = NULL)
  descriptores <- vapply(ediciones_ns, function(year) enigh_descriptor("enigh_ns", year), character(1))
  expect_identical(
    descriptores,
    c(paste0("https://www.inegi.org.mx/app/biblioteca/ficha.html?upc=",
             c("702825091996", "702825188061", "889463901242", "889463910626")),
      "https://www.inegi.org.mx/contenidos/programas/enigh/nc/2024/microdatos/889463924494.pdf")
  )
})

# Validacion -------------------------------------------------------------------

test_that("enigh_ns() valida el a\u00f1o y remite a las otras series", {
  expect_error(
    enigh_ns(),
    "Falta indicar el a\u00f1o en `year` \\(un solo valor\\)\\. A\u00f1os disponibles en enigh_ns\\(\\): 2016, 2018, 2020, 2022, 2024\\."
  )
  expect_error(enigh_ns(c(2022, 2024)), "Falta indicar el a\u00f1o en `year`")
  expect_error(enigh_ns("dos mil"), "`year = \"dos mil\"` no es un a\u00f1o")
  # Un año sin levantamiento, sin mas explicacion
  expect_error(
    enigh_ns(2017),
    "`year = 2017` no est\u00e1 disponible\\. A\u00f1os disponibles en enigh_ns\\(\\): 2016, 2018, 2020, 2022, 2024\\. Registro consultado: [0-9-]{10}\\.$"
  )
  expect_error(enigh_ns(2026), "2024\\. Registro consultado: [0-9-]{10}\\.$")
  # Una edicion de las otras series
  expect_error(
    enigh_ns(2014),
    "2024\\. La Nueva serie empieza en 2016: la edici\u00f3n 2014 est\u00e1 en la Nueva construcci\u00f3n y en la serie tradicional, que se descargan con enigh_nc\\(\\) y enigh_tradicional\\(\\)\\. Registro consultado: [0-9-]{10}\\.$"
  )
  expect_error(
    enigh_ns(2006),
    "La Nueva serie empieza en 2016: la edici\u00f3n 2006 est\u00e1 en la serie tradicional, que se descarga con enigh_tradicional\\(\\)\\. Registro consultado: [0-9-]{10}\\.$"
  )
  expect_error(
    enigh_ns(2015),
    "La Nueva serie empieza en 2016: las ediciones anteriores se descargan con enigh_nc\\(\\) y enigh_tradicional\\(\\)\\. Registro consultado: [0-9-]{10}\\.$"
  )
  # El año tambien se acepta como texto
  expect_identical(enigh_validar_year("enigh_ns", "2024"), 2024L)
})

test_that("las otras dos funciones de la ENIGH remiten a enigh_ns() desde 2016", {
  nota <- "Desde 2016 el INEGI publica la ENIGH como Nueva serie, que se descarga con enigh_ns\\(\\)\\. Registro consultado: [0-9-]{10}\\.$"
  expect_error(enigh_nc(2016), nota)
  expect_error(enigh_nc(2024), nota)
  expect_error(enigh_tradicional(2016), nota)
  expect_error(enigh_tradicional(2022), nota)
})

test_that("enigh_ns() valida la tabla y dice en que ediciones existe", {
  expect_error(
    enigh_ns(2016, tabla = "salud"),
    "`tabla = \"salud\"` no es una tabla de la Nueva serie de la ENIGH\\. Tablas de enigh_ns\\(2016\\): \"concentrado\", \"viviendas\", "
  )
  expect_error(
    enigh_ns(2016, tabla = "ingresos_jcf"),
    "La tabla \"ingresos_jcf\" no existe en la edici\u00f3n 2016: existe en 2020, 2022 y 2024\\. Tablas de enigh_ns\\(2016\\)"
  )
  expect_error(enigh_ns(2018, tabla = "Noagro Importes"), "La tabla \"noagroimportes\" no existe en la edici\u00f3n 2018")
  expect_error(enigh_ns(2024, tabla = NULL), "`tabla` debe ser el nombre de una o varias tablas")
  expect_error(enigh_ns(2024, tabla = 3), "`tabla` debe ser el nombre de una o varias tablas")
  # Las tablas se aceptan con mayusculas, acentos y espacios
  expect_identical(
    enigh_validar_tabla("enigh_ns", 2024, c("Poblaci\u00f3n", "GASTO HOGAR", "ingresos jcf", "Ingresos_JCF", "noagro")),
    c("poblacion", "gastohogar", "ingresos_jcf", "noagro")
  )
  for (year in ediciones_ns) {
    propias <- enigh_archivos("enigh_ns", year)$tabla
    expect_identical(enigh_validar_tabla("enigh_ns", year, propias), propias, info = year)
  }
})

test_that("los nombres del INEGI no se aceptan: el error dice como se llama la tabla en el paquete", {
  servidor <- censo_local()
  expect_error(
    enigh_ns(2024, tabla = "concentradohogar"),
    "`tabla = \"concentradohogar\"` es el nombre que el INEGI da al archivo de esa tabla en la Nueva serie\\. En el paquete, esa tabla se llama \"concentrado\"\\. Tablas de enigh_ns\\(2024\\): \"concentrado\", "
  )
  expect_error(enigh_ns(2016, tabla = "gastoshogar"), "En el paquete, esa tabla se llama \"gastohogar\"\\.")
  expect_error(enigh_ns(2022, tabla = "Gastos Persona"), "`tabla = \"Gastos Persona\"` es el nombre .* se llama \"gastopersona\"\\.")
  # Tambien cuando se pide junto con otras tablas
  expect_error(
    enigh_ns(2020, tabla = c("hogares", "gastoshogar", "concentradohogar")),
    "se llama \"gastohogar\"\\. `tabla = \"concentradohogar\"` es el nombre .* se llama \"concentrado\"\\."
  )
  # Nada se descarga
  expect_identical(descargas_enigh(servidor), 0L)
  # En las otras series, donde el INEGI no usa esos nombres, el error es el de siempre
  expect_error(
    enigh_nc(2014, tabla = "concentradohogar"),
    "`tabla = \"concentradohogar\"` no es una tabla de la Nueva construcci\u00f3n de la ENIGH\\."
  )
  expect_error(enigh_tradicional(2014, tabla = "gastoshogar"), "no es una tabla de la serie tradicional de la ENIGH")
})

test_that("enigh_ns() valida `estado` antes de descargar y antes de avisar", {
  servidor <- censo_local()
  expect_error(enigh_ns(2024, estado = "Jalisko"), "Jalisco")
  expect_error(enigh_ns(2024, tabla = "poblacion", estado = 40), "no es una clave de entidad v\u00e1lida")
  expect_error(enigh_ns(2024, estado = NA), "`estado` debe ser una o varias entidades")
  expect_error(enigh_ns(2024, estado = c("nacional", "Jalisco")), "`estado = \"nacional\"` ya incluye a todas las entidades y no se combina con otras")
  expect_error(enigh_ns(2024, estado = "todas"), "`estado = \"todas\"` no es una entidad. Para todo el pa\u00eds usa")
  expect_error(enigh_ns(2024, estado = character()), "`estado` debe ser una o varias entidades")
  mensajes <- testthat::capture_messages(try(enigh_ns(2024, estado = "Jalisko"), silent = TRUE))
  expect_identical(mensajes, character())
  # Un texto vacio y una clave con decimales, en español
  expect_error(enigh_ns(2024, estado = ""), "No se reconoce la entidad `estado = \"\"`", fixed = TRUE)
  expect_error(enigh_ns(2024, estado = 9.5), "`estado = 9.5` no es una clave de entidad v\u00e1lida")
  expect_identical(descargas_enigh(servidor), 0L)
})

test_that("enigh_ns() dice que el valor de `estado` es una tabla", {
  servidor <- censo_local()
  # El segundo argumento es `estado`, como en enigh_tradicional() y enigh_nc()
  expect_error(
    enigh_ns(2024, "poblacion"),
    "`estado = \"poblacion\"` no es una entidad. \"poblacion\" es una tabla: escr\u00edbela con `tabla = \"poblacion\"`.",
    fixed = TRUE
  )
  expect_error(enigh_ns(2024, "Poblaci\u00f3n"), "\"poblacion\" es una tabla: escr\u00edbela con `tabla = \"poblacion\"`", fixed = TRUE)
  expect_error(enigh_ns(2024, "Ingresos JCF"), "escr\u00edbela con `tabla = \"ingresos_jcf\"`", fixed = TRUE)
  # Con el nombre que el INEGI da al archivo, la pista lleva el nombre del paquete
  expect_error(enigh_ns(2024, "gastoshogar"), "\"gastohogar\" es una tabla: escr\u00edbela con `tabla = \"gastohogar\"`", fixed = TRUE)
  # Una tabla de la serie que no existe en esa edicion tambien es una tabla
  expect_error(enigh_ns(2016, "agroproductos"), "escr\u00edbela con `tabla = \"agroproductos\"`", fixed = TRUE)
  expect_error(enigh_ns(2024, estado = c("Colima", "hogares")), "`estado = \"hogares\"` no es una entidad", fixed = TRUE)
  # Lo que no es entidad ni tabla conserva el error de siempre
  expect_error(enigh_ns(2024, "zzz"), "No se reconoce la entidad `estado = \"zzz\"`", fixed = TRUE)
  expect_error(enigh_ns(2024, "Jalisko"), "Jalisco")
  expect_identical(descargas_enigh(servidor), 0L)
  # Con el argumento con nombre, la tabla se descarga
  expect_identical(nrow(enigh_ns(2022, tabla = "poblacion")), 5L)
})

# Lectura ----------------------------------------------------------------------

test_that("enigh_ns() descarga el concentrado por omision y lo avisa", {
  servidor <- censo_local()
  mensajes <- testthat::capture_messages(concentrado <- enigh_ns(2024))
  aviso <- mensajes[grepl("No indicaste", mensajes)]
  expect_length(aviso, 1L)
  expect_identical(
    trimws(aviso),
    paste0(
      "No indicaste `tabla`: se descarga \"concentrado\", la tabla con una fila por hogar. ",
      "Otras tablas de enigh_ns(2024): \"viviendas\", \"hogares\", \"poblacion\", \"trabajos\", \"ingresos\", ",
      "\"ingresos_jcf\", \"gastohogar\", \"gastopersona\", \"gastotarjetas\", \"erogaciones\", \"agro\", \"noagro\", ",
      "\"agroproductos\", \"agroconsumo\", \"agrogasto\", \"noagroimportes\"."
    )
  )
  expect_false(any(grepl("es grande", mensajes)))
  expect_s3_class(concentrado, "data.frame")
  expect_identical(
    names(concentrado),
    c("FOLIOVIV", "FOLIOHOG", "UBICA_GEO", "TAM_LOC", "EST_SOCIO", "EST_DIS", "UPM", "FACTOR", "ING_COR",
      "AMBUL_SERV", "MEDIC_PROD")
  )
  expect_identical(nrow(concentrado), 5L)
  expect_identical(descargas_enigh(servidor), 1L)
  expect_identical(concentrado$FOLIOVIV, c("0100013605", "0600123401", "1400456702", "1460456703", "2600789104"))
  expect_identical(concentrado$FACTOR, c(270L, 195L, 1480L, 110L, 440L))
  expect_identical(concentrado$ING_COR, c(61250.8, 37990.1, 12400, 7015.5, 55120))
  expect_match(attr(concentrado, "fuente"), "/programas/enigh/nc/2024/microdatos/enigh2024_ns_concentradohogar_dbf[.]zip$")
  expect_match(attr(concentrado, "descriptor"), "/programas/enigh/nc/2024/microdatos/889463924494[.]pdf$")
  expect_null(attr(concentrado, "data_types"))

  # Si se escribe la tabla, no hay aviso; el resultado es el mismo
  mensajes <- testthat::capture_messages(escrita <- enigh_ns("2024", tabla = "Concentrado"))
  expect_false(any(grepl("No indicaste", mensajes)))
  expect_identical(escrita, concentrado)
  # Con `estado` y sin `tabla`, el aviso es el mismo
  expect_message(enigh_ns(2024, estado = "Colima"), "No indicaste `tabla`: se descarga \"concentrado\"")
})

test_that("los nombres quedan en mayusculas y las columnas conservan el tipo del INEGI", {
  censo_local()
  # 2016: el zip trae ademas una nota de texto, que no estorba
  concentrado <- enigh_ns(2016, tabla = "concentrado")
  expect_identical(
    vapply(concentrado, typeof, character(1)),
    c(FOLIOVIV = "character", FOLIOHOG = "character", UBICA_GEO = "character", AGEB = "character",
      TAM_LOC = "character", EST_SOCIO = "character", EST_DIS = "character", UPM = "character",
      FACTOR = "integer", CLASE_HOG = "character", ING_COR = "double", GASTO_MON = "double")
  )
  expect_identical(nrow(concentrado), 4L)
  # Las claves de texto conservan sus ceros a la izquierda
  expect_identical(concentrado$FOLIOVIV, c("0100013605", "0600123401", "1400456702", "1460456703"))
  expect_identical(concentrado$FOLIOHOG, c("1", "1", "1", "2"))
  expect_identical(concentrado$EST_DIS, c("002", "101", "235", "241"))
  expect_identical(concentrado$UPM, c("0000136", "0001234", "0004567", "0004567"))
  # El factor de 2016 y 2018 se declara con 8 digitos; el de 2020 en adelante, con 5
  expect_identical(concentrado$FACTOR, c(245L, 180L, 1310L, 96L))
  expect_identical(concentrado$ING_COR, c(48213.55, 30110, 9120.4, 0))
  # Un dato en blanco es NA; un cero es un cero
  expect_identical(concentrado$GASTO_MON, c(31077.02, 28990.5, NA, 4100))

  # En 2016 la ubicacion geografica tiene 9 caracteres y hay AGEB; desde 2018, 5 y sin AGEB
  expect_identical(concentrado$UBICA_GEO, c("010010000", "060020000", "140390000", "140940000"))
  expect_identical(concentrado$AGEB, rep("000-0", 4))
  de_2018 <- enigh_ns(2018, tabla = "concentrado")
  expect_identical(de_2018$UBICA_GEO, c("01001", "14039", "26030"))
  expect_false("AGEB" %in% names(de_2018))
  expect_identical(de_2018$FACTOR, c(250L, 1340L, 415L))
  expect_identical(typeof(enigh_ns(2020, tabla = "concentrado")$FACTOR), "integer")

  # Los dos primeros digitos del folio son la entidad, y coinciden con UBICA_GEO
  expect_identical(substr(concentrado$FOLIOVIV, 1, 2), substr(concentrado$UBICA_GEO, 1, 2))
  expect_identical(substr(de_2018$FOLIOVIV, 1, 2), substr(de_2018$UBICA_GEO, 1, 2))
})

test_that("los codigos de no especificado se conservan y los nombres recortados quedan como en el DBF", {
  censo_local()
  viviendas <- enigh_ns(2016, tabla = "viviendas")
  # De 2016 a 2022, dos nombres llegan recortados a 10 caracteres
  expect_identical(
    names(viviendas),
    c("FOLIOVIV", "TIPO_VIV", "ANTIGUEDAD", "ESTIM_PAGO", "COMBUSTIBL", "MEDIDOR_LU", "UBICA_GEO", "AGEB",
      "TAM_LOC", "EST_DIS", "UPM", "FACTOR")
  )
  # "&" en texto y -1 en numero son codigos del INEGI: no se convierten en NA
  expect_identical(viviendas$TIPO_VIV, c("1", "&", "2", "1"))
  expect_identical(viviendas$COMBUSTIBL, c("3", "3", "1", "&"))
  expect_identical(viviendas$ESTIM_PAGO, c(-1L, 2500L, NA, 1800L))
  expect_identical(viviendas$ANTIGUEDAD, c(35L, NA, 20L, 8L))
  expect_identical(viviendas$MEDIDOR_LU, c("1", "1", "2", NA))
  hogares <- enigh_ns(2016, tabla = "hogares")
  expect_identical(
    names(hogares),
    c("FOLIOVIV", "FOLIOHOG", "HUESPEDES", "NUM_PICKUP", "ANIO_PICKU", "NUM_CARRET", "ANIO_CARRE", "ACC_ALIM1")
  )
  expect_identical(hogares$ANIO_PICKU, c(NA, "98", NA, "&"))
  expect_identical(hogares$NUM_PICKUP, c(0L, 1L, 0L, -1L))
  expect_identical(hogares$ANIO_CARRE, c(NA, NA, "05", NA))
  de_2018 <- enigh_ns(2018, tabla = "viviendas")
  expect_true(all(c("COMBUSTIBL", "MEDIDOR_LU", "PROCAPTAR") %in% names(de_2018)))
  expect_identical(de_2018$PROCAPTAR, c("2", "&", "1"))

  # En 2024 el INEGI acorto esos nombres
  de_2024 <- enigh_ns(2024, tabla = c("viviendas", "hogares"))
  expect_true(all(c("COMBUS", "MEDID_LUZ") %in% names(de_2024$viviendas)))
  expect_false(any(c("COMBUSTIBL", "MEDIDOR_LU") %in% names(de_2024$viviendas)))
  expect_true(all(c("ANIO_PICK", "ANIO_CARRE") %in% names(de_2024$hogares)))
  expect_identical(de_2024$viviendas$TIPO_VIV, c("1", "1", "&", "2", "1"))
  expect_identical(de_2024$viviendas$ANTIGUEDAD, c(40L, 12L, NA, 25L, -1L))
  expect_identical(de_2024$hogares$ANIO_PICK, c("12", NA, NA, NA, "&"))
  # Un codigo -1 en una cantidad con decimales
  expect_identical(enigh_ns(2024, tabla = "concentrado")$MEDIC_PROD, c(0, 150.25, 0, -1, 80))
})

test_that("la clave de gasto tiene 4 caracteres hasta 2022 y 6 en 2024", {
  censo_local()
  expect_identical(enigh_ns(2022, tabla = "ingresos")$CLAVE, c("P032", "P001", "P009", "P001"))
  expect_identical(enigh_ns(2020, tabla = "ingresos_jcf")$CLAVE, c("P108", "P108"))
  gastos <- suppressMessages(enigh_ns(2024, tabla = "gastohogar"))
  expect_identical(gastos$CLAVE, c("011111", "045111", "011111", "072211", "011111", "181212"))
  expect_identical(gastos$MES_DIA, c("0914", NA, "1002", NA, "0921", NA))
  expect_identical(gastos$GASTO, c(151.2, 900, 77, NA, 210.4, 3300))
  expect_identical(gastos$GASTO_TRI, c(1971.43, 2655.74, 1003.97, 0, 2743.34, 9737.7))
})

test_that("varias tablas se devuelven en una lista, con una descarga por tabla", {
  servidor <- censo_local()
  tablas <- enigh_ns(2022, tabla = c("poblacion", "ingresos", "poblacion"))
  expect_type(tablas, "list")
  expect_false(is.data.frame(tablas))
  expect_named(tablas, c("poblacion", "ingresos"))
  expect_identical(descargas_enigh(servidor), 2L)
  expect_length(attr(tablas, "fuente"), 2L)
  expect_match(attr(tablas, "descriptor"), "ficha[.]html[?]upc=889463910626$")
  expect_identical(attr(tablas$ingresos, "descriptor"), attr(tablas, "descriptor"))
  expect_match(attr(tablas$ingresos, "fuente"), "/2022/microdatos/enigh2022_ns_ingresos_dbf[.]zip$")
  # Desde 2022, las tablas de personas traen la entidad, el diseño muestral y el factor
  expect_true(all(c("ENTIDAD", "EST_DIS", "UPM", "FACTOR") %in% names(tablas$poblacion)))
  expect_true(all(c("ENTIDAD", "EST_DIS", "UPM", "FACTOR") %in% names(tablas$ingresos)))
  expect_identical(tablas$poblacion$ENTIDAD, substr(tablas$poblacion$FOLIOVIV, 1, 2))
  expect_identical(tablas$ingresos$ENTIDAD, substr(tablas$ingresos$FOLIOVIV, 1, 2))
  expect_identical(tablas$ingresos$ING_TRI, c(7524.59, 26557.37, 1500.5, 42786.88))
})

test_that("el factor del concentrado se une a una tabla que no lo trae, como en la ayuda", {
  censo_local()
  tablas <- enigh_ns(year = 2020, tabla = c("concentrado", "poblacion"))
  expect_false("FACTOR" %in% names(tablas$poblacion))
  factores <- tablas$concentrado[, c("FOLIOVIV", "FOLIOHOG", "FACTOR")]
  personas <- merge(tablas$poblacion, factores, by = c("FOLIOVIV", "FOLIOHOG"))
  expect_identical(nrow(personas), nrow(tablas$poblacion))
  expect_identical(sum(personas$FACTOR), 260L + 260L + 1405L + 101L + 101L)
  expect_identical(tablas$poblacion$DISC_CAMIN, c("4", "4", "4", "2", "&"))
  # Hogares que representa la muestra de cada entidad
  concentrado <- enigh_ns(2024, tabla = "concentrado")
  expect_identical(
    c(tapply(concentrado$FACTOR, substr(concentrado$FOLIOVIV, 1, 2), sum)),
    c("01" = 270L, "06" = 195L, "14" = 1590L, "26" = 440L)
  )
})

# Entidades federativas --------------------------------------------------------

test_that("`estado` conserva las filas de la entidad, que se toma del folio de la vivienda", {
  servidor <- censo_local()
  completo <- enigh_ns(2024, tabla = "concentrado")
  jalisco <- enigh_ns(year = 2024, tabla = "concentrado", estado = "Jalisco")
  # El archivo es nacional: se descarga igual
  expect_identical(descargas_enigh(servidor), 2L)
  # Avisa que descarga el archivo nacional para conservar la entidad
  expect_message(
    enigh_ns(2024, tabla = "concentrado", estado = "Jalisco"),
    "El INEGI publica la tabla \"concentrado\" en un solo archivo nacional: se descarga ese archivo \\([0-9.]+ [KMG]B\\) y se conservan las filas de Jalisco\\."
  )
  expect_message(
    enigh_ns(2024, tabla = c("concentrado", "viviendas"), estado = c("Jalisco", "Colima")),
    "El INEGI publica estas tablas solo en archivos nacionales: se descargan esos archivos \\([0-9.]+ [KMG]B en total\\) y se conservan las filas de Jalisco, Colima\\."
  )
  sin_estado <- testthat::capture_messages(enigh_ns(2024, tabla = "concentrado"))
  expect_false(any(grepl("archivo nacional", sin_estado)))
  todo <- testthat::capture_messages(enigh_ns(2024, tabla = "concentrado", estado = "nacional"))
  expect_false(any(grepl("se conservan las filas", todo)))
  expect_s3_class(jalisco, "data.frame")
  expect_identical(names(jalisco), names(completo))
  # Una vivienda urbana y una rural de Jalisco
  expect_identical(jalisco$FOLIOVIV, c("1400456702", "1460456703"))
  expect_identical(jalisco$FACTOR, c(1480L, 110L))
  expect_identical(rownames(jalisco), c("1", "2"))
  expect_identical(vapply(jalisco, typeof, character(1)), vapply(completo, typeof, character(1)))
  # Los atributos son los de la tabla completa
  expect_identical(attr(jalisco, "fuente"), attr(completo, "fuente"))
  expect_identical(attr(jalisco, "descriptor"), attr(completo, "descriptor"))
  esperado <- completo[substr(completo$FOLIOVIV, 1, 2) == "14", ]
  rownames(esperado) <- NULL
  expect_equal(jalisco, esperado, ignore_attr = TRUE)

  # La entidad se escribe con su nombre, su abreviatura o su clave
  expect_identical(enigh_ns(2024, tabla = "concentrado", estado = "jal"), jalisco)
  expect_identical(enigh_ns(2024, tabla = "concentrado", estado = 14), jalisco)
  expect_identical(enigh_ns(2024, tabla = "concentrado", estado = "14"), jalisco)
  expect_identical(enigh_ns(2024, tabla = "concentrado", estado = "JALISCO"), jalisco)
  # Una clave de un digito no se confunde con el inicio de otra
  expect_identical(enigh_ns(2024, tabla = "concentrado", estado = 1)$FOLIOVIV, "0100013605")
  expect_identical(enigh_ns(2024, tabla = "concentrado", estado = "06")$FOLIOVIV, "0600123401")
  # Todo el pais
  expect_identical(enigh_ns(2024, tabla = "concentrado", estado = "nacional"), completo)
  expect_identical(enigh_ns(2024, tabla = "concentrado", estado = NULL), completo)
})

test_that("`estado` acepta varias entidades y se aplica a cada tabla", {
  censo_local()
  poblacion <- enigh_ns(year = 2022, tabla = "poblacion", estado = c("Jalisco", "Colima"))
  expect_identical(poblacion$FOLIOVIV, c("0600123401", "1400456702", "1400456702", "1460456703"))
  expect_identical(poblacion$ENTIDAD, c("06", "14", "14", "14"))
  expect_identical(enigh_ns(2022, tabla = "poblacion", estado = c("col", "jal", "col")), poblacion)
  expect_identical(enigh_ns(2022, tabla = "poblacion", estado = c(14, 6)), poblacion)

  # Una tabla sin la columna ENTIDAD se filtra igual: la entidad sale del folio
  tablas <- enigh_ns(2020, tabla = c("concentrado", "poblacion", "ingresos_jcf"), estado = "Jalisco")
  expect_named(tablas, c("concentrado", "poblacion", "ingresos_jcf"))
  expect_false(any(c("ENTIDAD", "ENT") %in% unlist(lapply(tablas, names))))
  expect_identical(vapply(tablas, nrow, integer(1)), c(concentrado = 2L, poblacion = 3L, ingresos_jcf = 2L))
  expect_true(all(substr(unlist(lapply(tablas, `[[`, "FOLIOVIV")), 1, 2) == "14"))
  expect_length(attr(tablas, "fuente"), 3L)
  expect_match(attr(tablas, "descriptor"), "ficha[.]html[?]upc=889463901242$")
  expect_match(attr(tablas$poblacion, "fuente"), "enigh2020_ns_poblacion_dbf[.]zip$")
  # Las personas de Jalisco con el factor de su hogar
  personas <- merge(tablas$poblacion, tablas$concentrado[, c("FOLIOVIV", "FOLIOHOG", "FACTOR")], by = c("FOLIOVIV", "FOLIOHOG"))
  expect_identical(sum(personas$FACTOR), 1405L + 101L + 101L)
})

test_that("una entidad sin filas en la tabla devuelve la tabla vacia, con sus columnas", {
  censo_local()
  completa <- enigh_ns(2020, tabla = "ingresos_jcf")
  vacia <- enigh_ns(2020, tabla = "ingresos_jcf", estado = "Sonora")
  expect_identical(nrow(vacia), 0L)
  expect_identical(names(vacia), names(completa))
  expect_identical(vapply(vacia, typeof, character(1)), vapply(completa, typeof, character(1)))
  expect_identical(attr(vacia, "fuente"), attr(completa, "fuente"))
  # Sonora si esta en el concentrado de 2018
  expect_identical(enigh_ns(2018, tabla = "concentrado", estado = "son")$FOLIOVIV, "2600789104")
})

test_that("enigh_filtrar_entidades() usa los dos primeros digitos del folio y exige que exista", {
  datos <- data.frame(
    FOLIOVIV = c("0100013605", "1400456702", NA, "1460456703", "0140000001"), X = 1:5, stringsAsFactors = FALSE
  )
  expect_identical(enigh_filtrar_entidades(datos, "14")$X, c(2L, 4L))
  expect_identical(enigh_filtrar_entidades(datos, c("01", "14"))$X, c(1L, 2L, 4L, 5L))
  expect_identical(nrow(enigh_filtrar_entidades(datos, "32")), 0L)
  expect_identical(rownames(enigh_filtrar_entidades(datos, "14")), c("1", "2"))
  # Sin FOLIOVIV, la entidad no se toma del folio del hogar: hace falta la
  # entidad de cada hogar (ver las pruebas de enigh_tradicional())
  expect_error(
    enigh_filtrar_entidades(data.frame(FOLIO = "1400456702"), "14"),
    "La tabla no tiene el folio de la vivienda \\(FOLIOVIV\\) ni el del hogar \\(FOLIO\\), as\u00ed que `estado` no puede elegir sus filas"
  )
  expect_error(
    enigh_filtrar_entidades(data.frame(X = 1), "14", referencia = c("19980110010" = "01")),
    "no puede elegir sus filas. Columnas: \"X\""
  )
})

# Tabla grande -----------------------------------------------------------------

test_that("enigh_ns() avisa antes de descargar la tabla de gastos del hogar", {
  servidor <- censo_local()
  mensajes <- testthat::capture_messages(gastos <- enigh_ns(2024, tabla = "gastohogar"))
  aviso <- mensajes[grepl("es grande", mensajes)]
  expect_length(aviso, 1L)
  expect_identical(
    trimws(aviso),
    paste0(
      "La tabla \"gastohogar\" es grande: su descarga pesa 58 MB y tiene varios millones de filas. ",
      "Leerla puede tardar: la tabla ocupa de 0.8 a 1.2 GB de memoria y, mientras se lee, R usa hasta 3 GB."
    )
  )
  # El aviso llega antes que la descarga
  expect_lt(which(grepl("es grande", mensajes)), which(grepl("enigh2024_ns_gastoshogar_dbf[.]zip", mensajes))[1])
  expect_identical(nrow(gastos), 6L)
  expect_match(attr(gastos, "fuente"), "enigh2024_ns_gastoshogar_dbf[.]zip$")

  # `estado` no evita la descarga, y el aviso lo dice
  mensajes <- testthat::capture_messages(de_sonora <- enigh_ns(2024, tabla = "gastohogar", estado = "Sonora"))
  aviso <- mensajes[grepl("es grande", mensajes)]
  expect_match(
    aviso,
    "R usa hasta 3 GB\\. `estado` no lo evita: las filas se eligen despu\u00e9s de leer el archivo nacional\\."
  )
  expect_identical(de_sonora$CLAVE, c("011111", "181212"))
  expect_identical(de_sonora$ENTIDAD, c("26", "26"))
  expect_identical(descargas_enigh(servidor), 2L)

  # Solo se avisa de la tabla grande, tambien cuando se piden varias
  mensajes <- testthat::capture_messages(enigh_ns(2024, tabla = c("hogares", "gastohogar", "viviendas")))
  expect_identical(sum(grepl("es grande", mensajes)), 1L)
  expect_match(mensajes[grepl("es grande", mensajes)], "^La tabla \"gastohogar\" es grande")
  mensajes <- testthat::capture_messages(enigh_ns(2024, tabla = c("hogares", "viviendas")))
  expect_false(any(grepl("es grande", mensajes)))
})

test_that("el aviso de tabla grande dice lo que pesa cada edicion y no aparece en las otras series", {
  for (year in ediciones_ns) {
    plan <- enigh_archivos("enigh_ns", year)
    mensajes <- testthat::capture_messages(enigh_avisar_grande(plan))
    expect_length(mensajes, 1L)
    peso <- tamano_texto(plan$bytes[plan$tabla == "gastohogar"])
    expect_match(mensajes, paste0("La tabla \"gastohogar\" es grande: su descarga pesa ", peso, " y tiene"), fixed = TRUE)
  }
  expect_identical(
    vapply(ediciones_ns, function(year) {
      plan <- enigh_archivos("enigh_ns", year)
      tamano_texto(plan$bytes[plan$tabla == "gastohogar"])
    }, character(1)),
    c("43 MB", "39 MB", "44 MB", "53 MB", "58 MB")
  )
  expect_silent(enigh_avisar_grande(enigh_archivos("enigh_nc")))
  expect_silent(enigh_avisar_grande(enigh_archivos("enigh_tradicional")))
  # Una tabla sin tamaño en el registro no provoca el aviso
  plan <- enigh_archivos("enigh_ns", 2024)
  plan$bytes <- NA_real_
  expect_silent(enigh_avisar_grande(plan))
})

# Errores de descarga y del registro -------------------------------------------

test_that("enigh_ns() explica cuando el archivo no trae la tabla o no existe", {
  censo_local()
  expect_error(
    enigh_ns(2024, tabla = "gastotarjetas"),
    "El archivo enigh2024_ns_gastotarjetas_dbf.zip no contiene la tabla \"gastotarjetas\" con el nombre que se esperaba\\. Tablas que contiene: \"otra_tabla.dbf\""
  )
  # El servidor local no tiene los ingresos de 2024
  expect_error(enigh_ns(2024, tabla = "ingresos"), "El INEGI no tiene publicado el archivo")
  # Si falla una tabla de varias, las ya descargadas se conservan para repetir la llamada
  expect_error(
    suppressMessages(enigh_ns(2024, tabla = c("hogares", "ingresos"))),
    "El INEGI no tiene publicado el archivo .*El archivo que ya se descarg\u00f3 se conserva"
  )
  mensajes <- testthat::capture_messages(dos <- enigh_ns(2024, tabla = c("hogares", "viviendas"), estado = "Colima"))
  expect_true(any(grepl("Usando la copia local de enigh2024_ns_hogares_dbf.zip", mensajes, fixed = TRUE)))
  expect_named(dos, c("hogares", "viviendas"))
  expect_identical(dos$hogares$FOLIOVIV, "0600123401")
  expect_identical(dos$viviendas$FOLIOVIV, "0600123401")
})

test_that("una tabla cuyo archivo falta en el registro deja de ofrecerse", {
  registro <- registro_paquete()$archivos
  falta <- registro$proyecto == "enigh_ns" & registro$edicion == 2024 & registro$formato == "dbf" &
    grepl("_ns_concentradohogar$", registro$ruta)
  expect_identical(sum(falta), 1L)
  recortado <- registro[!falta, ]
  attr(recortado, "generado") <- registro_generado()
  withr::local_options(importinegi.registro_archivos = recortado, importinegi.base = "http://127.0.0.1:9")
  archivos <- enigh_archivos("enigh_ns", 2024)
  expect_false("concentrado" %in% archivos$tabla)
  expect_identical(nrow(archivos), 16L)
  expect_error(
    enigh_ns(2024),
    "La tabla \"concentrado\" no existe en la edici\u00f3n 2024: existe en 2016, 2018, 2020 y 2022"
  )
})

test_that("bases_importinegi() lista las cinco ediciones de la Nueva serie de la ENIGH", {
  withr::local_options(importinegi.registro_archivos = NULL)
  ediciones <- bases_importinegi("enigh_ns")
  expect_identical(nrow(ediciones), 5L)
  expect_identical(ediciones$year, ediciones_ns)
  expect_identical(unique(ediciones$proyecto), "enigh_ns")
  expect_identical(unique(ediciones$base), "microdatos")
  expect_identical(unique(ediciones$cobertura), "nacional")
  expect_identical(ediciones$formato, rep("dbf", 5))
  expect_identical(
    ediciones$descripcion[5],
    "Encuesta Nacional de Ingresos y Gastos de los Hogares 2024, Nueva serie"
  )
  expect_identical(ediciones$tablas[1], paste(doce_tablas, collapse = ", "))
  expect_identical(ediciones$tablas[2], ediciones$tablas[1])
  expect_identical(ediciones$tablas[5], paste(diecisiete_tablas, collapse = ", "))
  # La primera tabla de la lista es la que se descarga por omision
  expect_true(all(startsWith(ediciones$tablas, paste0(formals(enigh_ns)$tabla, ", "))))
  # Cada edicion pesa lo que suman sus 12 o 17 archivos
  expect_identical(ediciones$tamano_mb, c(76.4, 71.2, 84.7, 95.5, 101.4))
  # En ningun año coinciden dos series de la ENIGH con la Nueva serie
  todas <- bases_importinegi(c("enigh_tradicional", "enigh_nc", "enigh_ns"))
  expect_identical(nrow(todas), 15L + 4L + 5L)
  expect_identical(unique(todas$proyecto[todas$year >= 2016]), "enigh_ns")
})
