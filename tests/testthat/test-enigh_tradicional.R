# enigh_tradicional(): serie tradicional de la ENIGH, 1984 a 2014.
# Las pruebas usan las muestras de fixtures/enigh (data-raw/muestras_enigh.R),
# que imitan la forma de los zip del INEGI, y el servidor local.

ediciones_tradicional <- c(1984L, 1989L, 1992L, 1994L, 1996L, 1998L, 2000L, 2002L, 2004L, 2005L,
                           2006L, 2008L, 2010L, 2012L, 2014L)

# Nombre de los DBF que trae cada zip del INEGI, por edicion y nombre corto del
# archivo, como estaban el 22 de noviembre de 2026 (indice de los 106 zip).
contenido_inegi <- function() {
  basico <- function(poblacion, concentrado, gastos = "gastos") {
    list(hogares = "hogares", poblacion = poblacion, gastos = gastos, nomon = "nomon",
         ingresos = "ingresos", concen = concentrado)
  }
  con_sufijo <- function(year, tablas, sin_dbf = character()) {
    stats::setNames(
      lapply(tablas, function(tabla) {
        paste0("tra_", tabla, "_", year, "_concil_2010", if (tabla %in% sin_dbf) "" else "_dbf")
      }),
      tablas
    )
  }
  doce <- c("hogares", "poblacion", "trabajos", "erogaciones", "gastohogar", "gastopersona",
            "gastotarjetas", "ingresos", "agropecuario", "noagropecuario", "concentrado")
  list(
    "1984" = basico("POBLA84", "CONCE84"),
    "1989" = basico("POBLA89", "CONCE89"),
    "1992" = basico("POBLA92", "concen"),
    "1994" = basico("POBLA94", "concen", c("gastos94", "eroga94")),
    "1996" = basico("POBLA96", "concen", c("gastos96", "eroga96")),
    "1998" = basico("POBLA98", "concen", c("gastos98", "eroga98")),
    "2000" = basico("pobla", "concen", c("eroga", "gastos")),
    "2002" = basico("POBLA02", "concen", c("gastos", "eroga")),
    "2004" = basico("POBLA04", "concen", c("gastos", "eroga")),
    "2005" = basico("pobla", "concen", c("gastos", "eroga")),
    "2006" = list(hogares = "Hogares", poblacion = "Pobla06", gastos = c("Eroga", "Gastos"),
                  nomonetario = "Nomon", ingresos = "Ingresos", concentrado = "concen"),
    "2008" = list(
      hogares = "Tra_Hogares_2008_concil_2010_DBF", poblacion = c("Pobla08", "Trabajos"),
      tarjetas = "G_tarje", gastos = c("G_educa", "Gastos", "Eroga", "G_diario"),
      nomonetario = "Tra_Nomonetario_2008_concil_2010_DBF", ingresos = "Tra_Ingresos_2008_concil_2010_DBF",
      negocios = c("Noagro", "Agro"), concentrado = "Tra_Concentrado_2008_concil_2010_DBF"
    ),
    "2010" = list(
      hogares = "Tra_Hogares_2010_concil_2010_DBF", poblacion = c("Trabajos", "Poblacion"),
      tarjetas = "Tra_Tarjetas_2010_concil_2010_DBF",
      gastos = c("G_educa", "G_recibo", "Gastos", "Eroga", "G_costo", "G_diario"),
      nomonetario = "Tra_Nomonetario_2010_concil_2010_DBF", ingresos = "Tra_Ingresos_2010_concil_2010_DBF",
      negocios = c("Noagro", "Agro"), concentrado = "Tra_Concentrado_2010_concil_2010_DBF"
    ),
    "2012" = c(list(viviendas = "tra_viviendas_2012_concil_2010"), con_sufijo(2012, doce, "concentrado")),
    "2014" = c(list(vivi = "tra_vivi_2014_concil_2010"), con_sufijo(2014, doce, "concentrado"))
  )
}

test_that("el registro tiene un archivo para cada tabla de cada edicion", {
  withr::local_options(importinegi.registro_archivos = NULL)
  curadas <- enigh_tablas("enigh_tradicional")
  archivos <- enigh_archivos("enigh_tradicional")
  expect_identical(nrow(curadas), 126L)
  expect_identical(nrow(archivos), nrow(curadas))
  expect_identical(anyDuplicated(curadas[, c("tabla", "year")]), 0L)
  expect_identical(sort(unique(archivos$year)), ediciones_tradicional)
  expect_identical(
    as.integer(table(archivos$year)),
    c(6L, 6L, 6L, 7L, 7L, 7L, 7L, 7L, 7L, 7L, 7L, 13L, 15L, 12L, 12L)
  )
  expect_false(anyNA(archivos$url))
  expect_true(all(grepl("/programas/enigh/tradicional/[0-9]{4}/microdatos/[^/]+_dbf[.]zip$", archivos$url)))
  # 126 tablas en 106 archivos: varias tablas vienen juntas en un zip
  expect_identical(length(unique(archivos$url)), 106L)
  expect_true(all(archivos$bytes > 0))
  # El concentrado existe en todas las ediciones y va primero
  expect_true(all(tapply(archivos$tabla, archivos$year, function(tablas) tablas[1]) == "concentrado"))
})

test_that("cada tabla se reconoce en el zip del INEGI por el nombre de su DBF", {
  withr::local_options(importinegi.registro_archivos = NULL)
  archivos <- enigh_archivos("enigh_tradicional")
  contenido <- contenido_inegi()
  expect_identical(names(contenido), as.character(ediciones_tradicional))
  elegidos <- vapply(seq_len(nrow(archivos)), function(i) {
    dentro <- tolower(contenido[[as.character(archivos$year[i])]][[archivos$nombre[i]]])
    hallados <- grep(archivos$patron[i], dentro, value = TRUE)
    if (length(hallados) == 1) hallados else NA_character_
  }, character(1))
  expect_false(anyNA(elegidos), info = paste(archivos$year[is.na(elegidos)], archivos$tabla[is.na(elegidos)], collapse = "; "))
  # Dos tablas de una edicion nunca eligen el mismo DBF
  expect_identical(anyDuplicated(data.frame(archivos$year, archivos$nombre, elegidos)), 0L)
  # Todos los DBF del INEGI corresponden a una tabla
  expect_identical(length(elegidos), length(unlist(contenido)))
  elegido <- function(year, tabla) elegidos[archivos$year == year & archivos$tabla == tabla]
  expect_identical(elegido(1984, "concentrado"), "conce84")
  expect_identical(elegido(1994, "gastos"), "gastos94")
  expect_identical(elegido(1994, "erogaciones"), "eroga94")
  expect_identical(elegido(2006, "gastos"), "gastos")
  expect_identical(elegido(2008, "poblacion"), "pobla08")
  expect_identical(elegido(2008, "gastotarjetas"), "g_tarje")
  expect_identical(elegido(2010, "gastos"), "gastos")
  expect_identical(elegido(2010, "agro"), "agro")
  expect_identical(elegido(2010, "noagro"), "noagro")
  expect_identical(elegido(2014, "agro"), "tra_agropecuario_2014_concil_2010_dbf")
  expect_identical(elegido(2014, "viviendas"), "tra_vivi_2014_concil_2010")
})

test_that("enigh_nombre_archivo() quita el prefijo de la serie y el sufijo de la edicion", {
  expect_identical(
    enigh_nombre_archivo(c(
      "/programas/enigh/tradicional/1984/microdatos/concen",
      "/programas/enigh/tradicional/2006/microdatos/Tra_Gastos_2006_concil_2010",
      "/programas/enigh/tradicional/2014/microdatos/tra_vivi_2014_concil_2010"
    )),
    c("concen", "gastos", "vivi")
  )
})

test_that("enigh_tradicional() valida el a\u00f1o", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  expect_error(enigh_tradicional(), "Falta indicar el a\u00f1o en `year`")
  expect_error(enigh_tradicional(c(1984, 1989)), "Falta indicar el a\u00f1o en `year`")
  expect_error(enigh_tradicional(NA), "Falta indicar el a\u00f1o en `year`")
  expect_error(enigh_tradicional("dosmil"), "no es un a\u00f1o")
  expect_error(enigh_tradicional(1995), "`year = 1995` no est\u00e1 disponible. A\u00f1os disponibles en enigh_tradicional\\(\\): 1984, 1989")
  # Un año de la Nueva serie
  expect_error(enigh_tradicional(2018), "Desde 2016 el INEGI publica la ENIGH como Nueva serie")
  mensaje <- tryCatch(enigh_tradicional(1995), error = conditionMessage)
  expect_false(grepl("Nueva serie", mensaje))
})

test_that("enigh_tradicional() valida la tabla", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  expect_error(enigh_tradicional(1994, tabla = NULL), "`tabla` debe ser el nombre de una o varias tablas")
  expect_error(enigh_tradicional(1994, tabla = 3), "`tabla` debe ser el nombre de una o varias tablas")
  expect_error(enigh_tradicional(1994, tabla = c("hogares", NA)), "`tabla` debe ser el nombre de una o varias tablas")
  expect_error(enigh_tradicional(1994, tabla = character()), "`tabla` debe ser el nombre de una o varias tablas")
  expect_error(
    enigh_tradicional(1994, tabla = "salarios"),
    "`tabla = \"salarios\"` no es una tabla de la serie tradicional de la ENIGH"
  )
  # El error lista las tablas de la edicion
  expect_error(
    enigh_tradicional(1994, tabla = "salarios"),
    "Tablas de enigh_tradicional\\(1994\\): \"concentrado\", \"hogares\", \"poblacion\", \"ingresos\", \"gastos\", \"erogaciones\", \"nomonetario\""
  )
  # Una tabla que existe en otras ediciones
  expect_error(
    enigh_tradicional(1994, tabla = "viviendas"),
    "La tabla \"viviendas\" no existe en la edici\u00f3n 1994: existe en 2012 y 2014"
  )
  expect_error(
    enigh_tradicional(1984, tabla = c("concentrado", "erogaciones")),
    "La tabla \"erogaciones\" no existe en la edici\u00f3n 1984"
  )
  expect_error(enigh_tradicional(2014, tabla = "gastos"), "La tabla \"gastos\" no existe en la edici\u00f3n 2014")
  # Cuando el contenido de la tabla esta en otra tabla de la edicion, el error lo dice
  expect_error(enigh_tradicional(1994, tabla = "viviendas"), "Hasta 2010 las caracter\u00edsticas de la vivienda est\u00e1n en la tabla \"hogares\"")
  expect_error(enigh_tradicional(2006, tabla = "gastohogar"), "Hasta 2010 los gastos est\u00e1n en la tabla \"gastos\"")
  expect_error(enigh_tradicional(2014, tabla = "gastos"), "Desde 2012 los gastos est\u00e1n en las tablas \"gastohogar\" y \"gastopersona\"")
  mensaje <- tryCatch(enigh_tradicional(1984, tabla = "erogaciones"), error = conditionMessage)
  expect_false(grepl("Hasta 2010|Desde 2012", mensaje))
})

test_that("enigh_tradicional() descarga el concentrado por omision", {
  servidor <- censo_local()
  concentrado <- enigh_tradicional(1984)
  expect_s3_class(concentrado, "data.frame")
  expect_identical(names(concentrado), c("FOLIO", "UBICA_GEO", "ZONA", "HOG", "INGCOR", "TAM_HOG"))
  expect_identical(nrow(concentrado), 3L)
  expect_identical(rownames(concentrado), c("1", "2", "3"))
  # La numeracion de las filas es la automatica, no texto
  expect_identical(.row_names_info(concentrado), -3L)
  expect_identical(descargas_enigh(servidor), 1L)
  # El texto queda como texto, con sus ceros; los numeros, como numero
  expect_identical(concentrado$FOLIO, c("19840119001", "19840119002", "19840910540"))
  expect_identical(concentrado$UBICA_GEO, c("01001", "01001", "09015"))
  expect_identical(concentrado$HOG, c(1653, 1653, 2210.5))
  expect_identical(concentrado$TAM_HOG, c(5L, 3L, 7L))
  # Un numero en blanco es NA
  expect_identical(concentrado$INGCOR, c(97204.3, 45051.98, NA))
  expect_match(attr(concentrado, "fuente"), "/programas/enigh/tradicional/1984/microdatos/concen_dbf[.]zip$")
  expect_match(attr(concentrado, "descriptor"), "/programas/enigh/tradicional/1984/doc/describe84[.]pdf$")
  expect_null(attr(concentrado, "data_types"))
  # El año se acepta como texto y la tabla, con mayusculas
  expect_identical(enigh_tradicional("1984", tabla = "CONCENTRADO"), concentrado)
})

test_that("al descargar ingresos o erogaciones de 2000 se avisa que su FACTOR no es el de hogares", {
  servidor <- censo_local()
  aviso <- paste0(
    "La tabla \"ingresos\" de 2000 trae una columna FACTOR que no es el factor de expansi\u00f3n de los hogares. ",
    "Usa el factor de la tabla \"hogares\" o el del concentrado."
  )
  mensajes <- testthat::capture_messages(tablas <- enigh_tradicional(2000, tabla = c("hogares", "ingresos")))
  expect_identical(trimws(mensajes[grepl("FACTOR", mensajes)]), aviso)
  # El aviso llega antes que la descarga
  expect_lt(which(grepl("FACTOR", mensajes)), which(grepl("Descargando", mensajes))[1])
  # La funcion devuelve la columna como viene: no coincide con la de hogares
  expect_identical(tablas$hogares$FACTOR, c(2345, 1545, 310))
  expect_identical(tablas$ingresos$FACTOR, c(2276, 2276, 1503, 310))
  expect_identical(names(tablas$ingresos), c("FOLIO", "NUM_REN", "CLAVE", "ING_TRI", "FACTOR", "ESTRATO"))
  unidas <- merge(tablas$ingresos, tablas$hogares[, c("FOLIO", "FACTOR")], by = "FOLIO", suffixes = c("", "_HOGAR"))
  expect_identical(sum(unidas$FACTOR != unidas$FACTOR_HOGAR), 3L)

  # Solo con esas dos tablas de esa edicion
  expect_false(any(grepl("FACTOR", testthat::capture_messages(enigh_tradicional(2000, tabla = "hogares")))))
  expect_message(enigh_avisar_factor("enigh_tradicional", 2000, "erogaciones"), "La tabla \"erogaciones\" de 2000")
  expect_length(testthat::capture_messages(enigh_avisar_factor("enigh_tradicional", 2000, c("ingresos", "erogaciones"))), 2L)
  expect_silent(enigh_avisar_factor("enigh_tradicional", 2000, c("concentrado", "hogares", "gastos")))
  expect_silent(enigh_avisar_factor("enigh_tradicional", 1998, "ingresos"))
  expect_silent(enigh_avisar_factor("enigh_tradicional", 2002, c("ingresos", "erogaciones")))
  expect_silent(enigh_avisar_factor("enigh_nc", 2008, "ingresos"))
  expect_silent(enigh_avisar_factor("enigh_ns", 2020, "ingresos"))
})

test_that("las columnas conservan el tipo que declara el INEGI", {
  censo_local()
  hogares <- enigh_tradicional(1984, tabla = "hogares")
  expect_identical(vapply(hogares, typeof, character(1), USE.NAMES = FALSE),
                   c("character", "character", "integer", "character", "double", "character"))
  # Un campo con varios codigos pegados no se convierte a numero
  expect_identical(hogares$APARATOS, c("1000001010101011011001", "0000000000000000000000", "1010000000000000000001"))
  # Un texto en blanco es NA
  expect_identical(hogares$CARAC_VIV, c("1", "2", NA))
  expect_identical(hogares$FACTOR, c(1653, 1653, 2210.5))

  poblacion <- enigh_tradicional(1994, tabla = "Poblaci\u00f3n")
  expect_identical(poblacion$NUM_REN, c("01", "02", "01", "01"))
  expect_identical(poblacion$EDAD, c(30L, 28L, 61L, 8L))
  expect_identical(poblacion$PRESTACIO1, c("010203", NA, "000000", NA))
})

test_that("varias tablas de un mismo archivo se obtienen con una sola descarga", {
  servidor <- censo_local()
  tablas <- enigh_tradicional(1994, tabla = c("erogaciones", "gastos"))
  expect_type(tablas, "list")
  expect_false(is.data.frame(tablas))
  # En el orden en que se pidieron
  expect_named(tablas, c("erogaciones", "gastos"))
  expect_identical(descargas_enigh(servidor), 1L)
  expect_identical(names(tablas$gastos), c("FOLIO", "CLAVE", "NUM_REN", "GASTO", "GAS_TRI"))
  expect_identical(nrow(tablas$gastos), 4L)
  expect_identical(names(tablas$erogaciones), c("FOLIO", "CLAVE", "ERO_TRI"))
  expect_identical(tablas$erogaciones$ERO_TRI, c(540, 1800))
  # La direccion queda en cada tabla y en la lista
  expect_match(attr(tablas, "fuente"), "/1994/microdatos/gastos_dbf[.]zip$")
  expect_identical(attr(tablas$gastos, "fuente"), attr(tablas, "fuente"))
  expect_identical(attr(tablas$erogaciones, "fuente"), attr(tablas, "fuente"))
  expect_match(attr(tablas, "descriptor"), "/1994/doc/describe94[.]pdf$")
  expect_identical(attr(tablas$gastos, "descriptor"), attr(tablas, "descriptor"))

  # Tablas de archivos distintos: una descarga por archivo. Una tabla repetida
  # se devuelve una vez
  varias <- enigh_tradicional(1994, tabla = c("concentrado", "gastos", "poblacion", "gastos"))
  expect_named(varias, c("concentrado", "gastos", "poblacion"))
  expect_identical(descargas_enigh(servidor), 4L)
  expect_length(attr(varias, "fuente"), 3L)
  expect_identical(varias$gastos, tablas$gastos)
  # El zip del concentrado trae ademas una nota, que no estorba
  expect_identical(varias$concentrado$UPM, c("00012", "00012", "03377"))
  expect_identical(varias$concentrado$GASMON, c(5982.72, 4100, NA))
})

test_that("los nombres de las columnas quedan en mayusculas y las tablas se pueden unir", {
  censo_local()
  # En 2006 el INEGI publica el concentrado en minusculas y los hogares en mayusculas
  tablas <- enigh_tradicional(2006, tabla = c("concentrado", "hogares", "poblacion"))
  expect_identical(names(tablas$concentrado), c("FOLIO", "HOG", "ESTRATO", "UBICA_GEO", "INGCOR", "EST_DIS", "UPM"))
  expect_identical(names(tablas$hogares), c("FOLIO", "ESTRATO", "CONAPO", "UBICA_GEO", "RESIDENTES", "FACTOR"))
  expect_identical(tablas$concentrado$FOLIO, tablas$hogares$FOLIO)
  unidas <- merge(tablas$poblacion, tablas$hogares[, c("FOLIO", "FACTOR")], by = "FOLIO")
  expect_identical(nrow(unidas), nrow(tablas$poblacion))
  expect_identical(sum(unidas$FACTOR), 861L + 861L + 861L + 1204L)

  # En 2010, dos tablas del mismo zip: una en mayusculas y otra en minusculas
  personas <- enigh_tradicional(2010, tabla = c("poblacion", "trabajos"))
  expect_identical(names(personas$poblacion), c("FOLIOVIV", "FOLIOHOG", "NUMREN", "PARENTESCO", "SEXO", "EDAD"))
  expect_identical(names(personas$trabajos), c("FOLIOVIV", "FOLIOHOG", "NUMREN", "NUMTRAB", "SUBOR", "HTRAB"))
  expect_identical(nrow(merge(personas$trabajos, personas$poblacion, by = c("FOLIOVIV", "FOLIOHOG", "NUMREN"))), 2L)
  expect_identical(names(enigh_tradicional(2010)), c("FOLIOVIV", "FOLIOHOG", "FACTOR", "TAM_LOC", "UBICA_GEO", "INGCOR", "EST_DIS", "UPM"))
})

test_that("se leen las tablas que vienen dentro de una carpeta y se omiten los registros borrados", {
  servidor <- censo_local()
  tablas <- enigh_tradicional(2006, tabla = c("gastos", "erogaciones"))
  expect_identical(descargas_enigh(servidor), 1L)
  expect_identical(tablas$gastos$CLAVE, c("A004", "A244", "C001"))
  # El DBF de erogaciones declara cuatro registros; el tercero esta borrado
  expect_identical(nrow(tablas$erogaciones), 3L)
  expect_identical(tablas$erogaciones$CLAVE, c("Q001", "Q005", "Q014"))
  expect_identical(tablas$erogaciones$ERO_TRI, c(498.63, 2.99, 30))
  expect_identical(rownames(tablas$erogaciones), c("1", "2", "3"))
  expect_identical(tablas$erogaciones$MESES, rep("070605040302", 3))
})

test_that("se distinguen las tablas que comparten archivo en 2008 y 2010", {
  servidor <- censo_local()
  gastos <- enigh_tradicional(2008, tabla = c("gastos", "gastodiario", "gastoeducacion", "erogaciones"))
  expect_identical(descargas_enigh(servidor), 1L)
  expect_identical(gastos$gastos$CLAVE, c("C001", "K012"))
  expect_identical(gastos$gastodiario$CLAVE, c("A009", "A075", "A009"))
  expect_identical(gastos$gastoeducacion$CLAVE, "E005")
  expect_identical(gastos$erogaciones$CLAVE, "Q014")
  # Campos de tipo F: conservan sus decimales
  expect_identical(gastos$gastodiario$CANTIDAD, c(0.2, 1.5, 12))
  expect_identical(gastos$gastodiario$GAS_TRI, c(51.86, 239.85, 1244.57))
  expect_identical(gastos$gastos$GAS_TRI, c(41.88, 1047.12))
  # Los codigos negativos del INEGI se conservan; un numero en blanco es NA
  expect_identical(gastos$gastos$INMUJER, c(-1L, -1L))
  expect_identical(gastos$gastos$LUG_COM, c(4L, NA))

  negocios <- enigh_tradicional(2008, tabla = c("agro", "noagro"))
  expect_identical(descargas_enigh(servidor), 2L)
  expect_identical(negocios$agro$VENTAS, 15000L)
  expect_identical(negocios$noagro$VENTAS, c(5600L, 0L))
  expect_identical(negocios$noagro$T_EMP, c(3L, -1L))
  tarjetas <- enigh_tradicional(2008, tabla = "gastotarjetas")
  expect_identical(tarjetas$CLAVE, c("TB01", "TB04"))
  expect_identical(tarjetas$GAS_TRI, c(3590.14, 2468.22))

  # En 2010 el zip de gastos trae seis tablas
  seis <- c("gastos", "gastodiario", "gastoeducacion", "gastorecibo", "gastocosto", "erogaciones")
  gastos10 <- enigh_tradicional(2010, tabla = seis)
  expect_named(gastos10, seis)
  expect_identical(
    vapply(gastos10, function(tabla) tabla$CLAVE, character(1), USE.NAMES = FALSE),
    c("C001", "A215", "E003", "R001", "H056", "Q001")
  )
})

test_that("en 2012 y 2014 cada tabla viene en su archivo", {
  servidor <- censo_local()
  tablas <- enigh_tradicional(2014, tabla = c("viviendas", "hogares", "agro", "noagro"))
  expect_identical(descargas_enigh(servidor), 4L)
  expect_length(attr(tablas, "fuente"), 4L)
  expect_match(attr(tablas$viviendas, "fuente"), "/2014/microdatos/tra_vivi_2014_concil_2010_dbf[.]zip$")
  expect_match(attr(tablas$agro, "fuente"), "/tra_agropecuario_2014_concil_2010_dbf[.]zip$")
  expect_match(attr(tablas$noagro, "fuente"), "/tra_noagropecuario_2014_concil_2010_dbf[.]zip$")
  expect_identical(tablas$agro$VENTAS, 144000L)
  expect_identical(tablas$noagro$VENTAS, 5200L)
  # El folio de la vivienda tiene 10 caracteres desde 2014
  expect_identical(tablas$viviendas$FOLIOVIV, c("0100008302", "0100008304", "3160511012"))
  # Los campos numericos llenos de asteriscos son NA
  expect_identical(tablas$viviendas$RENTA, c(NA, 4000L, NA))
  expect_identical(tablas$viviendas$ESTIM_PAGO, c(3500L, NA, 1200L))
  expect_identical(tablas$viviendas$ANTIGUEDAD, c(12L, 30L, NA))
  # Hogares se publica en minusculas y viviendas en mayusculas
  expect_identical(names(tablas$hogares), c("FOLIOVIV", "FOLIOHOG", "HUESPEDES", "ACC_ALIM1", "FACTOR_HOG"))
  expect_identical(tablas$hogares$ACC_ALIM1, c("2", "1", NA))
  expect_identical(nrow(merge(tablas$hogares, tablas$viviendas, by = "FOLIOVIV")), 3L)
  # El descriptor de 2014 es una ficha de la biblioteca del INEGI
  expect_match(attr(tablas, "descriptor"), "/app/biblioteca/ficha[.]html[?]upc=702825070366$")
})

test_that("enigh_tradicional() explica cuando el archivo no trae la tabla o no existe", {
  censo_local()
  # El zip de gastos de la muestra de 1984 trae otra tabla
  expect_error(
    enigh_tradicional(1984, tabla = "gastos"),
    "El archivo gastos_dbf.zip no contiene la tabla \"gastos\" con el nombre que se esperaba. Tablas que contiene: \"otra_tabla.dbf\""
  )
  # El servidor local no tiene los ingresos de 1994: responde como el INEGI
  # cuando un archivo no existe
  expect_error(enigh_tradicional(1994, tabla = "ingresos"), "El INEGI no tiene publicado el archivo")
})

test_that("si falla una descarga de varios archivos, los ya descargados se conservan para repetirla", {
  servidor <- censo_local()
  # El servidor local no tiene los ingresos de 1994. Si falla una tabla, no se
  # devuelve ninguna
  expect_error(
    suppressMessages(enigh_tradicional(1994, tabla = c("concentrado", "ingresos"))),
    "El INEGI no tiene publicado el archivo .*ingresos_dbf[.]zip.* El archivo que ya se descarg\u00f3 se conserva durante esta sesi\u00f3n de R: si repites la llamada, solo se descargar\u00e1n los que faltan\\."
  )
  expect_identical(descargas_enigh(servidor), 2L)
  archivos <- enigh_archivos("enigh_tradicional", 1994L)
  conservado <- ruta_reintento(archivos$url[archivos$tabla == "concentrado"])
  expect_true(file.exists(conservado))

  # La siguiente llamada usa el archivo que ya estaba y, si termina bien, borra
  # los archivos de la carpeta temporal
  mensajes <- testthat::capture_messages(dos <- enigh_tradicional(1994, tabla = c("concentrado", "gastos")))
  expect_true(any(grepl("Usando la copia local de concen_dbf.zip", mensajes, fixed = TRUE)))
  expect_identical(descargas_enigh(servidor), 3L)
  expect_named(dos, c("concentrado", "gastos"))
  expect_identical(nrow(dos$concentrado), 3L)
  expect_false(file.exists(conservado))
  expect_false(any(file.exists(ruta_reintento(attr(dos, "fuente")))))

  # Con un solo archivo no se usa la carpeta temporal
  error <- tryCatch(suppressMessages(enigh_tradicional(1994, tabla = "ingresos")), error = conditionMessage)
  expect_match(error, "El INEGI no tiene publicado el archivo")
  expect_false(grepl("se conserva", error))
  expect_false(dir.exists(dirname(conservado)) && length(list.files(dirname(conservado))) > 0)
})

test_that("enigh_tradicional() usa la copia local de las descargas si esta activada", {
  servidor <- censo_local()
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = withr::local_tempdir())
  primera <- enigh_tradicional(2006, tabla = "hogares")
  expect_identical(descargas_enigh(servidor), 1L)
  expect_message(segunda <- enigh_tradicional(2006, tabla = "hogares"), "Usando la copia local")
  expect_identical(descargas_enigh(servidor), 1L)
  expect_identical(segunda, primera)
})

test_that("una tabla cuyo archivo falta en el registro deja de ofrecerse", {
  registro <- registro_paquete()$archivos
  quitar <- registro$proyecto == "enigh_trad" & registro$edicion == 2010 &
    grepl("Tra_Negocios_2010", registro$ruta, fixed = TRUE)
  expect_identical(sum(quitar), 3L)
  attr(registro, "generado") <- registro_generado()
  withr::local_options(importinegi.registro_archivos = registro[!quitar, ], importinegi.base = "http://127.0.0.1:9")
  tablas <- enigh_archivos("enigh_tradicional", 2010)$tabla
  expect_false(any(c("agro", "noagro") %in% tablas))
  expect_length(tablas, 13L)
  expect_error(enigh_tradicional(2010, tabla = "agro"), "La tabla \"agro\" no existe en la edici\u00f3n 2010: existe en 2008, 2012 y 2014")
})

# Entidades federativas (regla E-6) ---------------------------------------------------

test_that("enigh_tradicional() valida `estado` antes de descargar", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  expect_error(enigh_tradicional(2006, estado = "Jalisko"), "Jalisco")
  expect_error(enigh_tradicional(1994, estado = 40, tabla = "poblacion"), "no es una clave de entidad v\u00e1lida")
  expect_error(enigh_tradicional(2006, estado = NA), "`estado` debe ser una o varias entidades")
  expect_error(
    enigh_tradicional(2006, estado = c("nacional", "Jalisco")),
    "`estado = \"nacional\"` ya incluye a todas las entidades y no se combina con otras"
  )
  expect_error(enigh_tradicional(2006, estado = "todas"), "`estado = \"todas\"` no es una entidad. Para todo el pa\u00eds usa")
  # El segundo argumento es `estado`: una tabla escrita ahi recibe una pista
  expect_error(
    enigh_tradicional(2006, "hogares"),
    "`estado = \"hogares\"` no es una entidad. \"hogares\" es una tabla: escr\u00edbela con `tabla = \"hogares\"`.",
    fixed = TRUE
  )
  expect_error(enigh_tradicional(1994, "Poblaci\u00f3n"), "\"poblacion\" es una tabla: escr\u00edbela con `tabla = \"poblacion\"`", fixed = TRUE)
  expect_error(enigh_tradicional(2006, "zzz"), "No se reconoce la entidad `estado = \"zzz\"`", fixed = TRUE)
  # La tabla se valida antes que la entidad
  expect_error(enigh_tradicional(1994, estado = "Jalisko", tabla = "viviendas"), "La tabla \"viviendas\" no existe en la edici\u00f3n 1994")
})

test_that("hasta 2006, la entidad de cada hogar se toma de UBICA_GEO del concentrado", {
  hogares <- data.frame(FOLIO = c("19980110010", "19985810020", "19980910030", "19980110010"),
                        UBICA_GEO = c("01001", "15033", "09015", "32001"), stringsAsFactors = FALSE)
  referencia <- enigh_entidad_hogares(hogares)
  # Una entidad por hogar; si un folio se repite, vale su primera fila
  expect_identical(referencia, c("19980110010" = "01", "19985810020" = "15", "19980910030" = "09"))
  # El folio no dice la entidad: "19985810020" es del Estado de Mexico (15)
  ingresos <- data.frame(FOLIO = c("19980110010", "19985810020", "19985810020", "19980910030", "199DIR20920", NA),
                         X = 1:6, stringsAsFactors = FALSE)
  expect_identical(enigh_filtrar_entidades(ingresos, "15", referencia)$X, 2:3)
  expect_identical(enigh_filtrar_entidades(ingresos, c("09", "01"), referencia)$X, c(1L, 4L))
  expect_identical(nrow(enigh_filtrar_entidades(ingresos, "58", referencia)), 0L)
  expect_identical(rownames(enigh_filtrar_entidades(ingresos, "15", referencia)), c("1", "2"))
  # Una fila cuyo hogar no esta en el concentrado no es de ninguna entidad
  todas <- enigh_filtrar_entidades(ingresos, sprintf("%02d", 1:32), referencia)
  expect_identical(todas$X, 1:4)
  # Con FOLIOVIV, la entidad sale del folio de la vivienda y la referencia no se usa
  desde_2008 <- data.frame(FOLIOVIV = c("011002", "301477"), FOLIO = c("19985810020", "19985810020"), stringsAsFactors = FALSE)
  expect_identical(enigh_filtrar_entidades(desde_2008, "30", referencia)$FOLIOVIV, "301477")
  expect_error(
    enigh_entidad_hogares(data.frame(FOLIO = "1", X = 2)),
    "El concentrado no tiene las columnas FOLIO y UBICA_GEO, as\u00ed que `estado` no puede elegir las filas de esta edici\u00f3n"
  )
  # Solo la serie tradicional hasta 2006 necesita el concentrado
  expect_true(enigh_entidad_en_concentrado("enigh_tradicional", 1984L))
  expect_true(enigh_entidad_en_concentrado("enigh_tradicional", 2006L))
  expect_false(enigh_entidad_en_concentrado("enigh_tradicional", 2008L))
  expect_false(enigh_entidad_en_concentrado("enigh_nc", 2008L))
  expect_false(enigh_entidad_en_concentrado("enigh_ns", 2016L))
})

test_that("`estado` en una edicion hasta 2006 descarga tambien el concentrado y no lo devuelve", {
  servidor <- censo_local()
  mensajes <- testthat::capture_messages(
    zacatecas <- enigh_tradicional(1994, estado = "Zacatecas", tabla = "poblacion")
  )
  expect_true(any(grepl(
    "El INEGI publica la tabla \"poblacion\" en un solo archivo nacional: se descarga ese archivo \\([0-9.]+ [KM]B\\) y se conservan las filas de Zacatecas\\.",
    mensajes
  )))
  expect_true(any(grepl(
    "Hasta 2006, la entidad de cada hogar solo est\u00e1 en el concentrado: tambi\u00e9n se descarga esa tabla \\([0-9.]+ [KM]B\\) para elegir las filas\\.",
    mensajes
  )))
  expect_identical(descargas_enigh(servidor), 2L)
  # Una sola tabla pedida: un data.frame, sin el concentrado
  expect_s3_class(zacatecas, "data.frame")
  expect_identical(zacatecas$FOLIO, "19943250011")
  expect_identical(names(zacatecas), c("FOLIO", "NUM_REN", "PARENTESCO", "SEXO", "EDAD", "PRESTACIO1"))
  expect_identical(rownames(zacatecas), "1")
  expect_match(attr(zacatecas, "fuente"), "/1994/microdatos/poblacion_dbf[.]zip$")
  expect_match(attr(zacatecas, "descriptor"), "describe94")
  # Los dos archivos se borran de la carpeta temporal al terminar
  archivos <- enigh_archivos("enigh_tradicional", 1994L)
  expect_false(any(file.exists(ruta_reintento(archivos$url))))
  # Las mismas filas que al elegirlas a mano con el concentrado
  completa <- suppressMessages(enigh_tradicional(1994, tabla = c("concentrado", "poblacion")))
  de_zacatecas <- completa$concentrado$FOLIO[substr(completa$concentrado$UBICA_GEO, 1, 2) == "32"]
  esperada <- completa$poblacion[completa$poblacion$FOLIO %in% de_zacatecas, ]
  expect_identical(zacatecas$FOLIO, esperada$FOLIO)
  expect_identical(zacatecas$EDAD, esperada$EDAD)
  # Otras formas de escribir la entidad
  expect_identical(suppressMessages(enigh_tradicional(1994, estado = 32, tabla = "poblacion")), zacatecas)
  expect_identical(suppressMessages(enigh_tradicional(1994, estado = "zac", tabla = "poblacion")), zacatecas)
  # Una entidad sin hogares en la muestra: la tabla vacia, con sus columnas
  vacia <- suppressMessages(enigh_tradicional(1994, estado = "Sonora", tabla = "poblacion"))
  expect_identical(nrow(vacia), 0L)
  expect_identical(names(vacia), names(zacatecas))
})

test_that("`estado` con el concentrado entre las tablas pedidas no descarga nada de mas", {
  servidor <- censo_local()
  mensajes <- testthat::capture_messages(
    tablas <- enigh_tradicional(1994, estado = "ags", tabla = c("gastos", "concentrado", "erogaciones"))
  )
  expect_true(any(grepl(
    "El INEGI publica estas tablas solo en archivos nacionales: se descargan esos archivos \\([0-9.]+ [KM]B en total\\) y se conservan las filas de Aguascalientes\\.",
    mensajes
  )))
  expect_false(any(grepl("Hasta 2006", mensajes)))
  # Dos archivos: el del concentrado y el de gastos, que trae las erogaciones
  expect_identical(descargas_enigh(servidor), 2L)
  # Las tablas quedan en el orden en que se pidieron
  expect_named(tablas, c("gastos", "concentrado", "erogaciones"))
  expect_identical(tablas$concentrado$FOLIO, c("19940110010", "19940110020"))
  expect_identical(tablas$concentrado$UBICA_GEO, c("01001", "01001"))
  expect_identical(tablas$gastos$FOLIO, c("19940110010", "19940110010", "19940110020"))
  expect_identical(tablas$erogaciones$FOLIO, "19940110010")
  expect_match(attr(tablas$concentrado, "fuente"), "concen_dbf[.]zip$")
  expect_match(attr(tablas$gastos, "descriptor"), "describe94")
  expect_length(attr(tablas, "fuente"), 2L)
  # Varias entidades
  dos <- suppressMessages(enigh_tradicional(1994, estado = c("Zacatecas", "Aguascalientes"), tabla = c("concentrado", "poblacion")))
  expect_identical(nrow(dos$concentrado), 3L)
  expect_identical(nrow(dos$poblacion), 4L)
})

test_that("la entidad no se toma del folio: en 1998 no la trae", {
  servidor <- censo_local()
  mexico <- suppressMessages(enigh_tradicional(1998, estado = "M\u00e9xico", tabla = "ingresos"))
  # El folio de ese hogar lleva "58" donde otras ediciones llevan la entidad
  expect_identical(mexico$FOLIO, c("19985810020", "19985810020"))
  expect_identical(mexico$ING_TRI, c(8200, 1600))
  expect_identical(suppressMessages(enigh_tradicional(1998, estado = "cdmx", tabla = "ingresos"))$FOLIO, "19980910030")
  expect_identical(suppressMessages(enigh_tradicional(1998, estado = 1, tabla = "ingresos"))$FOLIO, "19980110010")
  concentrado <- suppressMessages(enigh_tradicional(1998, estado = c(15, 9)))
  expect_identical(concentrado$UBICA_GEO, c("15033", "09015"))
})

test_that("sin `estado`, o con \"nacional\", se devuelve todo el pais y no se descarga el concentrado", {
  servidor <- censo_local()
  completa <- suppressMessages(enigh_tradicional(1994, tabla = "poblacion"))
  expect_identical(descargas_enigh(servidor), 1L)
  mensajes <- testthat::capture_messages(nacional <- enigh_tradicional(1994, estado = "nacional", tabla = "poblacion"))
  expect_identical(descargas_enigh(servidor), 2L)
  expect_false(any(grepl("archivo nacional|Hasta 2006", mensajes)))
  expect_identical(nacional, completa)
  expect_identical(nrow(completa), 4L)
  # Sin `tabla`, el concentrado de la entidad, con el aviso de la tabla por omision
  expect_message(veracruz <- enigh_tradicional(2006, estado = "Veracruz"), "No indicaste `tabla`: se descarga \"concentrado\"")
  expect_identical(veracruz$FOLIO, "20063032070")
})

test_that("desde 2008, la entidad se toma de los dos primeros digitos del folio de la vivienda", {
  servidor <- censo_local()
  mensajes <- testthat::capture_messages(
    campeche <- enigh_tradicional(2010, estado = "Campeche", tabla = c("concentrado", "poblacion", "trabajos"))
  )
  expect_true(any(grepl("se conservan las filas de Campeche\\.", mensajes)))
  expect_false(any(grepl("Hasta 2006", mensajes)))
  # El concentrado y el zip de poblacion, que trae los trabajos
  expect_identical(descargas_enigh(servidor), 2L)
  expect_identical(campeche$concentrado$FOLIOVIV, "046001")
  expect_identical(campeche$concentrado$UBICA_GEO, "04002")
  expect_identical(campeche$poblacion$FOLIOVIV, "046001")
  expect_identical(campeche$trabajos$FOLIOVIV, "046001")
  # Una tabla sin el concentrado no lo descarga
  gastos <- suppressMessages(enigh_tradicional(2008, estado = 30, tabla = "gastos"))
  expect_identical(descargas_enigh(servidor), 3L)
  expect_identical(gastos$FOLIOVIV, "301477")
  # Folio de 10 caracteres en 2014
  yucatan <- suppressMessages(enigh_tradicional(2014, estado = "yuc", tabla = c("viviendas", "agro", "noagro")))
  expect_identical(yucatan$viviendas$FOLIOVIV, "3160511012")
  expect_identical(yucatan$agro$FOLIOVIV, "3160511012")
  expect_identical(nrow(yucatan$noagro), 0L)
})

test_that("bases_importinegi() lista las ediciones de la serie tradicional de la ENIGH", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  ediciones <- bases_importinegi("enigh_tradicional")
  expect_identical(nrow(ediciones), 15L)
  expect_identical(ediciones$year, ediciones_tradicional)
  expect_identical(unique(ediciones$proyecto), "enigh_tradicional")
  expect_true(all(is.na(ediciones$modulo)))
  expect_identical(unique(ediciones$base), "microdatos")
  expect_identical(unique(ediciones$cobertura), "nacional")
  expect_identical(unique(ediciones$formato), "dbf")
  expect_identical(ediciones$descripcion[1], "Encuesta Nacional de Ingresos y Gastos de los Hogares 1984, serie tradicional")
  expect_identical(ediciones$tablas[ediciones$year == 1984], "concentrado, hogares, poblacion, ingresos, gastos, nomonetario")
  expect_identical(
    ediciones$tablas[ediciones$year == 2014],
    "concentrado, viviendas, hogares, poblacion, trabajos, ingresos, gastohogar, gastopersona, gastotarjetas, erogaciones, agro, noagro"
  )
  # Las tablas que lista son las que acepta la funcion
  archivos <- enigh_archivos("enigh_tradicional")
  expect_identical(
    strsplit(ediciones$tablas, ", ", fixed = TRUE),
    unname(split(archivos$tabla, archivos$year))
  )
  # El peso de una edicion cuenta una vez cada archivo, aunque traiga varias tablas
  de_2010 <- archivos[archivos$year == 2010, ]
  expect_equal(ediciones$tamano_mb[ediciones$year == 2010],
               round(sumar_bytes(de_2010$bytes[!duplicated(de_2010$url)]) / 1024^2, 1))
  expect_true(all(ediciones$tamano_mb > 3 & ediciones$tamano_mb < 26))
  expect_identical(bases_importinegi("enigh_tradicional", year = c(1994, 2014))$year, c(1994L, 2014L))
  expect_true("enigh_tradicional" %in% bases_importinegi()$proyecto)
  # Una parte del nombre elige todos los proyectos que la llevan
  expect_identical(unique(bases_importinegi("enigh")$proyecto), c("enigh_nc", "enigh_ns", "enigh_tradicional"))
  expect_identical(unique(bases_importinegi("tradicional")$proyecto), "enigh_tradicional")
  expect_error(bases_importinegi("enig"), "Proyectos disponibles: .*\"enigh_tradicional\"")
})
