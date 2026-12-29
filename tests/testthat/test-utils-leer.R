iter_muestra <- function() {
  carpeta <- inegi_descomprimir(muestra("muestra_dbf.zip"))
  buscar_archivos(carpeta, patron = "^ITER", extension = "dbf", exigir = TRUE)
}

test_that("leer_tabla() lee un DBF igual que foreign::read.dbf(as.is = TRUE)", {
  archivo <- iter_muestra()
  # Lo unico que cambia es la numeracion de las filas, que foreign deja como texto
  crudo <- foreign::read.dbf(archivo, as.is = TRUE)
  rownames(crudo) <- NULL
  expect_identical(leer_tabla(archivo), crudo)
  expect_identical(leer_tabla(archivo)$ENTIDAD, c("01", "01", "01"))
})

test_that("leer_tabla() lee DBF con la extension en mayusculas", {
  carpeta <- inegi_descomprimir(muestra("muestra_dbf.zip"))
  otra <- leer_tabla(buscar_archivos(carpeta, patron = "otra"))
  expect_identical(otra$VALOR, c(1.5, 2))
})

test_that("leer_tabla() convierte los codigos de dato faltante en NA", {
  datos <- leer_tabla(iter_muestra(), faltantes = c("*", "N/D"))
  expect_identical(datos$POBTOT, c("1184996", "797010", NA))
  expect_identical(datos$VPH_PISODT, c("270984", NA, NA))
  expect_identical(datos$NOM_LOC[3], "Aguascalientes")
})

test_that("leer_tabla() convierte a numero solo las columnas que no son claves", {
  datos <- leer_tabla(iter_muestra(), faltantes = c("*", "N/D"), convertir = TRUE)
  expect_identical(datos$POBTOT, c(1184996L, 797010L, NA))
  expect_identical(datos$PROM_OCUP, c(4.08, 3.9, NA))
  # Las claves geograficas conservan sus ceros a la izquierda
  expect_identical(datos$ENTIDAD, c("01", "01", "01"))
  expect_identical(datos$MUN, c("000", "001", "001"))
  expect_identical(datos$LOC, c("0000", "0000", "0001"))
  expect_type(datos$NOM_LOC, "character")
})

test_that("sin limpiar los faltantes, una columna con '*' queda como texto", {
  datos <- leer_tabla(iter_muestra(), convertir = TRUE)
  expect_type(datos$POBTOT, "character")
})

test_that("convertir_numericas() respeta las columnas protegidas y los valores especiales", {
  datos <- data.frame(
    ENT = c("10", "32"), n = c("5", "12"), decimal = c("-1.5", "2"),
    mixto = c("1", "a"), vacia = c(NA_character_, NA_character_),
    grande = c("3000000000", "1"), ya_numerica = c(1.5, 2),
    stringsAsFactors = FALSE
  )
  resultado <- convertir_numericas(datos, texto = "ent")
  expect_identical(resultado$ENT, c("10", "32"))
  expect_identical(resultado$n, c(5L, 12L))
  expect_identical(resultado$decimal, c(-1.5, 2))
  expect_identical(resultado$mixto, c("1", "a"))
  expect_identical(resultado$vacia, c(NA_character_, NA_character_))
  expect_identical(resultado$grande, c(3e9, 1))
  expect_identical(resultado$ya_numerica, c(1.5, 2))
  # Sin proteger, una clave sin ceros a la izquierda se convierte
  expect_identical(convertir_numericas(datos)$ENT, c(10L, 32L))
})

test_that("leer_tabla() lee CSV en UTF-8 con BOM y conserva las claves", {
  datos <- leer_tabla(muestra("utf8_bom.csv"))
  expect_named(datos, c("ENTIDAD", "NOM_ENT", "POBTOT", "PROM_OCUP"))
  expect_identical(datos$ENTIDAD, c("01", "09", "19"))
  expect_identical(datos$NOM_ENT, c("Aguascalientes", "Ciudad de M\u00e9xico", "Nuevo Le\u00f3n"))

  limpio <- leer_tabla(muestra("utf8_bom.csv"), faltantes = c("*", "N/D"), convertir = TRUE)
  expect_identical(limpio$POBTOT, c(1425607L, 9209944L, NA))
  expect_identical(limpio$PROM_OCUP, c(3.8, 3.3, NA))
  expect_identical(limpio$ENTIDAD, c("01", "09", "19"))
})

test_that("leer_tabla() lee CSV en Latin-1", {
  datos <- leer_tabla(muestra("latin1.csv"))
  expect_identical(datos$NOM_ENT, c("Michoac\u00e1n de Ocampo", "Quer\u00e9taro"))
  expect_identical(datos$ENTIDAD, c("16", "22"))
})

test_that("leer_tabla() avisa cuando el formato no esta soportado", {
  expect_error(
    leer_tabla(muestra("no_encontrada.html")),
    "el formato \"html\" no est\u00e1 soportado"
  )
})

test_that("leer_dbf() omite los registros marcados como borrados", {
  archivo <- withr::local_tempfile(fileext = ".dbf")
  datos <- data.frame(CLAVE = c("A001", "A002", "A003", "A004"), GASTO = c(10.5, 20, 30.25, 40),
                      stringsAsFactors = FALSE)
  foreign::write.dbf(datos, archivo)
  expect_identical(dbf_borrados(archivo), c(FALSE, FALSE, FALSE, FALSE))
  expect_identical(nrow(leer_dbf(archivo)), 4L)

  # El primer byte de cada registro es un espacio; un asterisco lo marca como borrado
  bytes <- readBin(archivo, "raw", n = file.size(archivo))
  entero <- function(x) sum(as.numeric(x) * 256^(seq_along(x) - 1))
  inicio <- entero(bytes[9:10])
  largo <- entero(bytes[11:12])
  expect_identical(bytes[inicio + 1 + (0:3) * largo], rep(as.raw(0x20), 4))
  bytes[inicio + 1 + c(1, 3) * largo] <- as.raw(0x2a)
  writeBin(bytes, archivo)

  expect_identical(dbf_borrados(archivo), c(FALSE, TRUE, FALSE, TRUE))
  # foreign::read.dbf() no revisa la marca
  expect_identical(nrow(foreign::read.dbf(archivo, as.is = TRUE)), 4L)
  leidos <- leer_dbf(archivo)
  expect_identical(leidos$CLAVE, c("A001", "A003"))
  expect_identical(leidos$GASTO, c(10.5, 30.25))
  expect_identical(rownames(leidos), c("1", "2"))
})

test_that("las capas se leen sin los registros borrados y sin escribir en la consola", {
  testthat::skip_if_not_installed("sf")
  shp <- file.path(withr::local_tempdir(), "capa.shp")
  dbf <- sub("shp$", "dbf", shp)
  puntos <- lapply(1:5, function(i) sf::st_point(c(-100 - i, 20)))
  capa <- sf::st_sf(CLAVE = sprintf("A%03d", 1:5), VALOR = 1:5, geometry = sf::st_sfc(puntos, crs = 4326))
  suppressWarnings(sf::st_write(capa, shp, quiet = TRUE))
  bytes <- readBin(dbf, "raw", n = file.size(dbf))
  entero <- function(b) sum(as.numeric(b) * 256^(seq_along(b) - 1))
  bytes[entero(bytes[9:10]) + 1 + c(1, 4) * entero(bytes[11:12])] <- as.raw(0x2a)
  writeBin(bytes, dbf)
  expect_identical(dbf_borrados(dbf), c(FALSE, TRUE, FALSE, FALSE, TRUE))
  # sf 1.0-15 y las posteriores lo dicen en la consola, en ingles; las anteriores dejan
  # una fila vacia por cada registro borrado
  for (leer in list(marcogeo_leer, denue_leer_shp)) {
    expect_silent(leida <- leer(shp))
    expect_identical(leida$CLAVE, c("A001", "A003", "A004"))
    expect_equal(leida$VALOR, c(1, 3, 4))
    expect_identical(unname(sf::st_coordinates(leida)[, "X"]), c(-101, -103, -104))
    expect_identical(attr(leida, "row.names"), 1:3)
  }
})

test_that("leer_dbf() deja la numeracion automatica de las filas", {
  archivo <- tempfile(fileext = ".dbf")
  on.exit(unlink(archivo))
  foreign::write.dbf(data.frame(CLAVE = c("A001", "A002", "A003"), GASTO = c(1.5, 2, 3), stringsAsFactors = FALSE), archivo)
  # foreign::read.dbf() numera las filas con texto: 61 MB por millon de filas
  crudo <- foreign::read.dbf(archivo, as.is = TRUE)
  expect_type(attr(crudo, "row.names"), "character")
  leidos <- leer_dbf(archivo)
  expect_identical(.row_names_info(leidos), -3L)
  expect_identical(rownames(leidos), c("1", "2", "3"))
  expect_identical(leidos$CLAVE, crudo$CLAVE)
  expect_identical(leidos$GASTO, crudo$GASTO)
  expect_lt(as.numeric(utils::object.size(leidos)), as.numeric(utils::object.size(crudo)))
})

# Copia de un DBF con el espacio que Visual FoxPro reserva en el encabezado
# despues de la lista de campos: 263 bytes en cero, como en el ITER del Censo
# 2010 y el del Conteo 2005.
dbf_con_reserva <- function(origen, destino) {
  bytes <- readBin(origen, "raw", n = file.size(origen))
  largo <- sum(as.numeric(bytes[9:10]) * c(1, 256))
  nuevo <- largo + 263
  bytes <- c(bytes[seq_len(largo)], raw(263), bytes[-seq_len(largo)])
  bytes[9:10] <- as.raw(c(nuevo %% 256, nuevo %/% 256))
  writeBin(bytes, destino)
  destino
}

test_that("leer_dbf() quita las columnas que foreign lee de mas en el encabezado", {
  original <- withr::local_tempfile(fileext = ".dbf")
  datos <- data.frame(CLAVE = c("A001", "A002", "A003"), NOM_LOC = c("Le\u00f3n", "Colima", NA),
                      POBTOT = c(10, 20, 30), stringsAsFactors = FALSE)
  foreign::write.dbf(datos, original)
  reservado <- dbf_con_reserva(original, withr::local_tempfile(fileext = ".dbf"))

  # foreign::read.dbf() lee el espacio reservado como ocho campos sin nombre ni
  # datos y anuncia en ingles el nombre que les pone
  mensajes <- testthat::capture_messages(crudo <- foreign::read.dbf(reservado, as.is = TRUE))
  expect_identical(setdiff(names(crudo), names(datos)), c("X.", "X", paste0("X.", 1:6)))
  expect_length(mensajes, 8)
  expect_true(all(startsWith(mensajes, "Field name: ")))

  expect_identical(dbf_campos(reservado), 3L)
  expect_identical(dbf_campos(original), 3L)
  expect_no_message(leidos <- leer_dbf(reservado))
  expect_identical(leidos, leer_dbf(original))
  expect_identical(names(leidos), names(datos))
  expect_identical(attr(leidos, "data_types"), c("C", "C", "N"))
})

test_that("leer_dbf() quita las columnas de mas y omite los registros borrados en el mismo archivo", {
  original <- withr::local_tempfile(fileext = ".dbf")
  foreign::write.dbf(data.frame(CLAVE = c("A001", "A002", "A003"), stringsAsFactors = FALSE), original)
  reservado <- dbf_con_reserva(original, withr::local_tempfile(fileext = ".dbf"))
  bytes <- readBin(reservado, "raw", n = file.size(reservado))
  inicio <- sum(as.numeric(bytes[9:10]) * c(1, 256))
  largo <- sum(as.numeric(bytes[11:12]) * c(1, 256))
  bytes[inicio + 1 + largo] <- as.raw(0x2a)
  writeBin(bytes, reservado)

  leidos <- leer_dbf(reservado)
  expect_identical(names(leidos), "CLAVE")
  expect_identical(leidos$CLAVE, c("A001", "A003"))
})

# Copia de un DBF cuya ultima columna es interna de Visual FoxPro: en el encabezado es
# de tipo "0" y guarda bits, no texto.
dbf_con_interna <- function(origen, destino) {
  bytes <- readBin(origen, "raw", n = file.size(origen))
  inicio <- sum(as.numeric(bytes[9:10]) * c(1, 256))
  largo <- sum(as.numeric(bytes[11:12]) * c(1, 256))
  registros <- sum(as.numeric(bytes[5:8]) * 256^(0:3))
  bytes[32 * dbf_campos(origen) + 12] <- charToRaw("0")
  bytes[inicio + seq_len(registros) * largo] <- as.raw(c(0x00, 0x06, 0xf4)[seq_len(registros)])
  writeBin(bytes, destino)
  destino
}

test_that("leer_dbf() quita la columna interna de Visual FoxPro", {
  datos <- data.frame(CLAVE = c("A001", "A002", "A003"), NOM_LOC = c("Le\u00f3n", NA, "Colima"), N = c(1.5, NA, 3),
                      stringsAsFactors = FALSE)
  original <- withr::local_tempfile(fileext = ".dbf")
  foreign::write.dbf(datos, original)
  con_marca <- withr::local_tempfile(fileext = ".dbf")
  foreign::write.dbf(cbind(datos, `_NullFlags` = "#", stringsAsFactors = FALSE), con_marca)
  interna <- dbf_con_interna(con_marca, withr::local_tempfile(fileext = ".dbf"))
  expect_identical(dbf_internas(interna), 4L)
  expect_identical(dbf_internas(con_marca), integer())
  expect_identical(dbf_internas(original), integer())

  # foreign::read.dbf() la devuelve, y anuncia en ingles el nombre que le pone
  expect_message(crudo <- foreign::read.dbf(interna, as.is = TRUE), "X_NullFlags", fixed = TRUE)
  expect_identical(names(crudo), c(names(datos), "X_NullFlags"))
  expect_no_message(leidos <- leer_dbf(interna))
  expect_identical(leidos, leer_dbf(original))
  expect_identical(attr(leidos, "data_types"), c("C", "C", "N"))

  # Los DBF de Visual FoxPro traen ademas el espacio reservado en el encabezado
  reservado <- dbf_con_reserva(interna, withr::local_tempfile(fileext = ".dbf"))
  expect_no_message(leidos <- leer_dbf(reservado))
  expect_identical(leidos, leer_dbf(original))

  # Una columna de texto que se llame igual no es interna: se conserva
  expect_identical(ncol(suppressMessages(leer_dbf(con_marca))), 4L)
})

test_that("dbf_quitar_sobrantes() no quita columnas con datos o con nombre", {
  archivo <- withr::local_tempfile(fileext = ".dbf")
  foreign::write.dbf(data.frame(CLAVE = c("A001", "A002"), stringsAsFactors = FALSE), archivo)
  base <- foreign::read.dbf(archivo, as.is = TRUE)

  # Una columna de mas con un valor se conserva
  con_valor <- cbind(base, X. = c(NA, "x"), stringsAsFactors = FALSE)
  expect_identical(names(dbf_quitar_sobrantes(con_valor, archivo, list())), c("CLAVE", "X."))
  # Una columna de mas con un nombre que no es de los que pone R se conserva
  con_nombre <- cbind(base, OTRA = NA_character_, stringsAsFactors = FALSE)
  expect_identical(names(dbf_quitar_sobrantes(con_nombre, archivo, list())), c("CLAVE", "OTRA"))
  # Una columna vacia con el nombre que pone R se quita, y su mensaje no sale
  vacia <- cbind(base, X. = NA_character_, stringsAsFactors = FALSE)
  aviso <- simpleMessage(paste0("Field name: ", sQuote("\r"), " changed to: ", sQuote("X."), "\n"))
  expect_no_message(resultado <- dbf_quitar_sobrantes(vacia, archivo, list(aviso)))
  expect_identical(names(resultado), "CLAVE")
  # Los mensajes de otras columnas se vuelven a emitir
  otro <- simpleMessage(paste0("Field name: ", sQuote("1A"), " changed to: ", sQuote("X1A"), "\n"))
  expect_message(dbf_quitar_sobrantes(vacia, archivo, list(aviso, otro)), "X1A")
})

# Copia de un DBF con el nombre de un campo cambiado por otro de bytes dados,
# del mismo largo. `pagina` es el byte del encabezado con la pagina de codigos.
dbf_con_nombre <- function(origen, campo, nombre, destino, pagina = NULL) {
  bytes <- readBin(origen, "raw", n = file.size(origen))
  bytes[32 * campo + seq_along(nombre)] <- nombre
  if (!is.null(pagina)) {
    bytes[30] <- pagina
  }
  writeBin(bytes, destino)
  destino
}

test_that("leer_dbf() lee los nombres de columna con \u00f1 y los devuelve en UTF-8", {
  original <- withr::local_tempfile(fileext = ".dbf")
  datos <- data.frame(FOLIO = c("0100001", "0100002"), TAMANO_LOC = c("1", "2"), TAMANO = c(3L, 4L),
                      NOMBRE = c("Le\u00f3n", "Colima"), stringsAsFactors = FALSE)
  foreign::write.dbf(datos, original)
  esperado <- leer_dbf(original)
  expect_named(esperado, names(datos))

  # Los nombres de la tabla de hogares de la ENUT 2002: la letra es el byte D1
  # de la pagina de codigos 1252
  raya <- charToRaw("TAMANO_LOC")
  raya[5] <- as.raw(0xd1)
  archivo <- withr::local_tempfile(fileext = ".dbf")
  dbf_con_nombre(original, 2, raya, archivo)
  dbf_con_nombre(archivo, 3, raya[1:6], archivo)
  expect_identical(dbf_nombres(archivo)[[2]], raya)
  if (l10n_info()[["UTF-8"]]) {
    expect_error(foreign::read.dbf(archivo, as.is = TRUE), "multibyte")
  }
  antes <- list.files(tempdir(), pattern = "^importinegi_")
  leidos <- leer_dbf(archivo)
  expect_identical(list.files(tempdir(), pattern = "^importinegi_"), antes)
  expect_named(leidos, c("FOLIO", "TAMA\u00d1O_LOC", "TAMA\u00d1O", "NOMBRE"))
  expect_true(all(validUTF8(names(leidos))))
  expect_identical(Encoding(names(leidos)), c("unknown", "UTF-8", "UTF-8", "unknown"))
  # Lo demas es igual: los valores, los tipos y los atributos
  names(leidos) <- names(datos)
  expect_identical(leidos, esperado)

  # Si el archivo declara otra pagina de codigos, se usa esa: en la 850, la
  # letra es el byte A5
  raya[5] <- as.raw(0xa5)
  dbf_con_nombre(original, 2, raya, archivo, pagina = as.raw(0x02))
  expect_identical(dbf_codificacion(archivo), "CP850")
  expect_identical(names(leer_dbf(archivo))[2], "TAMA\u00d1O_LOC")
})

test_that("dbf_nombres() devuelve los nombres de los campos y tolera un encabezado que no se puede leer", {
  archivo <- withr::local_tempfile(fileext = ".dbf")
  foreign::write.dbf(data.frame(CLAVE = "A001", UN_NOMBRE_ = 1L, stringsAsFactors = FALSE), archivo)
  expect_identical(vapply(dbf_nombres(archivo), rawToChar, character(1)), c("CLAVE", "UN_NOMBRE_"))
  expect_identical(nrow(dbf_nombres_no_ascii(archivo)), 0L)
  vacio <- withr::local_tempfile(fileext = ".dbf")
  file.create(vacio)
  expect_identical(dbf_nombres(vacio), list())
  expect_identical(nrow(dbf_nombres_no_ascii(vacio)), 0L)
})

test_that("dbf_campos() devuelve NA si el encabezado no se puede leer", {
  vacio <- withr::local_tempfile(fileext = ".dbf")
  file.create(vacio)
  expect_identical(dbf_campos(vacio), NA_integer_)
  corto <- withr::local_tempfile(fileext = ".dbf")
  writeBin(as.raw(c(3, 124, 1, 1, 2, 0, 0, 0, 200, 0, 6, 0)), corto)
  expect_identical(dbf_campos(corto), NA_integer_)
})

test_that("dbf_borrados() tolera archivos vacios, cortos o con muchos registros", {
  vacio <- withr::local_tempfile(fileext = ".dbf")
  file.create(vacio)
  expect_identical(dbf_borrados(vacio), logical())

  # Un archivo mas corto de lo que declara su encabezado
  archivo <- withr::local_tempfile(fileext = ".dbf")
  foreign::write.dbf(data.frame(CLAVE = sprintf("A%03d", 1:6), stringsAsFactors = FALSE), archivo)
  bytes <- readBin(archivo, "raw", n = file.size(archivo))
  entero <- function(x) sum(as.numeric(x) * 256^(seq_along(x) - 1))
  inicio <- entero(bytes[9:10])
  largo <- entero(bytes[11:12])
  corto <- withr::local_tempfile(fileext = ".dbf")
  writeBin(bytes[seq_len(inicio + 4 * largo)], corto)
  expect_identical(dbf_borrados(corto), rep(FALSE, 4))

  # Mas registros de los que caben en un bloque de lectura
  grande <- withr::local_tempfile(fileext = ".dbf")
  filas <- 60000L
  foreign::write.dbf(data.frame(TEXTO = rep(strrep("x", 200), filas), stringsAsFactors = FALSE), grande)
  bytes <- readBin(grande, "raw", n = file.size(grande))
  inicio <- entero(bytes[9:10])
  largo <- entero(bytes[11:12])
  expect_gt(filas * largo, 8 * 1024^2)
  borrar <- c(1L, 41235L, 41236L, filas)
  bytes[inicio + 1 + (borrar - 1) * largo] <- as.raw(0x2a)
  writeBin(bytes, grande)
  expect_identical(which(dbf_borrados(grande)), borrar)
  expect_identical(nrow(leer_dbf(grande)), filas - 4L)
})

test_that("leer_csv() lee sin avisos un CSV que no termina con salto de linea", {
  archivo <- withr::local_tempfile(fileext = ".csv")
  # Una tabla de una sola fila, como las del censo de derechos humanos federal
  writeBin(charToRaw("re_snn1,re_snn2\r\n1,2"), archivo)
  expect_warning(utils::read.csv(archivo), "readTableHeader")
  expect_no_warning(datos <- leer_csv(archivo))
  expect_identical(datos, data.frame(re_snn1 = "1", re_snn2 = "2"))
  # Con mas filas tampoco se pierde la ultima
  writeBin(charToRaw("a,b\n1,2\n3,4\n5,6"), archivo)
  expect_no_warning(datos <- leer_csv(archivo))
  expect_identical(datos, data.frame(a = c("1", "3", "5"), b = c("2", "4", "6")))
})

test_that("nulos_a_na() convierte el texto NULL en NA y no toca lo demas", {
  datos <- data.frame(
    cantidad = c("1", "NULL", " NULL ", "3"),
    variantes = c("null", "Null", " nuLL", "4"),
    texto = c("NULLIDAD", "nulo", "valor NULL", "null y vacio"),
    numero = c(1, 2, 3, 4),
    categoria = factor(c("a", "NULL", "b", "null")),
    stringsAsFactors = FALSE
  )
  datos$lista <- I(list(1, "NULL", 3, 4))
  limpio <- nulos_a_na(datos)
  expect_identical(limpio$cantidad, c("1", NA, NA, "3"))
  # No distingue mayusculas de minusculas
  expect_identical(limpio$variantes, c(NA, NA, NA, "4"))
  # Solo cuenta la celda completa: un texto que contiene la palabra no cambia
  expect_identical(limpio$texto, datos$texto)
  expect_identical(limpio$numero, datos$numero)
  expect_identical(as.character(limpio$categoria), c("a", NA, "b", NA))
  expect_identical(levels(limpio$categoria), c("a", "b"))
  expect_identical(limpio$lista, datos$lista)
  expect_identical(names(limpio), names(datos))
  # Sin nada que cambiar devuelve la misma tabla, tambien si no tiene filas
  sin_nulos <- data.frame(a = c("x", NA), b = 1:2, stringsAsFactors = FALSE)
  expect_identical(nulos_a_na(sin_nulos), sin_nulos)
  expect_identical(nulos_a_na(sin_nulos[0, ]), sin_nulos[0, ])
})

test_that("nulos_a_na() acepta texto que no es UTF-8 valido", {
  datos <- data.frame(a = c("NULL", "ni\xf1o", "x"), stringsAsFactors = FALSE)
  expect_identical(nulos_a_na(datos)$a[c(1, 3)], c(NA, "x"))
})

test_that("leer_csv() y leer_dbf() devuelven como NA el texto NULL", {
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("clave,total,nota", "01,5,NULL", "02,NULL,\"Null\"", "03, null ,valor NULL"), csv)
  datos <- leer_csv(csv)
  expect_identical(datos$clave, c("01", "02", "03"))
  expect_identical(datos$total, c("5", NA, NA))
  expect_identical(datos$nota, c(NA, NA, "valor NULL"))
  # Sin el texto "NULL", la columna se puede convertir a numero
  expect_identical(leer_tabla(csv, convertir = TRUE)$total, c(5L, NA, NA))

  dbf <- withr::local_tempfile(fileext = ".dbf")
  foreign::write.dbf(
    data.frame(clave = c("01", "02", "03"), total = c("NULL", "7", "8"), stringsAsFactors = FALSE), dbf
  )
  expect_identical(leer_dbf(dbf)$total, c(NA, "7", "8"))
  expect_identical(foreign::read.dbf(dbf, as.is = TRUE)$total, c("NULL", "7", "8"))
})

test_that("leer_xlsx() devuelve como NA el texto NULL", {
  testthat::skip_if_not_installed("readxl")
  datos <- leer_tabla(muestra("intercensal/con_nulos.xlsx"))
  expect_identical(datos$CVE_ENT, c("01", "06", "14"))
  expect_identical(datos$NOM_ENT, c("Aguascalientes", NA, "Jalisco"))
  expect_identical(datos$POBTOT, c("900000", "250000", NA))
  expect_identical(datos$NOTA, c("NULL en otro texto", "nulo", NA))
})

test_that("las funciones que leen por su cuenta aplican nulos_a_na() a su resultado", {
  # Las capas no pasan por leer_dbf(): las leen marcogeo_leer(), de un
  # shapefile, y rnc_leer_gpkg(), de un GeoPackage. enoe() ya lee con
  # leer_dbf(). La regla se prueba con sus muestras en test-enoe.R, en
  # test-sig_mg.R y en test-sig_rnc.R
  for (funcion in list(marcogeo_leer, rnc_leer_gpkg)) {
    expect_true(any(grepl("nulos_a_na", deparse(body(funcion)), fixed = TRUE)))
  }
})

test_that("nulos_a_na() convierte otras marcas cuando se le indican", {
  datos <- data.frame(
    administra = c("Federal", "N/A", " n/a ", "N/D", "NULL"),
    nombre = c("Acceso N/A", "N/Disponible", "n/d", "N/A.", "Null"),
    numero = 1:5,
    categoria = factor(c("N/A", "si", "N/D", "no", "null")),
    stringsAsFactors = FALSE
  )
  # Por omision, solo "NULL"
  expect_identical(nulos_a_na(datos)$administra, c("Federal", "N/A", " n/a ", "N/D", NA))
  # Con otras marcas: la celda completa, sin distinguir mayusculas ni
  # espacios en los extremos
  limpio <- nulos_a_na(datos, marcas = c("N/A", "N/D"))
  expect_identical(limpio$administra, c("Federal", NA, NA, NA, "NULL"))
  expect_identical(limpio$nombre, c("Acceso N/A", "N/Disponible", NA, "N/A.", "Null"))
  expect_identical(limpio$numero, datos$numero)
  expect_identical(as.character(limpio$categoria), c(NA, "si", NA, "no", "null"))
  # Los caracteres con significado en una expresion regular se toman tal cual
  puntos <- data.frame(a = c("n.d.", "nxdx", "N.D."), stringsAsFactors = FALSE)
  expect_identical(nulos_a_na(puntos, marcas = "N.D.")$a, c(NA, "nxdx", NA))
  # Las marcas de sig_mg() y sig_rnc(): "no aplica", con siglas o con palabras.
  # "N/D", "No disponible" y "Ninguno" no son de ellas
  palabras <- data.frame(
    a = c("No Aplica", "NO DISPONIBLE", " no aplica ", "Ninguno", "No aplica aqu\u00ed", "N/A", "n/d"),
    stringsAsFactors = FALSE
  )
  expect_identical(
    nulos_a_na(palabras, marcas = marcas_no_aplica())$a,
    c(NA, "NO DISPONIBLE", NA, "Ninguno", "No aplica aqu\u00ed", NA, "n/d")
  )
  expect_identical(nulos_a_na(palabras, marcas = c("NULL", marcas_no_aplica()))$a[4], "Ninguno")
})

test_that("leer_dbf() marca como UTF-8 el texto que ya lo es", {
  # La tabla de tarifas de la Red Nacional de Caminos esta en UTF-8, aunque su
  # DBF declare una pagina de codigos de Windows
  dbf <- withr::local_tempfile(fileext = ".dbf")
  nombres <- c("Tepotzotl\u00e1n", "Torre\u00f3n", "Palmillas")
  foreign::write.dbf(data.frame(clave = 1:3, nombre = enc2utf8(nombres), stringsAsFactors = FALSE), dbf)
  conexion <- file(dbf, open = "r+b")
  seek(conexion, where = 29, rw = "write")
  writeBin(as.raw(0x57), conexion)
  close(conexion)
  expect_identical(dbf_codificacion(dbf), "CP1252")
  datos <- leer_dbf(dbf)
  expect_identical(datos$nombre, nombres)
  expect_identical(Encoding(datos$nombre), c("UTF-8", "UTF-8", "unknown"))
  expect_identical(charToRaw(datos$nombre[2]), charToRaw(enc2utf8("Torre\u00f3n")))
})

test_that("nulos_a_na() conserva los objetos espaciales de sf", {
  testthat::skip_if_not_installed("sf")
  mapa <- sf::st_sf(
    nombre = c("Centro", "NULL"), clave = c("NULL", "02"),
    geometry = sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 1))),
    stringsAsFactors = FALSE
  )
  limpio <- nulos_a_na(mapa)
  expect_s3_class(limpio, "sf")
  expect_identical(limpio$nombre, c("Centro", NA))
  expect_identical(limpio$clave, c(NA, "02"))
  expect_identical(sf::st_geometry(limpio), sf::st_geometry(mapa))
})
