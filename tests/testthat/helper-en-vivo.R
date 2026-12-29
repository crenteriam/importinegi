# Utilidades de las pruebas en vivo (tests/testthat/test-en-vivo-*.R), que
# descargan archivos reales del INEGI. Solo corren con IMPORTINEGI_EN_VIVO=true
# (ver omitir_si_no_en_vivo() y .github/workflows/pruebas-en-vivo.yaml).

# Omite la prueba si no es en vivo y conserva las descargas durante la
# ejecucion: varias pruebas leen el mismo zip.
en_vivo <- function(entorno = parent.frame()) {
  omitir_si_no_en_vivo()
  withr::local_options(
    importinegi.cache = TRUE,
    importinegi.cache_dir = file.path(tempdir(), "descargas_en_vivo"),
    .local_envir = entorno
  )
}

# Avisos de una llamada, sin los de la descarga. Las pruebas en vivo conservan los zip, y
# desde la segunda lectura de un archivo la funcion dice que usa la copia local.
avisos_en_vivo <- function(expr) {
  mensajes <- avisos(expr)
  mensajes[!grepl("^Usando la copia local ", mensajes)]
}

# Entidad con el archivo mas pequeño de una base, o NA si el registro no la tiene.
entidad_menor <- function(programa, year, base) {
  archivos <- poblacion_archivos(programa, year, base)
  archivos <- archivos[archivos$clave != "00", ]
  if (nrow(archivos) == 0) NA_character_ else archivos$clave[which.min(archivos$bytes)]
}

# Escribe el contenido del zip de una entidad.
describir_zip <- function(programa, year, base, clave) {
  archivos <- poblacion_archivos(programa, year, base)
  fila <- archivos[archivos$clave == clave, ]
  zip <- suppressMessages(inegi_descargar(fila$url))
  carpeta <- inegi_descomprimir(zip)
  on.exit(unlink(carpeta, recursive = TRUE))
  tablas <- buscar_archivos(carpeta, extension = "dbf")
  paginas <- vapply(tablas, function(tabla) sprintf("%02x", as.integer(readBin(tabla, "raw", n = 32)[30])), character(1))
  # Campos que declara cada DBF y bytes del encabezado que sobran despues de la
  # lista de campos (Visual FoxPro reserva 263)
  campos <- vapply(tablas, dbf_campos, integer(1))
  sobran <- vapply(seq_along(tablas), function(i) {
    largo <- sum(as.numeric(readBin(tablas[i], "raw", n = 12)[9:10]) * c(1, 256))
    largo - 32 - 32 * campos[i] - 1
  }, numeric(1))
  cat("[en vivo] ", programa, " ", year, " ", base, " ", clave, ": ", basename(fila$url), " (", fila$tamano,
      ") contiene: ", paste(list.files(carpeta, recursive = TRUE), collapse = " | "),
      if (length(tablas) > 0) paste0("; byte de pagina de codigos: ", paste(unique(paginas), collapse = ", "),
                                     "; campos declarados: ", paste(campos, collapse = ", "),
                                     "; bytes de mas en el encabezado: ", paste(sobran, collapse = ", ")),
      "\n", sep = "")
  invisible(campos)
}

# Comprueba que una tabla no tenga columnas con los nombres que R pone a las
# que el archivo no nombra ("X", "X.", "X.1"...), ni los mensajes en ingles de
# foreign::read.dbf() que las anuncian.
revisar_columnas <- function(etiqueta, datos, mensajes = character()) {
  inventadas <- grep("^X(\\.+[0-9]*)*$", names(datos), value = TRUE)
  expect_identical(inventadas, character(), info = paste(etiqueta, "columnas sin nombre"))
  expect_false(any(grepl("^Field name", mensajes)), info = paste(etiqueta, "mensajes de foreign::read.dbf()"))
}

# Comprueba que, sin `nivel`, un aviso diga cuantas filas de totales se quitaron (regla
# A-11). `niveles` es el nivel de todas las filas de la tabla y `detalle`, el que se
# devuelve por omision.
revisar_aviso_nivel <- function(etiqueta, mensajes, niveles, detalle) {
  aviso <- grep("No indicaste `nivel`", mensajes, value = TRUE, fixed = TRUE)
  expect_length(aviso, 1)
  quitadas <- format(sum(niveles != detalle), big.mark = ",")
  expect_true(any(grepl(paste("Se quitaron", quitadas, "filas"), aviso, fixed = TRUE)), info = etiqueta)
  cat("[en vivo] ", etiqueta, " aviso: ", aviso, sep = "")
}

# Textos distintos de una tabla, de una capa o de una lista de tablas.
textos_distintos <- function(datos) {
  if (inherits(datos, "sf")) {
    datos <- sf::st_drop_geometry(datos)
  }
  tablas <- if (is.data.frame(datos)) list(datos) else datos
  textos <- unlist(lapply(tablas, function(tabla) {
    lapply(tabla[vapply(tabla, is.character, logical(1))], unique)
  }), use.names = FALSE)
  textos <- unique(as.character(textos))
  textos[!is.na(textos)]
}

# Comprueba el texto de una tabla, de una capa o de una lista de tablas: que este
# en UTF-8, que no tenga espacios en los extremos y que no queden textos danados
# (texto_danado()). `sin_arreglo` es el numero de textos distintos que el INEGI
# publica danados y que no se pueden corregir, porque les falta una letra. Muestra
# los danados y algunos valores con acento; con `mostrar = FALSE`, solo cuantos son,
# para las tablas con nombres, telefonos y correos: el registro de GitHub es publico.
revisar_texto <- function(etiqueta, datos, sin_arreglo = 0, mostrar = TRUE) {
  textos <- textos_distintos(datos)
  validos <- validUTF8(textos)
  expect_true(all(validos), info = paste(etiqueta, "texto que no es UTF-8"))
  textos <- textos[validos]
  con_borde <- grep("^[ \t\r\n]|[ \t\r\n]$", textos, value = TRUE)
  expect_identical(if (mostrar) con_borde else character(length(con_borde)), character(), info = paste(etiqueta, "espacios en los extremos"))
  danados <- textos[texto_danado(textos)]
  con_acento <- grep("[^ -~]", textos, value = TRUE)
  ejemplos <- function(valores) {
    if (mostrar && length(valores) > 0) paste0(" (", paste(utils::head(valores, 5), collapse = " | "), ")")
  }
  cat("[en vivo] ", etiqueta, " textos distintos: ", length(textos), "; con acento: ", length(con_acento), ejemplos(con_acento),
      if (length(danados) > 0) paste0("; danados: ", length(danados), ejemplos(danados)), "\n", sep = "")
  expect_lte(length(danados), sin_arreglo, label = paste(etiqueta, "textos danados"))
  invisible(textos)
}

describir_tabla <- function(etiqueta, datos) {
  tipos <- paste0(names(datos), "=", vapply(datos, function(x) class(x)[1], character(1)))
  cat("[en vivo] ", etiqueta, ": ", nrow(datos), " filas x ", ncol(datos), " columnas. ",
      paste(utils::head(tipos, 16), collapse = ", "), if (length(tipos) > 16) ", ...", "\n", sep = "")
}

# Niveles de agregacion de una tabla, como texto ("entidad=1, municipio=10, ...").
resumir_niveles <- function(niveles) {
  paste(names(table(niveles)), table(niveles), sep = "=", collapse = ", ")
}

# Revisa un DBF sin interpretarlo: registros que declara, registros marcados
# como borrados y campos numericos sin decimales declarados que tienen un punto
# decimal en algun registro (foreign::read.dbf() los leeria como enteros y
# perderia los decimales).
revisar_dbf <- function(archivo) {
  conexion <- file(archivo, open = "rb")
  on.exit(close(conexion))
  entero <- function(x) sum(as.numeric(x) * 256^(seq_along(x) - 1))
  encabezado <- readBin(conexion, "raw", n = 32)
  declarados <- entero(encabezado[5:8])
  inicio <- entero(encabezado[9:10])
  largo <- entero(encabezado[11:12])
  resto <- readBin(conexion, "raw", n = inicio - 32)
  campos <- 0
  while (32 * campos < length(resto) && resto[32 * campos + 1] != as.raw(0x0d)) {
    campos <- campos + 1
  }
  descriptor <- matrix(resto[seq_len(campos * 32)], nrow = 32)
  nombre <- apply(descriptor[1:11, , drop = FALSE], 2, function(x) rawToChar(x[cumsum(x == as.raw(0)) == 0]))
  tipo <- rawToChar(descriptor[12, ], multiple = TRUE)
  ancho <- as.integer(descriptor[17, ])
  decimales <- as.integer(descriptor[18, ])
  # Los registros, uno por columna de la matriz
  registros <- readBin(conexion, "raw", n = declarados * largo)
  completos <- length(registros) %/% largo
  length(registros) <- completos * largo
  dim(registros) <- c(largo, completos)
  desde <- cumsum(c(2, ancho))[seq_len(campos)]
  enteros <- which(tipo %in% c("N", "F") & decimales == 0)
  con_punto <- vapply(enteros, function(i) {
    any(registros[desde[i] + seq_len(ancho[i]) - 1, , drop = FALSE] == as.raw(0x2e))
  }, logical(1))
  list(
    declarados = declarados,
    leidos = as.numeric(completos),
    borrados = sum(registros[1, ] == as.raw(0x2a)),
    con_decimales = nombre[enteros[con_punto]],
    tipos = table(tipo),
    ancho_registro = c(declarado = largo, campos = 1 + sum(ancho))
  )
}
