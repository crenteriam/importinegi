# Las muestras de fixtures/sig las genera data-raw/muestras_sig.R.

# Servidor local con las muestras, sin esperas y sin indices en la memoria.
zip_local <- function(entorno = parent.frame()) {
  memoria_borrar()
  withr::defer(memoria_borrar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")), importinegi.espera = 0, .local_envir = entorno
  )
  servidor
}

ruta_producto <- function(archivo) {
  paste0("/contenidos/productos/prod_serv/contenidos/espanol/bvinegi/productos/geografia/marcogeo/", archivo)
}

test_that("zip_numero() y zip_campo() leen enteros con el byte menos significativo primero", {
  expect_identical(zip_numero(as.raw(c(0x01, 0x02))), 513)
  expect_identical(zip_numero(as.raw(c(0xff, 0xff, 0xff, 0xff))), 4294967295)
  # Ocho bytes: mas alla de lo que cabe en un entero de R
  expect_identical(zip_numero(as.raw(c(0, 0, 0, 0, 1, 0, 0, 0))), 4294967296)
  bytes <- as.raw(c(0xaa, 0x10, 0x27, 0x00, 0x00))
  expect_identical(zip_campo(bytes, 1, 1, 2), 10000)
})

test_that("zip_indice_local() lista el contenido de un zip igual que utils::unzip()", {
  for (archivo in c("muestra_dbf.zip", "anidado.zip", "sig/capa_2025_1_00_MUN.zip")) {
    indice <- zip_indice_local(muestra(archivo))
    listado <- utils::unzip(muestra(archivo), list = TRUE)
    expect_named(indice, c("nombre", "original", "metodo", "comprimido", "tamano", "posicion", "crc", "fin"))
    expect_identical(indice$nombre, listado$Name, info = archivo)
    expect_identical(indice$original, listado$Name, info = archivo)
    expect_equal(indice$tamano, listado$Length, info = archivo)
    expect_true(all(indice$metodo %in% c(0, 8)), info = archivo)
  }
})

test_that("zip_indice_local() distingue los archivos guardados sin comprimir", {
  indice <- zip_indice_local(muestra("sig/producto_889463526636_s.zip"))
  expect_identical(indice$nombre, c("01_aguascalientes.zip", "06_colima.zip"))
  expect_identical(indice$metodo, c(0, 0))
  expect_identical(indice$comprimido, indice$tamano)
  # La posicion es la del encabezado de cada archivo dentro del zip
  bytes <- readBin(muestra("sig/producto_889463526636_s.zip"), what = "raw", n = 1e5)
  for (posicion in indice$posicion) {
    expect_true(zip_firma(bytes, posicion + 1, c(0x50, 0x4b, 0x03, 0x04)))
  }
})

test_that("zip_indice_local() lee nombres que no son UTF-8 y separadores con barra invertida", {
  # Nombres en la pagina de codigos de DOS: cada byte que no es ASCII queda
  # como "_" y el nombre original no se puede usar
  indice <- zip_indice_local(muestra("cndhf/cndhf2017_capacitacion.zip"))
  ajenos <- is.na(indice$original)
  expect_true(any(ajenos))
  expect_true(all(grepl("_", indice$nombre[ajenos], fixed = TRUE)))
  expect_true(all(validUTF8(indice$nombre)))
  expect_false(any(grepl("\\", indice$nombre, fixed = TRUE)))
  # La barra invertida se devuelve como "/", y el nombre original se conserva
  indice <- zip_indice_local(muestra("cndhf/cndhf2017_participacion.zip"))
  expect_true("metadatos/" %in% indice$nombre)
  expect_true("metadatos\\" %in% indice$original)

  indice <- zip_indice_local(muestra("sig/producto_702825296520_s.zip"))
  expect_identical(sum(is.na(indice$original)), 1L)
  expect_match(indice$nombre[is.na(indice$original)], "^LEEME MARCO GEOESTAD_STICO 2010")
})

test_that("zip_indice_local() lee el indice en formato zip64", {
  indice <- zip_indice_local(muestra("sig/zip64.zip"))
  expect_identical(indice$nombre, c("carpeta/uno.txt", "dos.txt"))
  expect_identical(indice$tamano, c(360, 18))
  expect_identical(indice$metodo, c(8, 8))
  expect_identical(indice$posicion[1], 0)
  expect_gt(indice$posicion[2], 0)
  # La posicion es la del encabezado de cada archivo dentro del zip. El
  # contenido no se extrae aqui: utils::unzip() de R 4.1 no abre los zip en
  # formato zip64.
  bytes <- readBin(muestra("sig/zip64.zip"), what = "raw", n = 1e4)
  for (posicion in indice$posicion) {
    expect_true(zip_firma(bytes, posicion + 1, c(0x50, 0x4b, 0x03, 0x04)))
  }
})

test_that("zip_indice_local() encuentra el indice aunque no quepa en el tramo final", {
  completo <- zip_indice_local(muestra("sig/producto_702825296520_s.zip"))
  local_mocked_bindings(zip_tamano_cola = function() 100)
  expect_identical(zip_indice_local(muestra("sig/producto_702825296520_s.zip")), completo)
  expect_identical(zip_indice_local(muestra("sig/zip64.zip"))$nombre, c("carpeta/uno.txt", "dos.txt"))
})

test_that("zip_indice_local() rechaza lo que no es un zip", {
  expect_error(zip_indice_local(muestra("no_encontrada.html")), "no es un zip v\u00e1lido")
  # Un archivo que empieza como zip pero no tiene indice
  truncado <- withr::local_tempfile(fileext = ".zip")
  writeBin(readBin(muestra("muestra_dbf.zip"), what = "raw", n = 60), truncado)
  expect_error(zip_indice_local(truncado), "no se encontr\u00f3 su \u00edndice")
})

test_that("zip_exigir_metodos() explica que R no abre Deflate64", {
  indice <- zip_indice_local(muestra("sig/capa_deflate64.zip"))
  expect_true(9 %in% indice$metodo)
  expect_error(
    zip_exigir_metodos(indice, muestra("sig/capa_deflate64.zip")),
    "R no puede descomprimir .*2025_1_00_FM[.]dbf.* de capa_deflate64[.]zip: el INEGI lo comprimi\u00f3 con Deflate64"
  )
  # utils::unzip() solo avisa que el zip esta dañado
  carpeta <- withr::local_tempdir()
  expect_warning(utils::unzip(muestra("sig/capa_deflate64.zip"), exdir = carpeta))
  expect_true(zip_exigir_metodos(zip_indice_local(muestra("muestra_dbf.zip")), "muestra_dbf.zip"))
  expect_identical(
    unname(zip_metodo(c(0, 8, 9, 12, 14, 99))),
    c("sin comprimir", "Deflate", "Deflate64", "BZIP2", "LZMA", "m\u00e9todo 99")
  )
})

test_that("zip_posicion() escribe posiciones grandes sin notacion cientifica", {
  expect_identical(zip_posicion(2623314163), "2623314163")
  expect_identical(zip_posicion(1e5), "100000")
  expect_identical(zip_posicion(0), "0")
})

test_that("zip_remoto_indice() lee el indice de un zip remoto sin descargarlo completo", {
  servidor <- zip_local()
  archivo <- muestra("sig/producto_794551067284_s.zip")
  local_mocked_bindings(zip_tamano_cola = function() 400)
  antes <- descargas_sig(servidor)
  indice <- zip_remoto_indice(ruta_producto("794551067284_s.zip"))
  despues <- descargas_sig(servidor)
  expect_identical(indice, zip_indice_local(archivo))
  expect_identical(indice$nombre, c("01_aguascalientes.zip", "06_colima.zip", "mgagro2022_integrado.zip"))
  # Una sola solicitud, de los ultimos 400 bytes
  expect_identical(despues$solicitudes - antes$solicitudes, 1)
  expect_identical(despues$bytes - antes$bytes, 400)
  # La segunda vez sale de la memoria de la sesion
  expect_identical(zip_remoto_indice(ruta_producto("794551067284_s.zip")), indice)
  expect_identical(descargas_sig(servidor)$solicitudes, despues$solicitudes)
})

test_that("zip_remoto_indice() pide el indice aparte cuando no cabe en el tramo final", {
  servidor <- zip_local()
  local_mocked_bindings(zip_tamano_cola = function() 60)
  antes <- descargas_sig(servidor)
  indice <- zip_remoto_indice(ruta_producto("794551067284_s.zip"))
  despues <- descargas_sig(servidor)
  expect_identical(indice, zip_indice_local(muestra("sig/producto_794551067284_s.zip")))
  expect_identical(despues$solicitudes - antes$solicitudes, 2)
  expect_lt(despues$bytes - antes$bytes, file.size(muestra("sig/producto_794551067284_s.zip")))
})

test_that("zip_remoto_indice() se detiene si el archivo no existe o el servidor no atiende la solicitud parcial", {
  servidor <- zip_local()
  # El INEGI responde 200 con una pagina HTML cuando el archivo no existe
  expect_error(
    zip_remoto_indice(ruta_producto("no_existe_s.zip")),
    "El INEGI no tiene publicado el archivo .*no_existe_s[.]zip"
  )
  expect_error(zip_remoto_indice("/datos/404.zip"), "c\u00f3digo 404 a la descarga parcial")
  # Servidor que no atiende la cabecera Range: responde con el archivo completo
  error <- tryCatch(zip_remoto_indice("/datos/muestra_dbf.zip"), error = function(e) e)
  expect_s3_class(error, "importinegi_sin_parcial")
  expect_match(conditionMessage(error), "c\u00f3digo 200 a la descarga parcial")
})

test_that("zip_remoto_entrada() descarga solo una parte del zip remoto", {
  servidor <- zip_local()
  local_mocked_bindings(zip_tamano_cola = function() 400)
  url <- ruta_producto("794551067284_s.zip")
  indice <- zip_remoto_indice(url)
  entrada <- indice[indice$nombre == "06_colima.zip", ]
  destino <- file.path(withr::local_tempdir(), "sub", "colima.zip")
  antes <- descargas_sig(servidor)
  expect_message(
    resultado <- zip_remoto_entrada(url, entrada, destino),
    "Descargando 06_colima[.]zip \\(.*es una parte de 794551067284_s[.]zip\\)"
  )
  despues <- descargas_sig(servidor)
  expect_identical(resultado, destino)
  # Dos solicitudes: el encabezado del archivo (30 bytes) y sus datos
  expect_identical(despues$solicitudes - antes$solicitudes, 2)
  expect_identical(despues$bytes - antes$bytes, 30 + entrada$comprimido)
  # Lo descargado es identico al archivo que contiene el producto
  carpeta <- withr::local_tempdir()
  utils::unzip(muestra("sig/producto_794551067284_s.zip"), files = "06_colima.zip", exdir = carpeta)
  expect_identical(unname(tools::md5sum(destino)), unname(tools::md5sum(file.path(carpeta, "06_colima.zip"))))
  expect_true(es_zip(destino))
  expect_false(file.exists(paste0(destino, ".parcial")))
  expect_silent(zip_remoto_entrada(url, entrada, destino, silencioso = TRUE))
})

test_that("zip_remoto_entrada() descarga y descomprime un archivo comprimido", {
  servidor <- zip_local()
  local_mocked_bindings(zip_tamano_cola = function() 400)
  # El Marco Geoestadistico 2026 comprime el zip de cada entidad dentro del producto
  url <- ruta_producto("794551207543_s.zip")
  indice <- zip_remoto_indice(url)
  expect_true(all(indice$metodo == 8))
  entrada <- indice[indice$nombre == "06_colima.zip", ]
  destino <- file.path(withr::local_tempdir(), "sub", "colima.zip")
  antes <- descargas_sig(servidor)
  expect_message(
    resultado <- zip_remoto_entrada(url, entrada, destino),
    "Descargando 06_colima[.]zip \\(.*es una parte de 794551207543_s[.]zip\\)"
  )
  despues <- descargas_sig(servidor)
  expect_identical(resultado, destino)
  # Una sola solicitud: el tramo que ocupa el archivo, con su encabezado
  expect_identical(despues$solicitudes - antes$solicitudes, 1)
  expect_identical(despues$bytes - antes$bytes, entrada$fin - entrada$posicion)
  expect_lt(despues$bytes - antes$bytes, entrada$tamano)
  # Lo descargado es identico al archivo que contiene el producto, ya descomprimido
  carpeta <- withr::local_tempdir()
  utils::unzip(muestra("sig/producto_794551207543_s.zip"), files = "06_colima.zip", exdir = carpeta)
  expect_identical(unname(tools::md5sum(destino)), unname(tools::md5sum(file.path(carpeta, "06_colima.zip"))))
  expect_identical(file.size(destino), entrada$tamano)
  expect_true(es_zip(destino))
  # No queda nada mas en la carpeta
  expect_identical(list.files(dirname(destino)), "colima.zip")
  expect_silent(zip_remoto_entrada(url, entrada, destino, silencioso = TRUE))
  # Un metodo de compresion que R no abre se reporta antes de descargar
  entrada$metodo <- 9
  antes <- descargas_sig(servidor)
  expect_error(
    zip_remoto_entrada(url, entrada, destino),
    "R no puede descomprimir \"06_colima[.]zip\" de 794551207543_s[.]zip: el INEGI lo comprimi\u00f3 con Deflate64"
  )
  expect_identical(descargas_sig(servidor)$solicitudes, antes$solicitudes)
})

test_that("zip_remoto_entrada() se detiene si el archivo comprimido llega da\u00f1ado", {
  servidor <- zip_local()
  url <- ruta_producto("794551207543_s.zip")
  entrada <- zip_remoto_indice(url)[2, ]
  # El indice dice que el archivo mide mas de lo que resulta al descomprimirlo
  entrada$tamano <- entrada$tamano + 10
  destino <- file.path(withr::local_tempdir(), "colima.zip")
  expect_error(
    zip_remoto_entrada(url, entrada, destino, silencioso = TRUE),
    "La descarga de 06_colima[.]zip qued\u00f3 incompleta[.] Intenta de nuevo[.]"
  )
  expect_identical(list.files(dirname(destino)), character())
})

test_that("zip_remoto_entrada() comprueba que el indice corresponda al contenido", {
  servidor <- zip_local()
  url <- ruta_producto("794551067284_s.zip")
  entrada <- zip_remoto_indice(url)[2, ]
  entrada$posicion <- entrada$posicion + 5
  expect_error(zip_remoto_entrada(url, entrada, withr::local_tempfile(), silencioso = TRUE), "no corresponde a su contenido")
})

# Fuentes: lectura por tramos y descarga de archivos comprimidos ---------------------

ruta_rnc <- function(archivo) {
  paste0("/contenidos/productos/prod_serv/contenidos/espanol/bvinegi/productos/geografia/caminos/", archivo)
}

# Extrae un zip en una carpeta temporal y devuelve la suma de comprobacion de
# cada archivo, con su nombre.
sumas_de_zip <- function(zip, entorno = parent.frame()) {
  carpeta <- withr::local_tempdir(.local_envir = entorno)
  utils::unzip(zip, exdir = carpeta)
  archivos <- list.files(carpeta, recursive = TRUE)
  stats::setNames(unname(tools::md5sum(file.path(carpeta, archivos))), archivos)
}

test_that("el indice dice donde termina cada archivo y trae su suma de comprobacion", {
  zip <- muestra("sig/capa_2025_1_00_MUN.zip")
  indice <- zip_indice_local(zip)
  # Cada archivo termina donde empieza el siguiente; el ultimo, en el indice
  expect_identical(indice$fin[-nrow(indice)], indice$posicion[-1])
  expect_gt(indice$fin[nrow(indice)], indice$posicion[nrow(indice)] + 30 + indice$comprimido[nrow(indice)] - 1)
  bytes <- readBin(zip, what = "raw", n = file.size(zip))
  expect_true(zip_firma(bytes, indice$fin[nrow(indice)] + 1, c(0x50, 0x4b, 0x01, 0x02)))
  # La suma de comprobacion es un numero de 32 bits y cambia con el contenido
  expect_true(all(indice$crc >= 0 & indice$crc < 2^32))
  expect_identical(anyDuplicated(indice$crc), 0L)
  # Aunque el zip guarde sus archivos en otro orden
  desordenado <- indice[c(3, 1, 2), ]
  expect_identical(desordenado$fin, indice$fin[c(3, 1, 2)])
  # Un zip sin archivos
  vacio <- withr::local_tempfile(fileext = ".zip")
  writeBin(c(as.raw(c(0x50, 0x4b, 0x05, 0x06)), raw(18)), vacio)
  expect_named(zip_indice_local(vacio), c("nombre", "original", "metodo", "comprimido", "tamano", "posicion", "crc", "fin"))
  expect_identical(nrow(zip_indice_local(vacio)), 0L)
})

test_that("zip_bytes() escribe enteros con el byte menos significativo primero", {
  expect_identical(zip_bytes(513, 2), as.raw(c(0x01, 0x02)))
  expect_identical(zip_bytes(0, 4), raw(4))
  expect_identical(zip_bytes(4294967295, 4), as.raw(c(0xff, 0xff, 0xff, 0xff)))
  expect_identical(zip_numero(zip_bytes(3110656367, 4)), 3110656367)
})

test_that("zip_fuente_local() lee el indice y los tramos de un zip en disco", {
  zip <- muestra("sig/capa_2025_1_00_MUN.zip")
  fuente <- zip_fuente_local(zip)
  expect_identical(fuente$tipo, "local")
  expect_identical(fuente$nombre, "capa_2025_1_00_MUN.zip")
  expect_identical(fuente$tamano, file.size(zip))
  expect_identical(zip_fuente_indice(fuente), zip_indice_local(zip))
  bytes <- readBin(zip, what = "raw", n = file.size(zip))
  expect_identical(zip_fuente_leer(fuente, 0, 4), bytes[1:4])
  expect_identical(zip_fuente_leer(fuente, 100, 25), bytes[101:125])
  expect_identical(zip_fuente_leer(fuente, 100, 0), raw())
  expect_error(zip_fuente_local(muestra("no_encontrada.html")), "no es un zip v\u00e1lido")
})

test_that("zip_fuente_empacar() arma un zip nuevo con algunos archivos, sin descomprimirlos", {
  zip <- muestra("sig/capa_2025_1_00_MUN.zip")
  fuente <- zip_fuente_local(zip)
  indice <- zip_fuente_indice(fuente)
  # Archivos comprimidos y guardados sin comprimir, que no son contiguos
  elegidos <- indice[indice$nombre %in% paste0("2025_1_00_MUN.", c("shp", "cpg", "dbf", "shx")), ]
  expect_true(all(c(0, 8) %in% elegidos$metodo))
  destino <- file.path(withr::local_tempdir(), "sub", "municipios.zip")
  nombres <- paste0("municipios.", tools::file_ext(elegidos$nombre))
  expect_silent(resultado <- zip_fuente_empacar(fuente, elegidos, nombres, destino))
  expect_identical(resultado, destino)
  expect_true(es_zip(destino))
  expect_false(file.exists(paste0(destino, ".parcial")))
  # El zip nuevo tiene los nombres pedidos y los mismos tamaños
  listado <- utils::unzip(destino, list = TRUE)
  expect_setequal(listado$Name, nombres)
  expect_identical(sort(listado$Length), sort(elegidos$tamano))
  # Su contenido es identico al del zip original: utils::unzip() comprueba la
  # suma de comprobacion de cada archivo al extraerlo
  originales <- sumas_de_zip(zip)
  nuevos <- sumas_de_zip(destino)
  for (extension in c("shp", "cpg", "dbf", "shx")) {
    expect_identical(
      nuevos[[paste0("municipios.", extension)]], originales[[paste0("2025_1_00_MUN.", extension)]],
      info = extension
    )
  }
  # Los datos se copian tal como estan: mismos metodos y tamaños comprimidos
  nuevo <- zip_indice_local(destino)
  expect_identical(sort(nuevo$comprimido), sort(elegidos$comprimido))
  expect_identical(sort(nuevo$crc), sort(elegidos$crc))
  expect_identical(sort(nuevo$metodo), sort(elegidos$metodo))
})

test_that("zip_fuente_empacar() detecta un contenido que no corresponde al indice", {
  zip <- muestra("sig/capa_2025_1_00_MUN.zip")
  fuente <- zip_fuente_local(zip)
  indice <- zip_fuente_indice(fuente)
  entrada <- indice[indice$nombre == "2025_1_00_MUN.dbf", ]
  destino <- withr::local_tempfile(fileext = ".zip")
  # Posicion equivocada: ahi no hay un encabezado
  movida <- entrada
  movida$posicion <- movida$posicion + 7
  expect_error(zip_fuente_empacar(fuente, movida, "a.dbf", destino), "no corresponde a su contenido")
  expect_false(file.exists(destino))
  # Datos comprimidos truncados: el zip se arma, pero no se puede extraer
  truncada <- entrada
  truncada$comprimido <- truncada$comprimido - 40
  zip_fuente_empacar(fuente, truncada, "a.dbf", destino)
  expect_error(zip_extraer_completo(destino, withr::local_tempdir()), "No se pudo descomprimir")
  # Medida que no corresponde: utils::unzip() no lo nota; la comprobacion, si
  corta <- indice[indice$nombre == "2025_1_00_MUN.cpg", ]
  expect_identical(corta$metodo, 0)
  corta$tamano <- corta$tamano + 3
  zip_fuente_empacar(fuente, corta, "a.cpg", destino)
  expect_length(extraer_zip(destino, withr::local_tempdir()), 1)
  expect_error(
    zip_extraer_completo(destino, withr::local_tempdir()),
    "su contenido no mide lo que indica su \u00edndice"
  )
  # Un zip bien armado se extrae completo
  zip_fuente_empacar(fuente, entrada, "a.dbf", destino)
  carpeta <- withr::local_tempdir()
  expect_identical(zip_extraer_completo(destino, carpeta), carpeta)
  expect_identical(file.size(file.path(carpeta, "a.dbf")), entrada$tamano)
  # Metodo de compresion que R no abre
  ajena <- zip_fuente_local(muestra("sig/capa_deflate64.zip"))
  expect_error(
    zip_fuente_empacar(ajena, zip_fuente_indice(ajena), paste0("x", seq_len(nrow(zip_fuente_indice(ajena)))), destino),
    "el INEGI lo comprimi\u00f3 con Deflate64"
  )
  # Archivos de 4 GB o mas
  enorme <- entrada
  enorme$tamano <- 4294967296
  expect_error(zip_fuente_empacar(fuente, enorme, "a.dbf", destino), "pesan 4 GB o m\u00e1s")
})

test_that("zip_fuente_remota() abre un zip remoto con una sola solicitud parcial", {
  servidor <- zip_local()
  local_mocked_bindings(zip_tamano_cola = function() 400)
  archivo <- muestra("rnc/producto_794551132166_s.zip")
  completo <- file.path(withr::local_tempdir(), "producto.zip")
  antes <- descargas_sig(servidor)
  fuente <- zip_fuente_remota(ruta_rnc("2024/794551132166_s.zip"), completo)
  despues <- descargas_sig(servidor)
  expect_identical(fuente$tipo, "remota")
  expect_identical(fuente$nombre, "794551132166_s.zip")
  expect_identical(fuente$tamano, file.size(archivo))
  expect_identical(length(fuente$cola), 400L)
  expect_null(fuente$completa)
  expect_false(file.exists(completo))
  expect_false(file.exists(paste0(completo, ".parcial")))
  expect_identical(despues$solicitudes - antes$solicitudes, 1)
  expect_identical(despues$bytes - antes$bytes, 400)
  # La fuente queda en la memoria de la sesion
  expect_identical(zip_fuente_remota(ruta_rnc("2024/794551132166_s.zip"), completo), fuente)
  expect_identical(descargas_sig(servidor)$solicitudes, despues$solicitudes)
  # Lo que cae en el final del archivo no se pide otra vez; lo demas, si
  bytes <- readBin(archivo, what = "raw", n = file.size(archivo))
  expect_identical(zip_fuente_leer(fuente, fuente$tamano - 22, 22), utils::tail(bytes, 22))
  expect_identical(descargas_sig(servidor)$solicitudes, despues$solicitudes)
  expect_identical(zip_fuente_leer(fuente, 0, 30), bytes[1:30])
  expect_identical(descargas_sig(servidor)$solicitudes, despues$solicitudes + 1)
  # El indice es el mismo que el del archivo en disco, y tambien se guarda
  indice <- zip_fuente_indice(fuente)
  expect_identical(indice, zip_indice_local(archivo))
  pedidas <- descargas_sig(servidor)$solicitudes
  expect_identical(zip_fuente_indice(fuente), indice)
  expect_identical(descargas_sig(servidor)$solicitudes, pedidas)
})

test_that("zip_fuente_empacar() descarga de un zip remoto solo los archivos pedidos", {
  servidor <- zip_local()
  local_mocked_bindings(zip_tamano_cola = function() 400)
  archivo <- muestra("rnc/producto_794551132166_s.zip")
  fuente <- zip_fuente_remota(ruta_rnc("2024/794551132166_s.zip"), withr::local_tempfile(fileext = ".zip"))
  indice <- zip_fuente_indice(fuente)
  # Los cinco archivos de una capa son contiguos: una sola solicitud
  capa <- indice[grepl("/puente[.]", indice$nombre), ]
  expect_identical(nrow(capa), 5L)
  destino <- withr::local_tempfile(fileext = ".zip")
  antes <- descargas_sig(servidor)
  zip_fuente_empacar(fuente, capa, basename(capa$nombre), destino)
  despues <- descargas_sig(servidor)
  expect_identical(despues$solicitudes - antes$solicitudes, 1)
  expect_identical(despues$bytes - antes$bytes, max(capa$fin) - min(capa$posicion))
  expect_lt(despues$bytes - antes$bytes, file.size(archivo) / 4)
  originales <- sumas_de_zip(archivo)
  nuevos <- sumas_de_zip(destino)
  expect_identical(unname(nuevos[sort(names(nuevos))]), unname(originales[sort(paste0("conjunto_de_datos/", names(nuevos)))]))
  # Dos archivos que no son contiguos: una solicitud por cada uno, y no se
  # descarga lo que hay entre ellos
  sueltos <- indice[indice$nombre %in% paste0("conjunto_de_datos/", c("puente.dbf", "tarifas.dbf")), ]
  antes <- descargas_sig(servidor)
  zip_fuente_empacar(fuente, sueltos, c("a.dbf", "b.dbf"), destino)
  despues <- descargas_sig(servidor)
  expect_identical(despues$solicitudes - antes$solicitudes, 2)
  expect_identical(despues$bytes - antes$bytes, sum(sueltos$fin - sueltos$posicion))
  expect_setequal(utils::unzip(destino, list = TRUE)$Name, c("a.dbf", "b.dbf"))
})

test_that("zip_fuente_indice() lee el indice de un zip guardado sin comprimir dentro de otro", {
  servidor <- zip_local()
  local_mocked_bindings(zip_tamano_cola = function() 300)
  archivo <- muestra("rnc/producto_702825219000_s.zip")
  carpeta <- withr::local_tempdir()
  utils::unzip(archivo, exdir = carpeta)
  interno_local <- zip_indice_local(file.path(carpeta, "conjunto_de_datos", "red_nacional_de_caminos_2016.zip"))
  for (fuente in list(
    zip_fuente_local(archivo),
    zip_fuente_remota(ruta_rnc("2016/702825219000_s.zip"), withr::local_tempfile(fileext = ".zip"))
  )) {
    externo <- zip_fuente_indice(fuente)
    entrada <- externo[basename(externo$nombre) == "red_nacional_de_caminos_2016.zip", ]
    expect_identical(entrada$metodo, 0)
    inicio <- zip_fuente_datos(fuente, entrada)
    expect_identical(zip_fuente_leer(fuente, inicio, 4), as.raw(c(0x50, 0x4b, 0x03, 0x04)))
    interno <- zip_fuente_indice(fuente, inicio, entrada$comprimido)
    # Mismos archivos; las posiciones son posiciones en el zip de fuera
    expect_identical(interno$nombre, interno_local$nombre)
    expect_identical(interno$crc, interno_local$crc)
    expect_identical(interno$posicion, interno_local$posicion + inicio)
    expect_identical(interno$fin, interno_local$fin + inicio)
    # Y de ahi se empacan sus archivos, sin extraer el zip de dentro
    destino <- withr::local_tempfile(fileext = ".zip")
    tabla <- interno[interno$nombre == "tarifas.dbf", ]
    zip_fuente_empacar(fuente, tabla, "tarifas.dbf", destino)
    expect_identical(
      unname(sumas_de_zip(destino)), unname(sumas_de_zip(file.path(carpeta, "conjunto_de_datos", "red_nacional_de_caminos_2016.zip"))["tarifas.dbf"])
    )
  }
  # Una posicion que no es la de un archivo
  fuente <- zip_fuente_local(archivo)
  falsa <- zip_fuente_indice(fuente)[1, ]
  falsa$posicion <- falsa$posicion + 3
  expect_error(zip_fuente_datos(fuente, falsa), "no corresponde a su contenido")
})

test_that("el final de un zip guardado dentro de otro no se pide si ya vino con el del producto", {
  servidor <- zip_local()
  # Una carta de sig_geol(): 2.7 KB, y su zip de adentro ocupa casi todo
  ruta <- paste0(
    "/contenidos/productos/prod_serv/contenidos/espanol/bvinegi/productos/geografia/tematicas/Geologia_hist/1_250_000/",
    "702825674625_s.zip"
  )
  zip <- muestra("geol/producto_702825674625_s.zip")
  carpeta <- withr::local_tempdir()
  utils::unzip(zip, exdir = carpeta)
  esperado <- zip_indice_local(file.path(carpeta, "conjunto_de_datos", "cdgv_1_250_000_serie1.zip"))
  # Solicitudes que hacen falta para leer el indice de adentro, segun lo que ya se tiene del producto
  solicitudes <- function(cola) {
    memoria_borrar()
    testthat::local_mocked_bindings(zip_tamano_cola = function() cola)
    fuente <- zip_fuente_remota(ruta, withr::local_tempfile(fileext = ".zip"))
    entrada <- zip_fuente_indice(fuente)[1, ]
    inicio <- zip_fuente_datos(fuente, entrada)
    antes <- descargas_sig(servidor)$solicitudes
    indice <- zip_fuente_indice(fuente, inicio, entrada$comprimido)
    # Siempre es el mismo
    columnas <- c("nombre", "metodo", "comprimido", "tamano", "crc")
    expect_identical(indice[columnas], esperado[columnas], info = as.character(cola))
    expect_identical(indice$posicion - inicio, esperado$posicion, info = as.character(cola))
    descargas_sig(servidor)$solicitudes - antes
  }
  # Todo el producto; el final del zip de adentro con su indice; solo una parte del indice, y tan
  # poco que se pide como si no se tuviera nada
  expect_identical(vapply(c(3000, 2000, 1300, 900), solicitudes, numeric(1)), c(0, 0, 0, 1))
  # Si lo que ya se tiene no trae el registro que cierra el zip, se pide
  testthat::local_mocked_bindings(zip_indice_interpretar = function(cola, tamano, leer) {
    if (length(cola) < 2000) {
      detener("El archivo no es un zip v\u00e1lido: no se encontr\u00f3 su \u00edndice.")
    }
    esperado
  })
  local({
    fuente <- list(tipo = "remota", nombre = "x", url = "http://x/x.zip", tamano = 5000, cola = raw(2000))
    leidos <- list()
    testthat::local_mocked_bindings(zip_fuente_leer = function(fuente, desde, cuantos) {
      leidos[[length(leidos) + 1]] <<- c(desde, cuantos)
      raw(cuantos)
    })
    testthat::local_mocked_bindings(zip_tamano_cola = function() 2500)
    memoria_borrar()
    expect_identical(zip_fuente_indice(fuente, 100, 4500)$nombre, esperado$nombre)
    expect_identical(leidos, list(c(3000, 1600), c(2100, 2500)))
  })
})

test_that("zip_fuente_remota() conserva el archivo completo si el servidor no atiende la solicitud parcial", {
  servidor <- zip_local()
  completo <- file.path(withr::local_tempdir(), "descargas", "muestra.zip")
  # Esta direccion del servidor local responde siempre con el archivo completo
  fuente <- zip_fuente_remota("/datos/muestra_dbf.zip", completo)
  expect_identical(fuente$tipo, "local")
  expect_true(fuente$completa)
  expect_identical(fuente$ruta, completo)
  expect_identical(unname(tools::md5sum(completo)), unname(tools::md5sum(muestra("muestra_dbf.zip"))))
  expect_false(file.exists(paste0(completo, ".parcial")))
  expect_identical(zip_fuente_indice(fuente), zip_indice_local(muestra("muestra_dbf.zip")))
  # Una fuente local no se guarda en la memoria: el archivo puede desaparecer
  expect_null(memoria_obtener(paste0("zip_fuente:", inegi_url("/datos/muestra_dbf.zip"))))
})

test_that("zip_fuente_remota() se detiene si el archivo no existe", {
  servidor <- zip_local()
  completo <- file.path(withr::local_tempdir(), "x.zip")
  # El INEGI responde 200 con una pagina HTML cuando el archivo no existe
  expect_error(
    zip_fuente_remota(ruta_rnc("2019/no_existe_s.zip"), completo),
    "El INEGI no tiene publicado el archivo .*no_existe_s[.]zip"
  )
  expect_error(zip_fuente_remota("/datos/404.zip", completo), "El INEGI no tiene publicado el archivo")
  expect_error(zip_fuente_remota("/datos/403.zip", completo), "respondi\u00f3 con el c\u00f3digo 403")
  expect_false(file.exists(completo))
  expect_false(file.exists(paste0(completo, ".parcial")))
})

# El servidor no acepta la descarga parcial (H-20, regla D-7) ---------------------------

test_that("zip_largo_rango() cuenta los bytes de un rango", {
  expect_identical(zip_largo_rango("0-99"), 100)
  expect_identical(zip_largo_rango("-66000"), 66000)
  expect_identical(zip_largo_rango("3000000000-3000000029"), 30)
})

test_that("si el servidor env\u00eda m\u00e1s que el tramo pedido, la transferencia se corta sin recibir el archivo", {
  servidor <- zip_local()
  atender_rango(servidor, FALSE)
  producto <- muestra("sig/producto_889463526636_s.zip")
  antes <- descargas_sig(servidor)
  # Se piden 100 bytes y el servidor responde con el producto completo
  error <- tryCatch(zip_remoto_solicitar(inegi_url(ruta_producto("889463526636_s.zip")), "0-99"), error = function(e) e)
  expect_s3_class(error, "importinegi_sin_parcial")
  expect_match(conditionMessage(error), "El servidor del INEGI no acept\u00f3 la descarga parcial de .*889463526636_s.zip")
  despues <- descargas_sig(servidor)
  # Una sola solicitud, sin reintentos
  expect_identical(despues$solicitudes - antes$solicitudes, 1)
})

test_that("zip_fuente_remota() avisa antes, con el tama\u00f1o, y descarga el producto completo al disco", {
  servidor <- zip_local()
  atender_rango(servidor, FALSE)
  testthat::local_mocked_bindings(zip_tamano_cola = function() 600)
  producto <- muestra("sig/producto_889463526636_s.zip")
  completo <- file.path(withr::local_tempdir(), "descargas", "889463526636_s.zip")
  mensajes <- testthat::capture_messages(
    fuente <- zip_fuente_remota(ruta_producto("889463526636_s.zip"), completo, tamano = "2.9 GB")
  )
  # El aviso sale antes de la descarga
  expect_identical(
    mensajes[1],
    "El servidor del INEGI no acept\u00f3 la descarga parcial de 889463526636_s.zip: se descarga el archivo completo (2.9 GB), que se conserva durante esta sesi\u00f3n de R.\n"
  )
  expect_match(mensajes[2], "Descargando 889463526636_s.zip \\(2.9 GB\\)")
  expect_identical(fuente$tipo, "local")
  expect_true(fuente$completa)
  expect_true(fuente$avisado)
  expect_identical(unname(tools::md5sum(completo)), unname(tools::md5sum(producto)))
  expect_false(file.exists(paste0(completo, ".parcial")))
})

test_that("zip_local_entrada() copia un archivo de un zip en disco, comprimido o sin comprimir", {
  producto <- muestra("sig/producto_889463526636_s.zip")
  indice <- zip_indice_local(producto)
  destino <- file.path(withr::local_tempdir(), "partes", "06_colima.zip")
  zip_local_entrada(producto, indice[2, ], destino)
  expect_true(zip_completo(destino))
  expect_identical(file.size(destino), indice$comprimido[2])
  expect_false(file.exists(paste0(destino, ".parcial")))
  # Un archivo comprimido se copia descomprimido
  producto <- muestra("sig/producto_794551207543_s.zip")
  indice <- zip_indice_local(producto)
  expect_identical(indice$metodo[2], 8)
  destino <- file.path(withr::local_tempdir(), "partes", "06_colima.zip")
  zip_local_entrada(producto, indice[2, ], destino)
  expect_true(zip_completo(destino))
  expect_identical(file.size(destino), indice$tamano[2])
  carpeta <- withr::local_tempdir()
  utils::unzip(producto, files = "06_colima.zip", exdir = carpeta)
  expect_identical(unname(tools::md5sum(destino)), unname(tools::md5sum(file.path(carpeta, "06_colima.zip"))))
  expect_identical(list.files(dirname(destino)), "06_colima.zip")
  # Si no mide lo que dice el indice, se reporta y no queda nada
  falsa <- indice[2, ]
  falsa$tamano <- falsa$tamano + 10
  otro <- file.path(withr::local_tempdir(), "06_colima.zip")
  expect_error(
    zip_local_entrada(producto, falsa, otro),
    "No se pudo copiar 06_colima[.]zip de producto_794551207543_s[.]zip: el archivo est\u00e1 incompleto"
  )
  expect_identical(list.files(dirname(otro)), character())
})
