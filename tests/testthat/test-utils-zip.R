test_that("inegi_descomprimir() usa una carpeta nueva en cada llamada", {
  antes <- list.files(getwd(), recursive = TRUE)
  primera <- inegi_descomprimir(muestra("muestra_dbf.zip"))
  segunda <- inegi_descomprimir(muestra("muestra_dbf.zip"))
  expect_false(identical(primera, segunda))
  expect_true(dir.exists(primera))
  expect_setequal(
    list.files(primera, recursive = TRUE),
    c("ITER_01DBF10.dbf", "carpeta/OTRA.DBF")
  )
  # No deja archivos en la carpeta de trabajo
  expect_identical(list.files(getwd(), recursive = TRUE), antes)
})

test_that("inegi_descomprimir() abre los zip que vienen dentro de otro zip", {
  carpeta <- inegi_descomprimir(muestra("anidado.zip"))
  expect_true(file.exists(file.path(carpeta, "interno", "datos.dbf")))
  expect_true(file.exists(file.path(carpeta, "leeme.txt")))

  sin_anidados <- inegi_descomprimir(muestra("anidado.zip"), anidados = FALSE)
  expect_false(dir.exists(file.path(sin_anidados, "interno")))
  expect_true(file.exists(file.path(sin_anidados, "interno.zip")))
})

test_that("inegi_descomprimir() rechaza lo que no es un zip", {
  expect_error(
    inegi_descomprimir(muestra("no_encontrada.html")),
    "no_encontrada.html no es un zip v\u00e1lido"
  )
})

test_that("inegi_descomprimir() avisa si el zip esta danado", {
  danado <- tempfile(fileext = ".zip")
  contenido <- readBin(muestra("muestra_dbf.zip"), "raw", n = 60)
  writeBin(contenido, danado)
  expect_error(inegi_descomprimir(danado), "No se pudo descomprimir")
})

test_that("buscar_archivos() filtra por extension y patron sin distinguir mayusculas", {
  carpeta <- inegi_descomprimir(muestra("muestra_dbf.zip"))
  expect_identical(
    basename(buscar_archivos(carpeta, extension = "dbf")),
    c("ITER_01DBF10.dbf", "OTRA.DBF")
  )
  expect_identical(basename(buscar_archivos(carpeta, patron = "^iter_")), "ITER_01DBF10.dbf")
  expect_identical(basename(buscar_archivos(carpeta, patron = "otra", extension = "DBF")), "OTRA.DBF")
  expect_length(buscar_archivos(carpeta, extension = "csv"), 0)
})

test_that("buscar_archivos() muestra el contenido cuando no encuentra lo esperado", {
  carpeta <- inegi_descomprimir(muestra("muestra_dbf.zip"))
  expect_error(
    buscar_archivos(carpeta, patron = "viviendas", extension = "dbf", exigir = TRUE),
    "no contiene lo que se esperaba \\(patr\u00f3n \"viviendas\"\\).*ITER_01DBF10.dbf"
  )
})

# Revision antes de extraer (H-28 y H-30) -----------------------------------------------

# Copia de un zip de muestra con el nombre de su primer archivo cambiado, en el
# encabezado y en el indice, por otro del mismo largo
zip_con_nombre <- function(archivo, nuevo, entorno = parent.frame()) {
  bytes <- readBin(archivo, what = "raw", n = file.size(archivo))
  viejo <- charToRaw(zip_indice_local(archivo)$original[1])
  nuevo <- charToRaw(substr(paste0(nuevo, rawToChar(viejo)), 1, length(viejo)))
  n <- length(viejo)
  for (inicio in seq_len(length(bytes) - n + 1)) {
    if (identical(bytes[inicio:(inicio + n - 1)], viejo)) {
      bytes[inicio:(inicio + n - 1)] <- nuevo
    }
  }
  destino <- withr::local_tempfile(fileext = ".zip", .local_envir = entorno)
  writeBin(bytes, destino)
  destino
}

test_that("un zip con rutas que salen de la carpeta no se descomprime", {
  original <- zip_indice_local(muestra("muestra_dbf.zip"))$original[1]
  for (prefijo in c("../", "/", "C:/")) {
    alterado <- zip_con_nombre(muestra("muestra_dbf.zip"), prefijo)
    expect_true(startsWith(zip_indice_local(alterado)$original[1], prefijo), info = prefijo)
    carpeta <- withr::local_tempdir()
    expect_error(
      extraer_zip(alterado, carpeta),
      "no se descomprime: contiene rutas que salen de la carpeta de destino \\(.*\\)\\. Puedes reportarlo en",
      info = prefijo
    )
    expect_error(inegi_descomprimir(alterado), "contiene rutas que salen de la carpeta de destino", info = prefijo)
    # No se escribio nada, ni dentro ni fuera de la carpeta
    expect_length(list.files(carpeta, recursive = TRUE), 0)
    expect_false(file.exists(file.path(dirname(carpeta), basename(original))))
  }
  # Un nombre con dos puntos seguidos que no es una carpeta superior si se acepta
  expect_true(zip_revisar(zip_con_nombre(muestra("muestra_dbf.zip"), "a..")))
})

test_that("el metodo de compresion se revisa antes de extraer, con el nombre del archivo del INEGI", {
  deflate64 <- muestra("sig/capa_deflate64.zip")
  carpeta <- withr::local_tempdir()
  error <- tryCatch(extraer_zip(deflate64, carpeta), error = function(e) e)
  expect_s3_class(error, "importinegi_metodo_zip")
  expect_match(
    conditionMessage(error),
    "R no puede descomprimir .* de capa_deflate64.zip: el INEGI lo comprimi\u00f3 con Deflate64, un m\u00e9todo que utils::unzip\\(\\) no maneja\\.$"
  )
  expect_error(inegi_descomprimir(deflate64), "el INEGI lo comprimi\u00f3 con Deflate64")
  # Solo se revisa lo que se va a extraer
  indice <- zip_indice_local(deflate64)
  legibles <- indice$original[indice$metodo %in% c(0, 8)]
  if (length(legibles) > 0) {
    expect_true(zip_revisar(deflate64, legibles[1]))
  }
  # El mensaje usa el nombre con que el INEGI publica el archivo
  temporal <- withr::local_tempfile(pattern = "importinegi_", fileext = ".zip")
  file.copy(deflate64, temporal)
  memoria_guardar(paste0("origen:", temporal), "Censo2020_CA_eum_csv.zip")
  withr::defer(memoria_borrar(paste0("origen:", temporal)))
  expect_error(extraer_zip(temporal, carpeta), " de Censo2020_CA_eum_csv.zip: el INEGI lo comprimi\u00f3 con Deflate64")
})

test_that("el motor de los censos de gobierno y de la ENIGH explica el metodo de compresion", {
  deflate64 <- muestra("sig/capa_deflate64.zip")
  indice <- zip_indice_local(deflate64)
  filas <- data.frame(ruta = indice$nombre, original = indice$original, stringsAsFactors = FALSE)
  filas <- filas[indice$metodo == 9, , drop = FALSE]
  error <- tryCatch(gobierno_extraer(deflate64, filas), error = function(e) e)
  expect_s3_class(error, "importinegi_metodo_zip")
  expect_match(conditionMessage(error), "de capa_deflate64.zip: el INEGI lo comprimi\u00f3 con Deflate64")
})
