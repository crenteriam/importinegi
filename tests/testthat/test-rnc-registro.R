# La muestra rnc/api_productos.json tiene la forma de la respuesta del servicio
# de productos del INEGI al programa de la Red Nacional de Caminos (28 de
# noviembre de 2026), reducida a 7 de sus 44 productos: las cinco ediciones de
# las muestras y dos de los 32 conjuntos de Carreteras y Vialidades Urbanas.

productos_rnc <- function() {
  jsonlite::fromJSON(leer_muestra("rnc/api_productos.json"), simplifyVector = FALSE)$list$mapas
}

# Servidor local con las muestras, sin esperas y sin nada en la memoria.
registro_rnc_local <- function(entorno = parent.frame()) {
  memoria_borrar()
  withr::defer(memoria_borrar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")), importinegi.espera = 0, .local_envir = entorno
  )
  servidor
}

# Tamaño de la descarga de una capa en una muestra: la suma de sus archivos
# comprimidos, del indice del zip que la contiene.
bytes_capa <- function(archivo, capa) {
  sum(rnc_ubicar(zip_fuente_local(muestra(archivo)), capa)$comprimido)
}

test_that("la consulta del servicio de productos es la del programa de la Red Nacional de Caminos", {
  consulta <- jsonlite::fromJSON(rnc_api_consulta(), simplifyVector = FALSE)
  expect_identical(consulta$prog, "3221")
  # El servicio exige estos campos nulos, no vacios
  for (campo in c("tema", "titg", "esca")) {
    expect_true(campo %in% names(consulta), info = campo)
    expect_null(consulta[[campo]], info = campo)
  }
  expect_identical(consulta$tipoB, 2L)
  expect_identical(consulta$tam, "100")
  expect_match(rnc_api_consulta(), "\"tema\":null,\"titg\":null,\"esca\":null", fixed = TRUE)
})

test_that("rnc_api_a_tabla() conserva solo las ediciones de la Red Nacional de Caminos", {
  rnc_productos <- registro_paquete()$rnc_productos
  tabla <- rnc_api_a_tabla(productos_rnc())
  expect_named(tabla, c("clave", "titulo", "edicion", "formato", "ruta"))
  # Quedan fuera los conjuntos de Carreteras y Vialidades Urbanas de 2008 y 2011
  expect_identical(tabla$edicion, c(2014L, 2016L, 2017L, 2024L, 2025L))
  expect_identical(tabla$clave, c("702825278724", "702825219000", "889463171836", "794551132166", "794551163030"))
  expect_identical(tabla$formato, c("shp", "shp", "shp", "shp", "gpkg"))
  expect_identical(tabla$titulo[4], "Red Nacional de Caminos. RNC. 2024")
  # Las ediciones de la muestra estan en el registro del paquete, con los mismos datos
  registro <- rnc_productos[match(tabla$clave, rnc_productos$clave), names(tabla)]
  rownames(registro) <- NULL
  expect_identical(registro, tabla)
})

test_that("rnc_api_a_tabla() tolera productos incompletos y listas vacias", {
  vacia <- rnc_api_a_tabla(list())
  expect_named(vacia, c("clave", "titulo", "edicion", "formato", "ruta"))
  expect_identical(nrow(vacia), 0L)
  productos <- productos_rnc()
  # Una edicion en un formato que el paquete no lee, otra sin direccion y un
  # producto sin titulo
  productos[[1]]$formatos[[1]]$extension <- "PDF"
  productos[[2]]$formatos[[1]]$url$valor <- ""
  productos[[3]]$titulo <- NULL
  expect_identical(rnc_api_a_tabla(productos)$edicion, c(2014L, 2016L))
  expect_identical(nrow(rnc_api_a_tabla(productos[6:7])), 0L)
})

test_that("rnc_api_productos() consulta el servicio y valida su respuesta", {
  servidor <- registro_rnc_local()
  expect_identical(rnc_api_productos(), rnc_api_a_tabla(productos_rnc()))
  # Respuesta del servicio cuando los campos van vacios en lugar de nulos
  local_mocked_bindings(rnc_api_consulta = function() "{\"tema\":\"\",\"titg\":\"\",\"prog\":\"3221\",\"tam\":\"100\"}")
  expect_error(rnc_api_productos(), "no devolvi\u00f3 una lista v\u00e1lida: Par\u00e1metros de consulta nulos")
})

test_that("rnc_registro_productos() agrega el tama\u00f1o exacto de cada producto", {
  servidor <- registro_rnc_local()
  expect_message(tabla <- rnc_registro_productos(), "Ediciones de la Red Nacional de Caminos en el servicio del INEGI: 5")
  expect_named(tabla, c("clave", "titulo", "edicion", "formato", "ruta", "bytes"))
  archivos <- c(
    "producto_702825278724_s.zip", "producto_702825219000_s.zip", "producto_889463171836_s.zip",
    "producto_794551132166_s.zip", "producto_794551163030_gpk.zip"
  )
  expect_identical(tabla$bytes, as.numeric(file.size(muestra(file.path("rnc", archivos)))))
  expect_silent(rnc_registro_productos(silencioso = TRUE))
})

test_that("rnc_registro_capas() lee las capas de cada edicion en el indice de su zip", {
  servidor <- registro_rnc_local()
  local_mocked_bindings(zip_tamano_cola = function() 900)
  productos <- rnc_api_a_tabla(productos_rnc())
  antes <- descargas_sig(servidor)
  expect_message(capas <- rnc_registro_capas(productos), "Leyendo el \u00edndice de la edici\u00f3n 2014")
  despues <- descargas_sig(servidor)
  expect_named(capas, c("year", "capa", "bytes", "bytes_sin_comprimir"))
  expect_type(capas$year, "integer")
  por_edicion <- split(capas$capa, capas$year)
  # Las capas van en el orden del vocabulario; solo las que trae cada muestra
  expect_identical(por_edicion[["2014"]], c("red_vial", "transbordador", "puente", "tarifas", "tred_sitio_de_interes"))
  # 2016: las capas estan en un zip interno
  expect_identical(por_edicion[["2016"]], c("plaza_cobro", "localidad", "tarifas", "tred_localidad"))
  expect_identical(por_edicion[["2017"]], c("estructura", "tred_sitio_de_interes"))
  expect_identical(
    por_edicion[["2024"]],
    c("red_vial", "union", "transbordador", "maniobra_prohibida", "puente", "tarifas", "tred_localidad")
  )
  # 2025, en GeoPackage: las capas del vocabulario, sin tamaño
  expect_identical(por_edicion[["2025"]], rnc_vocabulario()$capa)
  expect_true(all(is.na(capas$bytes[capas$year == 2025]) & is.na(capas$bytes_sin_comprimir[capas$year == 2025])))
  expect_false(anyNA(capas$bytes[capas$year != 2025]))
  # El tamaño de una capa es la suma de sus archivos comprimidos
  fila <- function(year, capa) capas[capas$year == year & capas$capa == capa, ]
  expect_identical(fila(2024, "puente")$bytes, bytes_capa("rnc/producto_794551132166_s.zip", "puente"))
  expect_identical(fila(2014, "red_vial")$bytes, bytes_capa("rnc/producto_702825278724_s.zip", "red_vial"))
  expect_identical(fila(2016, "localidad")$bytes, bytes_capa("rnc/producto_702825219000_s.zip", "localidad"))
  # En 2017 no cuentan los archivos que no se descargan (.sbn, .sbx, .shp.xml)
  expect_identical(fila(2017, "estructura")$bytes, bytes_capa("rnc/producto_889463171836_s.zip", "estructura"))
  expect_identical(fila(2017, "estructura")$bytes, 70 + 151 + 59 + 49)
  expect_gt(fila(2024, "red_vial")$bytes_sin_comprimir, fila(2024, "red_vial")$bytes)
  # Solo solicitudes parciales: ningun producto se descarga completo, y del
  # GeoPackage no se pide nada
  muestras <- file.size(muestra(file.path("rnc", list.files(muestra("rnc"), pattern = "_s[.]zip$"))))
  expect_lt(despues$bytes - antes$bytes, sum(muestras))
  # De una a tres solicitudes por edicion; cinco en la muestra de 2016, que
  # tiene dos zip internos y no trae todas las capas
  expect_lte(despues$solicitudes - antes$solicitudes, 11)
  expect_silent(rnc_registro_capas(productos[1, ], silencioso = TRUE))
  vacia <- rnc_registro_capas(productos[0, ], silencioso = TRUE)
  expect_named(vacia, c("year", "capa", "bytes", "bytes_sin_comprimir"))
  expect_identical(nrow(vacia), 0L)
})

test_that("rnc_registro_capas() da lo mismo si el servidor no atiende las solicitudes parciales", {
  servidor <- registro_rnc_local()
  productos <- rnc_api_a_tabla(productos_rnc())
  con_rango <- rnc_registro_capas(productos, silencioso = TRUE)
  memoria_borrar()
  atender_rango(servidor, FALSE)
  antes <- length(list.files(tempdir(), pattern = "^importinegi_.*[.]zip"))
  sin_rango <- rnc_registro_capas(productos, silencioso = TRUE)
  atender_rango(servidor, TRUE)
  expect_identical(sin_rango, con_rango)
  # Los productos que llegaron completos no se conservan
  expect_identical(length(list.files(tempdir(), pattern = "^importinegi_.*[.]zip")), antes)
})

test_that("los datos de la Red Nacional de Caminos que se distribuyen con el paquete son consistentes", {
  rnc_capas <- registro_paquete()$rnc_capas
  rnc_productos <- registro_paquete()$rnc_productos
  expect_named(rnc_productos, c("clave", "titulo", "edicion", "formato", "ruta", "bytes"))
  # 13 ediciones el 18 de diciembre de 2026; el INEGI agrega una cada diciembre
  expect_gte(nrow(rnc_productos), 13L)
  expect_identical(anyDuplicated(rnc_productos$clave), 0L)
  # Una edicion por año, sin huecos
  expect_identical(sort(rnc_productos$edicion), seq(2014L, max(rnc_productos$edicion)))
  expect_type(rnc_productos$edicion, "integer")
  expect_type(rnc_productos$bytes, "double")
  expect_false(anyNA(rnc_productos))
  expect_true(all(rnc_productos$formato %in% c("shp", "gpkg")))
  expect_true(all(rnc_productos$bytes > 100e6 & rnc_productos$bytes < 4e9))
  expect_true(all(grepl(
    "^/contenidos/productos/prod_serv/contenidos/espanol/bvinegi/productos/geografia/caminos/([0-9]{4}/)?[0-9]+_(s|gpk)[.]zip$",
    rnc_productos$ruta
  )))
  expect_identical(rnc_productos$titulo, paste("Red Nacional de Caminos. RNC.", rnc_productos$edicion))

  expect_named(rnc_capas, c("year", "capa", "bytes", "bytes_sin_comprimir"))
  expect_type(rnc_capas$year, "integer")
  expect_type(rnc_capas$bytes, "double")
  expect_setequal(unique(rnc_capas$year), rnc_productos$edicion)
  expect_true(all(rnc_capas$capa %in% rnc_vocabulario()$capa))
  # Las ediciones en shapefile tienen el tamaño de cada capa; las demas, no
  en_shp <- rnc_capas$year %in% rnc_productos$edicion[rnc_productos$formato == "shp"]
  expect_identical(is.na(rnc_capas$bytes), !en_shp)
  expect_identical(is.na(rnc_capas$bytes_sin_comprimir), !en_shp)
  # Todas las ediciones tienen, al menos, la red vial y las uniones
  for (year in rnc_productos$edicion) {
    expect_true(all(c("red_vial", "union") %in% rnc_capas$capa[rnc_capas$year == year]), info = year)
  }
  # Cifras revisadas en el indice de los zip del INEGI
  fila <- function(year, capa) rnc_capas[rnc_capas$year == year & rnc_capas$capa == capa, ]
  expect_identical(fila(2024, "red_vial")$bytes, 619425436)
  expect_identical(fila(2024, "puente")$bytes, 376769)
  expect_identical(fila(2014, "transbordador")$bytes, 3938)
  expect_identical(fila(2014, "transbordador")$bytes_sin_comprimir, 19664)
})

test_that("los CSV de data-raw coinciden con los datos internos de la Red Nacional de Caminos", {
  # data-raw no se incluye en el paquete construido
  rnc_capas <- registro_paquete()$rnc_capas
  rnc_productos <- registro_paquete()$rnc_productos
  productos <- test_path("..", "..", "data-raw", "rnc_productos.csv")
  capas <- test_path("..", "..", "data-raw", "rnc_capas.csv")
  skip_if_not(file.exists(productos) && file.exists(capas), "data-raw no esta disponible")
  leidos <- utils::read.csv(
    productos, encoding = "UTF-8", na.strings = character(), stringsAsFactors = FALSE,
    colClasses = c(clave = "character", titulo = "character", edicion = "integer", formato = "character",
                   ruta = "character", bytes = "numeric")
  )
  expect_identical(leidos, rnc_productos, ignore_attr = TRUE)
  leidas <- utils::read.csv(
    capas, encoding = "UTF-8", na.strings = "", stringsAsFactors = FALSE,
    colClasses = c(year = "integer", capa = "character", bytes = "numeric", bytes_sin_comprimir = "numeric")
  )
  expect_identical(leidas, rnc_capas, ignore_attr = TRUE)
})
