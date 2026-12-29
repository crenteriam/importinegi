# La muestra usyv/api_productos.json tiene la forma de la respuesta del servicio de
# productos del INEGI al programa de Uso del Suelo y Vegetacion (20 de diciembre
# de 2026), reducida a 12 de sus 618 productos: los nueve de las series, la
# vegetacion primaria y dos mapas municipales.

productos_usyv <- function() {
  jsonlite::fromJSON(leer_muestra("usyv/api_productos.json"), simplifyVector = FALSE)$list$mapas
}

# Servidor local con las muestras, sin esperas y sin nada en la memoria.
registro_usyv_local <- function(entorno = parent.frame()) {
  memoria_borrar()
  withr::defer(memoria_borrar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")), importinegi.espera = 0, .local_envir = entorno
  )
  servidor
}

test_that("la consulta del servicio de productos es la del programa de Uso del Suelo y Vegetaci\u00f3n", {
  consulta <- jsonlite::fromJSON(usyv_api_consulta(), simplifyVector = FALSE)
  expect_identical(consulta$prog, "3220")
  expect_identical(consulta$pag, 0L)
  expect_identical(consulta$tam, "100")
  # El servicio exige estos campos nulos, no vacios
  expect_match(usyv_api_consulta(), "\"tema\":null,\"titg\":null,\"esca\":null", fixed = TRUE)
  # Salvo el programa, la pagina es la misma consulta de la Red Nacional de Caminos
  caminos <- jsonlite::fromJSON(rnc_api_consulta(), simplifyVector = FALSE)
  expect_identical(consulta[names(consulta) != "prog"], caminos[names(caminos) != "prog"])
  expect_identical(jsonlite::fromJSON(usyv_api_consulta(6))$pag, 6L)
})

test_that("usyv_api_mapas() re\u00fane todas las p\u00e1ginas del servicio", {
  servidor <- registro_usyv_local()
  todos <- productos_usyv()
  claves <- function(mapas) vapply(mapas, function(mapa) mapa$key, character(1))
  # Una sola pagina
  expect_identical(claves(usyv_api_mapas()), claves(todos))
  # Varias; con 4 o con 6 por pagina, la ultima llega vacia
  for (tam in c(5, 4, 6, 1)) {
    local_mocked_bindings(usyv_api_tam = function() tam)
    expect_identical(claves(usyv_api_mapas()), claves(todos), info = tam)
  }
  # Un servicio que cuenta las paginas desde la 1 repite la primera
  real <- usyv_api_pagina
  local_mocked_bindings(usyv_api_tam = function() 5, usyv_api_pagina = function(pagina, ...) real(max(pagina - 1, 0)))
  expect_identical(claves(usyv_api_mapas()), claves(todos))
  # Un servicio que repite la misma pagina no deja la consulta en un ciclo
  local_mocked_bindings(usyv_api_tam = function() 3, usyv_api_pagina = function(pagina, ...) todos[1:3])
  expect_identical(claves(usyv_api_mapas()), claves(todos[1:3]))
})

test_that("usyv_api_pagina() valida la respuesta del servicio", {
  servidor <- registro_usyv_local()
  local_mocked_bindings(usyv_api_consulta = function(...) "{\"tema\":\"\",\"prog\":\"3220\",\"pag\":0,\"tam\":\"100\"}")
  expect_error(usyv_api_mapas(), "no devolvi\u00f3 una lista v\u00e1lida: Par\u00e1metros de consulta nulos")
})

test_that("usyv_serie_titulo() reconoce el n\u00famero de la serie", {
  usyv_productos <- registro_paquete()$usyv_productos
  expect_identical(usyv_serie_titulo(usyv_productos$titulo[1]), "I")
  expect_identical(vapply(usyv_productos$titulo, usyv_serie_titulo, character(1), USE.NAMES = FALSE), usyv_productos$serie)
  expect_identical(usyv_serie_titulo("Escala 1:250 000. SERIE IX (Capa Uni\u00f3n)"), "IX")
  expect_identical(usyv_serie_titulo("Vegetaci\u00f3n primaria. Escala 1:1 000 000 (niveles I y II)"), NA_character_)
  expect_identical(usyv_serie_titulo("Mapa municipal de uso del suelo y vegetaci\u00f3n. Colima, Colima"), NA_character_)
  expect_identical(usyv_serie_titulo(""), NA_character_)
})

test_that("usyv_api_a_tabla() conserva solo los productos de las series", {
  usyv_productos <- registro_paquete()$usyv_productos
  tabla <- usyv_api_a_tabla(productos_usyv())
  expect_named(tabla, c("clave", "titulo", "serie", "year", "edicion", "formato", "ruta"))
  # De la serie VI hay dos productos. Quedan fuera los mapas municipales y la
  # vegetacion primaria
  expect_identical(tabla$serie, c("I", "II", "III", "IV", "V", "VI", "VI", "VII", "VIII"))
  expect_identical(tabla$edicion[tabla$serie == "VI"], c(2016L, 2017L))
  expect_false("702825293246" %in% tabla$clave)
  expect_identical(tabla$year[tabla$serie == "VIII"], 2023L)
  # Sin el producto excluido, son los del registro del paquete
  propia <- tabla[!tabla$clave %in% usyv_excluidos(), ]
  rownames(propia) <- NULL
  expect_identical(propia, usyv_productos[names(tabla)])
})

test_that("usyv_api_a_tabla() tolera productos incompletos, series nuevas y listas vac\u00edas", {
  vacia <- usyv_api_a_tabla(list())
  expect_named(vacia, c("clave", "titulo", "serie", "year", "edicion", "formato", "ruta"))
  expect_identical(nrow(vacia), 0L)
  productos <- productos_usyv()
  productos[[1]]$titulo <- NULL
  productos[[4]]$formatos[[1]]$url$valor <- ""
  productos[[5]]$formatos[[1]]$extension <- "TIF"
  tabla <- usyv_api_a_tabla(productos)
  expect_identical(tabla$serie, c("I", "II", "III", "IV", "V", "VI"))
  # Una serie que el paquete no conoce queda sin año base: el script se detiene
  nueva <- productos_usyv()[1]
  nueva[[1]]$titulo <- sub("VIII", "IX", nueva[[1]]$titulo)
  expect_identical(usyv_api_a_tabla(nueva)$serie, "IX")
  expect_identical(usyv_api_a_tabla(nueva)$year, NA_integer_)
})

test_that("usyv_registro_productos() deja un producto por serie, con su tama\u00f1o exacto", {
  usyv_productos <- registro_paquete()$usyv_productos
  servidor <- registro_usyv_local()
  expect_message(
    tabla <- usyv_registro_productos(), "Series de Uso del Suelo y Vegetaci\u00f3n en el servicio del INEGI: 8"
  )
  expect_named(tabla, names(usyv_productos))
  expect_identical(tabla$serie, usyv_productos$serie)
  expect_false(any(usyv_excluidos() %in% tabla$clave))
  archivos <- paste0("producto_", basename(usyv_productos$ruta))
  expect_identical(tabla$bytes, as.numeric(file.size(muestra(file.path("usyv", archivos)))))
  expect_silent(usyv_registro_productos(silencioso = TRUE))
})

test_that("usyv_nombre_capa() reconoce los nombres de archivo del INEGI", {
  usyv_capas <- registro_paquete()$usyv_capas
  # Todos los del registro
  expect_identical(vapply(usyv_capas$archivo, usyv_nombre_capa, character(1), USE.NAMES = FALSE), usyv_capas$capa)
  # La "a" cambia de significado
  expect_identical(usyv_nombre_capa("us250s2a_lcc"), "actividades")
  expect_identical(usyv_nombre_capa("us250s3a"), "aspecto_matorral")
  # Sin distinguir mayusculas; una serie nueva con la misma forma
  expect_identical(usyv_nombre_capa("USV250S6V"), "vegetacion")
  expect_identical(usyv_nombre_capa("usv250s9_union"), "union")
  # Otras formas
  for (ajeno in c("vp1mn1", "us250s3z", "usv250s6", "metadatos", "union")) {
    expect_identical(usyv_nombre_capa(ajeno), NA_character_, info = ajeno)
  }
})

test_that("usyv_registro_capas() lee las capas de cada serie en el \u00edndice de su zip", {
  usyv_productos <- registro_paquete()$usyv_productos
  usyv_capas <- registro_paquete()$usyv_capas
  servidor <- registro_usyv_local()
  local_mocked_bindings(zip_tamano_cola = function() 900)
  antes <- descargas_sig(servidor)
  suppressMessages(
    expect_message(capas <- usyv_registro_capas(usyv_productos), "Leyendo el \u00edndice de la serie VIII")
  )
  despues <- descargas_sig(servidor)
  expect_named(capas, c("year", "capa", "archivo", "bytes", "bytes_sin_comprimir"))
  expect_type(capas$year, "integer")
  expect_false(anyNA(capas))
  por_serie <- split(capas$capa, capas$year)
  # En el orden del vocabulario; solo las que trae cada muestra
  expect_identical(por_serie[["1985"]], "vegetacion")
  expect_identical(por_serie[["1993"]], c("vegetacion", "nomadismo", "especies", "cultivos", "actividades"))
  expect_identical(
    por_serie[["2002"]],
    c(
      "vegetacion", "aspecto_matorral", "nomadismo", "cobertura_arborea", "erosion", "especies", "actividades_pecuarias",
      "lineas_importancia_ecologica"
    )
  )
  expect_identical(por_serie[["2014"]], c("union", "vegetacion", "cultivos"))
  expect_identical(por_serie[["2023"]], "union")
  # El nombre del archivo es el que ya tiene el registro
  llave <- function(tabla) paste(tabla$year, tabla$capa, tabla$archivo)
  expect_true(all(llave(capas) %in% llave(usyv_capas)))
  # El tamaño de una capa es la suma de los archivos que se descargan: en la
  # serie VI no cuentan los .sbn, .sbx y .shp.xml
  union <- usyv_ubicar(zip_fuente_local(muestra("usyv/producto_889463598459_s.zip")), 2014, "union")
  fila <- capas[capas$year == 2014 & capas$capa == "union", ]
  expect_identical(fila$bytes, sum(union$comprimido))
  expect_identical(fila$bytes_sin_comprimir, sum(union$tamano))
  # Solo solicitudes parciales
  muestras <- file.size(muestra(file.path("usyv", list.files(muestra("usyv"), pattern = "[.]zip$"))))
  expect_lt(despues$bytes - antes$bytes, sum(muestras))
  expect_lte(despues$solicitudes - antes$solicitudes, 2 * nrow(usyv_productos))
  expect_silent(usyv_registro_capas(usyv_productos[1, ], silencioso = TRUE))
  vacia <- usyv_registro_capas(usyv_productos[0, ], silencioso = TRUE)
  expect_named(vacia, names(usyv_capas))
  expect_identical(nrow(vacia), 0L)
})

test_that("usyv_registro_capas() da lo mismo si el servidor no atiende las solicitudes parciales", {
  usyv_productos <- registro_paquete()$usyv_productos
  servidor <- registro_usyv_local()
  productos <- usyv_productos[usyv_productos$year %in% c(1985, 2014), ]
  con_rango <- usyv_registro_capas(productos, silencioso = TRUE)
  memoria_borrar()
  atender_rango(servidor, FALSE)
  antes <- length(list.files(tempdir(), pattern = "^importinegi_.*[.]zip"))
  sin_rango <- usyv_registro_capas(productos, silencioso = TRUE)
  atender_rango(servidor, TRUE)
  expect_identical(sin_rango, con_rango)
  # Los productos que llegaron completos no se conservan
  expect_identical(length(list.files(tempdir(), pattern = "^importinegi_.*[.]zip")), antes)
})

test_that("los datos de Uso del Suelo y Vegetaci\u00f3n que se distribuyen con el paquete son consistentes", {
  usyv_productos <- registro_paquete()$usyv_productos
  usyv_capas <- registro_paquete()$usyv_capas
  expect_named(usyv_productos, c("clave", "titulo", "serie", "year", "edicion", "formato", "ruta", "bytes"))
  expect_false(anyNA(usyv_productos))
  expect_identical(anyDuplicated(usyv_productos$clave), 0L)
  expect_type(usyv_productos$year, "integer")
  expect_type(usyv_productos$bytes, "double")
  expect_true(all(usyv_productos$bytes > 200e6 & usyv_productos$bytes < 2e9))
  # La direccion termina con la clave; las series I a VII tienen su carpeta
  expect_identical(basename(usyv_productos$ruta), paste0(usyv_productos$clave, "_s.zip"))
  base <- "^/contenidos/productos/prod_serv/contenidos/espanol/bvinegi/productos/geografia/tematicas/uso_suelo/"
  expect_true(all(grepl(base, usyv_productos$ruta)))
  con_carpeta <- usyv_productos$serie != "VIII"
  expect_identical(
    basename(dirname(usyv_productos$ruta[con_carpeta])), paste0("serie_", usyv_productos$serie[con_carpeta])
  )

  expect_named(usyv_capas, c("year", "capa", "archivo", "bytes", "bytes_sin_comprimir"))
  expect_type(usyv_capas$year, "integer")
  expect_type(usyv_capas$bytes, "double")
  expect_setequal(unique(usyv_capas$year), usyv_productos$year)
  expect_false(anyNA(usyv_capas[c("year", "capa", "archivo")]))
  expect_identical(anyDuplicated(tolower(usyv_capas$archivo)), 0L)
})

test_that("el registro tiene el tama\u00f1o de cada capa", {
  usyv_productos <- registro_paquete()$usyv_productos
  usyv_capas <- registro_paquete()$usyv_capas
  expect_false(anyNA(usyv_capas))
  expect_true(all(usyv_capas$bytes > 0 & usyv_capas$bytes_sin_comprimir >= usyv_capas$bytes))
  # Las capas de una serie suman menos que su producto
  for (year in usyv_productos$year) {
    expect_lt(sum(usyv_capas$bytes[usyv_capas$year == year]), usyv_productos$bytes[usyv_productos$year == year])
  }
  # Las que da la documentacion, en MB: la suma de los archivos que se descargan
  en_mb <- function(year, capa) round(usyv_capas$bytes[usyv_capas$year == year & usyv_capas$capa == capa] / 1024^2, 1)
  expect_equal(en_mb(2023, "union"), 583.2)
  expect_equal(en_mb(2018, "union"), 278.2)
  expect_equal(en_mb(2014, "union"), 217.3)
  expect_equal(en_mb(1993, "vegetacion"), 308.6)
  expect_equal(en_mb(1985, "vegetacion"), 205.7)
  # Las demas pesan menos de 260 MB
  expect_identical(sum(usyv_capas$bytes > 260 * 1024^2), 3L)
  # Las de puntos pesan menos de 1 MB
  puntos <- c("especies", "cultivos", "actividades", "actividades_pecuarias", "actividades_forestales",
              "otras_actividades", "sitios_importancia_ecologica")
  expect_lt(max(usyv_capas$bytes[usyv_capas$capa %in% puntos]), 1024^2)
  # La union de 2023 ocupa 2.8 GB sin comprimir
  expect_identical(tamano_texto(usyv_capas$bytes_sin_comprimir[usyv_capas$year == 2023]), "2.8 GB")
})

test_that("los CSV de data-raw coinciden con los datos internos de Uso del Suelo y Vegetaci\u00f3n", {
  usyv_productos <- registro_paquete()$usyv_productos
  usyv_capas <- registro_paquete()$usyv_capas
  # data-raw no se incluye en el paquete construido
  productos <- test_path("..", "..", "data-raw", "usyv_productos.csv")
  capas <- test_path("..", "..", "data-raw", "usyv_capas.csv")
  skip_if_not(file.exists(productos) && file.exists(capas), "data-raw no esta disponible")
  leidos <- utils::read.csv(
    productos, encoding = "UTF-8", na.strings = character(), stringsAsFactors = FALSE,
    colClasses = c(clave = "character", titulo = "character", serie = "character", year = "integer",
                   edicion = "integer", formato = "character", ruta = "character", bytes = "numeric")
  )
  expect_identical(leidos, usyv_productos, ignore_attr = TRUE)
  leidas <- utils::read.csv(
    capas, encoding = "UTF-8", na.strings = "", stringsAsFactors = FALSE,
    colClasses = c(year = "integer", capa = "character", archivo = "character", bytes = "numeric",
                   bytes_sin_comprimir = "numeric")
  )
  expect_identical(leidas, usyv_capas, ignore_attr = TRUE)
})
