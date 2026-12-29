# La muestra suelos/api_productos.json tiene la forma de la respuesta del servicio de
# productos del INEGI al programa de Suelos (28 de diciembre de 2026), reducida a 12 de sus
# 1,192 productos: los siete de todo el pais, cuatro cartas y un mapa a escala 1:4 000 000.

productos_suelos <- function() {
  jsonlite::fromJSON(leer_muestra("suelos/api_productos.json"), simplifyVector = FALSE)$list$mapas
}

# Servidor local con las muestras, sin esperas y sin nada en la memoria.
registro_suelos_local <- function(entorno = parent.frame()) {
  memoria_borrar()
  withr::defer(memoria_borrar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")), importinegi.espera = 0, .local_envir = entorno
  )
  servidor
}

# Los cinco productos que traen las capas de sig_suelos().
claves_suelos <- c("702825004223", "702825266691", "702825266707", "794551118313", "794551131916")

test_that("la consulta del servicio de productos es la del programa de Suelos", {
  consulta <- jsonlite::fromJSON(usyv_api_consulta(3, programa = "3460"), simplifyVector = FALSE)
  expect_identical(consulta$prog, "3460")
  expect_identical(consulta$pag, 3L)
  # Salvo el programa, es la de Uso del Suelo y Vegetacion
  usyv <- jsonlite::fromJSON(usyv_api_consulta(3), simplifyVector = FALSE)
  expect_identical(usyv$prog, "3220")
  expect_identical(consulta[names(consulta) != "prog"], usyv[names(usyv) != "prog"])
})

test_that("suelos_api_a_tabla() conserva solo las capas de todo el pa\u00eds a escala 1:250 000", {
  tabla <- suelos_api_a_tabla(productos_suelos())
  expect_named(tabla, c("clave", "titulo", "edicion", "ruta"))
  # Quedan fuera las cartas, el raster, la escala 1:1 000 000 y los mapas en PDF
  expect_identical(tabla$clave, claves_suelos)
  expect_identical(tabla$edicion, c(2014L, 2004L, 2013L, 2024L, 2024L))
  # Los espacios de las carpetas se escriben como en una direccion
  expect_match(tabla$ruta[4], "/1_250_000/serie%20III/794551118313_s[.]zip$")
  expect_false(any(grepl(" ", tabla$ruta, fixed = TRUE)))
  # Son los del registro del paquete
  capas <- registro_paquete()$suelos_capas
  fila <- match(capas$clave, tabla$clave)
  expect_identical(tabla$titulo[fila], capas$titulo)
  expect_identical(tabla$edicion[fila], capas$edicion)
  expect_identical(tabla$ruta[fila], capas$ruta)
})

test_that("suelos_api_a_tabla() tolera productos incompletos y listas vac\u00edas", {
  vacia <- suelos_api_a_tabla(list())
  expect_named(vacia, c("clave", "titulo", "edicion", "ruta"))
  expect_identical(nrow(vacia), 0L)
  productos <- productos_suelos()
  claves <- vapply(productos, function(uno) uno$key, "")
  productos[[match("702825004223", claves)]]$escala <- NULL
  productos[[match("702825266691", claves)]]$formatos[[1]]$url$valor <- ""
  productos[[match("702825266707", claves)]]$titulo <- NULL
  # La escala se puede escribir con otros espacios
  productos[[match("794551118313", claves)]]$escala <- "1: 250 000"
  tabla <- suelos_api_a_tabla(productos)
  expect_identical(tabla$clave, claves_suelos[3:5])
  expect_identical(tabla$titulo[1], "")
})

test_that("suelos_registro_productos() re\u00fane todas las p\u00e1ginas del servicio", {
  registro_suelos_local()
  expect_message(tabla <- suelos_registro_productos(), "Productos de Suelos de todo el pa\u00eds en el servicio del INEGI: 5")
  expect_identical(tabla$clave, claves_suelos)
  local_mocked_bindings(usyv_api_tam = function() 5)
  expect_identical(suelos_registro_productos(silencioso = TRUE), tabla)
  expect_silent(suelos_registro_productos(silencioso = TRUE))
})

test_that("suelos_registro_archivos() lee las capas de cada producto en el \u00edndice de su zip", {
  servidor <- registro_suelos_local()
  productos <- suelos_registro_productos(silencioso = TRUE)
  local_mocked_bindings(zip_tamano_cola = function() 1100)
  antes <- descargas_sig(servidor)
  suppressMessages(
    expect_message(archivos <- suelos_registro_archivos(productos), "Leyendo el \u00edndice de Conjunto de Datos de Erosi\u00f3n")
  )
  despues <- descargas_sig(servidor)
  expect_named(archivos, c("clave", "archivo", "declara", "bytes", "bytes_capa", "bytes_sin_comprimir"))
  # Los nombres de los archivos son los que ya tiene el registro
  capas <- registro_paquete()$suelos_capas
  llave <- function(tabla) paste(tabla$clave, tabla$archivo)
  expect_setequal(llave(archivos), llave(capas))
  # Solo dos no declaran su proyeccion, y son las que la llevan anotada
  fila <- match(llave(capas), llave(archivos))
  expect_identical(!archivos$declara[fila], nzchar(capas$proyeccion))
  # El tamaño de una capa es la suma de los archivos que se descargan: no cuentan los .sbn
  zip <- muestra("suelos/producto_702825004223_s.zip")
  partes <- usyv_archivos_capa(zip_indice_local(zip), "Poligonos_erosion")
  propia <- archivos[archivos$archivo == "Poligonos_erosion", ]
  expect_identical(propia$bytes, as.numeric(file.size(zip)))
  expect_identical(propia$bytes_capa, sum(partes$comprimido))
  expect_identical(propia$bytes_sin_comprimir, sum(partes$tamano))
  # Solo solicitudes parciales
  expect_lte(despues$solicitudes - antes$solicitudes, 2 * nrow(productos))
  expect_lt(despues$bytes - antes$bytes, sum(file.size(muestra(file.path("suelos", paste0("producto_", productos$clave, "_s.zip"))))))
  expect_silent(suelos_registro_archivos(productos[2, ], silencioso = TRUE))
  vacia <- suelos_registro_archivos(productos[0, ], silencioso = TRUE)
  expect_named(vacia, names(archivos))
  expect_identical(nrow(vacia), 0L)
})

test_that("suelos_registro_archivos() da lo mismo si el servidor no atiende las solicitudes parciales", {
  servidor <- registro_suelos_local()
  productos <- suelos_registro_productos(silencioso = TRUE)
  con_rango <- suelos_registro_archivos(productos, silencioso = TRUE)
  memoria_borrar()
  atender_rango(servidor, FALSE)
  antes <- length(list.files(tempdir(), pattern = "^importinegi_.*[.]zip"))
  sin_rango <- suelos_registro_archivos(productos, silencioso = TRUE)
  atender_rango(servidor, TRUE)
  expect_identical(sin_rango, con_rango)
  # Los productos que llegaron completos no se conservan
  expect_identical(length(list.files(tempdir(), pattern = "^importinegi_.*[.]zip")), antes)
})

test_that("suelos_registro_archivos() se detiene si a una capa le falta un archivo", {
  registro_suelos_local()
  productos <- suelos_registro_productos(silencioso = TRUE)
  archivos <- usyv_archivos_capa
  local_mocked_bindings(usyv_archivos_capa = function(indice, archivo) {
    partes <- archivos(indice, archivo)
    partes[partes$extension != "shx", ]
  })
  expect_error(suelos_registro_archivos(productos, silencioso = TRUE), "no trae completa la capa \"Poligonos_erosion\"")
})

test_that("suelos_registro_completar() repite la tabla del registro y avisa lo que falta anotar", {
  registro_suelos_local()
  productos <- suelos_registro_productos(silencioso = TRUE)
  archivos <- suelos_registro_archivos(productos, silencioso = TRUE)
  capas <- registro_paquete()$suelos_capas
  tamanos <- c("bytes", "bytes_capa", "bytes_sin_comprimir")
  # Lo anotado a mano basta: lo demas lo pone el script
  anotada <- capas
  anotada[c("titulo", "ruta")] <- ""
  anotada$edicion <- NA_integer_
  anotada[tamanos] <- NA_real_
  completa <- suelos_registro_completar(anotada[sample(nrow(anotada)), ], productos, archivos)
  expect_length(attr(completa, "problemas"), 0)
  sin_tamano <- setdiff(names(capas), tamanos)
  expect_identical(completa[sin_tamano], capas[sin_tamano], ignore_attr = TRUE)
  expect_false(anyNA(completa[tamanos]))
  expect_identical(vapply(completa, class, ""), vapply(capas, class, ""))

  problemas <- function(capas, ...) attr(suelos_registro_completar(capas, ...), "problemas")
  # Una serie nueva: el script dice que capa falta
  expect_identical(
    problemas(capas[capas$year != 2008, ], productos, archivos),
    paste0(
      "Capas del INEGI que faltan por anotar: Poligonos_erosion (producto 702825004223); Puntos_erosion (producto ",
      "702825004223)."
    )
  )
  # Un producto que ya no esta, o una capa con otro nombre
  expect_identical(
    problemas(capas, productos[productos$clave != "702825266707", ], archivos[archivos$clave != "702825266707", ]),
    "El servicio ya no lista estos productos: 702825266707."
  )
  otra <- capas
  otra$archivo[otra$archivo == "perfilv12"] <- "perfilv11"
  expect_identical(
    problemas(otra, productos, archivos),
    c(
      "Capas que ya no estan en su producto: perfilv11 (producto 702825266691).",
      "Capas del INEGI que faltan por anotar: perfilv12 (producto 702825266691)."
    )
  )
  # La proyeccion se anota solo si el archivo no la declara
  otra <- capas
  otra$proyeccion <- ""
  expect_match(problemas(otra, productos, archivos), "^Capas cuyo archivo no declara la proyeccion, sin `proyeccion`: perfilv12 .*serie II_cont_nac")
  otra <- capas
  otra$proyeccion <- "EPSG:6362"
  expect_match(problemas(otra, productos, archivos), "^Capas cuyo archivo ya declara la proyeccion, con `proyeccion`: perfiles_serieii ")
})

test_that("los datos de Suelos que se distribuyen con el paquete son consistentes", {
  ediciones <- registro_paquete()$suelos_ediciones
  expect_named(ediciones, c("year", "hasta", "base", "titulo", "formato"))
  expect_type(ediciones$year, "integer")
  expect_type(ediciones$hasta, "integer")
  expect_false(anyNA(ediciones))
  expect_identical(anyDuplicated(ediciones$year), 0L)
  expect_true(all(ediciones$hasta >= ediciones$year))
  # El titulo dice el periodo
  expect_true(all(endsWith(ediciones$titulo, paste0("(", ediciones$year, " a ", ediciones$hasta, ")"))))

  capas <- registro_paquete()$suelos_capas
  expect_named(capas, c(
    "year", "capa", "clave", "titulo", "edicion", "ruta", "archivo", "proyeccion", "bytes", "bytes_capa", "bytes_sin_comprimir"
  ))
  expect_false(anyNA(capas))
  expect_setequal(capas$year, ediciones$year)
  expect_true(all(capas$capa %in% suelos_vocabulario()))
  expect_identical(anyDuplicated(capas[c("year", "capa")]), 0L)
  expect_identical(basename(capas$ruta), paste0(capas$clave, "_s.zip"))
  expect_true(all(startsWith(capas$ruta, "/contenidos/productos/prod_serv/contenidos/espanol/bvinegi/productos/geografia/")))
  expect_true(all(capas$bytes_capa > 0 & capas$bytes_capa < capas$bytes & capas$bytes_sin_comprimir > capas$bytes_capa))
  # Las cifras de la documentacion
  textos <- vapply(capas$bytes_capa, tamano_texto, character(1))
  expect_identical(textos, c("863 KB", "168 MB", "1.1 MB", "188 MB", "410 KB", "162 MB", "2.4 MB"))
  expect_identical(tamano_texto(max(capas$bytes_sin_comprimir)), "281 MB")
  # Las proyecciones anotadas se entienden
  skip_if_not_installed("sf")
  anotadas <- lapply(capas$proyeccion[nzchar(capas$proyeccion)], sf::st_crs)
  expect_identical(vapply(anotadas, crs_datum, ""), c("NAD27", "ITRF92"))
  expect_true(all(vapply(anotadas, function(crs) crs_parametros(crs)$proj, "") == "lcc"))
})

test_that("los CSV de data-raw coinciden con los datos internos de Suelos", {
  # data-raw no se incluye en el paquete construido
  for (nombre in c("suelos_ediciones", "suelos_capas")) {
    archivo <- test_path("..", "..", "data-raw", paste0(nombre, ".csv"))
    skip_if_not(file.exists(archivo), "data-raw no esta disponible")
    leida <- registro_tipificar(utils::read.csv(
      archivo, encoding = "UTF-8", colClasses = "character", na.strings = character(), stringsAsFactors = FALSE
    ))
    expect_identical(leida, registro_paquete()[[nombre]], ignore_attr = TRUE, info = nombre)
  }
})
