# La muestra geol/api_productos.json tiene la forma de la respuesta del servicio de productos del
# INEGI al programa de Geologia y Fisiografia (28 de diciembre de 2026), reducida a 26 de sus 1,081
# productos: los 15 de todo el pais en shapefile, nueve de las 143 cartas y dos mapas en PDF. Las rocas de
# todo el pais estan en otro programa, el de Topografia: geol/api_topografia.json.

productos_geol <- function(muestra = "api_productos") {
  jsonlite::fromJSON(leer_muestra(paste0("geol/", muestra, ".json")), simplifyVector = FALSE)$list$mapas
}

# Servidor local con las muestras, sin esperas y sin nada en la memoria.
registro_geol_local <- function(entorno = parent.frame()) {
  memoria_borrar()
  withr::defer(memoria_borrar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")), importinegi.espera = 0, .local_envir = entorno
  )
  servidor
}

# Las tablas que se editan a mano, con las cartas de las muestras y la de Aguascalientes, que esta dos
# veces en el servicio. data-raw no se incluye en el paquete construido.
tablas_geol <- function() {
  archivo <- test_path("..", "..", "data-raw", "geol_omitidas.csv")
  testthat::skip_if_not(file.exists(archivo), "data-raw no esta disponible")
  cartas <- registro_paquete()$geol_cartas
  cartas <- cartas[cartas$carta %in% c("E13-3", "E14-1", "E14-2", "E14-5", "E14-7", "F13-7", "F16-10"), ]
  rownames(cartas) <- NULL
  list(
    capas = registro_paquete()$geol_capas, cartas = cartas,
    omitidas = utils::read.csv(
      archivo, encoding = "UTF-8", colClasses = "character", na.strings = character(), stringsAsFactors = FALSE
    )
  )
}
# Productos del servicio que lee data-raw/geol.R: los demas estan omitidos. De Aguascalientes no hay una
# muestra
usados_geol <- function(omitidas) {
  productos <- geol_registro_productos(silencioso = TRUE)
  productos[!productos$clave %in% c(omitidas$clave[omitidas$archivo == ""], "702825219413"), ]
}

test_that("la consulta del servicio de productos es la del programa de Geolog\u00eda y Fisiograf\u00eda", {
  consulta <- jsonlite::fromJSON(usyv_api_consulta(2, programa = "3459"), simplifyVector = FALSE)
  expect_identical(consulta$prog, "3459")
  expect_identical(consulta$pag, 2L)
  expect_identical(consulta$enti, "")
  # Solo los productos de todo el pais
  nacional <- jsonlite::fromJSON(usyv_api_consulta(0, programa = "3496", entidad = "00"), simplifyVector = FALSE)
  expect_identical(nacional$enti, "00")
  expect_identical(nacional[c("muni", "loca", "form")], consulta[c("muni", "loca", "form")])
})

test_that("geol_api_a_tabla() conserva los productos en shapefile y separa las cartas", {
  tabla <- geol_api_a_tabla(productos_geol())
  expect_named(tabla, c("clave", "titulo", "nacional", "edicion", "ruta"))
  # Los de todo el pais van primero. Los mapas en PDF quedan fuera
  expect_identical(tabla$nacional, rep(c(TRUE, FALSE), c(15, 9)))
  expect_false(any(c("889463807490", "889463807513") %in% tabla$clave))
  # Son los del registro del paquete, salvo los de otro programa
  capas <- registro_paquete()$geol_capas
  capas <- capas[capas$cobertura == "nacional" & !capas$clave %in% geol_de_otro_programa()$clave, ]
  fila <- match(capas$clave, tabla$clave)
  expect_identical(tabla$titulo[fila], capas$titulo)
  expect_identical(tabla$edicion[fila], capas$edicion)
  expect_identical(tabla$ruta[fila], capas$ruta)
  cartas <- registro_paquete()$geol_cartas
  fila <- match(tabla$clave, cartas$clave, nomatch = 0)
  expect_identical(sum(fila > 0), 8L)
  expect_identical(tabla$edicion[fila > 0], cartas$edicion[fila])
  expect_identical(tabla$ruta[fila > 0], cartas$ruta[fila])
  expect_identical(sub("^.*serie I[.] ", "", tabla$titulo[fila > 0]), cartas$nombre[fila])
})

test_that("geol_api_a_tabla() tolera productos incompletos y listas vac\u00edas", {
  vacia <- geol_api_a_tabla(list())
  expect_named(vacia, c("clave", "titulo", "nacional", "edicion", "ruta"))
  expect_identical(nrow(vacia), 0L)
  productos <- productos_geol()[1:4]
  productos[[1]]$entidad <- NULL
  productos[[2]]$formatos[[1]]$url$valor <- ""
  productos[[3]]$titulo <- NULL
  productos[[4]]$formatos[[1]]$url$valor <- "/contenidos/una carpeta/x_s.zip"
  tabla <- geol_api_a_tabla(productos)
  expect_identical(tabla$clave, c("794551118276", "794551118283", "794551118269"))
  expect_identical(tabla$nacional, c(TRUE, TRUE, FALSE))
  expect_identical(tabla$titulo[2], "")
  expect_identical(tabla$ruta[1], "/contenidos/una%20carpeta/x_s.zip")
})

test_that("geol_registro_productos() re\u00fane todas las p\u00e1ginas del servicio", {
  registro_geol_local()
  expect_message(
    tabla <- geol_registro_productos(),
    "en shapefile en el servicio del INEGI: 16 de todo el pa\u00eds y 9 cartas."
  )
  local_mocked_bindings(usyv_api_tam = function() 7)
  expect_silent(por_paginas <- geol_registro_productos(silencioso = TRUE))
  expect_identical(por_paginas, tabla)
})

test_that("geol_registro_productos() agrega las rocas de todo el pa\u00eds, que el INEGI lista en Topograf\u00eda", {
  registro_geol_local()
  topografia <- geol_api_a_tabla(productos_geol("api_topografia"))
  expect_identical(topografia$clave, c("702825267827", "702825267858", "794551207550"))
  # De ese programa solo se toma la capa de Geologia: los demas no se reportan como nuevos
  tabla <- geol_registro_productos(silencioso = TRUE)
  expect_identical(intersect(tabla$clave, topografia$clave), "702825267827")
  rocas <- tabla[tabla$clave == "702825267827", ]
  expect_true(rocas$nacional)
  # El servicio le pone la edicion de la serie topografica. La del registro es la de sus metadatos
  expect_identical(topografia$edicion[1], 2000L)
  expect_identical(rocas$edicion, 2002L)
  capa <- registro_paquete()$geol_capas
  capa <- capa[capa$capa == "rocas_nacional", ]
  expect_identical(rocas$titulo, capa$titulo)
  expect_identical(rocas$edicion, capa$edicion)
  expect_identical(rocas$ruta, capa$ruta)
  # El orden es el de siempre: primero los de todo el pais y, entre ellos, por clave
  expect_false(is.unsorted(tabla$clave[tabla$nacional]))
  expect_identical(tabla$nacional, sort(tabla$nacional, decreasing = TRUE))
  # Si el INEGI la retira, falta en la tabla y geol_registro_completar() lo dice
  local_mocked_bindings(geol_de_otro_programa = function() {
    data.frame(clave = "000000000000", programa = "3496", edicion = 2002L, stringsAsFactors = FALSE)
  })
  expect_identical(geol_registro_productos(silencioso = TRUE)$clave, setdiff(tabla$clave, "702825267827"))
})

test_that("geol_registro_archivos() lee las capas de cada producto en el \u00edndice de su zip", {
  servidor <- registro_geol_local()
  productos <- usados_geol(tablas_geol()$omitidas)
  expect_identical(nrow(productos), 20L)
  local_mocked_bindings(zip_tamano_cola = function() 1500)
  antes <- descargas_sig(servidor)
  expect_message(archivos <- geol_registro_archivos(productos), "Leyendo el \u00edndice de 20 productos")
  despues <- descargas_sig(servidor)
  expect_named(archivos, c("clave", "archivo", "bytes", "bytes_capa", "bytes_sin_comprimir"))
  # Las 23 capas de todo el pais, dos que no se ofrecen y las 19 de siete cartas
  expect_identical(nrow(archivos), 44L)
  expect_identical(sum(archivos$clave == "702825236700"), 1L)
  # El tamaño de una capa es la suma de los archivos que se descargan, tambien en un zip guardado dentro
  # de otro: no cuentan los .sbn
  zip <- muestra("geol/producto_794551118276_s.zip")
  partes <- usyv_archivos_capa(zip_indice_local(zip), "sismo_infg_v3")
  sismos <- archivos[archivos$archivo == "sismo_infg_v3", ]
  expect_identical(sismos$bytes, as.numeric(file.size(zip)))
  expect_identical(sismos$bytes_capa, sum(partes$comprimido))
  expect_identical(sismos$bytes_sin_comprimir, sum(partes$tamano))
  zip <- muestra("geol/producto_702825674595_s.zip")
  carpeta <- withr::local_tempdir()
  utils::unzip(zip, exdir = carpeta)
  interno <- zip_indice_local(file.path(carpeta, "conjunto_de_datos", "cdgv_1_250_000_serie1.zip"))
  partes <- usyv_archivos_capa(interno, "e1402pg")
  rocas <- archivos[archivos$archivo == "e1402pg", ]
  expect_identical(rocas$bytes, as.numeric(file.size(zip)))
  expect_identical(rocas$bytes_capa, sum(partes$comprimido))
  # Solo solicitudes parciales
  expect_lte(despues$solicitudes - antes$solicitudes, 4 * nrow(productos))
  expect_silent(geol_registro_archivos(productos[1, ], silencioso = TRUE))
  vacia <- geol_registro_archivos(productos[0, ])
  expect_named(vacia, names(archivos))
  expect_identical(nrow(vacia), 0L)
})

test_that("geol_registro_archivos() da lo mismo si el servidor no atiende las solicitudes parciales", {
  servidor <- registro_geol_local()
  productos <- usados_geol(tablas_geol()$omitidas)[c(1, 5, 13, 19), ]
  con_rango <- geol_registro_archivos(productos, silencioso = TRUE)
  memoria_borrar()
  atender_rango(servidor, FALSE)
  antes <- length(list.files(tempdir(), pattern = "^importinegi_.*[.]zip"))
  sin_rango <- geol_registro_archivos(productos, silencioso = TRUE)
  atender_rango(servidor, TRUE)
  expect_identical(sin_rango, con_rango)
  # Los productos que llegaron completos no se conservan
  expect_identical(length(list.files(tempdir(), pattern = "^importinegi_.*[.]zip")), antes)
})

test_that("geol_registro_archivos() se detiene si a una capa le falta un archivo", {
  registro_geol_local()
  productos <- usados_geol(tablas_geol()$omitidas)
  archivos <- usyv_archivos_capa
  local_mocked_bindings(usyv_archivos_capa = function(indice, archivo) {
    partes <- archivos(indice, archivo)
    partes[partes$extension != "shx", ]
  })
  expect_error(geol_registro_archivos(productos, silencioso = TRUE), "_s[.]zip no trae completa la capa \"")
})

test_that("geol_registro_completar() repite las tablas del registro", {
  registro_geol_local()
  tablas <- tablas_geol()
  productos <- usados_geol(tablas$omitidas)
  archivos <- geol_registro_archivos(productos, silencioso = TRUE)
  tamanos <- c("bytes", "bytes_capa", "bytes_sin_comprimir")
  # Lo anotado a mano basta: lo demas lo pone el script
  capas <- tablas$capas
  nacional <- capas$cobertura == "nacional"
  capas[nacional, c("titulo", "ruta")] <- ""
  capas$edicion[nacional] <- NA_integer_
  capas[tamanos] <- NA_real_
  cartas <- tablas$cartas
  cartas[c("ruta", "archivo", "proyeccion")] <- ""
  cartas$edicion <- NA_integer_
  cartas[startsWith(names(cartas), "bytes")] <- NA_real_
  completas <- geol_registro_completar(capas, cartas[7:1, ], tablas$omitidas, productos, archivos)
  expect_identical(completas$problemas, character())
  expect_named(completas$capas, names(tablas$capas))
  expect_named(completas$cartas, names(tablas$cartas))
  sin_tamano <- setdiff(names(capas), tamanos)
  expect_identical(completas$capas[sin_tamano], tablas$capas[sin_tamano], ignore_attr = TRUE)
  sin_tamano <- grep("^bytes", names(cartas), value = TRUE, invert = TRUE)
  expect_identical(completas$cartas[sin_tamano], tablas$cartas[sin_tamano], ignore_attr = TRUE)
  expect_false(anyNA(completas$capas[tamanos]))
  for (nombre in c("capas", "cartas")) {
    expect_identical(vapply(completas[[nombre]], class, ""), vapply(tablas[[nombre]], class, ""), info = nombre)
  }
  # La carta que solo trae las rocas
  expect_identical(which(is.na(completas$cartas$bytes_estructuras)), 6L)
  expect_identical(which(is.na(completas$cartas$bytes_sitios_geologicos)), 6L)
  # Las tres capas de la carta geologica son la suma de las cartas
  sumas <- completas$capas[!nacional, ]
  expect_identical(sumas$bytes, rep(sum(completas$cartas$bytes), 3))
  expect_identical(sumas$bytes_capa[1], sum(completas$cartas$bytes_rocas))
  expect_identical(sumas$bytes_capa[3], sum(completas$cartas$bytes_sitios_geologicos, na.rm = TRUE))
  expect_true(all(sumas$bytes_sin_comprimir > sumas$bytes_capa))
})

test_that("geol_registro_completar() dice lo que hay que resolver a mano", {
  registro_geol_local()
  tablas <- tablas_geol()
  productos <- usados_geol(tablas$omitidas)
  archivos <- geol_registro_archivos(productos, silencioso = TRUE)
  problemas <- function(capas = tablas$capas, cartas = tablas$cartas, omitidas = tablas$omitidas, de = productos,
                        con = archivos) {
    geol_registro_completar(capas, cartas, omitidas, de, con)$problemas
  }
  expect_identical(problemas(), character())
  # Un producto o una capa que faltan anotar
  sin <- function(tabla, clave, archivo = NULL) {
    quitar <- tabla$clave == clave
    if (!is.null(archivo)) {
      quitar <- quitar & tabla$archivo == archivo
    }
    tabla[!quitar, ]
  }
  expect_identical(
    problemas(capas = sin(tablas$capas, "702825267605")),
    paste0(
      "Productos de todo el pais que faltan por anotar: 702825267605 (Conjunto de datos vectoriales Geol\u00f3gicos. ",
      "Continuo Nacional. Fallas fracturas)."
    )
  )
  expect_identical(
    problemas(capas = sin(tablas$capas, "794551118276", "sismo_infg_v3")),
    "Capas del INEGI que faltan por anotar: sismo_infg_v3 (producto 794551118276)."
  )
  expect_identical(
    problemas(omitidas = sin(tablas$omitidas, "702825004662")),
    "Capas del INEGI que faltan por anotar: Infg_sis (producto 702825004662)."
  )
  expect_identical(
    problemas(cartas = tablas$cartas[-1, ]),
    "Cartas que faltan por anotar: 702825236571 (Conjunto de datos vectoriales Geol\u00f3gicos serie I. Colima)."
  )
  # Un producto que ya no esta, o una capa con otro nombre
  expect_identical(
    problemas(de = sin(productos, "702825267612"), con = sin(archivos, "702825267612")),
    "El servicio ya no lista estos productos: 702825267612."
  )
  otras <- tablas$capas
  otras$archivo[otras$capa == "volcanes"] <- "volcanes_v4"
  expect_identical(
    problemas(capas = otras),
    c(
      "Capas que ya no estan en su producto: volcanes_v4 (producto 794551118276).",
      "Capas del INEGI que faltan por anotar: aparato_volcanico_infg_v3 (producto 794551118276)."
    )
  )
  expect_identical(
    problemas(de = sin(productos, "702825674595"), con = sin(archivos, "702825674595")),
    "El servicio ya no lista estas cartas: E14-2 (702825674595)."
  )
  # Una carta con la clave de otra
  otras <- tablas$cartas
  otras$carta[otras$carta == "E14-5"] <- "E14-6"
  expect_identical(
    problemas(cartas = otras),
    c(
      paste0(
        "Archivos de una carta que no se llaman como ella: e1405lg (producto 702825674625); e1405pg (producto ",
        "702825674625); e1405ptg (producto 702825674625)."
      ),
      "Cartas sin la capa de rocas: E14-6."
    )
  )
  expect_identical(
    problemas(con = archivos[!endsWith(archivos$archivo, "ptg"), ]), "Ninguna carta trae la capa: sitios_geologicos."
  )
})

test_that("los datos de Geolog\u00eda y Fisiograf\u00eda que se distribuyen con el paquete son consistentes", {
  capas <- registro_paquete()$geol_capas
  expect_named(capas, c(
    "capa", "base", "descripcion", "cobertura", "clave", "titulo", "edicion", "ruta", "archivo", "bytes", "bytes_capa",
    "bytes_sin_comprimir"
  ))
  expect_false(anyNA(capas))
  expect_type(capas$edicion, "integer")
  expect_identical(anyDuplicated(capas[c("capa", "edicion")]), 0L)
  expect_true(all(capas$cobertura %in% c("nacional", "por carta")))
  # Cada descripcion es de un solo tema
  expect_true(all(tapply(capas$base, capas$descripcion, function(x) length(unique(x))) == 1))
  nacionales <- capas[capas$cobertura == "nacional", ]
  expect_identical(basename(nacionales$ruta), paste0(nacionales$clave, "_s.zip"))
  expect_true(all(
    startsWith(nacionales$ruta, "/contenidos/productos/prod_serv/contenidos/espanol/bvinegi/productos/geografia/")
  ))
  expect_true(all(capas$bytes_capa < capas$bytes & capas$bytes_sin_comprimir > capas$bytes_capa))
  por_carta <- capas[capas$cobertura == "por carta", ]
  expect_identical(por_carta$archivo, c("pg", "lg", "ptg"))
  expect_true(all(por_carta$ruta == "" & por_carta$clave == ""))

  cartas <- registro_paquete()$geol_cartas
  expect_named(cartas, c(
    "carta", "nombre", "entidades", "clave", "edicion", "ruta", "archivo", "proyeccion", "bytes", "bytes_rocas",
    "bytes_estructuras", "bytes_sitios_geologicos"
  ))
  expect_false(anyNA(cartas[1:10]))
  expect_identical(anyDuplicated(cartas$carta), 0L)
  expect_identical(anyDuplicated(cartas$clave), 0L)
  expect_identical(basename(cartas$ruta), paste0(cartas$clave, "_s.zip"))
  # El nombre de los archivos y la zona salen de la clave
  partes <- strsplit(cartas$carta, "-", fixed = TRUE)
  hojas <- vapply(partes, `[`, "", 1)
  expect_identical(cartas$archivo, sprintf("%s%02d", tolower(hojas), as.integer(vapply(partes, `[`, "", 2))))
  expect_identical(cartas$proyeccion, paste0("EPSG:267", substr(hojas, 2, 3)))
  expect_setequal(cartas$proyeccion, paste0("EPSG:267", 11:16))
  # Entre todas cubren las 32 entidades
  entidades <- strsplit(cartas$entidades, ",", fixed = TRUE)
  expect_setequal(unlist(entidades), sprintf("%02d", 1:32))
  expect_false(any(vapply(entidades, function(x) is.unsorted(x, strictly = TRUE), logical(1))))
  # Los tamaños de las tres capas son la suma de los de las cartas
  sumas <- vapply(por_carta$capa, function(capa) sum(geol_bytes_carta(cartas, capa), na.rm = TRUE), 0, USE.NAMES = FALSE)
  expect_identical(por_carta$bytes_capa, sumas)
  expect_identical(por_carta$bytes, rep(sum(cartas$bytes), 3))
  expect_true(all(rowSums(cartas[startsWith(names(cartas), "bytes_")], na.rm = TRUE) < cartas$bytes))
  # La cifra de la ayuda
  expect_identical(tamano_texto(por_carta$bytes_capa[1]), "129 MB")
})

test_that("los CSV de data-raw coinciden con los datos internos de Geolog\u00eda y Fisiograf\u00eda", {
  # data-raw no se incluye en el paquete construido
  leer <- function(nombre) {
    archivo <- test_path("..", "..", "data-raw", paste0(nombre, ".csv"))
    skip_if_not(file.exists(archivo), "data-raw no esta disponible")
    utils::read.csv(archivo, encoding = "UTF-8", colClasses = "character", na.strings = character(), stringsAsFactors = FALSE)
  }
  for (nombre in c("geol_capas", "geol_cartas")) {
    expect_identical(registro_tipificar(leer(nombre)), registro_paquete()[[nombre]], ignore_attr = TRUE, info = nombre)
  }
  expect_identical(
    leer("geol_palabras")[c("palabra", "salvo", "signos", "corte")], geol_interno$palabras, ignore_attr = TRUE
  )
  # Lo omitido no se ofrece
  omitidas <- leer("geol_omitidas")
  expect_true(all(nzchar(omitidas$motivo)))
  registro <- registro_paquete()
  enteros <- omitidas$clave[omitidas$archivo == ""]
  expect_false(any(enteros %in% c(registro$geol_capas$clave, registro$geol_cartas$clave)))
  ofrecidas <- geol_llave(registro$geol_capas$clave, registro$geol_capas$archivo)
  expect_false(any(geol_llave(omitidas$clave, omitidas$archivo) %in% ofrecidas))
})
