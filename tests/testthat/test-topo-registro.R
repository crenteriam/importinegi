# La muestra topo/api_productos.json es la respuesta del servicio de productos del INEGI al programa de
# Topografia (1 de enero de 2027), solo con los de todo el pais: 29 en shapefile y cuatro mapas en PDF.

productos_topo <- function() {
  jsonlite::fromJSON(leer_muestra("topo/api_productos.json"), simplifyVector = FALSE)$list$mapas
}

# Servidor local con las muestras, sin esperas y sin nada en la memoria.
registro_topo_local <- function(entorno = parent.frame()) {
  memoria_borrar()
  withr::defer(memoria_borrar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")), importinegi.espera = 0, .local_envir = entorno
  )
  local_mocked_bindings(zip_tamano_cola = function() 1500, .env = entorno)
  servidor
}

# Las tablas del registro y la de lo que no se ofrece. data-raw no se incluye en el paquete construido.
tablas_topo <- function() {
  archivo <- test_path("..", "..", "data-raw", "topo_omitidas.csv")
  testthat::skip_if_not(file.exists(archivo), "data-raw no esta disponible")
  list(
    productos = topo_tabla("topo_productos"), capas = topo_tabla("topo_capas"), nombres = registro_tabla("topo_nombres"),
    omitidas = utils::read.csv(
      archivo, encoding = "UTF-8", colClasses = "character", na.strings = character(), stringsAsFactors = FALSE
    ),
    entidades = topo_tabla("topo_entidades")
  )
}

# Lo que daria topo_registro_archivos() con los productos del INEGI, a partir del registro: cada parte de una
# capa, en desorden, y los zip que trae por dentro el de 2023
archivos_topo <- function(tablas) {
  filas <- lapply(seq_len(nrow(tablas$capas)), function(i) {
    capa <- tablas$capas[i, ]
    producto <- tablas$productos[tablas$productos$year == capa$year & tablas$productos$escala == capa$escala, ]
    partes <- rev(strsplit(capa$archivo, ",", fixed = TRUE)[[1]])
    repartir <- function(total) c(total - length(partes) + 1, rep(1, length(partes) - 1))
    data.frame(
      clave = producto$clave, archivo = partes, interno = FALSE, bytes = producto$bytes,
      bytes_capa = repartir(capa$bytes_capa), bytes_sin_comprimir = repartir(capa$bytes_sin_comprimir),
      stringsAsFactors = FALSE
    )
  })
  internos <- data.frame(
    clave = "794551091975", archivo = c("corriente_ag_L_1", "corriente_ag_L_2", "curva_nivel_L_1"), interno = TRUE,
    bytes = tablas$productos$bytes[tablas$productos$clave == "794551091975"], bytes_capa = 1e9, bytes_sin_comprimir = 1e9,
    stringsAsFactors = FALSE
  )
  archivos <- do.call(rbind, c(filas[sample(length(filas))], list(internos)))
  archivos$capa <- topo_nombre_capa(archivos$archivo)
  archivos
}

test_that("topo_nombre_capa() reconoce la capa de cada archivo del INEGI", {
  nombres <- c(
    "presa_l", "PRESA_L", "presa250_l", "curva_nivel_l_7", "corriente_ag_L_1", "curva_nivel250_l", "via_ferrea250_l",
    "servicio_med_a"
  )
  expect_identical(topo_nombre_capa(nombres), c(
    "presa_l", "presa_l", "presa_l", "curva_nivel_l", "corriente_ag_l", "curva_nivel_l", "via_ferrea_l", "servicio_med_a"
  ))
  expect_identical(topo_nombre_capa(c("presa", "presa_x", "presa50_l", "presa l", "", "_l")), rep(NA_character_, 6))
  expect_identical(topo_nombre_capa(character()), character())
  # Todas las capas del registro salen del nombre de sus archivos
  capas <- topo_tabla("topo_capas")
  partes <- strsplit(capas$archivo, ",", fixed = TRUE)
  expect_identical(topo_nombre_capa(unlist(partes)), rep(capas$capa, lengths(partes)))
})

test_that("topo_registro_productos() lista los de todo el pa\u00eds en shapefile", {
  registro_topo_local()
  expect_message(
    tabla <- topo_registro_productos(),
    "Productos de Topograf\u00eda de todo el pa\u00eds en shapefile en el servicio del INEGI: 29.", fixed = TRUE
  )
  expect_named(tabla, c("clave", "titulo", "edicion", "ruta"))
  # Los cuatro mapas en PDF no estan
  claves <- vapply(productos_topo(), function(producto) producto$key, "")
  expect_length(claves, 33)
  expect_setequal(setdiff(claves, tabla$clave), c("702825691226", "702825691332", "702825691646", "702825691714"))
  # Cada uno es una edicion del registro o esta entre los que no se ofrecen
  tablas <- tablas_topo()
  fila <- match(tablas$productos$clave, tabla$clave)
  expect_identical(tabla$titulo[fila], tablas$productos$titulo)
  expect_identical(tabla$edicion[fila], tablas$productos$year)
  expect_identical(tabla$ruta[fila], tablas$productos$ruta)
  enteros <- tablas$omitidas$clave[tablas$omitidas$capa == ""]
  expect_setequal(tabla$clave, c(tablas$productos$clave, enteros))
  expect_silent(topo_registro_productos(silencioso = TRUE))
})

test_that("topo_registro_archivos() lee las capas de cada producto en el \u00edndice de su zip", {
  servidor <- registro_topo_local()
  productos <- topo_registro_productos(silencioso = TRUE)
  # A una capa de la muestra de 2024 le falta un archivo
  productos <- productos[match(c("794551207550", "794551163047", "794551091975", "794551091968"), productos$clave), ]
  antes <- descargas_sig(servidor)
  expect_message(archivos <- topo_registro_archivos(productos), "Leyendo el \u00edndice de 4 productos")
  despues <- descargas_sig(servidor)
  expect_named(archivos, c("clave", "archivo", "interno", "bytes", "bytes_capa", "bytes_sin_comprimir", "capa"))
  expect_identical(as.integer(table(archivos$clave)[productos$clave]), c(8L, 5L, 5L, 4L))
  # El tamaño de una capa es la suma de los archivos que se descargan
  zip <- muestra("topo/producto_794551207550_s.zip")
  partes <- usyv_archivos_capa(zip_indice_local(zip), "corriente_ag_l_2")
  corrientes <- archivos[archivos$clave == "794551207550" & archivos$archivo == "corriente_ag_l_2", ]
  expect_identical(corrientes$capa, "corriente_ag_l")
  expect_identical(corrientes$bytes, as.numeric(file.size(zip)))
  expect_identical(corrientes$bytes_capa, sum(partes$comprimido))
  expect_identical(corrientes$bytes_sin_comprimir, sum(partes$tamano))
  # En 2023, las partes de dos capas vienen cada una en un zip dentro del producto
  internos <- archivos[archivos$interno, ]
  expect_identical(internos$clave, rep("794551091975", 2))
  expect_identical(internos$archivo, c("corriente_ag_L_1", "curva_nivel_l_1"))
  expect_identical(internos$capa, c("corriente_ag_l", "curva_nivel_l"))
  expect_identical(archivos$capa[archivos$clave == "794551091968"], c("curva_nivel_l", "localidad_a", "presa_l", "presa_p"))
  # Solo solicitudes parciales
  expect_lte(despues$solicitudes - antes$solicitudes, 3 * nrow(productos))
  expect_silent(topo_registro_archivos(productos[1, ], silencioso = TRUE))
  vacia <- topo_registro_archivos(productos[0, ])
  expect_named(vacia, names(archivos))
  expect_identical(nrow(vacia), 0L)
})

test_that("topo_registro_archivos() no descarga un producto completo ni acepta una capa incompleta", {
  servidor <- registro_topo_local()
  productos <- topo_registro_productos(silencioso = TRUE)
  productos <- productos[match(c("794551131961", "794551207550"), productos$clave), ]
  expect_error(
    topo_registro_archivos(productos, silencioso = TRUE), "794551131961_s[.]zip no trae completa la capa \"pozo_p\"[.]"
  )
  memoria_borrar()
  atender_rango(servidor, FALSE)
  locales <- function() list.files(tempdir(), pattern = "^importinegi_.*[.]zip")
  antes <- locales()
  expect_error(
    topo_registro_archivos(productos[2, ], silencioso = TRUE),
    "no acept\u00f3 la descarga parcial de 794551207550_s[.]zip, y el archivo completo no se descarga[.]"
  )
  atender_rango(servidor, TRUE)
  expect_identical(locales(), antes)
})

test_that("topo_registro_entidades() lee la edici\u00f3n solo si el archivo cambi\u00f3 de tama\u00f1o", {
  servidor <- topo_local()
  entidades <- topo_tabla("topo_entidades")
  entidades <- entidades[entidades$entidad %in% c("01", "06", "17", "31"), ]
  de_la_muestra <- function(claves) as.numeric(file.size(muestra(paste0("topo/cnit50k_", claves, "_shp.zip"))))
  # Los de las muestras no miden lo que dice el registro. Los de Colima son de otra edicion y los de Morelos
  # no dicen de cual son
  expect_message(nuevas <- topo_registro_entidades(entidades), "Revisando los archivos de 4 entidades")
  expect_named(nuevas, names(entidades))
  expect_identical(nuevas$year, c(2025L, 2026L, NA, 2025L))
  expect_identical(nuevas$bytes, de_la_muestra(entidades$entidad))
  expect_identical(nuevas[c("escala", "entidad", "ruta")], entidades[c("escala", "entidad", "ruta")])
  # Con el mismo tamaño basta una solicitud por archivo, y la edicion es la del registro
  memoria_borrar()
  iguales <- entidades
  iguales$bytes <- de_la_muestra(entidades$entidad)
  antes <- descargas_sig(servidor)
  expect_silent(otra_vez <- topo_registro_entidades(iguales, silencioso = TRUE))
  expect_identical(descargas_sig(servidor)$solicitudes - antes$solicitudes, 4)
  expect_identical(otra_vez, iguales)
  # Espera entre una solicitud y otra, como sig_topo()
  memoria_borrar()
  esperas <- numeric()
  local_mocked_bindings(topo_pausa = function(entidades) esperas <<- c(esperas, entidades))
  topo_registro_entidades(iguales, silencioso = TRUE)
  expect_identical(esperas, c(4, 4, 4))
  expect_identical(topo_registro_entidades(iguales[0, ]), iguales[0, ])
})

test_that("topo_registro_completar() repite las tablas del registro", {
  registro_topo_local()
  tablas <- tablas_topo()
  servicio <- topo_registro_productos(silencioso = TRUE)
  archivos <- archivos_topo(tablas)
  # Lo anotado a mano basta: lo demas lo pone el script
  productos <- tablas$productos
  productos[c("titulo", "formato", "ruta")] <- ""
  productos$bytes <- NA_real_
  completas <- topo_registro_completar(
    productos[5:1, ], tablas$capas, tablas$nombres, tablas$omitidas, servicio, archivos, tablas$entidades
  )
  expect_identical(completas$problemas, character())
  for (nombre in c("productos", "capas", "entidades")) {
    expect_identical(completas[[nombre]], tablas[[nombre]], info = nombre)
  }
  # Con una edicion nueva, sus capas salen del indice de su zip
  nueva <- productos[productos$year == 2026, ]
  nueva[c("year", "clave")] <- list(2027L, "999999999999")
  anunciada <- servicio[servicio$clave == "794551207550", ]
  anunciada[c("clave", "ruta")] <- c("999999999999", "/topo/999999999999_s.zip")
  suyos <- archivos[archivos$clave == "794551207550", ]
  suyos$clave <- "999999999999"
  completas <- topo_registro_completar(
    rbind(productos, nueva), tablas$capas, tablas$nombres, tablas$omitidas, rbind(servicio, anunciada),
    rbind(archivos, suyos), tablas$entidades
  )
  expect_identical(completas$problemas, character())
  expect_identical(completas$productos$year, c(2023:2027, 2023L))
  expect_identical(completas$productos$ruta[5], "/topo/999999999999_s.zip")
  capas_de <- function(year) {
    capas <- completas$capas[completas$capas$year == year, names(completas$capas) != "year"]
    rownames(capas) <- NULL
    capas
  }
  expect_identical(capas_de(2027), capas_de(2026))
})

test_that("topo_registro_completar() dice lo que hay que resolver a mano", {
  registro_topo_local()
  tablas <- tablas_topo()
  servicio <- topo_registro_productos(silencioso = TRUE)
  archivos <- archivos_topo(tablas)
  problemas <- function(productos = tablas$productos, capas = tablas$capas, nombres = tablas$nombres,
                        omitidas = tablas$omitidas, de = servicio, con = archivos, entidades = tablas$entidades) {
    topo_registro_completar(productos, capas, nombres, omitidas, de, con, entidades)$problemas
  }
  expect_identical(problemas(), character())
  # Un producto o una capa que faltan por anotar
  expect_identical(
    problemas(omitidas = tablas$omitidas[tablas$omitidas$clave != "889463835585", ]),
    paste0(
      "Productos de todo el pais que faltan por anotar: 889463835585 (Continuo Nacional de las 5 Capas Actualizadas de ",
      "Informaci\u00f3n Topogr\u00e1fica a Escala 1:50 000 Serie III 2013-2018)."
    )
  )
  expect_identical(
    problemas(nombres = tablas$nombres[tablas$nombres$capa != "presa_l", ]), "Capas que faltan en topo_nombres.csv: presa_l."
  )
  sobra <- rbind(tablas$nombres, data.frame(capa = "otra_p", tema = "Agua", descripcion = "Otra"))
  expect_identical(problemas(nombres = sobra), "Capas de topo_nombres.csv que ninguna edicion trae: otra_p.")
  # Un producto que ya no esta
  expect_identical(
    problemas(de = servicio[servicio$clave != "794551207550", ]), "El servicio ya no lista estos productos: 794551207550."
  )
  # Una capa que ya no esta, o que le falta una parte
  quitar <- function(clave, archivo) archivos[!(archivos$clave == clave & archivos$archivo == archivo), ]
  expect_identical(
    problemas(con = quitar("794551207550", "presa_l")), "Capas que ya no estan en su producto: presa_l (2026, 1:50 000)."
  )
  falta <- "Capas a las que les falta una parte o les sobra un archivo: "
  expect_identical(
    problemas(con = quitar("794551163047", "corriente_ag_l_2")), paste0(falta, "corriente_ag_l (2025, 1:50 000).")
  )
  otro <- function(clave, archivo, nuevo, interno = FALSE) {
    fila <- archivos[archivos$clave == clave & archivos$archivo == archivo, ]
    fila$archivo <- nuevo
    fila$capa <- topo_nombre_capa(nuevo)
    fila$interno <- interno
    rbind(archivos, fila)
  }
  expect_identical(
    problemas(con = otro("794551091968", "presa250_l", "presa_l")), paste0(falta, "presa_l (2023, 1:250 000).")
  )
  # Un archivo con otro nombre, o una capa en un zip dentro del producto
  expect_identical(
    problemas(con = otro("794551207550", "presa_l", "presas")),
    "Archivos con un nombre que no corresponde a ninguna capa: presas (producto 794551207550)."
  )
  expect_identical(
    problemas(con = otro("794551207550", "presa_l", "curva_nivel_L_1", interno = TRUE)),
    "Capas guardadas en un zip dentro del producto, que la funcion no lee: curva_nivel_l (2026, 1:50 000)."
  )
  # Los archivos por entidad: a medio cambiar, sin edicion o de una que falta en el registro
  entidades <- tablas$entidades
  entidades$year[1:12] <- 2026L
  expect_identical(
    problemas(entidades = entidades),
    paste0(
      "Los archivos por entidad son de varias ediciones, como si el INEGI los estuviera cambiando: 12 de 2026; ",
      "20 de 2025."
    )
  )
  entidades$year[c(3, 7)] <- NA
  expect_identical(
    problemas(entidades = entidades), "Los metadatos de estas entidades no dicen de que edicion son: 03; 07."
  )
  entidades$year <- 2027L
  expect_identical(
    problemas(entidades = entidades), "Los archivos por entidad son de una edicion que falta en topo_productos.csv: 2027."
  )
  # Cuando pasan a otra de las que ya estan, basta correr el script
  entidades$year <- 2026L
  expect_identical(problemas(entidades = entidades), character())
})

test_that("los CSV de data-raw coinciden con los datos internos de Topograf\u00eda", {
  # data-raw no se incluye en el paquete construido
  leer <- function(nombre) {
    archivo <- test_path("..", "..", "data-raw", paste0(nombre, ".csv"))
    skip_if_not(file.exists(archivo), "data-raw no esta disponible")
    utils::read.csv(archivo, encoding = "UTF-8", colClasses = "character", na.strings = character(), stringsAsFactors = FALSE)
  }
  for (nombre in c("topo_productos", "topo_capas", "topo_entidades", "topo_nombres")) {
    expect_identical(registro_tipificar(leer(nombre)), registro_paquete()[[nombre]], ignore_attr = TRUE, info = nombre)
  }
  # Lo omitido no se ofrece
  omitidas <- leer("topo_omitidas")
  expect_named(omitidas, c("clave", "capa", "motivo"))
  expect_true(all(nzchar(omitidas$motivo)))
  productos <- registro_paquete()$topo_productos
  expect_false(any(omitidas$clave[omitidas$capa == ""] %in% productos$clave))
  capas <- registro_paquete()$topo_capas
  years <- productos$year[match(omitidas$clave, productos$clave)]
  escalas <- productos$escala[match(omitidas$clave, productos$clave)]
  expect_false(any(paste(years, escalas, omitidas$capa) %in% paste(capas$year, capas$escala, capas$capa)))
  # Las rocas a escala 1:1 000 000 las descarga sig_geol()
  rocas <- registro_paquete()$geol_capas$clave[registro_paquete()$geol_capas$capa == "rocas_nacional"]
  expect_match(omitidas$motivo[omitidas$clave == rocas], "la descarga sig_geol()", fixed = TRUE)
})
