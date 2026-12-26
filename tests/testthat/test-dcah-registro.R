# Las muestras dcah/api_productos.json y dcah/api_ficha_*.json tienen la forma de
# las respuestas de los servicios de productos del INEGI. Las fichas se leyeron el
# 25 de diciembre de 2026; aqui solo traen las entidades que tienen muestra.

# Servidor local con las muestras, sin esperas y sin nada en la memoria.
registro_dcah_local <- function(entorno = parent.frame()) {
  memoria_borrar()
  withr::defer(memoria_borrar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")), importinegi.espera = 0, .local_envir = entorno
  )
  servidor
}

test_that("la consulta del servicio de productos es la del programa de la Delimitaci\u00f3n de Colonias", {
  consulta <- jsonlite::fromJSON(dcah_api_consulta(), simplifyVector = FALSE)
  expect_identical(consulta$prog, "3374")
  # Salvo el programa, es la misma consulta de la Red Nacional de Caminos, con los
  # campos nulos que exige el servicio
  caminos <- jsonlite::fromJSON(rnc_api_consulta(), simplifyVector = FALSE)
  expect_identical(consulta[names(consulta) != "prog"], caminos[names(caminos) != "prog"])
  expect_match(dcah_api_consulta(), "\"tema\":null,\"titg\":null,\"esca\":null", fixed = TRUE)
})

test_that("dcah_year_titulo() reconoce el a\u00f1o de la edici\u00f3n en el t\u00edtulo", {
  titulos <- registro_paquete()$dcah_productos$titulo
  expect_identical(vapply(titulos, dcah_year_titulo, integer(1), USE.NAMES = FALSE), 2023:2026)
  expect_identical(dcah_year_titulo("DELIMITACI\u00d3N DE COLONIAS Y OTROS ASENTAMIENTOS HUMANOS 2027"), 2027L)
  for (otro in c(
    "", "Delimitaci\u00f3n de colonias y otros asentamientos humanos", "Marco Geoestad\u00edstico 2026",
    "Delimitaci\u00f3n de colonias y otros asentamientos humanos 2026. Jalisco"
  )) {
    expect_identical(dcah_year_titulo(otro), NA_integer_, info = otro)
  }
})

test_that("dcah_registro_productos() lista las ediciones del servicio", {
  dcah_productos <- registro_paquete()$dcah_productos
  registro_dcah_local()
  expect_message(
    tabla <- dcah_registro_productos(), "Ediciones de la Delimitaci\u00f3n de Colonias en el servicio del INEGI: 4"
  )
  # Son las del registro del paquete: la edicion 2023 no lleva el año del catalogo,
  # que es el de su publicacion
  expect_identical(tabla, dcah_productos)
  expect_silent(dcah_registro_productos(silencioso = TRUE))
})

test_that("un producto con otro t\u00edtulo queda sin a\u00f1o, para que el script se detenga", {
  registro_dcah_local()
  respuesta <- jsonlite::fromJSON(leer_muestra("dcah/api_productos.json"), simplifyVector = FALSE)
  respuesta$list$mapas[[1]]$titulo <- "Asentamientos humanos irregulares 2026"
  local_mocked_bindings(dcah_api_respuesta = function(solicitud, parte) parte(respuesta))
  tabla <- dcah_registro_productos(silencioso = TRUE)
  expect_identical(tabla$year, c(2023L, 2024L, 2025L, NA))
})

test_that("una respuesta que no es v\u00e1lida es un error", {
  registro_dcah_local()
  local({
    local_mocked_bindings(dcah_api_consulta = function() "{\"tema\":\"\",\"prog\":\"3374\"}")
    expect_error(
      dcah_registro_productos(), "no devolvi\u00f3 una respuesta v\u00e1lida: Par\u00e1metros de consulta nulos"
    )
  })
  # Una ficha que no existe
  expect_error(dcah_ficha_rutas("000000000000"), "no devolvi\u00f3 una respuesta v\u00e1lida[.]")
})

test_that("dcah_ficha_rutas() re\u00fane los archivos de la ficha, tambi\u00e9n los de las entidades", {
  registro_dcah_local()
  rutas <- dcah_ficha_rutas("794551207598")
  expect_true(all(startsWith(rutas, "/contenidos/productos/")))
  expect_identical(
    basename(rutas),
    c("794551207598_s.zip", "01_aguascalientes.zip", "06_colima.zip", "18_nayarit.zip", "00_integrado.zip", "documentos.zip")
  )
})

test_that("dcah_entidad_ruta() distingue la capa de todo el pa\u00eds del paquete con todos los archivos", {
  rutas <- function(...) paste0("/contenidos/x/", c(...))
  # Hasta 2024, la capa de todo el pais es <clave>_s.zip
  expect_identical(
    dcah_entidad_ruta(rutas("1_s.zip", "1/01_aguascalientes.zip", "1/32_zacatecas.zip", "1/documentos.zip"), "1"),
    c("00", "01", "32", NA)
  )
  # Desde 2025 es otro archivo
  expect_identical(
    dcah_entidad_ruta(rutas("2_s.zip", "2/01_aguascalientes.zip", "2/00_integrado.zip", "2/documentos.zip"), "2"),
    c(NA, "01", "00", NA)
  )
  # Otros nombres
  expect_identical(dcah_entidad_ruta(rutas("3/33_otro.zip", "3/1_colima.zip", "3/01_a.pdf", "4_s.zip"), "3"), rep(NA_character_, 4))
})

test_that("dcah_registro_archivos() lee el tama\u00f1o de cada capa en el \u00edndice de su zip", {
  dcah_productos <- registro_paquete()$dcah_productos
  dcah_archivos <- registro_paquete()$dcah_archivos
  servidor <- registro_dcah_local()
  local_mocked_bindings(zip_tamano_cola = function() 1500)
  antes <- descargas_sig(servidor)
  suppressMessages(expect_message(
    archivos <- dcah_registro_archivos(dcah_productos), "Leyendo el \u00edndice de los 4 archivos de la edici\u00f3n 2023"
  ))
  despues <- descargas_sig(servidor)
  expect_named(archivos, names(dcah_archivos))
  expect_identical(archivos$year, rep(2023:2026, each = 4))
  expect_identical(archivos$entidad, rep(c("00", "01", "06", "18"), 4))
  # Las direcciones son las del registro del paquete
  llave <- function(tabla) paste(tabla$year, tabla$entidad, tabla$ruta)
  expect_true(all(llave(archivos) %in% llave(dcah_archivos)))
  # El tamaño del zip y el de los archivos de la capa que se descargan
  locales <- muestra(file.path("dcah", sub("^.*/delimitaciones/", "", archivos$ruta)))
  expect_identical(archivos$bytes, as.numeric(file.size(locales)))
  capas <- vapply(seq_along(locales), function(i) {
    sum(usyv_archivos_capa(zip_indice_local(locales[i]), paste0(archivos$entidad[i], "as"))$comprimido)
  }, numeric(1))
  expect_identical(archivos$bytes_capa, capas)
  # Solo solicitudes parciales
  expect_lt(despues$bytes - antes$bytes, sum(file.size(locales)) / 2)
  expect_silent(dcah_registro_archivos(dcah_productos[1, ], silencioso = TRUE))
  vacia <- dcah_registro_archivos(dcah_productos[0, ], silencioso = TRUE)
  expect_identical(vapply(vacia, typeof, character(1)), vapply(dcah_archivos, typeof, character(1)))
})

test_that("dcah_registro_archivos() da lo mismo si el servidor no atiende las solicitudes parciales", {
  producto <- registro_paquete()$dcah_productos[3, ]
  servidor <- registro_dcah_local()
  con_rango <- dcah_registro_archivos(producto, silencioso = TRUE)
  memoria_borrar()
  atender_rango(servidor, FALSE)
  antes <- length(list.files(tempdir(), pattern = "^importinegi_.*[.]zip"))
  sin_rango <- suppressMessages(dcah_registro_archivos(producto, silencioso = TRUE))
  expect_identical(sin_rango, con_rango)
  # Los archivos que llegaron completos no se conservan
  expect_identical(length(list.files(tempdir(), pattern = "^importinegi_.*[.]zip")), antes)
})

test_that("un zip que no trae la capa de su entidad detiene el script", {
  registro_dcah_local()
  archivos <- usyv_archivos_capa
  local_mocked_bindings(usyv_archivos_capa = function(indice, archivo) {
    if (archivo == "06as") NULL else archivos(indice, archivo)
  })
  expect_error(
    dcah_registro_archivos(registro_paquete()$dcah_productos[4, ], silencioso = TRUE),
    "/06_colima[.]zip no trae completa la capa \"06as\""
  )
})

test_that("los datos de la Delimitaci\u00f3n de Colonias que se distribuyen con el paquete son consistentes", {
  dcah_productos <- registro_paquete()$dcah_productos
  dcah_archivos <- registro_paquete()$dcah_archivos
  expect_named(dcah_productos, c("clave", "titulo", "year", "formato"))
  expect_false(anyNA(dcah_productos))
  expect_type(dcah_productos$year, "integer")
  expect_identical(anyDuplicated(dcah_productos$year), 0L)
  expect_identical(anyDuplicated(dcah_productos$clave), 0L)

  expect_named(dcah_archivos, c("year", "entidad", "ruta", "bytes", "bytes_capa"))
  expect_false(anyNA(dcah_archivos))
  expect_type(dcah_archivos$year, "integer")
  expect_type(dcah_archivos$bytes, "double")
  expect_type(dcah_archivos$bytes_capa, "double")
  expect_identical(dcah_archivos$year, rep(dcah_productos$year, each = 33))
  expect_identical(dcah_archivos$entidad, rep(sprintf("%02d", 0:32), nrow(dcah_productos)))
  expect_identical(anyDuplicated(dcah_archivos$ruta), 0L)
  base <- "^/contenidos/productos/prod_serv/contenidos/espanol/bvinegi/productos/geografia/delimitaciones/"
  expect_true(all(grepl(base, dcah_archivos$ruta)))
  # La clave de cada archivo es la que se deduce de su nombre
  for (i in seq_len(nrow(dcah_productos))) {
    propios <- dcah_archivos[dcah_archivos$year == dcah_productos$year[i], ]
    expect_identical(dcah_entidad_ruta(propios$ruta, dcah_productos$clave[i]), propios$entidad)
  }
})
