# La muestra cem/api.json tiene la forma de las respuestas de los servicios de la
# aplicacion con que el INEGI entrega el Continuo de Elevaciones Mexicano, que se leyeron
# el 27 de diciembre de 2026; aqui solo listan los archivos que tienen muestra.

# Servidor local con las muestras, sin esperas y sin nada en la memoria.
registro_cem_local <- function(entorno = parent.frame()) {
  memoria_borrar()
  withr::defer(memoria_borrar(), envir = entorno)
  servidor <- servidor_prueba(entorno)
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")), importinegi.espera = 0, .local_envir = entorno
  )
  servidor
}

test_that("cem_registro_versiones() lista las versiones y las resoluciones del servicio", {
  productos <- cem_productos()
  registro_cem_local()
  versiones <- cem_registro_versiones()
  # Son las del registro del paquete, con el numero que tienen en el servicio
  expect_identical(versiones[c("version", "resolucion")], productos[c("version", "resolucion")])
  expect_identical(versiones$id, c(rep(1L, 5), 2L))
  expect_identical(cem_api_entidades(1), c("00", "01", "06", "09", "17"))
})

test_that("una respuesta que no es v\u00e1lida es un error", {
  registro_cem_local()
  # El servicio responde con nada si la version no es un numero
  expect_error(cem_api("resoluciones?version=4.0"), "no devolvi\u00f3 una respuesta v\u00e1lida: .*version=4.0[.]$")
  expect_error(cem_api("otro/servicio"), "El INEGI respondi\u00f3 con el c\u00f3digo 404 al consultar")
  # Y con una lista vacia si no tiene lo que se pide
  expect_identical(cem_api("resoluciones?version=9"), list())
  local_mocked_bindings(cem_api = function(consulta) list())
  expect_error(cem_registro_versiones(), "no lista ninguna versi\u00f3n")
})

test_that("cem_api_rutas() arma la direcci\u00f3n de cada archivo", {
  registro_cem_local()
  base <- "/app/geo2/elevacionesmex/DownloadFile.do?"
  expect_identical(cem_api_rutas(1, 120, "09"), paste0(base, "res=120&file=CEM_V3_20170619_R120_E09.zip"))
  # En partes, en su orden
  expect_identical(
    cem_api_rutas(1, 60, "00"), paste0(base, "res=60&file=CEM_V3_20170619_R60_Nacional.zip.00", 1:2)
  )
  # Completo y en partes: basta el completo
  expect_identical(cem_api_rutas(1, 15, "00"), paste0(base, "res=15&file=CEM_V3_20170619_R15_NACIONAL_TIF.zip"))
  expect_identical(cem_api_rutas(2, 15, "00"), paste0(base, "res=15&file=e00_cem_r15_v4_tif.zip"))
  # Uno que no se publica
  expect_identical(cem_api_rutas(1, 120, "14"), character())
})

test_that("un archivo publicado de otra forma detiene el script", {
  servicio <- function(..., base = "https://www.inegi.org.mx/app/geo2/elevacionesmex/DownloadFile.do?") {
    function(consulta) lapply(c(...), function(nombre) list(nom_archivo = nombre, url_archivo = base))
  }
  error <- "El INEGI cambi\u00f3 la forma de publicar el archivo de la entidad 09 a 15 metros: .*[.]$"
  casos <- list(
    # Falta una parte, dos completos, otra extension, otro sitio
    servicio("a.zip.001", "a.zip.003"), servicio("a.zip", "b.zip"), servicio("a.7z"), servicio(""),
    servicio("a.zip", base = "https://otro.sitio/")
  )
  for (caso in casos) {
    local({
      local_mocked_bindings(cem_api = caso)
      expect_error(cem_api_rutas(2, 15, "09"), error)
    })
  }
  local_mocked_bindings(cem_api = servicio("a.zip.002", "a.zip.001"))
  expect_match(cem_api_rutas(2, 15, "09"), "[.]zip[.]00[12]$")
})

test_that("cem_indice_partes() lee el \u00edndice de un zip cortado en partes", {
  partes <- muestra(paste0("cem/CEM_V3_20170619_R60_Nacional.zip.00", 1:2))
  completo <- withr::local_tempfile(fileext = ".zip")
  file.append(completo, partes)
  esperado <- zip_indice_local(completo)
  registro_cem_local()
  # El indice, entero en la ultima parte; repartido entre las dos, y en la primera
  for (cola in c(1000, 66000)) {
    memoria_borrar()
    local({
      local_mocked_bindings(zip_tamano_cola = function() cola)
      fuentes <- lapply(cem_api_rutas(1, 60, "00"), zip_fuente_remota, completo = withr::local_tempfile())
      expect_identical(cem_indice_partes(fuentes), esperado, info = cola)
    })
  }
  bytes <- readBin(completo, what = "raw", n = file.size(completo))
  tamano <- length(bytes)
  for (corte in c(tamano - 30, tamano - 5, tamano - 700)) {
    inicio <- withr::local_tempfile()
    final <- withr::local_tempfile()
    writeBin(bytes[seq_len(corte)], inicio)
    writeBin(bytes[-seq_len(corte)], final)
    fuentes <- lapply(c(inicio, final), function(ruta) list(tipo = "local", ruta = ruta, tamano = file.size(ruta)))
    expect_identical(cem_indice_partes(fuentes), esperado, info = corte)
  }
})

test_that("cem_registro_archivos() lee el tama\u00f1o de cada capa en el \u00edndice de su zip", {
  productos <- cem_productos()
  del_paquete <- registro_paquete()$cem_archivos
  servidor <- registro_cem_local()
  local_mocked_bindings(zip_tamano_cola = function() 1000)
  antes <- descargas_sig(servidor)
  mensajes <- testthat::capture_messages(archivos <- cem_registro_archivos(productos, cem_registro_versiones()))
  despues <- descargas_sig(servidor)
  expect_identical(
    sub("\n$", "", mensajes),
    c(
      "Leyendo el \u00edndice de los archivos de la versi\u00f3n 3.0 a 15 metros ...",
      paste(
        "  Sin el archivo de todo el pa\u00eds, que R no puede abrir: su capa pesa 1 KB y usa el m\u00e9todo de",
        "compresi\u00f3n LZMA."
      ),
      paste0("Leyendo el \u00edndice de los archivos de la versi\u00f3n 3.0 a ", c(30, 60, 90, 120), " metros ..."),
      "Leyendo el \u00edndice de los archivos de la versi\u00f3n 4.0 a 15 metros ...",
      paste(
        "  Sin el archivo de todo el pa\u00eds, que R no puede abrir: su capa pesa 1 KB y usa el m\u00e9todo de",
        "compresi\u00f3n Deflate64."
      )
    )
  )
  expect_named(archivos, names(del_paquete))
  expect_identical(vapply(archivos, typeof, character(1)), vapply(del_paquete, typeof, character(1)))
  llave <- function(tabla) paste(tabla$year, tabla$resolucion, tabla$entidad, tabla$parte, tabla$ruta)
  expect_identical(
    sub(" /.*$", "", llave(archivos)),
    c(
      "2013 15 09 1", "2013 15 17 1", "2013 60 00 1", "2013 60 00 2", "2013 120 00 1", "2013 120 06 1",
      "2013 120 09 1", "2013 120 17 1", "2025 15 01 1", "2025 15 09 1", "2025 15 17 1"
    )
  )
  # Las direcciones son las del registro del paquete
  expect_true(all(llave(archivos) %in% llave(del_paquete)))
  # El tamaño del zip y el de los archivos de la capa que se descargan
  locales <- muestra(file.path("cem", nombre_url(archivos$ruta)))
  expect_identical(archivos$bytes, as.numeric(file.size(locales)))
  en_partes <- archivos$resolucion == 60
  expect_true(all(is.na(archivos$bytes_capa[en_partes])))
  capas <- vapply(locales[!en_partes], function(zip) sum(cem_partes(zip_indice_local(zip))$comprimido), numeric(1))
  expect_identical(archivos$bytes_capa[!en_partes], unname(capas))
  # Solo solicitudes parciales
  expect_lt(despues$bytes - antes$bytes, sum(file.size(locales)) / 2)
  expect_silent(cem_registro_archivos(productos[6, ], cem_registro_versiones(), silencioso = TRUE))
})

test_that("cem_registro_archivos() da lo mismo si el servidor no atiende las solicitudes parciales", {
  producto <- cem_productos()[5, ]
  servidor <- registro_cem_local()
  versiones <- cem_registro_versiones()
  con_rango <- cem_registro_archivos(producto, versiones, silencioso = TRUE)
  memoria_borrar()
  atender_rango(servidor, FALSE)
  antes <- length(list.files(tempdir(), pattern = "^importinegi_.*[.]zip"))
  sin_rango <- suppressMessages(cem_registro_archivos(producto, versiones, silencioso = TRUE))
  expect_identical(sin_rango, con_rango)
  # Los archivos que llegaron completos no se conservan
  expect_identical(length(list.files(tempdir(), pattern = "^importinegi_.*[.]zip")), antes)
})

test_that("el archivo de todo el pa\u00eds queda fuera si su capa mide 4 GB o m\u00e1s", {
  registro_cem_local()
  producto <- cem_productos()[5, ]
  versiones <- cem_registro_versiones()
  partes <- cem_partes
  tamano <- 4294967294
  local_mocked_bindings(cem_partes = function(indice) {
    capa <- partes(indice)
    if (any(grepl("Republica", capa$nombre))) {
      capa$tamano[1] <- tamano
    }
    capa
  })
  expect_true("00" %in% cem_registro_archivos(producto, versiones, silencioso = TRUE)$entidad)
  tamano <- tamano + 1
  mensajes <- testthat::capture_messages(archivos <- cem_registro_archivos(producto, versiones))
  expect_match(mensajes[2], "su capa pesa 4.0 GB y usa el m\u00e9todo de compresi\u00f3n Deflate")
  expect_identical(archivos$entidad, c("06", "09", "17"))
})

test_that("un zip que no trae el r\u00e1ster de su versi\u00f3n detiene el script", {
  registro_cem_local()
  versiones <- cem_registro_versiones()
  producto <- cem_productos()[6, ]
  producto$formato <- "bil"
  expect_error(
    cem_registro_archivos(producto, versiones, silencioso = TRUE),
    "/DownloadFile.do.*tif[.]zip no trae un r\u00e1ster en formato bil[.]"
  )
  local_mocked_bindings(cem_partes = function(...) NULL)
  expect_error(
    cem_registro_archivos(cem_productos()[5, ], versiones, silencioso = TRUE), "no trae un r\u00e1ster en formato bil"
  )
})

test_that("los datos del Continuo de Elevaciones Mexicano que se distribuyen con el paquete son consistentes", {
  productos <- registro_paquete()$cem_productos
  archivos <- registro_paquete()$cem_archivos
  expect_named(
    productos, c("year", "version", "resolucion", "titulo", "formato", "franja", "sin_islas", "oeste", "norte")
  )
  expect_identical(anyDuplicated(productos[c("year", "resolucion")]), 0L)
  expect_identical(productos$titulo, paste("Continuo de Elevaciones Mexicano", productos$version))
  expect_true(all(productos$formato %in% c("tif", "bil")))
  # La version siguiente no tiene un año anterior
  expect_false(is.unsorted(productos$year[order(as.numeric(productos$version))]))
  # Solo la version 3.0 necesita una cuadricula de referencia
  expect_identical(is.na(productos$oeste), productos$version != "3.0")
  expect_identical(is.na(productos$norte), is.na(productos$oeste))

  expect_named(archivos, c("year", "resolucion", "entidad", "parte", "ruta", "bytes", "bytes_capa"))
  expect_false(anyNA(archivos[names(archivos) != "bytes_capa"]))
  expect_type(archivos$parte, "integer")
  expect_type(archivos$bytes, "double")
  expect_identical(anyDuplicated(archivos$ruta), 0L)
  expect_true(all(startsWith(archivos$ruta, "/app/geo2/elevacionesmex/DownloadFile.do?res=")))
  expect_setequal(paste(archivos$year, archivos$resolucion), paste(productos$year, productos$resolucion))
  # Solo no se sabe cuanto pesa la capa de un archivo que se publica en partes
  llave <- paste(archivos$year, archivos$resolucion, archivos$entidad)
  expect_identical(is.na(archivos$bytes_capa), llave %in% llave[archivos$parte > 1])
  expect_true(all(archivos$bytes_capa < archivos$bytes, na.rm = TRUE))
  # La clave de la entidad esta en el nombre del archivo
  nombres <- nombre_url(archivos$ruta)
  expect_identical(
    sub("^.*_E([0-9]{2})(_TIF)?[.]zip$|^e([0-9]{2})_.*$|^.*_Nacional[.]zip.*$", "\\1\\3", nombres),
    sub("^00$", "", archivos$entidad)
  )
})
