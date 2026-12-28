# Las muestras de fixtures/cem las genera data-raw/muestras_cem.R: la Ciudad de Mexico y
# Morelos, que son vecinas, y Aguascalientes y Colima. La altitud de cada celda es una
# formula de su columna y su renglon en la zona de la muestra.

leer_cem <- function(...) suppressMessages(sig_cem(...))
# Mensajes de una llamada a sig_cem(), sin el salto de linea final.
mensajes_cem <- function(...) sub("\n$", "", testthat::capture_messages(sig_cem(...)))
matriz_cem <- function(capa) unname(terra::as.matrix(capa, wide = TRUE))
carpeta_cem <- function() file.path(tempdir(), "importinegi", "cem")

# Altitudes de una zona, con NA donde `dentro(columna, renglon)` es FALSE.
esperada_cem <- function(columnas, renglones, dentro = function(columna, renglon) columna > 0) {
  outer(renglones, columnas, function(renglon, columna) {
    ifelse(dentro(columna, renglon), 1500 + 13 * columna + 7 * renglon, NA)
  })
}

# Los archivos del registro, con el tamaño y las partes de las muestras.
registro_cem <- function(...) {
  archivos <- registro_paquete()$cem_archivos
  local_registro(cem_archivos = archivos[..., ], entorno = parent.frame())
}

vigencias_cem <- "La versi\u00f3n 3.0 se usa a partir de 2013 y la 4.0, a partir de 2025."
disponibles_cem <- paste("A\u00f1os disponibles en sig_cem(): 2013, 2025.", vigencias_cem)
islas_cem <- paste(
  "La versi\u00f3n 3.0 no trae datos de las islas, salvo algunas pegadas a la costa: faltan, por ejemplo, Cozumel,",
  "Cedros y Tibur\u00f3n."
)
franja_cem <- paste(
  "El archivo de cada entidad incluye una franja a su alrededor, de 5 kil\u00f3metros (10 en las entidades con costa).",
  "Antes de calcular estad\u00edsticas de la entidad, recorta la capa con su l\u00edmite: ver ?sig_cem."
)
movidas_cem <- function(metros) {
  paste0(
    "Cada entidad tiene su propia cuadr\u00edcula: para unirlas, cada una se movi\u00f3 menos de media celda (", metros,
    " metros). Ninguna altitud cambi\u00f3. En el l\u00edmite entre dos entidades pueden quedar celdas sin dato."
  )
}
coordenadas_cem <- function(datum, epsg) {
  paste0(
    "La capa no tiene proyecci\u00f3n cartogr\u00e1fica: sus coordenadas son geogr\u00e1ficas (longitud y latitud, ",
    "en grados), con datum ", datum, ". Equivale a EPSG:", epsg, "."
  )
}

# Versiones ----------------------------------------------------------------------------

test_that("el registro tiene las dos versiones, con un archivo por entidad en cada resoluci\u00f3n", {
  expect_identical(cem_ediciones()$year, c(2013L, 2025L))
  expect_identical(cem_ediciones()$version, c("3.0", "4.0"))
  expect_identical(cem_resoluciones(2013), c(15L, 30L, 60L, 90L, 120L))
  expect_identical(cem_resoluciones(2025), 15L)
  productos <- cem_productos()
  for (i in seq_len(nrow(productos))) {
    producto <- productos[i, ]
    archivos <- cem_archivos(producto)
    info <- paste(producto$version, producto$resolucion)
    expect_identical(unique(setdiff(archivos$entidad, "00")), sprintf("%02d", 1:32), info = info)
    # Del pais completo, solo los archivos que R puede abrir; el de 60 metros, en dos partes
    partes <- sum(archivos$entidad == "00")
    expect_identical(partes, if (producto$resolucion == 60) 2L else as.integer(producto$resolucion > 60), info = info)
    expect_true(all(grepl(paste0("[.]do[?]res=", producto$resolucion, "&file="), archivos$ruta)), info = info)
    # La capa es todo el zip en la version 4.0, y cerca de tres cuartas partes en la 3.0
    parte <- sum(cem_bytes(archivos)) / sum(archivos$bytes)
    expect_true(if (producto$version == "4.0") parte > 0.99 else parte > 0.65 && parte < 0.9, info = info)
  }
})

test_that("bases_importinegi() lista las versiones y sus resoluciones", {
  cem <- bases_importinegi("sig_cem")
  expect_identical(cem$year, c(rep(2013L, 5), 2025L))
  expect_identical(cem$base, c("15", "30", "60", "90", "120", "15"))
  expect_identical(cem$descripcion[c(1, 6)], c(
    "Continuo de Elevaciones Mexicano 3.0, a 15 metros", "Continuo de Elevaciones Mexicano 4.0, a 15 metros"
  ))
  expect_identical(cem$formato, c("tif", "bil", "bil", "bil", "bil", "tif"))
  expect_true(all(is.na(cem$modulo)))
  expect_true(all(is.na(cem$tablas)))
  expect_identical(cem$cobertura, c(rep("por entidad", 2), rep("nacional y por entidad", 3), "por entidad"))
  # Lo que se descarga de todo el pais: un archivo o, si no lo hay, los de las 32 entidades
  expect_equal(cem$tamano_mb, c(6137.7, 1771, 739.9, 269, 159.7, 7542.5))
  expect_identical(bases_importinegi("cem"), cem)
})

test_that("sig_cem() exige el a\u00f1o y dice desde cu\u00e1ndo se usa cada versi\u00f3n", {
  expect_error(sig_cem(), paste("Falta indicar el a\u00f1o en `year` (un solo valor).", disponibles_cem), fixed = TRUE)
  expect_error(sig_cem(estado = "Colima"), "Falta indicar el a\u00f1o en `year`")
  expect_error(sig_cem(c(2013, 2025)), "Falta indicar el a\u00f1o en `year` \\(un solo valor\\)")
  expect_error(sig_cem("Colima"), paste("`year = \"Colima\"` no es un a\u00f1o.", disponibles_cem), fixed = TRUE)
  expect_error(sig_cem(2013.5), "`year = 2013.5` no es un a\u00f1o.", fixed = TRUE)
  expect_error(sig_cem(TRUE), "`year = TRUE` no es un a\u00f1o.", fixed = TRUE)
})

test_that("un a\u00f1o sin versi\u00f3n es un error que dice cu\u00e1l estaba vigente y c\u00f3mo se pide", {
  # Decision del autor (27-dic-2026)
  error <- function(year, nota) {
    expect_error(
      sig_cem(year), paste0("`year = ", year, "` no est\u00e1 disponible. ", nota, " ", disponibles_cem), fixed = TRUE,
      info = year
    )
  }
  for (year in c(2014, 2020, 2024)) {
    error(year, paste0("En ", year, ", la versi\u00f3n vigente era la 3.0, que se pide con `year = 2013`."))
  }
  for (year in c(2026, 2030)) {
    error(year, "La versi\u00f3n m\u00e1s reciente es la 4.0, que se pide con `year = 2025`.")
  }
  for (year in c(2003, 2012)) {
    error(year, "El INEGI ya no publica las versiones anteriores a la 3.0.")
  }
  expect_error(sig_cem("2020"), "En 2020, la versi\u00f3n vigente era la 3.0", fixed = TRUE)
})

test_that("el n\u00famero de la versi\u00f3n en lugar del a\u00f1o es un error que dice c\u00f3mo se pide", {
  error <- function(escrito, texto, version, year) {
    expect_error(
      sig_cem(escrito),
      paste0(
        "`year = ", texto, "` no es un a\u00f1o. La versi\u00f3n ", version, " se pide con `year = ", year, "`. ",
        disponibles_cem
      ),
      fixed = TRUE, info = texto
    )
  }
  error(4, "4", "4.0", 2025)
  error("4.0", "\"4.0\"", "4.0", 2025)
  error("versi\u00f3n 3", "\"versi\u00f3n 3\"", "3.0", 2013)
  error("CEM 3.0", "\"CEM 3.0\"", "3.0", 2013)
  error("v4", "\"v4\"", "4.0", 2025)
  # Una version que no existe no es un año
  expect_error(sig_cem(5), paste("`year = 5` no es un a\u00f1o.", disponibles_cem), fixed = TRUE)
})

# Resolucion ----------------------------------------------------------------------------

test_that("`resolucion` acepta los metros de cada versi\u00f3n", {
  edicion <- cem_edicion(2013)
  expect_identical(cem_resolucion(120, edicion)$formato, "bil")
  for (valor in list("120", "120 m", "120m", "120 metros", 120L)) {
    expect_identical(cem_resolucion(valor, edicion), cem_resolucion(120, edicion), info = valor)
  }
  # Por omision, 15 metros
  pide <- function(...) sub("^.*/DownloadFile.do[?]", "", primera_descarga(sig_cem(...))$url)
  expect_identical(pide(2013, "Colima"), "res=15&file=CEM_V3_20170619_R15_E06_TIF.zip")
  expect_identical(pide(2013, "Colima", 90), "res=90&file=CEM_V3_20170619_R90_E06.zip")
  expect_identical(pide(2025, "Colima"), "res=15&file=e06_cem_r15_v4_tif.zip")
})

test_that("una resoluci\u00f3n que no existe es un error que dice d\u00f3nde est\u00e1", {
  expect_error(
    sig_cem(2025, "Colima", 120),
    paste(
      "`resolucion = 120` no est\u00e1 disponible en la versi\u00f3n 4.0, que el INEGI publica solo a 15 metros. A 120",
      "metros est\u00e1 la versi\u00f3n 3.0: usa `year = 2013`. Para reducir el detalle de una capa ya descargada, usa",
      "terra::aggregate()."
    ),
    fixed = TRUE
  )
  expect_error(
    sig_cem(2013, "Colima", 5),
    "`resolucion = 5` no es una opci\u00f3n v\u00e1lida. Resoluciones de la versi\u00f3n 3.0, en metros: 15, 30, 60, 90, 120.",
    fixed = TRUE
  )
  expect_error(
    sig_cem(2025, "Colima", "alta"), "`resolucion = \"alta\"` no es una opci\u00f3n v\u00e1lida.", fixed = TRUE
  )
  for (valor in list(NULL, NA, c(15, 30))) {
    expect_error(
      sig_cem(2013, "Colima", valor), "Falta indicar el argumento `resolucion` (un solo valor).", fixed = TRUE
    )
  }
})

test_that("la resoluci\u00f3n escrita en el lugar de la entidad es un error que lo dice", {
  expect_error(
    sig_cem(2013, 120),
    paste(
      "`estado = 120` no es una entidad. Si es la resoluci\u00f3n, va en `resolucion`:",
      "sig_cem(2013, resolucion = 120)."
    ),
    fixed = TRUE
  )
  expect_error(sig_cem(2013, "60"), "va en `resolucion`: sig_cem(2013, resolucion = 60).", fixed = TRUE)
  # 15 y 30 son la clave de una entidad
  expect_match(primera_descarga(sig_cem(2013, 15))$url, "_E15_TIF[.]zip$")
  expect_match(primera_descarga(sig_cem(2013, 30))$url, "_E30_TIF[.]zip$")
})

# Entidades -----------------------------------------------------------------------------

test_that("`estado` acepta el nombre, la abreviatura o la clave, y varias entidades", {
  producto <- cem_resolucion(120, cem_edicion(2013))
  # En el orden de las claves y sin repetir
  expect_identical(cem_claves(c("Morelos", "cdmx", 1, "AGS"), producto), c("01", "09", "17"))
  expect_identical(cem_claves("nacional", producto), "00")
  expect_error(sig_cem(2013, "Cuernavaca"), "No se reconoce la entidad `estado = \"Cuernavaca\"`", fixed = TRUE)
  expect_error(sig_cem(2013, 33), "33")
  expect_error(sig_cem(2013, NA), "`estado` debe ser una o varias entidades")
  expect_error(sig_cem(2013, c("nacional", "Colima")), "ya incluye a todas las entidades")
  # Un registro al que le falta una entidad
  archivos <- registro_paquete()$cem_archivos
  local_registro(cem_archivos = archivos[!(archivos$year == 2025 & archivos$entidad == "17"), ])
  expect_error(
    sig_cem(2025, c("Colima", "Morelos")),
    paste(
      "El registro de bases de datos no tiene el archivo de Morelos de la versi\u00f3n 4.0 del Continuo de Elevaciones",
      "Mexicano, a 15 metros."
    ),
    fixed = TRUE
  )
})

test_that("sin `estado` descarga Aguascalientes y dice cu\u00e1nto pesa todo el pa\u00eds", {
  ligera <- "La versi\u00f3n 3.0 a 120 metros pesa 160 MB: sig_cem(2013, estado = \"nacional\", resolucion = 120)."
  aviso <- function(peso) {
    paste0(
      "No indicaste `estado`: se descarga la capa de Aguascalientes. Para todo el pa\u00eds usa estado = \"nacional\" (",
      peso, ")."
    )
  }
  primero <- function(...) sub("\n$", "", primera_descarga(sig_cem(...))$mensajes[1])
  expect_identical(primero(2025), paste(aviso("7.4 GB"), ligera))
  expect_identical(primero(2013), paste(aviso("6.0 GB"), ligera))
  # Si hay un archivo de todo el pais, no hace falta sugerir otro
  expect_identical(primero(2013, resolucion = 90), aviso("269 MB"))
  expect_match(primera_descarga(sig_cem(2025))$url, "/DownloadFile[.]do[?]res=15&file=e01_cem_r15_v4_tif[.]zip$")
})

test_that("\"nacional\" es el archivo de todo el pa\u00eds o, si R no lo puede abrir, las 32 entidades", {
  expect_match(primera_descarga(sig_cem(2013, "nacional", 120))$url, "file=CEM_V3_20170619_R120_Nacional[.]zip$")
  expect_match(primera_descarga(sig_cem(2013, "nacional", 60))$url, "file=CEM_V3_20170619_R60_Nacional[.]zip[.]001$")
  pedida <- primera_descarga(sig_cem(2025, "nacional"))
  expect_match(pedida$url, "file=e01_cem_r15_v4_tif[.]zip$")
  expect_identical(
    sub("\n$", "", pedida$mensajes),
    c(
      paste(
        "La capa de todo el pa\u00eds a 15 metros se arma con las de las 32 entidades (7.4 GB). La versi\u00f3n 3.0 a 120",
        "metros pesa 160 MB: sig_cem(2013, estado = \"nacional\", resolucion = 120)."
      ),
      "Descargando el Continuo de Elevaciones Mexicano 4.0, a 15 metros: 32 entidades (7.4 GB) ..."
    )
  )
  expect_match(
    primera_descarga(sig_cem(2013, "nacional", 30))$mensajes[1],
    "a 30 metros se arma con las de las 32 entidades \\(1.7 GB\\)"
  )
})

test_that("sig_cem() pide el paquete terra despu\u00e9s de validar sus argumentos y antes de descargar", {
  local_mocked_bindings(requiere_paquete = function(paquete) stop("falta ", paquete))
  expect_error(sig_cem(2025, "Colima"), "falta terra")
  expect_error(sig_cem(2020), "no est\u00e1 disponible")
  expect_error(sig_cem(2025, "Cuernavaca"), "No se reconoce la entidad")
  expect_error(sig_cem(2025, "Colima", 30), "no est\u00e1 disponible en la versi\u00f3n 4.0")
})

# Contenido -------------------------------------------------------------------------------

test_that("devuelve la capa como la publica el INEGI, con la columna ALTITUD", {
  cem_local()
  capa <- leer_cem(2025, "Ciudad de M\u00e9xico")
  expect_s4_class(capa, "SpatRaster")
  expect_identical(names(capa), "ALTITUD")
  expect_equal(dim(capa), c(13, 18, 1))
  # Sin cambios, con NA en las celdas sin dato (-32768 en este archivo)
  expect_equal(matriz_cem(capa), esperada_cem(3:20, 1:13, function(columna, renglon) columna + renglon > 5))
  expect_equal(terra::res(capa), rep(0.00013888889, 2), tolerance = 1e-8)
  expect_equal(as.vector(terra::ext(capa))[["xmin"]], -99.41262769778132 + 2 * 0.00013888889, tolerance = 1e-12)
  expect_match(
    attr(capa, "fuente"), "/app/geo2/elevacionesmex/DownloadFile[.]do[?]res=15&file=e09_cem_r15_v4_tif[.]zip$"
  )
  # No la lee a la memoria: esta en la carpeta temporal
  expect_false(terra::inMemory(capa))
  # En Windows, dirname() escribe la ruta con "/" y normalizePath(), con "\\"
  expect_identical(dirname(normalizePath(terra::sources(capa))), normalizePath(carpeta_cem(), winslash = "/"))
})

test_that("lee los tres formatos: TIFF, BigTIFF y BIL, con sus dos valores para la celda sin dato", {
  cem_local()
  # BigTIFF, -32768
  morelos <- function(columna, renglon) columna + renglon < 45
  expect_equal(matriz_cem(leer_cem(2025, "Morelos")), esperada_cem(1:24, 8:22, morelos))
  # TIFF, 32767
  cdmx <- function(columna, renglon) renglon < 10 | columna > 12
  expect_equal(matriz_cem(leer_cem(2013, "cdmx")), esperada_cem(3:18, 1:10, cdmx))
  # BIL, -32768
  expect_equal(matriz_cem(leer_cem(2013, "cdmx", 120)), esperada_cem(3:18, 1:10, cdmx))
})

test_that("reconoce las coordenadas de cada versi\u00f3n, sin cambiarlas", {
  cem_local()
  ultimo <- function(...) utils::tail(mensajes_cem(...), 1)
  expect_identical(ultimo(2025, "Morelos"), coordenadas_cem("ITRF2008", 6365))
  # Este TIFF no declara un codigo EPSG
  expect_identical(ultimo(2013, "Morelos"), coordenadas_cem("ITRF2008", 6365))
  expect_identical(ultimo(2013, "Morelos", 120), coordenadas_cem("ITRF92", 4483))
  # De una entidad y de varias
  expect_identical(ultimo(2013, c("cdmx", "Morelos"), 120), coordenadas_cem("ITRF92", 4483))
  expect_identical(terra::crs(leer_cem(2013, c("cdmx", "Morelos"), 120)), terra::crs(leer_cem(2013, "cdmx", 120)))
  expect_true(terra::is.lonlat(leer_cem(2025, "Morelos")))
  # Una capa que no las declara
  sin_ellas <- leer_cem(2025, "Morelos")
  terra::crs(sin_ellas) <- ""
  expect_null(cem_mensaje_crs(sin_ellas))
})

test_that("no necesita sf", {
  cem_local()
  pedidos <- character()
  local_mocked_bindings(
    requiere_paquete = function(paquete) pedidos <<- c(pedidos, paquete), crs_mensaje = function(...) stop("usa sf")
  )
  leer_cem(2013, c("cdmx", "Morelos"), 120)
  expect_identical(pedidos, "terra")
})

# Varias entidades ---------------------------------------------------------------------------

test_that("las entidades de la versi\u00f3n 3.0 se unen sin cambiar ninguna altitud", {
  cem_local()
  # En la mitad oeste del limite (renglon 10) falta una celda, como en los archivos del INEGI
  unida <- function(columna, renglon) {
    renglon > 10 | (renglon == 10 & columna > 12) | (renglon < 10 & columna > 2 & columna < 19)
  }
  for (resolucion in c(15, 120)) {
    capa <- leer_cem(2013, c("Morelos", "cdmx"), resolucion)
    expect_s4_class(capa, "SpatRaster")
    expect_identical(names(capa), "ALTITUD")
    expect_equal(matriz_cem(capa), esperada_cem(1:24, 1:20, unida), info = resolucion)
    expect_match(attr(capa, "fuente"), "_E(09|17)(_TIF)?[.]zip$")
    expect_length(attr(capa, "fuente"), 2)
    expect_null(attr(capa, "movida"))
  }
  # Cada celda queda en el lugar que tiene en el archivo de todo el pais
  nacional <- leer_cem(2013, "nacional", 120)
  expect_equal(as.vector(terra::ext(capa)), as.vector(terra::ext(nacional)), tolerance = 1e-10)
  juntas <- c(capa, nacional)
  valores <- terra::values(juntas)
  ambas <- stats::complete.cases(valores)
  expect_identical(sum(ambas), 24L * 10L + 12L + 16L * 9L)
  expect_identical(valores[ambas, 1], valores[ambas, 2])
})

test_that("las de la versi\u00f3n 4.0 comparten la cuadr\u00edcula y sus franjas coinciden", {
  cem_local()
  capa <- leer_cem(2025, c("cdmx", "Morelos"))
  unida <- function(columna, renglon) {
    (columna > 2 & columna < 21 & renglon < 14 & columna + renglon > 5) | (renglon > 7 & columna + renglon < 45)
  }
  expect_equal(matriz_cem(capa), esperada_cem(1:24, 1:22, unida))
  # Es lo mismo que terra::merge(), que las copia
  propia <- terra::merge(leer_cem(2025, "cdmx"), leer_cem(2025, "Morelos"))
  expect_equal(matriz_cem(propia), matriz_cem(capa))
})

test_that("si las cuadr\u00edculas no coinciden y el registro no tiene la referencia, no las une", {
  cem_local()
  productos <- registro_paquete()$cem_productos
  productos$oeste <- NA_real_
  local_registro(cem_productos = productos)
  expect_error(
    leer_cem(2013, c("cdmx", "Morelos"), 120),
    paste(
      "Las capas de estas entidades no comparten la misma cuadr\u00edcula y no se pueden unir sin cambiar las altitudes.",
      "Desc\u00e1rgalas por separado, una en cada llamada."
    ),
    fixed = TRUE
  )
  # Cada una se puede leer
  expect_equal(dim(leer_cem(2013, "cdmx", 120)), c(10, 16, 1))
  # Las que si coinciden no necesitan la referencia
  expect_equal(dim(leer_cem(2025, c("cdmx", "Morelos"))), c(22, 24, 1))
})

test_that("conserva el tipo de los valores al unir, y no une dos tipos distintos", {
  cem_local()
  producto <- cem_resolucion(15, cem_edicion(2025))
  leer_cem(2025, c("cdmx", "Morelos"))
  # Una version con decimales, que todavia no existe
  decimales <- function(entidad) {
    capa <- terra::rast(cem_extraida(cem_archivos(producto, entidad))) / 8
    ruta <- file.path(carpeta_cem(), paste0("decimales_", entidad, ".tif"))
    terra::writeRaster(capa, ruta, datatype = "FLT4S")
    ruta
  }
  rutas <- c(decimales("09"), decimales("17"))
  expect_identical(cem_banda(rutas[1])$tipo, "Float32")
  unida <- cem_unir(rutas, producto)
  expect_equal(matriz_cem(unida), matriz_cem(leer_cem(2025, c("cdmx", "Morelos"))) / 8, tolerance = 1e-6)
  enteros <- cem_extraida(cem_archivos(producto, "17"))
  expect_identical(cem_banda(enteros), list(tipo = "Int16", sin_dato = -32768))
  expect_error(cem_unir(c(rutas[1], enteros), producto), "no se pueden unir sin cambiar las altitudes")
})

test_that("\"nacional\" a 15 metros une las entidades del registro", {
  cem_local()
  registro_cem(registro_paquete()$cem_archivos$entidad %in% c("00", "09", "17"))
  expect_equal(matriz_cem(leer_cem(2025, "nacional")), matriz_cem(leer_cem(2025, c("cdmx", "Morelos"))))
  capa <- leer_cem(2013, "nacional")
  expect_equal(matriz_cem(capa), matriz_cem(leer_cem(2013, c("cdmx", "Morelos"))))
})

# Mensajes ----------------------------------------------------------------------------------

test_that("dice qu\u00e9 descarga, cu\u00e1nto pesa y lo que hay que saber de la capa", {
  cem_local()
  proyecto <- function(version, metros) {
    paste0("el Continuo de Elevaciones Mexicano ", version, ", a ", metros, " metros: ")
  }
  expect_identical(
    mensajes_cem(2025, "Morelos"),
    c(
      paste0("Descargando ", proyecto("4.0", 15), "Morelos (26 MB) ..."), franja_cem, coordenadas_cem("ITRF2008", 6365)
    )
  )
  # Lo que ya se tiene y lo que falta
  expect_identical(
    mensajes_cem(2025, c("cdmx", "Morelos"))[1:2],
    c(
      "Usando la copia local del Continuo de Elevaciones Mexicano 4.0, a 15 metros: Morelos.",
      paste0("Descargando ", proyecto("4.0", 15), "Ciudad de M\u00e9xico (8.3 MB) ...")
    )
  )
  # La version 3.0 no trae franja
  expect_identical(
    mensajes_cem(2013, "cdmx", 120),
    c(paste0("Descargando ", proyecto("3.0", 120), "Ciudad de M\u00e9xico (105 KB) ..."), coordenadas_cem("ITRF92", 4483))
  )
  # Varias entidades: la suma de sus capas y el corrimiento
  expect_identical(
    mensajes_cem(2013, c("cdmx", "Morelos")),
    c(
      paste0("Descargando ", proyecto("3.0", 15), "Ciudad de M\u00e9xico, Morelos (21 MB) ..."), movidas_cem("7.5"),
      coordenadas_cem("ITRF2008", 6365)
    )
  )
  expect_identical(mensajes_cem(2013, c("cdmx", "Morelos"), 120)[3], movidas_cem("60"))
  # Los mensajes se pueden omitir
  expect_silent(leer_cem(2025, "Morelos"))
})

test_that("avisa de las islas que faltan en la versi\u00f3n 3.0, solo donde las hay", {
  cem_local()
  expect_identical(mensajes_cem(2013, "Colima", 120)[2], islas_cem)
  expect_identical(mensajes_cem(2013, "nacional", 120)[2], islas_cem)
  expect_false(islas_cem %in% mensajes_cem(2013, "Morelos", 120))
  # Las entidades con islas alejadas de la costa
  productos <- cem_productos()
  expect_identical(unique(productos$sin_islas), c("00 02 03 06 18 23 26", ""))
  expect_identical(productos$version[!nzchar(productos$sin_islas)], "4.0")
})

# Descarga -------------------------------------------------------------------------------------

test_that("descarga solo los archivos de la capa", {
  servidor <- cem_local()
  antes <- descargas_sig(servidor)
  leer_cem(2013, "Morelos", 120)
  despues <- descargas_sig(servidor)
  # El indice, el raster y, aparte, su encabezado y su .prj, sin la vista reducida, que es
  # casi todo el peso del zip
  expect_lte(despues$solicitudes - antes$solicitudes, 3)
  expect_lt(despues$bytes - antes$bytes, file.size(muestra("cem/CEM_V3_20170619_R120_E17.zip")) / 2)
  expect_setequal(list.files(carpeta_cem()), paste0("cem_2013_120_17.", c("bil", "hdr", "prj")))
  leer_cem(2013, "Morelos")
  expect_true("cem_2013_15_17.tif" %in% list.files(carpeta_cem()))
  expect_length(list.files(tempdir(), pattern = "[.]tramo$"), 0)
})

test_that("lo descargado se conserva durante la sesi\u00f3n, sin confundir una versi\u00f3n con otra", {
  servidor <- cem_local()
  primera <- leer_cem(2013, "Morelos")
  antes <- descargas_sig(servidor)$solicitudes
  expect_match(mensajes_cem(2013, "Morelos")[1], "^Usando la copia local del Continuo de Elevaciones Mexicano 3.0, a 15")
  expect_equal(matriz_cem(leer_cem(2013, "Morelos")), matriz_cem(primera))
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
  expect_equal(dim(leer_cem(2025, "Morelos")), c(15, 24, 1))
  expect_equal(dim(leer_cem(2013, "Morelos", 120)), c(11, 24, 1))
  expect_setequal(
    sub("[.].*$", "", list.files(carpeta_cem())), c("cem_2013_15_17", "cem_2025_15_17", "cem_2013_120_17")
  )
})

test_that("con importinegi.cache = TRUE, lo descargado se conserva entre sesiones", {
  servidor <- cem_local()
  carpeta <- withr::local_tempdir()
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = carpeta)
  capa <- matriz_cem(leer_cem(2025, "Morelos"))
  # Guarda la capa comprimida, no el raster
  expect_identical(list.files(file.path(carpeta, "cem")), "cem_2025_15_17.zip")
  expect_true(zip_completo(file.path(carpeta, "cem", "cem_2025_15_17.zip")))
  # En otra sesion no hay nada en la carpeta temporal ni en la memoria
  unlink(carpeta_cem(), recursive = TRUE)
  memoria_borrar()
  antes <- descargas_sig(servidor)$solicitudes
  expect_match(mensajes_cem(2025, "Morelos")[1], "^Usando la copia local")
  expect_equal(matriz_cem(leer_cem(2025, "Morelos")), capa)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
})

test_that("si no puede crear la carpeta de la copia local, lo dice antes de descargar", {
  servidor <- cem_local()
  ocupada <- withr::local_tempfile()
  writeLines("a", ocupada)
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = file.path(ocupada, "copia"))
  # La carpeta, escrita como en el mensaje: en Windows, con "/"
  carpeta <- dirname(file.path(ocupada, "copia", "cem", "a.zip"))
  expect_error(
    leer_cem(2025, "Morelos"),
    paste0(
      "No se pudo crear la carpeta ", carpeta, ", donde se guardar\u00eda la descarga. ",
      "Revisa la opci\u00f3n `importinegi.cache_dir`."
    ),
    fixed = TRUE
  )
  expect_identical(descargas_sig(servidor)$solicitudes, 0)
})

test_that("en una llamada de varias entidades, las ya descargadas se conservan si falla otra", {
  cem_local()
  # El servidor de las pruebas no tiene el archivo de Puebla
  expect_error(
    leer_cem(2025, c("Morelos", "Puebla")), "El INEGI no tiene publicado el archivo .*e21_cem_r15_v4_tif[.]zip"
  )
  expect_identical(list.files(carpeta_cem()), "cem_2025_15_17.tif")
  expect_match(mensajes_cem(2025, "Morelos")[1], "^Usando la copia local")
})

test_that("el archivo de todo el pa\u00eds a 60 metros, que viene en dos partes, se une", {
  servidor <- cem_local()
  mensajes <- testthat::capture_messages(capa <- sig_cem(2013, "nacional", 60))
  expect_identical(
    sub("\n$", "", mensajes[1:3]),
    c(
      "Descargando el Continuo de Elevaciones Mexicano 3.0, a 60 metros: todo el pa\u00eds (740 MB) ...",
      "Descargando CEM_V3_20170619_R60_Nacional.zip.001 (512 MB) ...",
      "Descargando CEM_V3_20170619_R60_Nacional.zip.002 (228 MB) ..."
    )
  )
  expect_equal(matriz_cem(capa), esperada_cem(1:30, 1:24, function(columna, renglon) !(columna < 3 & renglon < 10)))
  expect_match(attr(capa, "fuente"), "R60_Nacional[.]zip[.]00[12]$")
  # No conserva las partes ni el zip completo
  expect_setequal(list.files(carpeta_cem()), paste0("cem_2013_60_00.", c("bil", "hdr", "prj")))
  antes <- descargas_sig(servidor)$solicitudes
  expect_match(mensajes_cem(2013, "nacional", 60)[1], "^Usando la copia local")
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
})

test_that("si una de las partes llega cortada, lo dice y no conserva nada", {
  cem_local()
  descargar <- inegi_descargar
  cortar <- function(cual) function(url, destino, ...) {
    descargar(url, destino = destino, ...)
    if (endsWith(url, cual)) {
      bytes <- readBin(destino, what = "raw", n = file.size(destino))
      writeBin(utils::head(bytes, -200), destino)
    }
    invisible(destino)
  }
  for (cual in c(".001", ".002")) {
    local_mocked_bindings(inegi_descargar = cortar(cual))
    expect_error(
      leer_cem(2013, "nacional", 60),
      "La descarga de CEM_V3_20170619_R60_Nacional.zip qued\u00f3 incompleta. Intenta de nuevo.", fixed = TRUE, info = cual
    )
    expect_length(list.files(carpeta_cem()), 0)
  }
})

test_that("si el servidor no acepta la descarga parcial, avisa y descarga el archivo completo", {
  servidor <- cem_local()
  por_partes <- matriz_cem(leer_cem(2013, "Morelos", 120))
  unlink(carpeta_cem(), recursive = TRUE)
  memoria_borrar()
  atender_rango(servidor, FALSE)
  mensajes <- testthat::capture_messages(completa <- sig_cem(2013, "Morelos", 120))
  expect_match(
    mensajes[2],
    paste0(
      "El servidor del INEGI no acept\u00f3 la descarga parcial de CEM_V3_20170619_R120_E17.zip: se descarga el archivo ",
      "completo (", tamano_texto(cem_archivos(cem_resolucion(120, cem_edicion(2013)), "17")$bytes), ")"
    ),
    fixed = TRUE
  )
  expect_equal(matriz_cem(completa), por_partes)
  # El archivo completo sirve si hay que extraer otra vez la capa
  expect_true("CEM_V3_20170619_R120_E17.zip" %in% list.files(carpeta_cem()))
  unlink(file.path(carpeta_cem(), paste0("cem_2013_120_17.", c("bil", "hdr", "prj"))))
  memoria_borrar()
  antes <- descargas_sig(servidor)$solicitudes
  expect_equal(matriz_cem(leer_cem(2013, "Morelos", 120)), por_partes)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
})

test_that("un archivo sin el r\u00e1ster, o con m\u00e1s de uno, se reporta", {
  cem_local()
  local_mocked_bindings(cem_partes = function(...) NULL)
  expect_error(
    leer_cem(2013, "Morelos", 120),
    paste(
      "El archivo CEM_V3_20170619_R120_E17.zip no tiene la estructura esperada: no contiene un r\u00e1ster en TIFF o en",
      "BIL. Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
    ),
    fixed = TRUE
  )
})

test_that("cem_partes() encuentra el r\u00e1ster por su extensi\u00f3n", {
  indice <- function(...) data.frame(nombre = c(...), metodo = 8, stringsAsFactors = FALSE)
  tif <- cem_partes(indice("a/X_r15m.tif.tif", "a/X.tif.ovr", "a/X.tfw", "a/X.tif.aux.xml"))
  expect_identical(tif$nombre, "a/X_r15m.tif.tif")
  expect_identical(cem_partes(indice("X.TIF"))$extension, "tif")
  bil <- cem_partes(indice("X.bil.ovr", "X.prj", "X.bil", "X.bil.xml", "X.hdr"))
  expect_identical(bil$nombre, c("X.bil", "X.hdr", "X.prj"))
  expect_identical(bil$extension, c("bil", "hdr", "prj"))
  expect_null(cem_partes(indice("X.bil", "X.prj")))
  expect_null(cem_partes(indice("X.tif", "Y.tif")))
  expect_null(cem_partes(indice("X.bil", "Y.bil", "X.hdr", "X.prj")))
  expect_null(cem_partes(indice("X.pdf")))
})

test_that("una copia da\u00f1ada no se conserva", {
  cem_local()
  carpeta <- withr::local_tempdir()
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = carpeta)
  leer_cem(2025, "Morelos")
  unlink(carpeta_cem(), recursive = TRUE)
  # Se trunca el raster dentro de la copia: el zip sigue siendo valido, pero su contenido no
  # se puede extraer completo
  copia <- file.path(carpeta, "cem", "cem_2025_15_17.zip")
  fuente <- zip_fuente_local(muestra("cem/e17_cem_r15_v4_tif.zip"))
  partes <- cem_partes(zip_fuente_indice(fuente))
  partes$comprimido <- partes$comprimido - 40
  zip_fuente_empacar(fuente, partes, "cem.tif", copia)
  expect_error(
    leer_cem(2025, "Morelos"), "La capa de Morelos lleg\u00f3 incompleta o da\u00f1ada \\(.*\\)[.] Intenta de nuevo[.]"
  )
  expect_false(file.exists(copia))
  expect_length(list.files(carpeta_cem()), 0)
  # La siguiente llamada la descarga otra vez
  expect_match(mensajes_cem(2025, "Morelos")[1], "^Descargando el Continuo")
})

# Version siguiente ------------------------------------------------------------------------------

test_that("una resoluci\u00f3n que pide una versi\u00f3n posterior del paquete lo dice", {
  productos <- registro_paquete()$cem_productos
  archivos <- registro_paquete()$cem_archivos
  local_registro(
    cem_productos = agregar_filas(productos, productos$year == 2025, resolucion = 5L, formato = "otro"),
    cem_archivos = agregar_filas(archivos, archivos$year == 2025, resolucion = 5L),
    versiones = data.frame(funcion = "sig_cem", year = 2025L, detalle = "5", version = "99.1.0")
  )
  expect_error(
    sig_cem(2025, "Colima", 5), "La edici\u00f3n 2025 (5) de sig_cem() necesita la versi\u00f3n 99.1.0 de importinegi",
    fixed = TRUE
  )
  # Las demas no cambian
  expect_match(primera_descarga(sig_cem(2025, "Colima"))$url, "e06_cem_r15_v4_tif[.]zip$")
  expect_identical(cem_resoluciones(2025), 15L)
  expect_error(sig_cem(2025, "Colima", 30), "publica solo a 15 metros")
  expect_message(bases <- bases_importinegi("sig_cem"), "sig_cem() 2025 5 (desde la versi\u00f3n 99.1.0)", fixed = TRUE)
  expect_identical(nrow(bases), 6L)
})

test_that("una versi\u00f3n nueva se ofrece con solo agregarla al registro", {
  cem_local()
  # Con otra franja, con islas y sin una cuadricula de referencia
  productos <- registro_paquete()$cem_productos
  archivos <- registro_paquete()$cem_archivos
  productos <- agregar_filas(
    productos, productos$year == 2025, year = 2031L, version = "5.0", titulo = "Continuo de Elevaciones Mexicano 5.0",
    franja = "2 kil\u00f3metros"
  )
  archivos <- agregar_filas(archivos, archivos$year == 2025, year = 2031L)
  local_registro(cem_productos = productos, cem_archivos = archivos)
  mensajes <- mensajes_cem(2031, "Morelos")
  expect_match(mensajes[1], "^Descargando el Continuo de Elevaciones Mexicano 5.0, a 15 metros: Morelos")
  expect_match(mensajes[2], "^El archivo de cada entidad incluye una franja a su alrededor, de 2 kil\u00f3metros[.]")
  expect_equal(dim(leer_cem(2031, c("cdmx", "Morelos"))), c(22, 24, 1))
  # Los errores del año
  vigencias <- "La versi\u00f3n 3.0 se usa a partir de 2013; la 4.0, a partir de 2025, y la 5.0, a partir de 2031."
  expect_error(sig_cem(), paste("A\u00f1os disponibles en sig_cem(): 2013, 2025, 2031.", vigencias), fixed = TRUE)
  expect_error(sig_cem(2028), "En 2028, la versi\u00f3n vigente era la 4.0, que se pide con `year = 2025`.", fixed = TRUE)
  expect_error(sig_cem(2040), "La versi\u00f3n m\u00e1s reciente es la 5.0, que se pide con `year = 2031`.", fixed = TRUE)
  expect_error(sig_cem("5.0"), "La versi\u00f3n 5.0 se pide con `year = 2031`.", fixed = TRUE)
})
