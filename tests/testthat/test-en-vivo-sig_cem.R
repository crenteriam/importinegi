# Pruebas en vivo de sig_cem(): descargan archivos reales del INEGI. Solo corren con
# IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# La forma y el contenido de las dos versiones se revisaron el 27 de diciembre de 2026 en
# los archivos del INEGI, sin leer ninguno con terra. Estas pruebas leen las capas con la
# funcion y comprueban:
#
#   - que el servidor del INEGI atiende la descarga de una parte de cada zip;
#   - que cada capa es un SpatRaster con el tamaño, las celdas con dato y las altitudes que
#     se contaron en su archivo, en los dos formatos (TIFF y BIL);
#   - que las coordenadas son las que dice la ayuda;
#   - que las entidades se unen sin cambiar ninguna altitud;
#   - que los ejemplos funcionan;
#   - que el registro del paquete coincide con los servicios del INEGI y con el indice de
#     cada zip.
#
# En los pull requests corren la Ciudad de Mexico y Morelos (54 MB). La opcion cem_completo
# del flujo lee las tres capas de todo el pais y las 32 entidades a 120 metros (1.3 GB), y
# compara la de todo el pais con las de las entidades.

cem_completo <- function() {
  skip_if_not(
    identical(Sys.getenv("IMPORTINEGI_CEM_COMPLETO"), "true"),
    "Las capas de todo el pais del Continuo de Elevaciones Mexicano solo se leen con IMPORTINEGI_CEM_COMPLETO=true"
  )
}

# Cifras de los archivos del INEGI: columnas, renglones, celdas con dato, altitud minima y
# maxima, y suma de las altitudes.
cifras_cem <- data.frame(
  year = c(2025, 2025, 2013, 2013, 2013, 2013, 2013),
  resolucion = c(15, 15, 15, 15, 120, 120, 60),
  entidad = c("09", "17", "09", "17", "09", "17", "09"),
  columnas = c(3744, 6887, 3057, 6203, 382, 775, 764),
  renglones = c(4572, 6407, 3921, 5755, 490, 719, 980),
  celdas = c(10952596, 29769283, 6658699, 21668209, 104046, 338546, 416160),
  minima = c(1961, 676, 2206, 559, 2207, 564, 2206),
  maxima = c(3930, 5405, 3932, 4930, 3920, 4807, 3931),
  suma = c(29033293615, 46611125272, 17624580328, 30503664326, 275397076, 476266844, 1101665717),
  stringsAsFactors = FALSE
)

# Llama a la funcion y guarda sus mensajes y el tiempo.
capa_cem_en_vivo <- function(...) {
  mensajes <- character()
  segundos <- system.time(
    capa <- withCallingHandlers(
      sig_cem(...),
      message = function(m) {
        mensajes <<- c(mensajes, sub("\n$", "", conditionMessage(m)))
        invokeRestart("muffleMessage")
      }
    )
  )[["elapsed"]]
  list(capa = capa, mensajes = mensajes, segundos = segundos)
}

# Celdas con dato, altitud minima y maxima, y suma de las altitudes de una capa.
medir_cem <- function(capa) {
  global <- function(...) terra::global(..., na.rm = TRUE)[1, 1]
  c(global(!is.na(capa), "sum"), global(capa, "min"), global(capa, "max"), global(capa, "sum"))
}

# Comprueba una capa descargada, la describe en el registro de la ejecucion y devuelve sus
# medidas. `datum` es el que debe decir el mensaje de las coordenadas.
revisar_cem <- function(etiqueta, resultado, datum) {
  capa <- resultado$capa
  mensajes <- resultado$mensajes
  expect_s4_class(capa, "SpatRaster")
  expect_identical(names(capa), "ALTITUD", info = etiqueta)
  expect_equal(terra::nlyr(capa), 1, info = etiqueta)
  expect_true(terra::is.lonlat(capa), info = etiqueta)
  expect_match(attr(capa, "fuente"), "^https://www[.]inegi[.]org[.]mx/app/geo2/elevacionesmex/", info = etiqueta)
  # Dentro de Mexico
  lugar <- as.vector(terra::ext(capa))
  expect_true(all(lugar[1:2] > -119 & lugar[1:2] < -86) && all(lugar[3:4] > 14 & lugar[3:4] < 33), info = etiqueta)
  epsg <- c(ITRF2008 = 6365, ITRF92 = 4483)[[datum]]
  expect_identical(
    mensajes[length(mensajes)],
    paste0(
      "La capa no tiene proyecci\u00f3n cartogr\u00e1fica: sus coordenadas son geogr\u00e1ficas (longitud y latitud, ",
      "en grados), con datum ", datum, ". Equivale a EPSG:", epsg, "."
    ),
    info = etiqueta
  )
  # La descarga fue solo de la capa
  expect_false(any(grepl("no acept\u00f3 la descarga parcial", mensajes)), info = etiqueta)
  medidas <- medir_cem(capa)
  expect_true(medidas[2] > -100 && medidas[3] < 5700, info = etiqueta)
  cat(
    "[en vivo] cem ", etiqueta, ": ", terra::ncol(capa), " x ", terra::nrow(capa), "; con dato: ",
    format(medidas[1], big.mark = ","), "; altitud de ", medidas[2], " a ", medidas[3], ", media ",
    round(medidas[4] / medidas[1], 1), "; ", terra::crs(capa, describe = TRUE)$name, "; ", round(resultado$segundos),
    " s\n", sep = ""
  )
  tropiezos <- grep("^No se complet\u00f3", mensajes, value = TRUE)
  if (length(tropiezos) > 0) {
    cat(paste0("[en vivo] cem ", etiqueta, ", aviso: ", tropiezos, "\n"), sep = "")
  }
  medidas
}

datum_cem <- function(year, resolucion) if (year == 2013 && resolucion > 15) "ITRF92" else "ITRF2008"

test_that("EN VIVO: el registro del Continuo de Elevaciones Mexicano coincide con el INEGI", {
  cem_productos <- registro_paquete()$cem_productos
  cem_archivos <- registro_paquete()$cem_archivos
  en_vivo()
  memoria_borrar()
  versiones <- cem_registro_versiones()
  expect_identical(versiones[c("version", "resolucion")], cem_productos[c("version", "resolucion")])
  # No descarga ningun raster: de cada archivo lee solo su indice
  archivos <- suppressMessages(cem_registro_archivos(cem_productos, versiones))
  direccion <- c("year", "resolucion", "entidad", "parte", "ruta")
  expect_identical(archivos[direccion], cem_archivos[direccion], ignore_attr = TRUE)
  expect_identical(archivos, cem_archivos, ignore_attr = TRUE)
  cat("[en vivo] cem registro: ", nrow(archivos), " archivos de ", nrow(cem_productos), " capas; ", sep = "")
  mb <- function(x) paste(round(range(x) / 1024^2, 1), collapse = " a ")
  for (i in seq_len(nrow(cem_productos))) {
    propios <- archivos[archivos$year == cem_productos$year[i] & archivos$resolucion == cem_productos$resolucion[i], ]
    propios <- propios[propios$entidad != "00", ]
    cat(cem_productos$version[i], " a ", cem_productos$resolucion[i], " m: ", mb(propios$bytes_capa), " MB. ", sep = "")
  }
  cat("\n")
})

test_that("EN VIVO: la Ciudad de M\u00e9xico y Morelos, en las dos versiones", {
  en_vivo()
  skip_if_not_installed("terra")
  for (i in seq_len(nrow(cifras_cem))) {
    caso <- cifras_cem[i, ]
    resultado <- capa_cem_en_vivo(caso$year, caso$entidad, caso$resolucion)
    etiqueta <- paste(caso$year, caso$entidad, "a", caso$resolucion)
    medidas <- revisar_cem(etiqueta, resultado, datum_cem(caso$year, caso$resolucion))
    expect_equal(dim(resultado$capa)[2:1], c(caso$columnas, caso$renglones), info = etiqueta)
    # Exactas: el INEGI publica metros enteros, y la suma cabe sin redondeo en un numero doble
    esperadas <- unname(unlist(caso[c("celdas", "minima", "maxima", "suma")]))
    expect_equal(medidas, esperadas, tolerance = 1e-14, info = etiqueta)
    # Solo la version 4.0 trae una franja
    expect_identical(any(grepl("incluye una franja", resultado$mensajes)), caso$year == 2025, info = etiqueta)
  }
})

test_that("EN VIVO: dos entidades se unen sin cambiar ninguna altitud", {
  en_vivo()
  skip_if_not_installed("terra")
  # Celdas que las dos tienen: en la version 4.0, las franjas; en la 3.0, unas cuantas del
  # limite
  casos <- data.frame(
    year = c(2025, 2013, 2013), resolucion = c(15, 15, 120), comunes = c(2018557, 404, 6), movida = c(FALSE, TRUE, TRUE)
  )
  for (i in seq_len(nrow(casos))) {
    caso <- casos[i, ]
    etiqueta <- paste(caso$year, "09 y 17 a", caso$resolucion)
    resultado <- capa_cem_en_vivo(caso$year, c("Ciudad de M\u00e9xico", "Morelos"), caso$resolucion)
    medidas <- revisar_cem(etiqueta, resultado, datum_cem(caso$year, caso$resolucion))
    propias <- cifras_cem[cifras_cem$year == caso$year & cifras_cem$resolucion == caso$resolucion, ]
    expect_equal(medidas[1], sum(propias$celdas) - caso$comunes, info = etiqueta)
    expect_identical(medidas[2:3], c(min(propias$minima), max(propias$maxima)), info = etiqueta)
    expect_identical(any(grepl("^Cada entidad tiene su propia cuadr\u00edcula", resultado$mensajes)), caso$movida)
    # Cada una de las celdas de Morelos, en su lugar
    morelos <- suppressMessages(sig_cem(caso$year, "Morelos", caso$resolucion))
    puntos <- terra::spatSample(morelos, 5000, method = "regular", na.rm = TRUE, xy = TRUE)
    # Las coordenadas de Morelos, llevadas a la cuadricula de la union
    celda <- terra::res(morelos)
    corre <- (as.vector(terra::ext(morelos))[c("xmin", "ymax")] -
      as.vector(terra::ext(resultado$capa))[c("xmin", "ymax")]) / celda
    corre <- (round(corre) - corre) * celda
    leidas <- terra::extract(resultado$capa, cbind(puntos$x + corre[1], puntos$y + corre[2]))
    expect_identical(leidas$ALTITUD, puntos$ALTITUD, info = etiqueta)
  }
})

test_that("EN VIVO: los ejemplos de la ayuda y de la vi\u00f1eta", {
  en_vivo()
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  completa <- suppressMessages(sig_cem(year = 2025, estado = "Morelos"))
  limite <- suppressMessages(sig_mg(2025, "entidades", estado = "Morelos"))
  limite <- terra::vect(sf::st_transform(limite, terra::crs(completa)))
  relieve <- terra::mask(terra::crop(completa, limite), limite)
  # La superficie de Morelos, sin la franja: 4,879 km2 segun el INEGI
  superficie <- terra::expanse(relieve, unit = "km")$area
  expect_true(superficie > 4800 && superficie < 4950, label = paste(round(superficie), "km2"))
  # Sin la franja quedan menos de tres cuartas partes de las celdas
  medidas <- medir_cem(relieve)
  expect_lt(medidas[1], medir_cem(completa)[1] * 0.75)
  expect_lte(medidas[3], medir_cem(completa)[3])
  # La altitud media de cada municipio
  municipios <- suppressMessages(sig_mg(2025, "municipios", estado = "Morelos"))
  zonas <- terra::vect(sf::st_transform(municipios, terra::crs(relieve)))
  municipios$ALTITUD <- terra::zonal(relieve, zonas, "mean", na.rm = TRUE)$ALTITUD
  esperar_un_mapa(municipios)
  expect_identical(nrow(municipios), 36L)
  expect_true(all(municipios$ALTITUD > 800 & municipios$ALTITUD < 3500))
  # La pendiente, en grados
  pendiente <- terra::terrain(relieve, "slope")
  expect_true(medir_cem(pendiente)[3] < 90)
  # Se puede guardar y leer en otra sesion
  archivo <- withr::local_tempfile(fileext = ".tif")
  terra::writeRaster(relieve, archivo)
  expect_identical(medir_cem(terra::rast(archivo)), medidas)
  altos <- utils::head(sf::st_drop_geometry(municipios)[order(-municipios$ALTITUD), c("NOMGEO", "ALTITUD")], 3)
  cat("[en vivo] cem ejemplos: ", round(superficie), " km2; altitud de ", medidas[2], " a ", medidas[3],
      " (con la franja, hasta ", medir_cem(completa)[3], "); municipios mas altos: ",
      paste0(altos$NOMGEO, " ", round(altos$ALTITUD), collapse = ", "), "; pendiente media: ",
      round(medir_cem(pendiente)[4] / medir_cem(pendiente)[1], 1), " grados\n", sep = "")
})

test_that("EN VIVO: las capas de todo el pa\u00eds, y la de 120 metros contra las 32 entidades", {
  en_vivo()
  cem_completo()
  skip_if_not_installed("terra")
  dimensiones <- list("120" = c(27345, 16368), "90" = c(36461, 21824), "60" = c(54691, 32736))
  maximas <- numeric()
  for (resolucion in c(120, 90, 60)) {
    resultado <- capa_cem_en_vivo(2013, "nacional", resolucion)
    etiqueta <- paste("2013 nacional a", resolucion)
    medidas <- revisar_cem(etiqueta, resultado, "ITRF92")
    expect_equal(dim(resultado$capa)[2:1], dimensiones[[as.character(resolucion)]], info = etiqueta)
    expect_true(any(grepl("no trae datos de las islas", resultado$mensajes)), info = etiqueta)
    # El Pico de Orizaba, de 5,636 metros
    expect_true(medidas[3] > 5400, info = etiqueta)
    if (resolucion == 120) {
      nacional <- resultado$capa
      con_dato <- medidas[1]
    } else {
      # Ocupa hasta 3.3 GB en el disco
      unlink(list.files(cem_carpeta(), pattern = paste0("^cem_2013_", resolucion, "_00[.]"), full.names = TRUE))
    }
  }
  # Las 32 entidades, unidas, estan en el lugar que tienen en la de todo el pais, con la
  # misma altitud. En los limites faltan algunas celdas, que el INEGI dejo fuera de todas
  resultado <- capa_cem_en_vivo(2013, 1:32, 120)
  medidas <- revisar_cem("2013, las 32 entidades a 120", resultado, "ITRF92")
  expect_match(resultado$mensajes, "En el l\u00edmite entre dos entidades pueden quedar celdas sin dato[.]", all = FALSE)
  unidas <- resultado$capa
  comun <- terra::intersect(terra::ext(nacional), terra::ext(unidas))
  una <- terra::crop(nacional, comun)
  otra <- terra::crop(unidas, comun)
  expect_equal(dim(una), dim(otra))
  expect_equal(as.vector(terra::ext(una)), as.vector(terra::ext(otra)), tolerance = 1e-9)
  terra::ext(otra) <- terra::ext(una)
  distintas <- terra::global(una != otra, "sum", na.rm = TRUE)[1, 1]
  expect_identical(distintas, 0)
  faltan <- con_dato - medidas[1]
  expect_true(faltan >= 0 && faltan < con_dato / 500, label = paste(faltan, "celdas de menos"))
  cat("[en vivo] cem: a las 32 entidades unidas les faltan ", format(faltan, big.mark = ","), " celdas de las ",
      format(con_dato, big.mark = ","), " de todo el pais; distintas: ", distintas, "\n", sep = "")
})
