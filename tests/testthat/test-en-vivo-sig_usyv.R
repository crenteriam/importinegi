# Pruebas en vivo de sig_usyv(): descargan archivos reales del INEGI. Solo corren
# con IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# La forma de los productos se reviso el 20 de diciembre de 2026 en el indice de
# los zip del INEGI, en el encabezado y el texto de los DBF y en los archivos
# .prj y .cpg de las 62 capas, sin leer ninguna con sf. Estas pruebas leen capas
# completas y comprueban lo que quedo por confirmar:
#
#   - que el servidor del INEGI atiende la descarga por capa desde R;
#   - que cada llamada devuelve una sola capa, un objeto de clase sf, con las
#     filas que declara su DBF, los nombres de las columnas en mayusculas y el
#     texto en UTF-8;
#   - que no quedan "NULL" ni las marcas de usyv_marcas() como texto;
#   - que la proyeccion es la que describe la ayuda en cada serie, y que en las
#     series I y II se asigna la que declara el archivo;
#   - que las coordenadas caen en Mexico;
#   - que las capas y los tamaños del registro del paquete son los del indice de
#     cada producto.
#
# Ademas escriben en el registro de la ejecucion lo que encontraron: filas,
# columnas, geometrias no validas, marcas y, en las capas grandes, el tiempo y la
# memoria.
#
# En los pull requests corren las capas ligeras de las series II a VI (menos de
# 5 MB) y la proyeccion de las 62 capas, que se lee sin descargarlas. La opcion
# usyv_completo del flujo lee todas las capas de las series que se le indiquen,
# con una tarea por serie (las ocho descargan cerca de 5.4 GB); no corre en los pull
# requests.

# Años base de las series que se leen completas: los que da la variable
# IMPORTINEGI_USYV_COMPLETO, separados por comas, o las ocho con "todas".
usyv_completo <- function() {
  pedidas <- Sys.getenv("IMPORTINEGI_USYV_COMPLETO")
  skip_if(
    pedidas %in% c("", "false"),
    "Las capas completas de Uso del Suelo y Vegetacion solo se leen con IMPORTINEGI_USYV_COMPLETO"
  )
  if (pedidas == "todas") {
    return(usyv_productos$year)
  }
  series <- suppressWarnings(as.integer(strsplit(pedidas, ",", fixed = TRUE)[[1]]))
  stopifnot(length(series) > 0, series %in% usyv_productos$year)
  series
}

# Registros que declara el DBF de cada capa, leidos en los archivos del INEGI el
# 20 de diciembre de 2026.
filas_usyv <- function(year, capa) {
  temas <- c(
    "vegetacion", "agricultura", "aspecto_matorral", "nomadismo", "altura_vegetacion", "cobertura_arborea", "especies",
    "cultivos", "actividades_pecuarias", "actividades_forestales", "otras_actividades", "sitios_importancia_ecologica",
    "lineas_importancia_ecologica"
  )
  filas <- list(
    "1985" = c(vegetacion = 141289),
    "1993" = c(vegetacion = 139153, nomadismo = 2729, especies = 5630, cultivos = 6514, actividades = 6010),
    "2002" = c(stats::setNames(
      c(106057, 50855, 83959, 43286, 94800, 93766, 2939, 3695, 2617, 1280, 342, 2144, 2165), temas
    ), erosion = 22741),
    "2007" = stats::setNames(c(110682, 55064, 63737, 47285, 100191, 99143, 1555, 1975, 3196, 1047, 540, 2649, 3862), temas),
    "2011" = stats::setNames(c(111495, 56846, 65391, 49364, 100866, 99912, 2222, 1229, 3069, 1074, 761, 1732, 2949), temas),
    "2014" = c(stats::setNames(
      c(134027, 71967, 78378, 3841, 123597, 122956, 1744, 953, 3100, 1130, 765, 1712, 3218), temas
    ), union = 148294),
    "2018" = c(union = 179099),
    "2023" = c(union = 385376)
  )
  as.integer(filas[[as.character(year)]][[capa]])
}

test_that("las filas esperadas cubren las 62 capas del registro", {
  esperadas <- vapply(seq_len(nrow(usyv_capas)), function(i) {
    filas_usyv(usyv_capas$year[i], usyv_capas$capa[i])
  }, integer(1))
  expect_false(anyNA(esperadas))
  # Los 3,202,724 registros de los 63 DBF, sin la capa union de 2016 (142,760)
  expect_identical(sum(esperadas), 3202724L - 142760L)
})

# Registros que el INEGI publica sin coordenadas validas. En el archivo de las
# especies de 2002, dos puntos tienen -Inf; no hay otros en las capas de puntos
# (revisado en los .shp del INEGI el 25 de diciembre de 2026).
sin_coordenadas_usyv <- function(year, capa) {
  if (year == 2002 && capa == "especies") c(2920L, 2921L) else integer(0)
}

# Proyeccion que describe la ayuda.
aviso_usyv_en_vivo <- function(year) {
  lambert <- "C\u00f3nica Conforme de Lambert (en metros)"
  albers <- "C\u00f3nica Equivalente de Albers (en metros)"
  inicio <- "Proyecci\u00f3n cartogr\u00e1fica de la capa: "
  if (year <= 1993) {
    paste0(
      "El archivo declara su proyecci\u00f3n cartogr\u00e1fica en un formato que sf no reconoce. Se asign\u00f3 la que declara: ",
      lambert, ", sobre el elipsoide GRS80; el archivo no declara el datum."
    )
  } else if (year <= 2014) {
    paste0(inicio, lambert, ", con datum ITRF92. Equivale a EPSG:6362.")
  } else if (year == 2018) {
    paste0(inicio, albers, "; el archivo no declara el datum.")
  } else {
    paste0(inicio, albers, ", con datum ITRF92.")
  }
}

# Memoria maxima que ha usado el proceso de R, en MB (solo en Linux).
memoria_maxima_usyv <- function() {
  if (!file.exists("/proc/self/status")) {
    return(NA_real_)
  }
  maxima <- grep("^VmHWM", readLines("/proc/self/status"), value = TRUE)
  as.numeric(gsub("[^0-9]", "", maxima)) / 1024
}

# Llama a la funcion y guarda sus mensajes, el tiempo y la memoria del resultado.
# Las advertencias se cuentan y se guarda una de cada tipo: si un archivo da una
# por fila, testthat tarda media hora en anotarlas.
capa_usyv_en_vivo <- function(year, capa) {
  mensajes <- character()
  advertencias <- 0
  tipos <- character()
  inicio <- Sys.time()
  resultado <- withCallingHandlers(
    sig_usyv(year, capa),
    message = function(m) {
      mensajes <<- c(mensajes, sub("\n$", "", conditionMessage(m)))
      invokeRestart("muffleMessage")
    },
    warning = function(w) {
      advertencias <<- advertencias + 1
      tipo <- gsub("[0-9.]+", "#", conditionMessage(w))
      if (length(tipos) < 20 && !tipo %in% names(tipos)) {
        tipos[[tipo]] <<- conditionMessage(w)
      }
      invokeRestart("muffleWarning")
    }
  )
  list(
    capa = resultado, mensajes = mensajes, segundos = as.numeric(difftime(Sys.time(), inicio, units = "secs")),
    memoria = as.numeric(utils::object.size(resultado)), advertencias = advertencias, tipos = unname(tipos)
  )
}

# Comprueba una capa descargada y la describe en el registro de la ejecucion.
revisar_usyv <- function(year, capa, resultado) {
  etiqueta <- paste(year, capa)
  datos <- resultado$capa
  esperar_un_mapa(datos)
  expect_identical(nrow(datos), filas_usyv(year, capa), info = etiqueta)
  expect_identical(names(datos), toupper(names(datos)), info = etiqueta)
  expect_identical(attr(datos, "sf_column"), "GEOMETRY", info = etiqueta)
  expect_match(attr(datos, "fuente"), "^https://www[.]inegi[.]org[.]mx/.*/tematicas/uso_suelo/", info = etiqueta)
  expect_identical(resultado$mensajes[length(resultado$mensajes)], aviso_usyv_en_vivo(year), info = etiqueta)
  # Los puntos que el INEGI publica sin coordenadas validas quedan vacios, con un
  # aviso; ninguna otra geometria esta vacia
  vacios <- sin_coordenadas_usyv(year, capa)
  expect_identical(which(sf::st_is_empty(datos)), vacios, info = etiqueta)
  expect_identical(sum(grepl("no tienen? coordenadas v\u00e1lidas", resultado$mensajes)), min(length(vacios), 1L), info = etiqueta)
  # Dentro de Mexico, en longitud y latitud. Las capas de 1985 y 1993 incluyen mar
  # y paises vecinos: van de -122.8 a -82.7 y empiezan en 11.1
  caja <- sf::st_bbox(sf::st_transform(sf::st_as_sfc(sf::st_bbox(datos)), 4326))
  expect_true(
    caja[["xmin"]] > -124 && caja[["xmax"]] < -82 && caja[["ymin"]] > 10 && caja[["ymax"]] < 35,
    info = paste(etiqueta, paste(round(caja, 2), collapse = " "))
  )
  tabla <- sf::st_drop_geometry(datos)
  texto <- names(tabla)[vapply(tabla, is.character, logical(1))]
  # Los valores distintos: son pocos aunque la capa tenga cientos de miles de filas
  valores <- lapply(tabla[texto], function(x) unique(x[!is.na(x)]))
  validos <- vapply(valores, function(x) all(validUTF8(x)), logical(1))
  expect_true(all(validos), info = paste(etiqueta, "texto no valido en:", paste(texto[!validos], collapse = ", ")))
  revueltos <- vapply(valores, function(x) any(grepl("\u00c3[^ -~]", x[validUTF8(x)])), logical(1))
  expect_false(any(revueltos), info = paste(etiqueta, "acentos revueltos en:", paste(texto[revueltos], collapse = ", ")))
  quedan <- lapply(valores, function(x) x[toupper(trimws(x)) %in% c("NULL", usyv_marcas())])
  quedan <- vapply(quedan[lengths(quedan) > 0], function(x) paste(encodeString(x, quote = "\""), collapse = ", "), character(1))
  expect_identical(
    length(quedan), 0L, info = paste(etiqueta, "marcas en:", paste(names(quedan), quedan, sep = " = ", collapse = "; "))
  )
  conservadas <- vapply(tabla[texto], function(x) sum(toupper(trimws(x)) %in% c("NO DISPONIBLE", "NINGUNO", "NINGUNA")), numeric(1))
  con_acento <- unique(unlist(lapply(valores, function(x) utils::head(grep("[^ -~]", x, value = TRUE), 2))))
  # sf considera no validas algunas geometrias: se cuentan, sin exigir que no haya
  no_validas <- sum(!sf::st_is_valid(datos), na.rm = TRUE)
  cat(
    "[en vivo] usyv ", etiqueta, ": ", nrow(datos), " filas; ", paste(names(tabla), collapse = ","), "; ",
    paste(unique(as.character(sf::st_geometry_type(datos))), collapse = "/"), "; geometrias no validas: ", no_validas,
    "; vacias: ", sum(sf::st_is_empty(datos)), "; celdas NA: ", sum(is.na(tabla)),
    "; \"No disponible\" o \"Ninguno\" conservadas: ", sum(conservadas), "; acentos: ",
    if (length(con_acento) > 0) paste(utils::head(con_acento, 3), collapse = " | ") else "(ninguno)",
    "; ", round(resultado$segundos), " s; memoria: ", round(resultado$memoria / 1024^2), " MB\n", sep = ""
  )
  # La lectura no da advertencias
  if (resultado$advertencias > 0) {
    cat("[en vivo] usyv ", etiqueta, ", advertencias: ", resultado$advertencias, "; ",
        paste(resultado$tipos, collapse = " | "), "\n", sep = "")
  }
  expect_identical(resultado$advertencias, 0, info = etiqueta)
  # Si la descarga tuvo tropiezos, se anota
  tropiezos <- grep("^No se complet\u00f3|no permiti\u00f3", resultado$mensajes, value = TRUE)
  if (length(tropiezos) > 0) {
    cat(paste0("[en vivo] usyv ", etiqueta, ", aviso: ", tropiezos, "\n"), sep = "")
  }
  # Lo que dice la ayuda de las areas agricolas en la capa "vegetacion": en las
  # series I y II se distinguen; desde la III son la clase IAPF
  if (capa == "vegetacion" && year <= 1993) {
    expect_true("AREA AGRICOLA" %in% toupper(valores$ENTIDAD), info = etiqueta)
  }
  if (capa == "vegetacion" && year >= 2002) {
    clave <- intersect(c("CLAVE", "CVE_V"), texto)[1]
    agricolas <- grepl("^AGR", toupper(tabla$TIP_INFO))
    expect_identical(unique(tabla[[clave]][agricolas]), "IAPF", info = etiqueta)
    expect_gt(sum(agricolas), 17000)
  }
  # Clases generales de los poligonos
  for (columna in intersect(c("ENTIDAD", "TIP_INFO"), texto)) {
    cat("[en vivo] usyv ", etiqueta, ", ", columna, ": ", paste(utils::head(valores[[columna]], 25), collapse = " | "),
        "\n", sep = "")
  }
  invisible(datos)
}

test_that("en vivo: el registro de Uso del Suelo y Vegetaci\u00f3n coincide con el servicio y con el \u00edndice de cada producto", {
  en_vivo()
  memoria_borrar()
  productos <- suppressMessages(usyv_registro_productos())
  expect_identical(productos, usyv_productos, ignore_attr = TRUE)
  # No descarga ningun producto: de cada uno lee solo su indice
  capas <- suppressMessages(usyv_registro_capas(productos))
  expect_identical(capas[c("year", "capa", "archivo")], usyv_capas[c("year", "capa", "archivo")], ignore_attr = TRUE)
  expect_identical(capas, usyv_capas, ignore_attr = TRUE)
  cat("[en vivo] usyv registro: ", nrow(capas), " capas de ", nrow(productos), " series; ",
      paste0(capas$year, " ", capas$capa, "=", round(capas$bytes / 1024^2, 1), collapse = ", "), "\n", sep = "")
})

test_that("en vivo: todas las capas declaran la proyecci\u00f3n que describe la ayuda", {
  en_vivo()
  skip_if_not_installed("sf")
  textos <- character()
  for (i in seq_len(nrow(usyv_productos))) {
    serie <- usyv_productos[i, ]
    fuente <- zip_fuente_remota(serie$ruta, tempfile("importinegi_", fileext = ".zip"))
    for (capa in usyv_capas_edicion(serie$year)$capa) {
      partes <- usyv_ubicar(fuente, serie$year, capa)
      carpeta <- withr::local_tempdir()
      zip_fuente_empacar(fuente, partes[partes$extension == "prj", ], "capa.prj", file.path(carpeta, "prj.zip"))
      utils::unzip(file.path(carpeta, "prj.zip"), exdir = carpeta)
      prj <- file.path(carpeta, "capa.prj")
      texto <- paste(readLines(prj, warn = FALSE), collapse = " ")
      textos <- union(textos, texto)
      crs <- if (serie$year <= 1993) crs_texto_proj(prj) else sf::st_crs(texto)
      expect_s3_class(crs, "crs")
      punto <- sf::st_sf(a = 1L, geometry = sf::st_sfc(sf::st_point(c(2500000, 1000000)), crs = crs))
      expect_identical(usyv_mensaje(punto, serie$year <= 1993), aviso_usyv_en_vivo(serie$year), info = paste(serie$year, capa))
    }
  }
  cat(paste0("[en vivo] usyv .prj: ", textos, "\n"), sep = "")
})

test_that("en vivo: las capas ligeras de las series II a VI", {
  en_vivo()
  skip_if_not_installed("sf")
  ligeras <- c("cultivos", "especies", "actividades", "actividades_pecuarias", "lineas_importancia_ecologica")
  for (year in c(1993, 2002, 2007, 2011, 2014)) {
    for (capa in intersect(ligeras, usyv_capas_edicion(year)$capa)) {
      resultado <- capa_usyv_en_vivo(year, capa)
      revisar_usyv(year, capa, resultado)
      # La descarga fue por capa: el producto completo no esta en la copia local
      expect_false(file.exists(usyv_ruta_local(basename(usyv_edicion(year)$ruta))), info = paste(year, capa))
      expect_false(any(grepl("no permiti\u00f3 descargar solo la capa", resultado$mensajes)), info = paste(year, capa))
    }
  }
  # La serie II tiene texto en Latin-1
  cultivos <- suppressMessages(sig_usyv(1993, "cultivos"))
  texto <- sf::st_drop_geometry(cultivos)
  texto <- unlist(texto[vapply(texto, is.character, logical(1))])
  expect_true(any(grepl("[\u00c1\u00c9\u00cd\u00d3\u00da\u00d1\u00e1\u00e9\u00ed\u00f3\u00fa\u00f1]", texto)))
  # Rarezas de los archivos: LOGITUD en la serie IV
  expect_true("LOGITUD" %in% names(suppressMessages(sig_usyv(2007, "actividades_pecuarias"))))
})

test_that("en vivo: los ejemplos de la ayuda y de la vi\u00f1eta con las capas uni\u00f3n de 2014 y 2018", {
  en_vivo()
  skip_if_not_installed("sf")
  skip_if_not(2018 %in% usyv_completo(), "Los ejemplos se prueban con la serie de 2018")
  usos <- suppressMessages(sig_usyv(2018, "union"))
  colima <- suppressMessages(sig_mg(2020, "entidades", estado = "Colima"))
  colima <- sf::st_transform(colima, sf::st_crs(usos))
  usos_colima <- usos[colima, ]
  esperar_un_mapa(usos_colima)
  expect_gt(nrow(usos_colima), 50)
  expect_lt(nrow(usos_colima), nrow(usos) / 20)
  # Los poligonos que tocan Colima cubren el estado: las dos capas coinciden en
  # el terreno aunque el archivo de la carta no declare el datum
  caja <- function(x) as.numeric(sf::st_bbox(x))
  expect_true(all((caja(usos_colima) - caja(colima)) * c(1, 1, -1, -1) < 5000))
  # Tamaño del mapa que dibujan los ejemplos: un poligono de la carta puede ser
  # mucho mayor que el estado que toca
  medidas <- function(x) paste(round((caja(x)[3:4] - caja(x)[1:2]) / 1000), collapse = " x ")
  for (estado in c("Colima", "Aguascalientes")) {
    entidad <- sf::st_transform(suppressMessages(sig_mg(2020, "entidades", estado = estado)), sf::st_crs(usos))
    tocan <- usos[entidad, ]
    anchos <- vapply(sf::st_geometry(tocan), function(g) diff(as.numeric(sf::st_bbox(g))[c(1, 3)]), numeric(1)) / 1000
    mayores <- utils::head(order(-anchos), 4)
    inicio <- Sys.time()
    recorte <- tryCatch(
      sf::st_intersection(sf::st_geometry(tocan), sf::st_geometry(entidad)),
      error = function(e) conditionMessage(e)
    )
    cat(
      "[en vivo] usyv ejemplo ", estado, ": ", nrow(tocan), " poligonos de ", medidas(tocan), " km; el estado mide ",
      medidas(entidad), " km. Los mas anchos: ",
      paste0(tocan$CLAVE[mayores], " ", tocan$DESCRIPCIO[mayores], " (", round(anchos[mayores]), " km)", collapse = ", "),
      ". Recortados al estado: ",
      if (is.character(recorte)) recorte else paste0(length(recorte), " de ", medidas(recorte), " km"), ", en ",
      round(as.numeric(difftime(Sys.time(), inicio, units = "secs"))), " s\n", sep = ""
    )
  }
  rm(usos)
  usos14 <- sf::st_transform(suppressMessages(sig_usyv(2014, "union")), sf::st_crs(usos_colima))
  expect_identical(sf::st_crs(usos14), sf::st_crs(usos_colima))
  colima14 <- usos14[colima, ]
  # En su proyeccion comun, las dos capas ocupan la misma caja
  cat("[en vivo] usyv Colima: ", nrow(usos_colima), " poligonos en 2018 y ", nrow(colima14), " en 2014; cajas (m): ",
      paste(round(caja(usos_colima)), collapse = " "), " | ", paste(round(caja(colima14)), collapse = " "), "\n", sep = "")
  expect_gt(nrow(colima14), 50)
})

test_that("en vivo: las capas completas de las series", {
  en_vivo()
  skip_if_not_installed("sf")
  for (year in usyv_completo()) {
    for (capa in usyv_capas_edicion(year)$capa) {
      resultado <- capa_usyv_en_vivo(year, capa)
      datos <- revisar_usyv(year, capa, resultado)
      if (year == 2023) {
        expect_match(resultado$mensajes[1], "La capa \"union\" de 2023 pesa 583 MB y ocupa 2.8 GB en el disco mientras se lee")
        # Los 20 campos que se revisaron, mas la geometria
        expect_length(names(datos), 21)
        # Memoria que dan la ayuda y la viñeta. Salio de una capa sintetica con las
        # dimensiones de esta (24-dic-2026): 1,333 MB ya leida y 4 GB al leerla
        expect_true(resultado$memoria > 1.15 * 1024^3 && resultado$memoria < 1.45 * 1024^3)
        cat("[en vivo] usyv 2023 union, memoria: ", round(resultado$memoria / 1024^2), " MB; maxima del proceso: ",
            round(memoria_maxima_usyv()), " MB\n", sep = "")
      }
      if (year == 2002 && capa == "cobertura_arborea") {
        expect_true(all(c("US250S3D_O", "US250S3D_O.1") %in% names(datos)))
      }
      # Las capas suman mas de 5 GB: no se conservan
      rm(datos, resultado)
      unlink(usyv_ruta_local(paste0("usyv_", year, "_", capa, ".zip")))
      gc()
    }
  }
})
