# Pruebas en vivo de sig_geol(): descargan archivos reales del INEGI. Solo corren con
# IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# Las cifras que se esperan salieron de los archivos del INEGI el 28 de diciembre de 2026: las
# tablas, leidas con otro programa, y las geometrias, con esta funcion en R dentro de un navegador.
# Estas pruebas comprueban lo que falta:
#
#   - que el servidor del INEGI atiende la descarga por capa desde R, tambien de los archivos que
#     estan en un zip guardado dentro de otro;
#   - que cada llamada devuelve una sola capa, un objeto de clase sf, con las filas y las columnas de
#     su archivo y el texto en UTF-8;
#   - que los avisos dan las cifras de la ayuda, y los ejemplos eligen lo que dicen;
#   - que cada carta queda en su lugar, y que las vecinas casan;
#   - que las capas, las cartas y los tamaños del registro del paquete son los del servicio y los del
#     indice de cada zip.
#
# En los pull requests corren las 23 capas de todo el pais y siete cartas (cerca de 115 MB). La opcion
# geol_completo del flujo lee tambien las tres capas de las 142 cartas (150 MB), y el indice de todos
# los productos. Escriben en el registro de la ejecucion el tiempo y la memoria.

geol_completo <- function() {
  identical(Sys.getenv("IMPORTINEGI_GEOL_COMPLETO"), "true")
}

# Filas y columnas (con la geometria) de cada capa de todo el pais.
esperado_geol <- c(
  provincias = "733 12", subprovincias = "823 12", topoformas = "4150 13", fallas = "5542 19", minas = "6500 14",
  rocas_nacional = "11591 19", sismos = "172423 14", volcanes = "3491 14", movimientos = "32375 21", inundaciones = "374 19",
  erosion_costera = "1270 13", subsidencia = "3049 18", sitios_subsidencia = "2100 18", colapsos = "43 19",
  zonas_inundacion = "25 22", playas = "3253 9", tipo_costa = "1592 7", infraestructura_costera = "1578 9",
  transectos = "3612 8", muestras_igneas = "3569 21", muestras_sedimentarias = "4002 18", muestras_metamorficas = "362 21",
  muestras_fosiles = "1213 25"
)

# Mensaje entre la descarga y la proyeccion, o NULL.
aviso_geol_en_vivo <- function(capa) {
  cobertura <- function(entidades) {
    paste0(
      "La capa tiene registros de ", entidades, " entidades, y no todas con el mismo detalle. Que un lugar no tenga ",
      "registros no significa que ah\u00ed no ocurra el fen\u00f3meno: ver ?sig_geol."
    )
  }
  texto <- function(celdas, cortadas) {
    paste0(
      "El INEGI public\u00f3 esta capa con un signo cualquiera en lugar de cada letra con acento (\"aloqu,mica\"): sig_geol() ",
      "repuso la letra en ", celdas, " celdas. En ", cortadas, " el texto se corta donde iba el acento, y lo que segu\u00eda ",
      "no est\u00e1 en el archivo: ver ?sig_geol."
    )
  }
  switch(
    capa,
    sismos = paste0(
      "En 115,351 de los 172,423 sismos, el INEGI dej\u00f3 la magnitud en \"N/D\" y la escribi\u00f3 en la tercera coordenada ",
      "del punto: sig_geol() la pasa a `MAGNITUD`."
    ),
    movimientos = cobertura(23), inundaciones = cobertura(28), subsidencia = cobertura(12),
    sitios_subsidencia = cobertura(18), colapsos = cobertura(14),
    minas = paste0(
      "182 de las 6,500 filas repiten a otra: el mismo punto y los mismos datos, con otro n\u00famero de registro. ",
      "Qu\u00edtalas antes de contar: ver ?sig_geol."
    ),
    playas = paste0(
      "`TASA` no siempre es una medici\u00f3n: trae 0 en las 1,077 l\u00edneas con acreci\u00f3n o sin dato, y 1 en 759 de las ",
      "estables. L\u00e9ela junto con `CONDICION`: ver ?sig_geol."
    ),
    muestras_sedimentarias = texto("16,033", "684"), muestras_fosiles = texto("3,823", "160")
  )
}

# Llama a la funcion y la comprueba. Devuelve la capa.
revisar_geol <- function(capa) {
  inicio <- Sys.time()
  mensajes <- testthat::capture_messages(datos <- sig_geol(capa))
  segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
  mensajes <- sub("\n$", "", mensajes)
  esperar_un_mapa(datos)
  expect_identical(paste(dim(datos), collapse = " "), esperado_geol[[capa]], info = capa)
  expect_identical(names(datos), toupper(names(datos)), info = capa)
  expect_identical(attr(datos, "sf_column"), "GEOMETRY", info = capa)
  expect_match(attr(datos, "fuente"), "^https://www[.]inegi[.]org[.]mx/.*/geografia/.*_s[.]zip$", info = capa)
  # El aviso de la capa, si lleva uno, y el de la proyeccion
  aviso <- aviso_geol_en_vivo(capa)
  expect_length(mensajes, 2 + length(aviso))
  expect_match(mensajes[1], paste0("^Descargando la capa \"", capa, "\" [(].*[)]: [0-9.]+ [KM]B [.]{3}$"), info = capa)
  expect_identical(mensajes[-c(1, length(mensajes))], as.character(aviso), info = capa)
  expect_match(mensajes[length(mensajes)], "Equivale a EPSG:(6362|6372|6365)[.]$", info = capa)
  # La descarga fue por capa: el producto completo no esta en la copia local
  expect_false(geol_guardado(geol_ruta_local(basename(attr(datos, "fuente")))), info = capa)
  tabla <- sf::st_drop_geometry(datos)
  revisar_texto(paste("geol", capa), tabla)
  valores <- unique(unlist(lapply(tabla[vapply(tabla, is.character, NA)], unique), use.names = FALSE))
  expect_false(any(toupper(valores) %in% c("NULL", usyv_marcas())), info = capa)
  # Dentro de Mexico, en longitud y latitud. La fisiografia incluye el mar y parte de los paises vecinos, y
  # el inventario, sismos del Pacifico y de Centroamerica
  caja <- sf::st_bbox(sf::st_transform(sf::st_as_sfc(sf::st_bbox(datos)), 4326))
  expect_true(
    caja[["xmin"]] > -125 && caja[["xmax"]] < -80 && caja[["ymin"]] > 8 && caja[["ymax"]] < 36,
    info = paste(capa, paste(round(caja, 2), collapse = " "))
  )
  cat(
    "[en vivo] geol ", capa, ": ", nrow(datos), " filas; ",
    paste(unique(as.character(sf::st_geometry_type(datos))), collapse = "/"), "; caja ",
    paste(round(caja, 2), collapse = " "), "; ", round(segundos), " s; memoria: ",
    round(as.numeric(utils::object.size(datos)) / 1024^2, 1), " MB\n", sep = ""
  )
  invisible(datos)
}

test_that("en vivo: el registro de Geolog\u00eda y Fisiograf\u00eda coincide con el servicio y con cada producto", {
  en_vivo()
  memoria_borrar()
  capas <- registro_paquete()$geol_capas
  cartas <- registro_paquete()$geol_cartas
  omitidas <- utils::read.csv(
    test_path("..", "..", "data-raw", "geol_omitidas.csv"), encoding = "UTF-8", colClasses = "character",
    na.strings = character(), stringsAsFactors = FALSE
  )
  productos <- suppressMessages(geol_registro_productos())
  de_cartas <- productos$clave[!productos$nacional]
  expect_setequal(setdiff(de_cartas, omitidas$clave), cartas$clave)
  cat("[en vivo] geol registro: ", sum(productos$nacional), " productos de todo el pais y ", length(de_cartas), " cartas\n",
      sep = "")
  # No descarga ningun producto: de cada uno lee solo su indice. En los pull requests, los de todo el pais y
  # ocho cartas
  if (!geol_completo()) {
    cartas <- cartas[cartas$carta %in% c("D15-3", "E14-2", "E14-5", "E14-7", "F13-7", "F16-10", "G11-6", "I12-10"), ]
  }
  usados <- productos[
    (productos$nacional | productos$clave %in% cartas$clave) & !productos$clave %in% omitidas$clave[omitidas$archivo == ""],
  ]
  archivos <- suppressMessages(geol_registro_archivos(usados))
  actual <- geol_registro_completar(capas, cartas, omitidas, usados, archivos)
  expect_identical(actual$problemas, character())
  expect_identical(actual$cartas, cartas, ignore_attr = TRUE)
  comparables <- if (geol_completo()) seq_len(nrow(capas)) else which(capas$cobertura == "nacional")
  expect_identical(actual$capas[comparables, ], capas[comparables, ], ignore_attr = TRUE)
  # Los titulos terminan con el nombre de la carta. Tres difieren solo en un acento
  titulos <- productos$titulo[match(cartas$clave, productos$clave)]
  coincide <- endsWith(normalizar_texto(titulos), normalizar_texto(cartas$nombre))
  expect_identical(titulos[!coincide], character())
})

test_that("en vivo: las 23 capas de Geolog\u00eda y Fisiograf\u00eda de todo el pa\u00eds", {
  en_vivo()
  skip_if_not_installed("sf")
  capas <- geol_capas()
  expect_setequal(names(esperado_geol), capas$capa[capas$cobertura == "nacional"])
  aparte <- c("provincias", "minas", "rocas_nacional", "sismos", "movimientos", "muestras_sedimentarias")
  for (capa in setdiff(names(esperado_geol), aparte)) {
    revisar_geol(capa)
  }

  # Los ejemplos y las cifras de la ayuda
  provincias <- revisar_geol("provincias")
  propias <- provincias[provincias$ENTIDAD == "PROVINCIA", ]
  expect_length(unique(propias$NOMBRE), 15)
  expect_true(all(c("PA\u00cdS EXTRANJERO", "CUERPO DE AGUA PERENNE") %in% provincias$ENTIDAD))
  minas <- revisar_geol("minas")
  datos <- c("X_COORD", "Y_COORD", "ENTIDAD", "TIPO", "P_MINERAL", "S_MINERAL", "T_MINERAL")
  expect_identical(sum(duplicated(sf::st_drop_geometry(minas)[datos])), 182L)
  # Las rocas de todo el pais, con el mar y los paises vecinos. Las cifras de la viñeta y de la ayuda
  rocas <- revisar_geol("rocas_nacional")
  expect_identical(
    as.integer(table(rocas$ENTIDAD)[c("UNIDAD CRONOESTRATIGR\u00c1FICA", "SUELO", "PA\u00cdS EXTRANJERO")]), c(10189L, 1289L, 3L)
  )
  expect_identical(
    as.integer(table(rocas$CLASE)[c("Sedimentaria", "\u00cdgnea extrusiva", "\u00cdgnea intrusiva", "Metam\u00f3rfica")]),
    c(5296L, 3250L, 1056L, 536L)
  )
  expect_identical(sum(!sf::st_is_valid(rocas)), 3L)
  movimientos <- revisar_geol("movimientos")
  en_dos <- mean(movimientos$ENTIDAD %in% c("Chiapas", "Oaxaca"))
  expect_identical(round(100 * en_dos), 62)
  sedimentarias <- revisar_geol("muestras_sedimentarias")
  expect_false(any(grepl("[a-z][0-9][a-z]", sedimentarias$NOM_ESTADO)))
  cortos <- sub(" de (Ocampo|Zaragoza|Ignacio de la Llave)$", "", sedimentarias$NOM_ESTADO)
  expect_true(all(cortos %in% inegi_estados()$nombre))
})

test_that("en vivo: la magnitud de los sismos", {
  en_vivo()
  skip_if_not_installed("sf")
  sismos <- revisar_geol("sismos")
  # No queda ninguno sin magnitud, y todas son un numero
  magnitud <- suppressWarnings(as.numeric(sismos$MAGNITUD))
  expect_false(anyNA(magnitud))
  expect_true(all(magnitud >= 0 & magnitud < 9))
  # Tres que el INEGI habia dejado en "N/D"
  del_dia <- function(...) max(magnitud[sismos$REGISTRO %in% c(...)])
  expect_identical(del_dia("07/09/2017", "08/09/2017"), 8.2)
  expect_identical(del_dia("19/09/2017"), 7.1)
  expect_identical(del_dia("16/02/2018"), 7.2)
  # El archivo trae "PUERTO PE?ASCO"
  expect_true(any(endsWith(sismos$LOCALIDAD, " de PUERTO PE\u00d1ASCO, SON")))
  # "N" es el mar, como dice la ayuda
  expect_identical(sum(sismos$ENTIDAD %in% "N"), 68944L)
  # Los enteros se escriben de una sola manera
  enteras <- table(ifelse(grepl("^[0-9]+$", sismos$MAGNITUD), "4", ifelse(grepl("[.]0$", sismos$MAGNITUD), "4.0", "4.1")))
  cat("[en vivo] geol, forma de la magnitud: ", paste(names(enteras), enteras, sep = " = ", collapse = "; "), "; de 7 o mas: ",
      sum(magnitud >= 7), "\n", sep = "")
  expect_false(all(c("4", "4.0") %in% names(enteras)))
})

test_that("en vivo: las cartas geol\u00f3gicas, una por una", {
  en_vivo()
  skip_if_not_installed("sf")
  filas <- list(
    "E14-2" = c(1061L, 659L, 455L), "E14-5" = c(952L, 3062L, 529L), "E14-7" = c(387L, 2099L, 65L),
    "F16-10" = c(43L, 631L, 5L), "E13-3" = c(819L, 1068L, 526L), "E14-1" = c(1042L, 1181L, 789L), "F13-7" = 20L
  )
  for (carta in names(filas)) {
    esperado <- stats::setNames(filas[[carta]], c("rocas", "estructuras", "sitios_geologicos")[seq_along(filas[[carta]])])
    for (capa in names(esperado)) {
      etiqueta <- paste(capa, carta)
      mensajes <- testthat::capture_messages(datos <- sig_geol(capa, carta))
      esperar_un_mapa(datos)
      expect_identical(nrow(datos), esperado[[capa]], info = etiqueta)
      # Solo la E14-7 declara una proyeccion, que no es la suya
      expect_match(
        mensajes[2],
        if (carta == "E14-7") "^El archivo declara el datum ITRF92, que no" else "^El archivo no declara su proyecci\u00f3n",
        info = etiqueta
      )
      expect_identical(sf::st_crs(datos)$epsg, 26700L + as.integer(substr(carta, 2, 3)), info = etiqueta)
      revisar_texto(paste("geol", etiqueta), sf::st_drop_geometry(datos))
      # La superficie, la longitud y las coordenadas son las que trae la tabla del INEGI
      if (capa == "rocas") {
        expect_equal(as.numeric(sf::st_area(datos)), datos$AREA, tolerance = 1e-5, info = etiqueta)
        expect_true(all(sf::st_is_valid(datos)), info = etiqueta)
      } else if (capa == "estructuras") {
        expect_equal(as.numeric(sf::st_length(datos)), datos$LENGTH, tolerance = 1e-5, info = etiqueta)
      } else {
        diferencia <- abs(unname(sf::st_coordinates(datos)[, 1:2]) - cbind(datos$X_COORD, datos$Y_COORD))
        expect_lt(max(diferencia), 1, label = etiqueta)
      }
    }
  }
  expect_error(sig_geol("estructuras", "F13-7"), "La carta F13-7 no trae la capa \"estructuras\", solo \"rocas\".", fixed = TRUE)
})

test_that("en vivo: varias cartas unidas", {
  en_vivo()
  skip_if_not_installed("sf")
  # El ejemplo de la ayuda y de la viñeta
  mensajes <- testthat::capture_messages(rocas <- sig_geol("rocas", carta = c("E14-2", "E14-5")))
  expect_match(mensajes[2], "^Se unieron 2 cartas en una sola capa")
  expect_identical(as.integer(table(rocas$CARTA)), c(1061L, 952L))
  expect_identical(sf::st_crs(rocas)$epsg, 6372L)
  morelos <- suppressMessages(sig_mg(2020, "entidades", estado = "Morelos"))
  morelos <- sf::st_transform(morelos, sf::st_crs(rocas))
  tocan <- rocas[morelos, ]
  esperar_un_mapa(tocan)
  expect_true(nrow(tocan) > 50 && nrow(tocan) < nrow(rocas) / 2)
  # Los poligonos que tocan el estado lo cubren por completo: 99.9 % de su superficie
  dentro <- suppressWarnings(sf::st_intersection(sf::st_geometry(tocan), sf::st_geometry(morelos)))
  cubierto <- sum(as.numeric(sf::st_area(dentro))) / as.numeric(sf::st_area(morelos))
  expect_true(cubierto > 0.999 && cubierto < 1.001)

  # Vertices de una carta que su vecina tiene a menos de un metro: en la misma zona UTM y en zonas distintas
  vertices <- function(carta) {
    datos <- suppressMessages(sig_geol("rocas", carta))
    unique(sf::st_coordinates(geol_transformar(datos))[, 1:2])
  }
  comunes <- function(a, b) {
    a <- sf::st_as_sf(as.data.frame(vertices(a)), coords = 1:2, crs = 6372)
    b <- sf::st_as_sf(as.data.frame(vertices(b)), coords = 1:2, crs = 6372)
    sum(as.numeric(sf::st_distance(a, b[sf::st_nearest_feature(a, b), ], by_element = TRUE)) < 1)
  }
  cuentas <- c(comunes("E14-2", "E14-5"), comunes("E14-1", "E14-2"), comunes("E13-3", "E14-1"))
  cat("[en vivo] geol, ", nrow(tocan), " rocas tocan Morelos; vertices comunes de cartas vecinas: ",
      paste(cuentas, collapse = ", "), "\n", sep = "")
  expect_true(all(cuentas > 10))
})

test_that("en vivo: las 142 cartas unidas", {
  en_vivo()
  skip_if_not_installed("sf")
  skip_if_not(geol_completo(), "Las 142 cartas solo se leen con IMPORTINEGI_GEOL_COMPLETO=true")
  esperado <- list(rocas = c(78394L, 142L), estructuras = c(88267L, 130L), sitios_geologicos = c(30602L, 135L))
  for (capa in names(esperado)) {
    inicio <- Sys.time()
    mensajes <- testthat::capture_messages(datos <- sig_geol(capa, "nacional"))
    segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
    esperar_un_mapa(datos)
    expect_identical(c(nrow(datos), length(unique(datos$CARTA))), esperado[[capa]], info = capa)
    expect_length(attr(datos, "fuente"), esperado[[capa]][2])
    expect_match(mensajes[length(mensajes) - 1], paste("^Se unieron", esperado[[capa]][2], "cartas en una sola capa"))
    expect_identical(names(datos)[1], "CARTA")
    # Las columnas propias de cada carta no quedan
    expect_false(any(grepl("^[A-Z][0-9]{4}(PG|LG|PTG)_", names(datos))), info = capa)
    revisar_texto(paste("geol", capa, "nacional"), sf::st_drop_geometry(datos))
    memoria <- as.numeric(utils::object.size(datos)) / 1024^2
    # Lo que dice la ayuda: cerca de 250 MB las rocas
    if (capa == "rocas") {
      expect_true(memoria > 200 && memoria < 300)
      # Los puntos de cada poligono quedan dentro de la hoja de su carta, con medio grado de margen
      centros <- suppressWarnings(sf::st_coordinates(sf::st_transform(sf::st_centroid(sf::st_geometry(datos)), 4326)))
      hoja <- substr(datos$CARTA, 1, 3)
      oeste <- (as.integer(substr(hoja, 2, 3)) - 1) * 6 - 180
      sur <- (match(substr(hoja, 1, 1), LETTERS) - 1) * 4
      expect_true(all(centros[, 1] > oeste - 0.5 & centros[, 1] < oeste + 6.5))
      expect_true(all(centros[, 2] > sur - 0.5 & centros[, 2] < sur + 4.5))
    }
    cat("[en vivo] geol ", capa, " nacional: ", nrow(datos), " filas de ", esperado[[capa]][2], " cartas; ", round(segundos),
        " s; memoria: ", round(memoria), " MB\n", sep = "")
    unlink(geol_ruta_local(paste0("geol_", unique(datos$CARTA), "_", capa, ".zip")))
    rm(datos)
  }
  maxima <- if (file.exists("/proc/self/status")) grep("^VmHWM", readLines("/proc/self/status"), value = TRUE) else "0"
  cat("[en vivo] geol, memoria maxima del proceso: ", round(as.numeric(gsub("[^0-9]", "", maxima)) / 1024), " MB\n", sep = "")
})
