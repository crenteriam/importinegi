# Pruebas en vivo de sig_suelos(): descargan archivos reales del INEGI. Solo corren con
# IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# Las cifras que se esperan salieron de los archivos del INEGI el 28 de diciembre de 2026: las
# tablas, leidas con otro programa, y la geometria de los poligonos, con esta funcion en R
# dentro de un navegador. Estas pruebas comprueban lo que falta:
#
#   - que el servidor del INEGI atiende la descarga por capa desde R, tambien en las carpetas
#     con un espacio en su nombre ("serie II" y "serie III");
#   - que cada llamada devuelve una sola capa, un objeto de clase sf, con las filas de su
#     archivo, los nombres de las columnas en mayusculas y el texto en UTF-8;
#   - que los avisos dan las cifras de la ayuda;
#   - que la proyeccion es la que describe la ayuda, y la que se asigna a las dos capas que no
#     la declaran es la correcta;
#   - que las capas y los tamaños del registro del paquete son los del indice de cada zip.
#
# De los poligonos comprueban ademas que cada uno tiene la superficie que dice la tabla del INEGI y
# cuantos considera no validos sf. Y escriben en el registro de la ejecucion el tiempo y la memoria.
#
# En los pull requests corren las cuatro capas de puntos (cerca de 5 MB). La opcion
# suelos_completo del flujo lee tambien las tres de poligonos (518 MB).

suelos_completo <- function() {
  skip_if_not(
    identical(Sys.getenv("IMPORTINEGI_SUELOS_COMPLETO"), "true"),
    "Los poligonos de Suelos solo se leen con IMPORTINEGI_SUELOS_COMPLETO=true"
  )
}

# Lo que se espera de cada capa: filas, columnas (con la geometria), celdas en NA, suma del
# pH y mensajes entre la descarga y la proyeccion.
esperado_suelos <- function(year, capa) {
  ceros <- function(cuantos, total, donde) {
    paste0(
      "El INEGI escribe 0 donde no hizo la medici\u00f3n: ", cuantos, " de los ", total, " ", donde,
      ". Qu\u00edtalos antes de calcular promedios: ver ?sig_suelos."
    )
  }
  horizontes <- "horizontes traen el pH en 0"
  switch(
    paste(year, capa),
    "1980 perfiles" = list(filas = 16061L, columnas = 65L, vacias = 459660L, ph = 78865.6, avisos = character()),
    "2002 perfiles" = list(
      filas = 16820L, columnas = 68L, vacias = 10780L, ph = 106404.1,
      avisos = c(
        ceros("2,471", "16,820", horizontes),
        paste0(
          "El n\u00famero 999 tampoco es una medici\u00f3n: est\u00e1 en el l\u00edmite inferior de 2,155 horizontes y en la ",
          "textura de 341."
        )
      )
    ),
    "2008 sitios_erosion" = list(
      filas = 5292L, columnas = 46L, vacias = 1017L,
      avisos = ceros("2,672", "5,292", "sitios traen en 0 la arcilla, el limo y la arena")
    ),
    "2013 perfiles" = list(
      filas = 20714L, columnas = 115L, vacias = 208178L, ph = 129381.834, avisos = ceros("3,359", "20,714", horizontes)
    ),
    "2002 suelos" = list(filas = 75491L, columnas = 26L, avisos = character()),
    "2008 erosion" = list(
      filas = 70281L, columnas = 12L,
      avisos = paste0(
        "En 8,914 de los 43,299 pol\u00edgonos con erosi\u00f3n, el INEGI dej\u00f3 vac\u00edas las columnas con el tipo, la forma y ",
        "el grado. Usa la clave `C_UNI_ERO`, que est\u00e1 completa: ver ?sig_suelos."
      )
    ),
    "2013 suelos" = list(filas = 73356L, columnas = 17L, avisos = character())
  )
}

# Mensaje final de cada capa.
aviso_suelos_en_vivo <- function(year, capa) {
  lambert <- "C\u00f3nica Conforme de Lambert (en metros), con datum "
  asignada <- paste0(
    "El archivo no declara su proyecci\u00f3n cartogr\u00e1fica: se asign\u00f3 la que indican los metadatos del INEGI, ", lambert
  )
  switch(
    paste(year, capa),
    "1980 perfiles" = paste0(asignada, "NAD27."),
    "2002 suelos" = paste0(asignada, "ITRF92. Equivale a EPSG:6362."),
    paste0("Proyecci\u00f3n cartogr\u00e1fica de la capa: ", lambert, "ITRF92. Equivale a EPSG:6362.")
  )
}

# Llama a la funcion y la comprueba. Devuelve la capa.
revisar_suelos <- function(year, capa) {
  etiqueta <- paste(year, capa)
  esperado <- esperado_suelos(year, capa)
  inicio <- Sys.time()
  mensajes <- testthat::capture_messages(datos <- sig_suelos(year, capa))
  segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
  mensajes <- sub("\n$", "", mensajes)
  esperar_un_mapa(datos)
  expect_identical(dim(datos), c(esperado$filas, esperado$columnas), info = etiqueta)
  expect_identical(names(datos), toupper(names(datos)), info = etiqueta)
  expect_identical(attr(datos, "sf_column"), "GEOMETRY", info = etiqueta)
  expect_match(attr(datos, "fuente"), "^https://www[.]inegi[.]org[.]mx/.*/geografia/.*_s[.]zip$", info = etiqueta)
  # Los avisos, con las cifras de la ayuda
  descarga <- grep("^Descargando la capa|^La capa pesa", mensajes)
  avisos <- mensajes[-seq_len(max(descarga))]
  expect_identical(avisos, c(esperado$avisos, aviso_suelos_en_vivo(year, capa)), info = etiqueta)
  # La descarga fue por capa: el producto completo no esta en la copia local
  expect_false(file.exists(suelos_ruta_local(basename(attr(datos, "fuente")))), info = etiqueta)
  tabla <- sf::st_drop_geometry(datos)
  if (!is.null(esperado$vacias)) {
    expect_identical(sum(is.na(tabla)), esperado$vacias, info = etiqueta)
  }
  if (!is.null(esperado$ph)) {
    expect_equal(sum(tabla$PH, na.rm = TRUE), esperado$ph, tolerance = 1e-9, info = etiqueta)
  }
  revisar_texto(paste("suelos", etiqueta), tabla)
  valores <- unique(unlist(lapply(tabla[vapply(tabla, is.character, NA)], unique), use.names = FALSE))
  expect_false(any(toupper(valores) %in% c("NULL", usyv_marcas())), info = etiqueta)
  # Dentro de Mexico, en longitud y latitud. Los suelos de 2002 y la erosion incluyen el mar y
  # parte de los paises vecinos
  caja <- sf::st_bbox(sf::st_transform(sf::st_as_sfc(sf::st_bbox(datos)), 4326))
  expect_true(
    caja[["xmin"]] > -124 && caja[["xmax"]] < -82 && caja[["ymin"]] > 10 && caja[["ymax"]] < 35,
    info = paste(etiqueta, paste(round(caja, 2), collapse = " "))
  )
  cat(
    "[en vivo] suelos ", etiqueta, ": ", nrow(datos), " filas; ",
    paste(unique(as.character(sf::st_geometry_type(datos))), collapse = "/"), "; caja ", paste(round(caja, 2), collapse = " "),
    "; ", round(segundos), " s; memoria: ", round(as.numeric(utils::object.size(datos)) / 1024^2), " MB\n", sep = ""
  )
  invisible(datos)
}

test_that("en vivo: el registro de Suelos coincide con el servicio y con el \u00edndice de cada producto", {
  en_vivo()
  memoria_borrar()
  capas <- registro_paquete()$suelos_capas
  # No descarga ningun producto: de cada uno lee solo su indice
  productos <- suppressMessages(suelos_registro_productos())
  archivos <- suppressMessages(suelos_registro_archivos(productos))
  actual <- suelos_registro_completar(capas, productos, archivos)
  expect_identical(attr(actual, "problemas"), character())
  expect_identical(actual, capas, ignore_attr = TRUE)
  cat("[en vivo] suelos registro: ", nrow(productos), " productos; ",
      paste0(actual$year, " ", actual$capa, "=", round(actual$bytes_capa / 1024^2, 1), collapse = ", "), "\n", sep = "")
})

test_that("en vivo: las cuatro capas de puntos de Suelos", {
  en_vivo()
  skip_if_not_installed("sf")
  antiguos <- revisar_suelos(1980, "perfiles")
  nuevos <- revisar_suelos(2002, "perfiles")
  sitios <- revisar_suelos(2008, "sitios_erosion")
  recientes <- revisar_suelos(2013, "perfiles")
  # Una fila por horizonte: el punto de un perfil se repite
  expect_identical(length(unique(recientes$ID_SITIO)), 5318L)
  expect_identical(nrow(unique(sf::st_coordinates(recientes))), 5318L)
  expect_identical(length(unique(sub("-[0-9]+$", "", nuevos$ID_PERFIL))), 4428L)
  # Lo que dice la ayuda del pH medio
  expect_equal(round(c(mean(recientes$PH), mean(recientes$PH[recientes$PH > 0])), 1), c(6.2, 7.5))
  # Un perfil de 1980 no trae coordenadas
  expect_identical(which(sf::st_is_empty(antiguos)), 7792L)
  expect_false(any(sf::st_is_empty(nuevos)) || any(sf::st_is_empty(sitios)) || any(sf::st_is_empty(recientes)))
  # El sodio se llama igual en las dos series, y los nombres con acento se leen
  expect_true("NA" %in% names(nuevos) && "NA" %in% names(recientes))
  expect_true(all(c("F_R\u00daDICA", "GEOLOG\u00cdA", "VEGETACI\u00d3N", "PEL\u00cdCULAS", "CONCRECI\u00d3N", "N\u00d3DULOS", "RA\u00cdCES") %in% names(nuevos)))
  # El ejemplo de la ayuda
  medidos <- recientes[recientes$PH > 0, ]
  por_perfil <- tapply(medidos$PH, medidos$ID_SITIO, mean)
  expect_length(por_perfil, 5306)
  expect_equal(round(range(por_perfil), 2), c(3, 11.03))
})

test_that("en vivo: los perfiles de 1980 est\u00e1n en NAD27, como dicen los metadatos del INEGI", {
  en_vivo()
  skip_if_not_installed("sf")
  antiguos <- suppressMessages(sig_suelos(1980, "perfiles"))
  nuevos <- suppressMessages(sig_suelos(2002, "perfiles"))
  antiguos <- antiguos[!duplicated(antiguos$IDENTIFI) & !sf::st_is_empty(antiguos), ]
  nuevos <- nuevos[!duplicated(sf::st_coordinates(nuevos)), ]
  cercanos <- function(a) {
    vecino <- sf::st_nearest_feature(a, nuevos)
    sum(sqrt(rowSums((sf::st_coordinates(a) - sf::st_coordinates(nuevos)[vecino, ])^2)) < 25)
  }
  transformados <- sf::st_transform(antiguos, sf::st_crs(nuevos))
  # Los mismos puntos, sin transformar
  sf::st_geometry(antiguos) <- sf::st_set_crs(sf::st_set_crs(sf::st_geometry(antiguos), NA), sf::st_crs(nuevos))
  cuentas <- c(cercanos(transformados), cercanos(antiguos))
  cat("[en vivo] suelos, perfiles de 1980 a menos de 25 metros de uno de 2002: ", cuentas[1], "; sin transformar: ",
      cuentas[2], "\n", sep = "")
  # El 28 de diciembre de 2026 eran 952 y 1. Cambia un poco con la version de PROJ
  expect_gt(cuentas[1], 900)
  expect_lt(cuentas[2], 10)
})

test_that("en vivo: las tres capas de pol\u00edgonos de Suelos", {
  en_vivo()
  skip_if_not_installed("sf")
  suelos_completo()
  # Las capas suman mas de 500 MB: no se conservan
  borrar <- function(year, capa) unlink(suelos_ruta_local(paste0("suelos_", year, "_", capa, ".zip")))
  # Lo que dice la ayuda de la memoria: 320 MB la capa ya leida
  memoria <- function(datos) as.numeric(utils::object.size(datos)) / 1024^2
  # sf considera no validas algunas geometrias: la ayuda dice cuantas y como corregirlas. El 28
  # de diciembre de 2026 eran 43, 96 y 23; cambia un poco con la version de GEOS
  revisar_geometria <- function(etiqueta, datos, no_validas) {
    malas <- which(!sf::st_is_valid(datos))
    cat("[en vivo] suelos ", etiqueta, ": geometrias no validas: ", length(malas), "\n", sep = "")
    expect_lte(length(malas), no_validas, label = paste("geometrias no validas de", etiqueta))
    expect_true(all(sf::st_is_valid(sf::st_make_valid(datos[malas, ]))), info = etiqueta)
    expect_false(any(sf::st_is_empty(datos)), info = etiqueta)
  }
  # Poligonos cuya superficie no es la que trae la tabla del INEGI: si la geometria se lee
  # completa, con sus huecos, son iguales
  otra_superficie <- function(datos) which(abs(as.numeric(sf::st_area(datos)) - datos$SHAPE_AREA) > 1)
  antes <- revisar_suelos(2002, "suelos")
  revisar_geometria("2002 suelos", antes, 60)
  expect_true(all(c("H2O", "PE") %in% antes$GRUPO1))
  expect_true("LEPTOSOL" %in% antes$N_G1)
  expect_true(memoria(antes) > 250 && memoria(antes) < 360)
  rm(antes)
  borrar(2002, "suelos")

  erosion <- revisar_suelos(2008, "erosion")
  revisar_geometria("2008 erosion", erosion, 120)
  expect_length(otra_superficie(erosion), 0)
  expect_true(memoria(erosion) > 250 && memoria(erosion) < 360)
  # Lo que dice la viñeta: la erosion fuerte y extrema que se pierde con la columna del grado
  dominante <- sub("[+].*$", "", erosion$C_UNI_ERO)
  expect_identical(sum(grepl("^H[LSC][34]$", dominante)), 6833L)
  expect_identical(sum(erosion$G_ERO_D %in% c("FUERTE", "EXTREMO")), 1602L)
  expect_true(all(is.na(erosion$T_ERO_D[startsWith(dominante, "HS")])))
  fuerte <- erosion[grepl("^H[LSC][34]", erosion$C_UNI_ERO), ]
  expect_identical(nrow(fuerte), 6833L)
  rm(erosion, fuerte)
  borrar(2008, "erosion")

  suelos <- revisar_suelos(2013, "suelos")
  revisar_geometria("2013 suelos", suelos, 40)
  # El INEGI cambio la geometria de este poligono y no su superficie en la tabla
  expect_equal(suelos$OBJECTID[otra_superficie(suelos)], 59964)
  expect_true(memoria(suelos) > 250 && memoria(suelos) < 360)
  expect_false(any(c("H2O", "PE") %in% suelos$GRUPO1))
  # El ejemplo de la ayuda y de la viñeta
  ags <- suppressMessages(sig_mg(2020, "entidades", estado = "Aguascalientes"))
  ags <- sf::st_transform(ags, sf::st_crs(suelos))
  suelos_ags <- suelos[ags, ]
  esperar_un_mapa(suelos_ags)
  expect_gt(nrow(suelos_ags), 50)
  expect_lt(nrow(suelos_ags), nrow(suelos) / 20)
  # Los poligonos que tocan el estado lo cubren
  caja <- function(x) as.numeric(sf::st_bbox(x))
  expect_true(all((caja(suelos_ags) - caja(ags)) * c(1, 1, -1, -1) < 5000))
  maxima <- if (file.exists("/proc/self/status")) grep("^VmHWM", readLines("/proc/self/status"), value = TRUE) else "0"
  cat("[en vivo] suelos ejemplo: ", nrow(suelos_ags), " poligonos tocan Aguascalientes; memoria maxima del proceso: ",
      round(as.numeric(gsub("[^0-9]", "", maxima)) / 1024), " MB\n", sep = "")
  borrar(2013, "suelos")
})
