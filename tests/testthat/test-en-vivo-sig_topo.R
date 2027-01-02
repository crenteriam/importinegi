# Pruebas en vivo de sig_topo(): descargan archivos reales del INEGI. Solo corren con
# IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# Las cifras que se esperan salieron de los archivos del INEGI el 1 de enero de 2027, leidos con esta funcion
# en R dentro de un navegador. Estas pruebas comprueban lo que falta:
#
#   - que el servidor del INEGI atiende la descarga por capa desde R, y que el de los archivos por
#     entidad, que es otro, no deja de responder;
#   - que cada llamada devuelve una sola capa, un objeto de clase sf, con tantas filas como objetos dice el
#     indice del zip, la geometria de su nombre y el texto en UTF-8;
#   - que los avisos dan las cifras de la ayuda, y los ejemplos hacen lo que dicen;
#   - que las ediciones, las capas, los archivos por entidad y los tamaños del registro del paquete son los
#     del servicio y los del indice de cada zip.
#
# En los pull requests corren las capas ligeras (cerca de 145 MB). La opcion topo_completo del flujo lee
# tambien las demas de la edicion mas reciente y de la escala 1:250 000, las corrientes de agua de todo el
# pais y una capa de las 32 entidades (cerca de 6 GB). Escriben en el registro de la ejecucion el tiempo
# y la memoria.

topo_completo <- function() {
  identical(Sys.getenv("IMPORTINEGI_TOPO_COMPLETO"), "true")
}

# Objetos de una capa segun el indice del zip: un .shx tiene un encabezado de 100 bytes y 8 por objeto
filas_topo <- function(edicion, capa, clave = "00") {
  if (clave == "00") {
    fuente <- topo_fuente(edicion$ruta, edicion$bytes, topo_ruta_local(basename(edicion$ruta)))
    archivos <- topo_archivos(capa)
  } else {
    de_la_entidad <- topo_entidades(edicion)
    de_la_entidad <- de_la_entidad[de_la_entidad$entidad == clave, ]
    fuente <- topo_fuente(de_la_entidad$ruta, de_la_entidad$bytes, tempfile())
    archivos <- capa$capa
  }
  sum(vapply(archivos, function(archivo) {
    partes <- topo_ubicar(fuente, archivo)
    (partes$tamano[partes$extension == "shx"] - 100) / 8
  }, numeric(1)))
}

# Nombres que el INEGI publica danados, uno en cada capa: "Pondiro" y "Pequeños Soles", con un guion que no se
# ve, y "investigacio?n"
danados_topo <- c("2026 50000 manantial_p" = 1, "2026 50000 escuela_p" = 1, "2023 250000 ins_diversa_p" = 1)

# Llama a la funcion y comprueba la capa. `filas` son las que tenia el 1 de enero de 2027; `avisos`, los
# mensajes entre la descarga y la proyeccion, y `danados`, los textos danados que se toleran en las capas que
# todavia no se han leido completas. Devuelve la capa.
revisar_topo <- function(year, capa, estado = NULL, escala = 50000, filas = NULL, avisos = character(), danados = 0) {
  etiqueta <- paste(c("topo", year, topo_nombrar_escala(escala), capa, estado), collapse = " ")
  conocidos <- danados_topo[paste(year, format(escala, scientific = FALSE), capa)]
  inicio <- Sys.time()
  mensajes <- testthat::capture_messages(datos <- sig_topo(year, capa, estado, escala))
  segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
  mensajes <- sub("\n$", "", mensajes)
  esperar_un_mapa(datos)
  edicion <- topo_edicion(year, escala)
  fila <- topo_capa(capa, edicion)
  nacional <- is.null(estado) || identical(estado, "nacional")
  claves <- if (nacional) "00" else unname(estados_claves(estado))
  objetos <- sum(vapply(claves, function(clave) filas_topo(edicion, fila, clave), numeric(1)))
  expect_identical(as.numeric(nrow(datos)), objetos, info = etiqueta)
  if (!is.null(filas)) expect_identical(nrow(datos), as.integer(filas), info = etiqueta)
  expect_identical(names(datos), toupper(names(datos)), info = etiqueta)
  expect_identical(attr(datos, "sf_column"), "GEOMETRY", info = etiqueta)
  expect_identical(sf::st_crs(datos)$epsg, 6365L, info = etiqueta)
  # La terminacion del nombre dice la geometria
  tipos <- unique(as.character(sf::st_geometry_type(datos)))
  esperados <- switch(
    sub("^.*_", "", fila$capa), p = "POINT", l = c("LINESTRING", "MULTILINESTRING"), a = c("POLYGON", "MULTIPOLYGON")
  )
  expect_true(all(tipos %in% esperados), info = paste(etiqueta, paste(tipos, collapse = "/")))
  # Dentro de Mexico, con una orilla para las islas
  caja <- sf::st_bbox(datos)
  expect_true(
    caja[["xmin"]] > -119 && caja[["xmax"]] < -86 && caja[["ymin"]] > 13.5 && caja[["ymax"]] < 33.5,
    info = paste(etiqueta, paste(round(caja, 2), collapse = " "))
  )
  # La descarga (o la copia local, si otra prueba ya la pidio), lo que avise la capa y la proyeccion
  de_la_descarga <- grepl("^(Buscando|Descargando|Usando la copia local de) ", mensajes)
  expect_true(any(de_la_descarga), info = etiqueta)
  expect_match(mensajes[1], paste0("la capa \"", fila$capa, "\""), fixed = TRUE, info = etiqueta)
  mensajes <- mensajes[!de_la_descarga]
  expect_length(mensajes, 1 + length(avisos))
  for (i in seq_along(avisos)) expect_match(mensajes[i], avisos[i], fixed = TRUE, info = etiqueta)
  expect_match(mensajes[length(mensajes)], "Equivale a EPSG:6365[.]$", info = etiqueta)
  expect_match(attr(datos, "fuente"), if (nacional) {
    "^https://www[.]inegi[.]org[.]mx/.*/imagen_cartografica/.*_s[.]zip$"
  } else {
    "^https://gaia[.]inegi[.]org[.]mx/.*cnit50k_[0-9]{2}_shp[.]zip$"
  }, info = etiqueta)
  tabla <- sf::st_drop_geometry(datos)
  revisar_texto(etiqueta, tabla, sin_arreglo = if (is.na(conocidos)) danados else conocidos[[1]])
  valores <- unique(unlist(lapply(tabla[vapply(tabla, is.character, NA)], unique), use.names = FALSE))
  expect_false(any(toupper(valores) %in% c("NULL", usyv_marcas())), info = etiqueta)
  cat(
    "[en vivo] ", etiqueta, ": ", nrow(datos), " filas; ", paste(tipos, collapse = "/"), "; ", round(segundos), " s; memoria: ",
    round(as.numeric(utils::object.size(datos)) / 1024^2, 1), " MB\n", sep = ""
  )
  invisible(datos)
}

# Borra la copia de una capa grande: en la tarea de GitHub no caben todas a la vez
olvidar_topo <- function(year, capa, escala = 50000) {
  edicion <- topo_edicion(year, escala)
  unlink(topo_destino(edicion, "00", topo_archivos(topo_capa(capa, edicion))))
}

test_that("en vivo: el registro de Topograf\u00eda coincide con el servicio y con cada producto", {
  en_vivo()
  memoria_borrar()
  omitidas <- utils::read.csv(
    test_path("..", "..", "data-raw", "topo_omitidas.csv"), encoding = "UTF-8", colClasses = "character",
    na.strings = character(), stringsAsFactors = FALSE
  )
  productos <- topo_tabla("topo_productos")
  capas <- topo_tabla("topo_capas")
  entidades <- topo_tabla("topo_entidades")
  servicio <- suppressMessages(topo_registro_productos())
  archivos <- suppressMessages(topo_registro_archivos(servicio[servicio$clave %in% productos$clave, ]))
  cat("[en vivo] topo registro: ", nrow(servicio), " productos de todo el pais; ", nrow(archivos), " archivos en ",
      nrow(productos), "\n", sep = "")
  # No descarga ningun archivo por entidad: de cada uno pide el final. En los pull requests, los de tres
  revisadas <- if (topo_completo()) entidades$entidad else c("01", "06", "31")
  nuevas <- suppressMessages(topo_registro_entidades(entidades[entidades$entidad %in% revisadas, ]))
  actual <- topo_registro_completar(
    productos, capas, registro_tabla("topo_nombres"), omitidas, servicio, archivos, nuevas
  )
  expect_identical(actual$problemas, character())
  expect_identical(actual$productos, productos, ignore_attr = TRUE)
  expect_identical(actual$capas, capas, ignore_attr = TRUE)
  expect_identical(nuevas, entidades[entidades$entidad %in% revisadas, ], ignore_attr = TRUE)
  # Cada producto trae un conjunto de la edicion y de la escala que dice el registro
  expect_match(productos$titulo[productos$escala == 50000], "1:50 000", fixed = TRUE)
  expect_match(productos$titulo[productos$escala == 250000], "1:250 000", fixed = TRUE)
})

test_that("en vivo: las capas ligeras de la edici\u00f3n m\u00e1s reciente y de la escala 1:250 000", {
  en_vivo()
  skip_if_not_installed("sf")
  capas <- topo_capas()
  ligeras <- function(year, escala, bytes) {
    capas$capa[capas$year == year & capas$escala == escala & capas$bytes_capa < bytes]
  }
  conocidas <- c(
    presa_l = 5079L, pozo_p = 56405L, aerodromo_a = 89L, mina_p = 1140L, servicio_med_a = 17009L
  )
  de_2026 <- ligeras(2026, 50000, 3 * 1024^2)
  expect_true(all(names(conocidas) %in% de_2026))
  for (capa in de_2026) {
    revisar_topo(2026, capa, filas = if (capa %in% names(conocidas)) conocidas[[capa]])
  }
  conocidas <- c(presa_l = 1218L, pozo_p = 6367L, cementerio_a = 37L)
  for (capa in ligeras(2023, 250000, 1024^2)) {
    revisar_topo(2023, capa, escala = 250000, filas = if (capa %in% names(conocidas)) conocidas[[capa]])
  }
})

test_that("en vivo: las mismas capas en las cuatro ediciones", {
  en_vivo()
  skip_if_not_installed("sf")
  # Lo que dice la ayuda: la diferencia es el avance del mapa
  filas <- list(presa_l = c(3081L, 4502L, 4846L, 5079L), pozo_p = c(19030L, 39650L, 46682L, 56405L))
  for (capa in names(filas)) {
    for (i in 1:4) revisar_topo(2022 + i, capa, filas = filas[[capa]][i])
  }
  for (year in 2023:2025) {
    for (capa in c("aerodromo_a", "servicio_med_a", "cementerio_a")) revisar_topo(year, capa)
  }
})

test_that("en vivo: la poblaci\u00f3n de las localidades", {
  en_vivo()
  skip_if_not_installed("sf")
  aviso <- function(repetidas) {
    paste0("No sumes `NUM_HAB`: cada pol\u00edgono trae la poblaci\u00f3n de toda su localidad, y en ", repetidas, " se repite")
  }
  localidades <- revisar_topo(2026, "localidad_a", filas = 40513L, avisos = aviso("1,907"), danados = 10)
  # Las cifras y el ejemplo de la ayuda
  expect_equal(sum(localidades$NUM_HAB, na.rm = TRUE) / 1e6, 292.5, tolerance = 0.001)
  poblacion <- stats::aggregate(NUM_HAB ~ CVEGEO, data = localidades, FUN = max)
  expect_identical(nrow(poblacion), 38540L)
  expect_equal(sum(poblacion$NUM_HAB) / 1e6, 115.7, tolerance = 0.001)
  monterrey <- localidades[localidades$CVE_ENT %in% "19" & localidades$CVE_MUN %in% "039" & localidades$CVE_LOC %in% "0001", ]
  expect_true(nrow(monterrey) > 0 && all(monterrey$NUM_HAB == 0))
  revisar_topo(2023, "localidad_a", escala = 250000, avisos = aviso("390"), danados = 10)
  # Los puntos no llevan el aviso
  revisar_topo(2026, "localidad_p", filas = 254320L)
  if (topo_completo()) {
    for (caso in list(list(2023, "697"), list(2024, "1,907"), list(2025, "1,914"))) {
      revisar_topo(caso[[1]], "localidad_a", avisos = aviso(caso[[2]]), danados = 10)
    }
  }
})

test_that("en vivo: los ejemplos de la ayuda", {
  en_vivo()
  skip_if_not_installed("sf")
  poligonos <- revisar_topo(2026, "escuela_a", filas = 143321L, danados = 10)
  puntos <- revisar_topo(2026, "escuela_p", filas = 52041L)
  cat("[en vivo] topo escuelas de 2026: ", nrow(poligonos), " poligonos y ", nrow(puntos), " puntos\n", sep = "")
  presas <- suppressMessages(sig_topo(year = 2026, capa = "presa_l"))
  jalisco <- suppressMessages(sig_mg(2025, "entidades", estado = "Jalisco"))
  jalisco <- sf::st_transform(jalisco, sf::st_crs(presas))
  de_jalisco <- presas[jalisco, ]
  esperar_un_mapa(de_jalisco)
  expect_true(nrow(de_jalisco) > 50 && nrow(de_jalisco) < 1500)
  cat("[en vivo] topo presas de Jalisco: ", nrow(de_jalisco), "\n", sep = "")
})

test_that("en vivo: la descarga por entidad", {
  en_vivo()
  skip_if_not_installed("sf")
  year <- topo_edicion_entidades()$year
  expect_identical(year, 2025L)
  revisar_topo(year, "presa_l", "Aguascalientes", filas = 192L)
  revisar_topo(year, "corriente_ag_l", "Yucat\u00e1n", filas = 1098L)
  # Sin `estado`, las dos capas grandes: Aguascalientes
  mensajes <- testthat::capture_messages(curvas <- sig_topo(year, "curva_nivel_l"))
  expect_match(
    mensajes[1], "^No indicaste `estado`: se descarga la capa de Aguascalientes[.] La de todo el pa\u00eds pesa 8[.]6 GB"
  )
  expect_identical(nrow(curvas), 4562L)
  revisar_topo(year, "curva_nivel_l", "Aguascalientes", filas = 4562L)
  # Dos entidades unidas: lo que cruza el limite viene cortado
  union <- "Se unieron 2 entidades en una sola capa. Lo que cruza un l\u00edmite estatal viene cortado"
  juntas <- revisar_topo(
    year, "localidad_a", c("Aguascalientes", "Zacatecas"), filas = 1800L, avisos = c(union, "y en 146 se repite")
  )
  expect_identical(sum(duplicated(juntas$ID)), 7L)
  expect_true("CVE_EDO" %in% names(juntas))
  # Una entidad sin ningun objeto de ese tipo
  expect_message(
    sig_topo(year, "presa_l", c("Aguascalientes", "Yucat\u00e1n")), "no tiene ning\u00fan objeto en Yucat\u00e1n", fixed = TRUE
  )
  expect_error(
    suppressMessages(sig_topo(year, "presa_l", "Yucat\u00e1n")), "no tiene ning\u00fan objeto en Yucat\u00e1n", fixed = TRUE
  )
})

test_that("en vivo: una capa de las 32 entidades", {
  en_vivo()
  skip_if_not_installed("sf")
  skip_if_not(topo_completo(), "Las 32 entidades solo se leen con IMPORTINEGI_TOPO_COMPLETO=true")
  # El servidor deja de atender a quien le hace muchas solicitudes seguidas: esta es la llamada que mas hace (64),
  # con un segundo entre una y otra
  year <- topo_edicion_entidades()$year
  inicio <- Sys.time()
  mensajes <- testthat::capture_messages(unidas <- sig_topo(year, "presa_l", sprintf("%02d", 1:32)))
  segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
  # Antes puede decir que usa la copia local de las que ya pidio otra prueba
  sin_presas <- "no tiene ning\u00fan objeto en Campeche, Quintana Roo, Tabasco, Yucat\u00e1n: se devuelve la de las dem\u00e1s."
  expect_true(any(grepl(sin_presas, mensajes, fixed = TRUE)), info = paste(mensajes, collapse = " // "))
  esperar_un_mapa(unidas)
  # Entre todas traen lo mismo que la de todo el pais
  nacional <- suppressMessages(sig_topo(year, "presa_l"))
  faltan <- length(setdiff(nacional$ID, unidas$ID))
  cat("[en vivo] topo presas de las 32 entidades: ", nrow(unidas), " filas, ", length(unique(unidas$ID)),
      " objetos; la de todo el pais, ", nrow(nacional), "; faltan ", faltan, " y sobran ",
      length(setdiff(unidas$ID, nacional$ID)), "; ", round(segundos), " s\n", sep = "")
  expect_lt(faltan, nrow(nacional) / 100)
})

test_that("en vivo: las capas que faltan de la edici\u00f3n m\u00e1s reciente y de la escala 1:250 000", {
  en_vivo()
  skip_if_not_installed("sf")
  skip_if_not(topo_completo(), "Las capas pesadas solo se leen con IMPORTINEGI_TOPO_COMPLETO=true")
  capas <- topo_capas()
  grandes <- topo_limites()[["grande"]]
  pesadas <- capas[
    (capas$year == 2026 & capas$bytes_capa >= 3 * 1024^2 | capas$escala == 250000 & capas$bytes_capa >= 1024^2) &
      capas$bytes_capa <= grandes & !capas$capa %in% c("localidad_a", "localidad_p", "escuela_a"),
  ]
  for (i in seq_len(nrow(pesadas))) {
    datos <- revisar_topo(pesadas$year[i], pesadas$capa[i], escala = pesadas$escala[i], danados = 10)
    # Lo que dice la ayuda: las mas grandes ocupan de 1 a 1.5 GB
    expect_lt(as.numeric(utils::object.size(datos)) / 1024^3, 1.6, label = paste(pesadas$year[i], pesadas$capa[i]))
    rm(datos)
    gc()
    olvidar_topo(pesadas$year[i], pesadas$capa[i], pesadas$escala[i])
  }
})

test_that("en vivo: las corrientes de agua de todo el pa\u00eds", {
  en_vivo()
  skip_if_not_installed("sf")
  skip_if_not(topo_completo(), "Las corrientes de todo el pais solo se leen con IMPORTINEGI_TOPO_COMPLETO=true")
  union <- "El INEGI publica la capa \"corriente_ag_l\" en 3 archivos, de \"corriente_ag_l_1\" a \"corriente_ag_l_3\""
  corrientes <- revisar_topo(2026, "corriente_ag_l", "nacional", avisos = union, danados = 10)
  memoria <- as.numeric(utils::object.size(corrientes)) / 1024^3
  # Lo que dice la ayuda: cerca de 4.5 GB
  expect_true(memoria > 3.5 && memoria < 5.5)
  olvidar_topo(2026, "corriente_ag_l")
  maxima <- if (file.exists("/proc/self/status")) grep("^VmHWM", readLines("/proc/self/status"), value = TRUE) else "0"
  cat("[en vivo] topo, memoria maxima del proceso: ", round(as.numeric(gsub("[^0-9]", "", maxima)) / 1024), " MB\n", sep = "")
})
