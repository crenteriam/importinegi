# Las muestras de fixtures/topo (data-raw/muestras_topo.R) imitan los productos de Topografia: uno por
# edicion, con unas cuantas capas, y los archivos de cinco entidades de la edicion de 2025.

topo_mensajes <- function(...) {
  sub("\n$", "", testthat::capture_messages(sig_topo(...)))
}
topo_error <- function(...) {
  conditionMessage(expect_error(suppressMessages(sig_topo(...))))
}
topo_sin_mensajes <- function(...) suppressMessages(sig_topo(...))
geograficas_topo <- paste0(
  "La capa no tiene proyecci\u00f3n cartogr\u00e1fica: sus coordenadas son geogr\u00e1ficas (longitud y latitud, en grados), con ",
  "datum ITRF2008. Equivale a EPSG:6365."
)

# Registro ------------------------------------------------------------------------------------------------

test_that("el registro tiene las cinco ediciones, sus capas y los archivos por entidad de 2025", {
  productos <- topo_tabla("topo_productos")
  expect_named(productos, c("year", "escala", "clave", "titulo", "formato", "ruta", "bytes"))
  expect_identical(productos$year, c(2023:2026, 2023L))
  expect_identical(productos$escala, rep(c(50000L, 250000L), c(4, 1)))
  expect_identical(basename(productos$ruta), paste0(productos$clave, "_s.zip"))
  expect_false(anyNA(productos))

  capas <- topo_tabla("topo_capas")
  expect_named(capas, c("year", "escala", "capa", "archivo", "bytes_capa", "bytes_sin_comprimir"))
  expect_false(anyNA(capas))
  expect_identical(anyDuplicated(capas[c("year", "escala", "capa")]), 0L)
  expect_identical(as.integer(table(paste(capas$escala, capas$year))), c(66L, 93L, 95L, 95L, 95L))
  expect_true(all(capas$bytes_sin_comprimir > capas$bytes_capa))
  # Las capas son las mismas en las cuatro ediciones a escala 1:50 000, salvo las dos que en 2023 vienen en
  # un zip dentro del zip
  por_year <- split(capas$capa[capas$escala == 50000], capas$year[capas$escala == 50000])
  expect_setequal(por_year[["2024"]], por_year[["2026"]])
  expect_setequal(por_year[["2025"]], por_year[["2026"]])
  expect_setequal(setdiff(por_year[["2026"]], por_year[["2023"]]), c("corriente_ag_l", "curva_nivel_l"))
  # Una capa se llama como su archivo; a escala 1:250 000 el INEGI le agrega "250"
  sola <- !grepl(",", capas$archivo, fixed = TRUE)
  expect_identical(sub("250(?=_[alp]$)", "", capas$archivo[sola], perl = TRUE), capas$capa[sola])
  expect_setequal(capas$capa[!sola], c("corriente_ag_l", "curva_nivel_l"))

  entidades <- topo_tabla("topo_entidades")
  expect_identical(entidades$entidad, sprintf("%02d", 1:32))
  expect_identical(unique(entidades$year), 2025L)
  expect_true(all(startsWith(entidades$ruta, "https://gaia.inegi.org.mx/app/geo2/cnit50k/")))

  # Cada capa tiene su tema y su descripcion, y no sobra ninguna
  nombres <- registro_tabla("topo_nombres")
  expect_identical(anyDuplicated(nombres$capa), 0L)
  expect_setequal(nombres$capa, capas$capa)
  expect_true(all(nzchar(nombres$tema) & nzchar(nombres$descripcion)))
  # Las de un mismo tema van juntas
  expect_false(any(duplicated(rle(nombres$tema)$values)))
})

test_that("las dos capas que no se ofrecen completas se reconocen por su tama\u00f1o", {
  capas <- topo_capas()
  limites <- topo_limites()
  expect_identical(unique(capas$capa[capas$bytes_capa > limites[["excesiva"]]]), "curva_nivel_l")
  grandes <- capas$bytes_capa > limites[["grande"]] & capas$bytes_capa <= limites[["excesiva"]]
  expect_identical(unique(capas$capa[grandes]), "corriente_ag_l")
  # Lo que dice la ayuda
  de <- function(year, capa, escala = 50000) {
    tamano_texto(capas$bytes_capa[capas$year == year & capas$capa == capa & capas$escala == escala])
  }
  expect_identical(de(2026, "corriente_ag_l"), "2.7 GB")
  expect_identical(de(2023, "corriente_ag_l", 250000), "390 MB")
  expect_identical(de(2023, "curva_nivel_l", 250000), "814 MB")
  # "Casi todas pesan menos de 60 MB"
  ultimas <- capas[capas$year == 2026, ]
  expect_identical(sum(ultimas$bytes_capa < 60 * 1024^2), 88L)
})

# Argumentos ----------------------------------------------------------------------------------------------

test_that("`escala` acepta el denominador y la escala como la escribe el INEGI", {
  for (escala in list(50000, 50000L, "50000", "1:50 000", "1:50000", "50,000", " 1 : 50 000 ", "1:50\u00a0000")) {
    expect_identical(topo_escala(escala), 50000L, info = escala)
  }
  for (escala in list(250000, "1:250 000", "250 000")) {
    expect_identical(topo_escala(escala), 250000L, info = escala)
  }
  fin <- "no es una opci\u00f3n v\u00e1lida. Escalas de sig_topo(): 50000 (1:50 000) y 250000 (1:250 000)."
  expect_error(topo_escala(20000), paste("`escala = 20000`", fin), fixed = TRUE)
  expect_error(topo_escala(1e5), paste("`escala = 100000`", fin), fixed = TRUE)
  expect_error(topo_escala("1:1 000 000"), paste("`escala = \"1:1 000 000\"`", fin), fixed = TRUE)
  for (escala in list(50000.5, "abc", "", TRUE, -50000, 1e15)) {
    expect_error(topo_escala(escala), fin, fixed = TRUE)
  }
  for (escala in list(NULL, NA, c(50000, 250000))) {
    expect_error(topo_escala(escala), "Falta indicar el argumento `escala` (un solo valor).", fixed = TRUE)
  }
})

test_that("el error de a\u00f1o dice los de las dos escalas", {
  cola <- " Son los de la escala 1:50 000. Con `escala = 250000` est\u00e1 la 1:250 000, de 2023."
  years <- "A\u00f1os disponibles en sig_topo(): 2023, 2024, 2025, 2026."
  expect_error(sig_topo(), paste0("Falta indicar el a\u00f1o en `year` (un solo valor). ", years, cola), fixed = TRUE)
  expect_error(sig_topo(2027, "presa_l"), paste0("`year = 2027` no est\u00e1 disponible. ", years, cola), fixed = TRUE)
  expect_match(
    topo_error(2022, "presa_l"),
    "no est\u00e1 disponible. El INEGI publica cada a\u00f1o el conjunto de todo el pa\u00eds desde 2023: lo anterior", fixed = TRUE
  )
  expect_match(
    topo_error(2025, "presa_l", escala = 250000),
    paste0(
      "A\u00f1os disponibles en sig_topo(): 2023. Son los de la escala 1:250 000. Con `escala = 50000` est\u00e1 la 1:50 000, de ",
      "2023, 2024, 2025 y 2026. Registro consultado: "
    ),
    fixed = TRUE
  )
  # Quien empieza por la capa
  expect_match(
    topo_error("Presa", 2026), "`year = \"Presa\"` no es un a\u00f1o. Si es la capa, va en `capa`: sig_topo(2026, \"presa_l\").",
    fixed = TRUE
  )
  expect_match(topo_error("roca_p", 2023, escala = 250000), "sig_topo(2023, \"roca_p\", escala = 250000).", fixed = TRUE)
  expect_match(topo_error(2025.5, "presa_l"), "`year = 2025.5` no es un a\u00f1o", fixed = TRUE)
})

test_that("`capa` acepta el nombre del INEGI, con terminaci\u00f3n o sin ella", {
  elegida <- function(capa, year = 2026, escala = 50000) topo_capa(capa, topo_edicion(year, escala))$capa
  for (capa in c("presa_l", "PRESA_L", "Presa l", "presa", " presa ")) {
    expect_identical(elegida(capa), "presa_l", info = capa)
  }
  # El nombre del archivo a escala 1:250 000
  expect_identical(elegida("curva_nivel250_l", 2023, 250000), "curva_nivel_l")
  for (year in 2023:2026) {
    for (capa in topo_capas(topo_edicion(year, 50000))$capa) expect_identical(elegida(capa, year), capa, info = capa)
  }
  for (capa in topo_capas(topo_edicion(2023, 250000))$capa) expect_identical(elegida(capa, 2023, 250000), capa, info = capa)
  expect_error(
    sig_topo(2026, "Escuela"),
    paste0(
      "Hay 2 capas con el nombre \"Escuela\": \"escuela_a\" (pol\u00edgonos) y \"escuela_p\" (puntos). Elige una. Para reunir ",
      "todos los objetos hacen falta las dos."
    ),
    fixed = TRUE
  )
  expect_match(
    topo_error(2023, "arrecife bajo", escala = 250000),
    "Hay 3 capas .*_a\" [(]pol\u00edgonos[)], \"arrecife_bajo_l\" [(]l\u00edneas[)] y .*hacen falta todas[.]$"
  )
})

test_that("una capa que no existe se sugiere por lo que describe", {
  ayuda <- paste0(
    "La edici\u00f3n de 2026 a escala 1:50 000 tiene 95 capas, como \"presa_l\", \"pozo_p\" y \"localidad_a\". La vi\u00f1eta ",
    "vignette(\"capas-geograficas\") las describe, y bases_importinegi(\"sig_topo\") las lista."
  )
  expect_error(sig_topo(2026), paste("Debes indicar la capa en `capa`.", ayuda), fixed = TRUE)
  expect_error(sig_topo(2026, "xyz"), paste("`capa = \"xyz\"` no es una opci\u00f3n v\u00e1lida.", ayuda), fixed = TRUE)
  expect_error(sig_topo(2026, 5), "`capa` debe ser el nombre de una capa, entre comillas", fixed = TRUE)
  expect_error(sig_topo(2026, c("presa_l", "pozo_p")), "Falta indicar el argumento `capa` (un solo valor).", fixed = TRUE)
  expect_error(
    sig_topo(2026, "hospitales"),
    paste0(
      "\u00bfQuisiste decir \"servicio_med_a\" y \"servicio_med_p\" (servicios m\u00e9dicos: hospitales, cl\u00ednicas y centros de ",
      "salud)? La vi\u00f1eta vignette(\"capas-geograficas\") describe las 95 capas de la edici\u00f3n de 2026."
    ),
    fixed = TRUE
  )
  sugeridas <- function(texto) topo_parecidas(texto, topo_capas(topo_edicion(2026, 50000)))$capa
  expect_identical(sugeridas("R\u00edos"), c("corriente_ag_l", "corriente_ag_a"))
  expect_identical(sugeridas("curvas de nivel"), "curva_nivel_l")
  expect_identical(sugeridas("gasolineras"), "estacion_abast_p")
  expect_identical(sugeridas("calles"), "vialidad_l")
  expect_identical(sugeridas("l\u00edneas de transmisi\u00f3n"), "linea_transm_l")
  expect_length(sugeridas("de la"), 0)
  expect_length(sugeridas("-"), 0)
  # Con demasiadas no se sugiere ninguna
  expect_gt(length(sugeridas("agua")), 6)
  expect_no_match(topo_error(2026, "agua"), "Quisiste", fixed = TRUE)
})

test_that("una capa de otra edici\u00f3n o de la otra escala dice d\u00f3nde est\u00e1", {
  expect_error(
    sig_topo(2026, "roca_p"),
    paste0(
      "La edici\u00f3n de 2026 a escala 1:50 000 no tiene la capa \"roca_p\" entre las que descarga la funci\u00f3n. De todo el ",
      "pa\u00eds, con menos detalle, est\u00e1 a escala 1:250 000 (3 KB): sig_topo(2023, \"roca_p\", escala = 250000)."
    ),
    fixed = TRUE
  )
  otra <- topo_error(2023, "escuela_a", escala = 250000)
  expect_match(otra, "La edici\u00f3n de 2023 a escala 1:250 000 no tiene la capa \"escuela_a\"", fixed = TRUE)
  expect_match(otra, "De todo el pa\u00eds est\u00e1 a escala 1:50 000 (15 MB): sig_topo(2026, \"escuela_a\").", fixed = TRUE)
  # Las dos que en 2023 vienen en otra forma
  corrientes <- topo_error(2023, "corriente_ag_l")
  expect_match(corrientes, "sig_topo(2025, \"corriente_ag_l\", estado = \"Aguascalientes\")", fixed = TRUE)
  expect_match(
    corrientes,
    "De todo el pa\u00eds est\u00e1 en 2024, 2025 y 2026 (2.7 GB en 2026): sig_topo(2026, \"corriente_ag_l\", estado = \"nacional\").",
    fixed = TRUE
  )
  curvas <- topo_error(2023, "curva_nivel_l")
  expect_no_match(curvas, "2026", fixed = TRUE)
  expect_match(curvas, "(814 MB): sig_topo(2023, \"curva_nivel_l\", escala = 250000).", fixed = TRUE)
})

test_that("una entidad en `capa` o la escala en `estado` se explican", {
  dice <- "`capa = \"Jalisco\"` es una entidad: va en `estado`, y en `capa`, la capa. Por ejemplo, "
  expect_error(
    sig_topo(2026, "Jalisco"), paste0(dice, "sig_topo(2025, \"presa_l\", estado = \"Jalisco\")."), fixed = TRUE
  )
  expect_error(
    sig_topo(2025, "Jalisco", "pozo"), paste0(dice, "sig_topo(2025, \"pozo_p\", estado = \"Jalisco\")."), fixed = TRUE
  )
  expect_error(
    sig_topo(2023, "presa_l", 250000),
    "`estado = 250000` no es una entidad. Si es la escala, va en `escala`: sig_topo(2023, \"presa_l\", escala = 250000).",
    fixed = TRUE
  )
  expect_error(
    sig_topo(2026, "presa_l", "1:250 000"), "va en `escala`: sig_topo(2023, \"presa_l\", escala = 250000).", fixed = TRUE
  )
  expect_error(sig_topo(2025, "presa_l", 99), "`estado = 99` no es una clave de entidad v\u00e1lida.", fixed = TRUE)
  expect_error(sig_topo(2025, "presa_l", "Jalisko"), "\u00bfQuisiste decir \"Jalisco\"?", fixed = TRUE)
  expect_error(sig_topo(2025, "presa_l", c("nacional", "Jalisco")), "ya incluye a todas las entidades", fixed = TRUE)
})

test_that("lo que se descarga depende del tama\u00f1o de la capa y de que haya archivos por entidad", {
  claves <- function(year, capa, estado = NULL, escala = 50000) {
    edicion <- topo_edicion(year, escala)
    topo_claves(estado, topo_capa(capa, edicion), edicion)
  }
  # Todo el pais por omision, sin avisos
  for (year in 2023:2026) expect_silent(expect_identical(claves(year, "presa_l"), "00"))
  expect_silent(expect_identical(claves(2023, "curva_nivel_l", escala = 250000), "00"))
  expect_identical(claves(2026, "presa_l", "nacional"), "00")
  expect_identical(claves(2026, "corriente_ag_l", "nacional"), "00")
  expect_identical(claves(2025, "curva_nivel_l", c("zac", "1", "Aguascalientes")), c("01", "32"))
  # Las dos grandes, sin `estado`
  expect_message(
    expect_identical(claves(2025, "corriente_ag_l"), "01"),
    "^No indicaste `estado`: se descarga la capa de Aguascalientes. Para todo el pa\u00eds usa estado = \"nacional\" [(]2.8 GB[)].\n$"
  )
  expect_message(
    expect_identical(claves(2025, "curva_nivel_l"), "01"),
    paste0(
      "No indicaste `estado`: se descarga la capa de Aguascalientes. La de todo el pa\u00eds pesa 8.6 GB y no se descarga ",
      "completa. De todo el pa\u00eds, con menos detalle, est\u00e1 a escala 1:250 000 (814 MB): sig_topo(2023, \"curva_nivel_l\", ",
      "escala = 250000)."
    ),
    fixed = TRUE
  )
  sin <- conditionMessage(expect_error(claves(2026, "corriente_ag_l")))
  expect_match(
    sin,
    paste0(
      "^La capa \"corriente_ag_l\" de todo el pa\u00eds pesa 2.7 GB. Para descargarla completa, usa estado = \"nacional\": ",
      "sig_topo[(]2026, \"corriente_ag_l\", estado = \"nacional\"[)]. Por entidad est\u00e1 en la edici\u00f3n de 2025: "
    )
  )
  # No manda a otra edicion, si la pedida la tiene
  expect_no_match(sin, "2024", fixed = TRUE)
  for (estado in list(NULL, "nacional")) {
    expect_error(
      claves(2026, "curva_nivel_l", estado),
      paste0(
        "La capa \"curva_nivel_l\" de todo el pa\u00eds pesa 8.3 GB y no se descarga completa. Por entidad est\u00e1 en la edici\u00f3n ",
        "de 2025: sig_topo(2025, \"curva_nivel_l\", estado = \"Aguascalientes\"). De todo el pa\u00eds, con menos detalle, "
      ),
      fixed = TRUE
    )
  }
  # Una entidad donde no hay archivos por entidad
  expect_error(
    claves(2026, "presa_l", c("Jalisco", "col")),
    paste0(
      "El INEGI publica la edici\u00f3n de 2026 a escala 1:50 000 solo para todo el pa\u00eds, y se pide sin `estado`: ",
      "sig_topo(2026, \"presa_l\"). Por entidad est\u00e1 la de 2025: sig_topo(2025, \"presa_l\", estado = c(\"Colima\", ",
      "\"Jalisco\"))."
    ),
    fixed = TRUE
  )
  expect_error(claves(2024, "corriente_ag_l", "Colima"), "se pide con estado = \"nacional\": sig_topo(2024,", fixed = TRUE)
  expect_error(claves(2026, "curva_nivel_l", "Colima"), "solo para todo el pa\u00eds. Por entidad est\u00e1 la de 2025:", fixed = TRUE)
  expect_error(
    claves(2023, "presa_l", "Jalisco", 250000),
    "Por entidad est\u00e1 la de 2025, a escala 1:50 000: sig_topo(2025, \"presa_l\", estado = \"Jalisco\").", fixed = TRUE
  )
  # Una capa que solo esta a 1:250 000
  expect_match(
    conditionMessage(expect_error(claves(2023, "roca_p", "Jalisco", 250000))), "escala = 250000[)][.]$"
  )
})

# Descarga -------------------------------------------------------------------------------------------------

test_that("descarga solo los archivos de la capa y la conserva durante la sesi\u00f3n", {
  servidor <- topo_local()
  antes <- descargas_sig(servidor)
  mensajes <- topo_mensajes(2026, "presa_l")
  despues <- descargas_sig(servidor)
  expect_identical(
    mensajes, c("Descargando la capa \"presa_l\" (escala 1:50 000, edici\u00f3n de 2026): 1 KB ...", geograficas_topo)
  )
  # El final del zip, el encabezado y la capa
  expect_lte(despues$solicitudes - antes$solicitudes, 4)
  expect_lt(despues$bytes - antes$bytes, file.size(muestra("topo/producto_794551207550_s.zip")) / 2)
  # La segunda vez no descarga nada
  expect_identical(
    topo_mensajes(2026, "presa"),
    c("Usando la copia local de la capa \"presa_l\" (escala 1:50 000, edici\u00f3n de 2026).", geograficas_topo)
  )
  expect_identical(descargas_sig(servidor)$solicitudes, despues$solicitudes)
  # Las dos escalas de 2023 no se confunden
  a <- topo_sin_mensajes(2023, "presa_l")
  b <- topo_sin_mensajes(2023, "presa_l", escala = 250000)
  expect_identical(c(nrow(a), nrow(b)), c(3L, 2L))
  expect_setequal(
    list.files(file.path(tempdir(), "importinegi", "topo")),
    c("topo_2026_50_00_presa_l.zip", "topo_2023_50_00_presa_l.zip", "topo_2023_250_00_presa250_l.zip")
  )
  expect_length(list.files(tempdir(), pattern = "[.]tramo$"), 0)
})

test_that("con importinegi.cache = TRUE las capas se conservan entre sesiones", {
  servidor <- topo_local()
  carpeta <- withr::local_tempdir()
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = carpeta)
  capa <- topo_sin_mensajes(2025, "presa_l", "Aguascalientes")
  expect_identical(list.files(file.path(carpeta, "topo")), "topo_2025_50_01_presa_l.zip")
  # En otra sesion no hay nada en la memoria, y no hace falta el servidor
  memoria_borrar()
  antes <- descargas_sig(servidor)$solicitudes
  suppressMessages(expect_message(
    otra <- sig_topo(2025, "presa_l", "Aguascalientes"), "Usando la copia local de la capa \"presa_l\" de Aguascalientes"
  ))
  expect_identical(otra, capa)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
  # La opcion se revisa antes de descargar
  options(importinegi.cache = "si")
  expect_error(sig_topo(2026, "pozo_p"), "La opci\u00f3n `importinegi.cache` debe ser TRUE o FALSE.", fixed = TRUE)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
})

test_that("avisa el tama\u00f1o y que puede tardar si la descarga pasa de 50 MB", {
  avisar <- function(capa, year = 2026, escala = 50000) {
    edicion <- topo_edicion(year, escala)
    fila <- topo_capa(capa, edicion)
    sub("\n$", "", testthat::capture_messages(
      topo_avisar_descarga(paste("la capa", comillas(capa)), edicion, fila$bytes_capa, fila$bytes_sin_comprimir)
    ))
  }
  expect_identical(
    avisar("camino_l"),
    paste0(
      "Descargando la capa \"camino_l\" (escala 1:50 000, edici\u00f3n de 2026): 573 MB (872 MB sin comprimir). Puede tardar ",
      "varios minutos ..."
    )
  )
  expect_match(avisar("curva_nivel_l", 2023, 250000), "814 MB (1.1 GB sin comprimir). Puede tardar", fixed = TRUE)
  expect_identical(avisar("pozo_p"), "Descargando la capa \"pozo_p\" (escala 1:50 000, edici\u00f3n de 2026): 1.4 MB ...")
})

test_that("una capa en varias partes se une, con aviso, y si una falla las dem\u00e1s se conservan", {
  servidor <- topo_local()
  empacar <- zip_fuente_empacar
  veces <- 0
  falla <- with_mocked_bindings(
    topo_error(2026, "corriente_ag_l", "nacional"),
    zip_fuente_empacar = function(...) {
      veces <<- veces + 1
      if (veces == 3) detener("Se cort\u00f3 la conexi\u00f3n.") else empacar(...)
    }
  )
  expect_identical(falla, paste0("Se cort\u00f3 la conexi\u00f3n. ", aviso_reintento(2)))
  antes <- descargas_sig(servidor)$solicitudes
  mensajes <- topo_mensajes(2026, "corriente_ag_l", "nacional")
  # Solo la que falta
  expect_lte(descargas_sig(servidor)$solicitudes - antes, 2)
  expect_identical(
    mensajes[2:3],
    c(
      paste0(
        "El INEGI publica la capa \"corriente_ag_l\" en 3 archivos, de \"corriente_ag_l_1\" a \"corriente_ag_l_3\": ",
        "sig_topo() los une en una sola."
      ),
      geograficas_topo
    )
  )
  capa <- topo_sin_mensajes(2026, "corriente_ag_l", "nacional")
  esperar_un_mapa(capa)
  expect_identical(capa$ID, 501:505)
  expect_identical(capa$FID, 1:5)
  expect_identical(capa$NOM_GEO[3:5], c("R\u00edo San Pedro", "La Ca\u00f1ada", "R\u00edo Lerma"))
  expect_length(attr(capa, "fuente"), 1)
  # En la edicion de 2025, una de las partes usa otra codificacion
  otra <- topo_sin_mensajes(2025, "corriente_ag_l", "nacional")
  expect_identical(otra$NOM_GEO, capa$NOM_GEO)
  expect_true(all(validUTF8(otra$NOM_GEO)))
})

test_that("si el servidor no permite descargar una parte, el zip de 13 GB no se descarga completo", {
  servidor <- topo_local()
  atender_rango(servidor, FALSE)
  expect_match(
    topo_error(2026, "presa_l"),
    paste0(
      "El servidor del INEGI no acept\u00f3 la descarga parcial de 794551207550_s.zip, y el archivo completo, que pesa 12.9 GB, ",
      "no se descarga. Intenta m\u00e1s tarde."
    ),
    fixed = TRUE
  )
  # Los demas si, con un aviso (regla D-7)
  mensajes <- topo_mensajes(2023, "presa_l", escala = 250000)
  expect_match(
    mensajes[1], "de 794551091968_s.zip: se descarga el archivo completo (1.5 GB), que se conserva durante esta sesi\u00f3n de R.",
    fixed = TRUE
  )
  mensajes <- topo_mensajes(2025, "presa_l", "Aguascalientes")
  expect_match(mensajes[1], "de cnit50k_01_shp.zip: se descarga el archivo completo (48 MB)", fixed = TRUE)
  completa <- topo_sin_mensajes(2025, "curva_nivel_l", "Aguascalientes")
  atender_rango(servidor, TRUE)
  unlink(file.path(tempdir(), "importinegi", "topo"), recursive = TRUE)
  memoria_borrar()
  expect_identical(topo_sin_mensajes(2025, "curva_nivel_l", "Aguascalientes"), completa)
})

test_that("un producto incompleto o una copia da\u00f1ada se reportan", {
  topo_local()
  expect_error(
    topo_sin_mensajes(2024, "pozo_p"),
    "El archivo 794551131961_s.zip no tiene la estructura esperada: no contiene completa la capa \"pozo_p\".", fixed = TRUE
  )
  expect_error(topo_sin_mensajes(2026, "mina_p"), "no contiene la capa \"mina_p\".", fixed = TRUE)
  expect_error(topo_sin_mensajes(2025, "presa_l", "Jalisco"), "El INEGI no tiene publicado el archivo .*cnit50k_14_shp[.]zip")
  # Una copia cortada no se usa: se descarga otra vez
  topo_sin_mensajes(2026, "presa_l")
  copia <- file.path(tempdir(), "importinegi", "topo", "topo_2026_50_00_presa_l.zip")
  writeBin(readBin(copia, "raw", 300), copia)
  suppressMessages(expect_message(sig_topo(2026, "presa_l"), "^Descargando la capa"))
  # Y una que no se puede extraer se borra
  fuente <- zip_fuente_local(copia)
  partes <- usyv_archivos_capa(zip_fuente_indice(fuente), "capa")
  partes$comprimido[partes$extension == "dbf"] <- partes$comprimido[partes$extension == "dbf"] - 30
  danada <- paste0(copia, ".danada")
  zip_fuente_empacar(fuente, partes, paste0("capa.", partes$extension), danada)
  file.copy(danada, copia, overwrite = TRUE)
  expect_error(topo_sin_mensajes(2026, "presa_l"), "La capa \"presa_l\" lleg\u00f3 incompleta o da\u00f1ada")
  expect_false(file.exists(copia))
})

# Entidades ------------------------------------------------------------------------------------------------

test_that("varias entidades se unen, y el mensaje dice que lo que cruza el l\u00edmite viene cortado", {
  topo_local()
  mensajes <- topo_mensajes(2025, "presa_l", c("Zacatecas", "ags"))
  expect_identical(
    mensajes,
    c(
      "Descargando la capa \"presa_l\" de Aguascalientes, Zacatecas (escala 1:50 000, edici\u00f3n de 2025): 1 KB ...",
      paste0(
        "Se unieron 2 entidades en una sola capa. Lo que cruza un l\u00edmite estatal viene cortado: cada parte es una fila, con ",
        "el mismo `ID`."
      ),
      geograficas_topo
    )
  )
  presas <- topo_sin_mensajes(2025, "presa_l", c("Zacatecas", "ags"))
  esperar_un_mapa(presas)
  # La presa 103 esta en las dos
  expect_identical(presas$ID, c(101L, 102L, 103L, 103L, 104L))
  expect_match(attr(presas, "fuente"), "nombre=cnit50k_(01|32)_shp[.]zip$")
  expect_length(attr(presas, "fuente"), 2)
  # Una sola no lleva ese aviso
  expect_identical(
    topo_mensajes(2025, "presa_l", "Zacatecas")[1],
    "Usando la copia local de la capa \"presa_l\" de Zacatecas (escala 1:50 000, edici\u00f3n de 2025)."
  )
})

test_that("las entidades que juntas pesan demasiado no se descargan", {
  servidor <- topo_local()
  bytes <- function(clave) {
    sum(usyv_archivos_capa(zip_indice_local(muestra(paste0("topo/cnit50k_", clave, "_shp.zip"))), "presa_l")$comprimido)
  }
  limites <- c(grande = 1024^3, excesiva = bytes("01") + bytes("32") - 1)
  local_mocked_bindings(topo_limites = function() limites)
  expect_identical(
    topo_error(2025, "presa_l", c("ags", "zac", "yuc")),
    paste0(
      "La capa \"presa_l\" de esas 2 entidades pesa 1 KB y no se descarga completa. Pide menos entidades a la vez."
    )
  )
  expect_length(list.files(file.path(tempdir(), "importinegi", "topo"), pattern = "presa_l"), 0)
  # Cuenta tambien la que ya se habia descargado
  topo_sin_mensajes(2025, "presa_l", "ags")
  expect_match(topo_error(2025, "presa_l", c("ags", "zac")), "Pide menos entidades a la vez.", fixed = TRUE)
  limites[["excesiva"]] <- limites[["excesiva"]] + 2000
  expect_identical(nrow(topo_sin_mensajes(2025, "presa_l", c("ags", "zac"))), 5L)
})

test_that("una entidad sin ning\u00fan objeto de ese tipo se dice", {
  topo_local()
  expect_error(
    sig_topo(2025, "presa_l", "yuc"),
    paste0(
      "La capa \"presa_l\" no tiene ning\u00fan objeto en Yucat\u00e1n (escala 1:50 000, edici\u00f3n de 2025): el INEGI no la ",
      "incluye en su archivo."
    ),
    fixed = TRUE
  )
  mensajes <- topo_mensajes(2025, "presa_l", c("yuc", "zac"))
  expect_identical(
    mensajes[1], "La capa \"presa_l\" no tiene ning\u00fan objeto en Yucat\u00e1n: se devuelve la de las dem\u00e1s."
  )
  presas <- topo_sin_mensajes(2025, "presa_l", c("yuc", "zac"))
  expect_identical(presas$ID, c(103L, 104L))
  expect_length(attr(presas, "fuente"), 1)
})

test_that("si el INEGI ya cambi\u00f3 los archivos por entidad a otra edici\u00f3n, la funci\u00f3n se detiene", {
  servidor <- topo_local()
  expect_match(
    topo_error(2025, "presa_l", "Colima"),
    paste0(
      "El INEGI cambi\u00f3 los archivos por entidad: los que publica ahora son de la edici\u00f3n de 2026, y pediste la de 2025. La ",
      "capa de todo el pa\u00eds sigue disponible: sig_topo(2025, \"presa_l\"). Registro consultado: "
    ),
    fixed = TRUE
  )
  # Aunque solo una de las entidades haya cambiado, y antes de descargar la capa
  antes <- descargas_sig(servidor)$solicitudes
  expect_match(topo_error(2025, "presa_l", c("ags", "col")), "son de la edici\u00f3n de 2026", fixed = TRUE)
  expect_length(list.files(file.path(tempdir(), "importinegi", "topo"), pattern = "presa_l"), 0)
  expect_lte(descargas_sig(servidor)$solicitudes - antes, 6)
  # De las curvas de nivel no hay una capa de todo el pais a la que remitir
  edicion <- topo_edicion(2025, 50000)
  fuente <- zip_fuente_local(muestra("topo/cnit50k_06_shp.zip"))
  sin_ella <- conditionMessage(expect_error(topo_comprobar_edicion(fuente, topo_capa("curva_nivel_l", edicion), edicion)))
  expect_no_match(sin_ella, "sigue disponible", fixed = TRUE)
  expect_match(topo_error(2025, "presa_l", "Morelos"), "sus metadatos no dicen de qu\u00e9 edici\u00f3n es", fixed = TRUE)
  # Ni se conserva el archivo completo, si el servidor no acepta descargar una parte
  memoria_borrar()
  atender_rango(servidor, FALSE)
  expect_match(topo_error(2025, "presa_l", "Colima"), "son de la edici\u00f3n de 2026", fixed = TRUE)
  expect_length(list.files(file.path(tempdir(), "importinegi", "topo"), pattern = "_06"), 0)
  expect_identical(topo_year_metadatos(zip_fuente_local(muestra("topo/cnit50k_01_shp.zip"))), 2025L)
})

test_that("si el archivo de la entidad mide lo que dice el registro, no hace falta leer sus metadatos", {
  servidor <- topo_local()
  archivos <- registro_paquete()$topo_entidades
  zip <- muestra(c("topo/cnit50k_01_shp.zip", "topo/cnit50k_17_shp.zip"))
  archivos$bytes[match(c("01", "17"), archivos$entidad)] <- file.size(zip)
  local_registro(topo_entidades = archivos)
  antes <- descargas_sig(servidor)$solicitudes
  # Dos de cada una: el final del zip y la capa. El indice de Aguascalientes no cabe en el tramo del final, que
  # en las pruebas es mas corto, y pide una mas
  presas <- topo_sin_mensajes(2025, "presa_l", c("Aguascalientes", "Morelos"))
  expect_equal(descargas_sig(servidor)$solicitudes - antes, 5)
  expect_identical(presas$ID, c(101:103, 106L))
})

test_that("espera entre una solicitud y otra si se piden muchas entidades", {
  # El servidor de los archivos por entidad deja de atender a quien le hace muchas seguidas. Menos de un segundo,
  # si asi lo pide la opcion
  expect_identical(topo_espera(5), 0)
  withr::local_options(importinegi.espera = NULL)
  expect_identical(topo_espera(6), 1)
  withr::local_options(importinegi.espera = 0.2)
  expect_identical(topo_espera(32), 0.2)
  tardar <- function(entidades) system.time(topo_pausa(entidades))[["elapsed"]]
  expect_lt(tardar(5), 0.1)
  expect_gte(tardar(6), 0.19)
  # Antes de buscar cada entidad, salvo la primera, y antes de descargar cada capa
  topo_local()
  archivos <- registro_paquete()$topo_entidades
  claves <- c("01", "06", "17", "31", "32")
  archivos$bytes[match(claves, archivos$entidad)] <- file.size(muestra(paste0("topo/cnit50k_", claves, "_shp.zip")))
  local_registro(topo_entidades = archivos)
  pausas <- integer()
  local_mocked_bindings(topo_pausa = function(entidades) pausas <<- c(pausas, entidades))
  # Yucatan no tiene presas
  mensajes <- topo_mensajes(2025, "presa_l", as.integer(claves))
  expect_identical(pausas, rep(c(5L, 4L), each = 4))
  buscando <- "Buscando la capa \"presa_l\" de las 5 entidades en los archivos del INEGI"
  expect_identical(mensajes[1], paste(buscando, "..."))
  # Con la copia local no hay nada que esperar
  pausas <- integer()
  presas <- topo_sin_mensajes(2025, "presa_l", c("Aguascalientes", "Zacatecas"))
  expect_identical(pausas, integer())
  expect_identical(nrow(presas), 5L)
  # Si hay que esperar, el mensaje lo dice
  unlink(dirname(topo_ruta_local("x")), recursive = TRUE)
  local_mocked_bindings(topo_espera = function(entidades) 0.01)
  expect_identical(topo_mensajes(2025, "presa_l", claves)[1], paste0(buscando, ", con una pausa entre una y otra ..."))
})

test_that("cuando los archivos por entidad pasan a otra edici\u00f3n, basta cambiar el registro", {
  servidor <- topo_local()
  archivos <- registro_paquete()$topo_entidades
  archivos$year <- 2026L
  local_registro(topo_entidades = archivos)
  presas <- topo_sin_mensajes(2026, "presa_l", "Colima")
  expect_identical(presas$ID, 105L)
  expect_match(topo_error(2025, "presa_l", "Colima"), "Por entidad est\u00e1 la de 2026: sig_topo(2026,", fixed = TRUE)
  expect_message(
    topo_claves(NULL, topo_capa("curva_nivel_l", topo_edicion(2026, 50000)), topo_edicion(2026, 50000)),
    "se descarga la capa de Aguascalientes. La de todo el pa\u00eds pesa 8.3 GB", fixed = TRUE
  )
  expect_identical(bases_importinegi("sig_topo")$cobertura[5], "nacional y por entidad")
})

# Contenido -------------------------------------------------------------------------------------------------

test_that("cada capa es un objeto sf con las columnas del INEGI, en may\u00fasculas, y sus marcas", {
  topo_local()
  presas <- topo_sin_mensajes(2026, "presa_l")
  esperar_un_mapa(presas)
  expect_named(presas, c(
    "ID", "NOM_OBJ", "CODIGO", "CALIF_POS", "CONDICION", "NOM_GEO", "NOM_CONO", "CLASE_GEO", "GEOMETRY"
  ))
  expect_identical(attr(presas, "sf_column"), "GEOMETRY")
  expect_identical(sf::st_crs(presas)$epsg, 6365L)
  # "N/D" se conserva y "N/A" pasa a NA
  expect_identical(presas$NOM_GEO, c("Plutarco El\u00edas Calles", "N/D", "El Ni\u00e1gara"))
  expect_identical(presas$NOM_CONO, c("N/D", "N/D", NA))
  expect_match(attr(presas, "fuente"), "/imagen_cartografica/1_50_000/794551207550_s[.]zip$")
  # El texto es el mismo aunque el archivo use otra codificacion
  for (year in 2023:2025) expect_identical(topo_sin_mensajes(year, "presa_l")$NOM_GEO, presas$NOM_GEO, info = year)
  # Algunas capas traen una columna de mas, que tambien se conserva
  minas <- topo_sin_mensajes(2023, "mina_p")
  expect_named(minas, c("FID", "ID", "NOM_OBJ", "CODIGO", "CALIF_POS", "NOM_GEO", "NOM_CONO", "CLASE_GEO", "GEOMETRY"))
  expect_identical(minas$NOM_GEO, c("La Ca\u00f1ada", "N/D"))
  pozos <- topo_sin_mensajes(2026, "pozo_p")
  expect_identical(pozos$TIPO, c("Agua", "Petr\u00f3leo", "Agua", "Gas"))
  a_250 <- topo_sin_mensajes(2023, "presa_l", escala = 250000)
  expect_identical(a_250$NOMBRE, c("Plutarco El\u00edas Calles", "Ninguno"))
})

test_that("avisa que la poblaci\u00f3n de una localidad se repite en cada pol\u00edgono", {
  topo_local()
  aviso <- function(n) {
    paste0(
      "No sumes `NUM_HAB`: cada pol\u00edgono trae la poblaci\u00f3n de toda su localidad, y en ", n, " se repite la de ",
      if (n == 1) "otro" else "otros", ". Un `0` no siempre significa que no viva nadie: ver ?sig_topo."
    )
  }
  # Con las tres formas de la clave: CVE_ENT desde 2025, y antes y a escala 1:250 000, CVE_EDO
  expect_identical(topo_mensajes(2026, "localidad_a")[2:3], c(aviso(1), geograficas_topo))
  expect_identical(topo_mensajes(2023, "localidad_a")[2], aviso(1))
  expect_identical(topo_mensajes(2023, "localidad_a", escala = 250000)[2], aviso(1))
  expect_identical(topo_mensajes(2025, "localidad_a", "Aguascalientes")[2], aviso(1))
  localidades <- topo_sin_mensajes(2026, "localidad_a")
  expect_null(topo_mensaje_poblacion(localidades[-2, ]))
  # Dos poligonos sin clave no son la misma localidad, y uno con 0 no repite a nadie
  sin_clave <- localidades[c(1, 6, 6, 4, 4), ]
  expect_null(topo_mensaje_poblacion(sin_clave))
  expect_identical(topo_mensaje_poblacion(localidades[c(1, 2, 2, 3), ]), aviso(2))
  # Ni en los puntos, ni en una capa sin esas columnas, ni en una sin filas
  puntos <- suppressWarnings(sf::st_centroid(localidades))
  expect_null(topo_mensaje_poblacion(puntos))
  expect_null(topo_mensaje_poblacion(topo_sin_mensajes(2026, "escuela_a")))
  expect_null(topo_mensaje_poblacion(localidades[0, ]))
})

test_that("los ejemplos de la ayuda hacen lo que dicen", {
  topo_local()
  poligonos <- topo_sin_mensajes(2026, "escuela_a")
  puntos <- topo_sin_mensajes(2026, "escuela_p")
  expect_identical(nrow(poligonos) + nrow(puntos), 5L)
  localidades <- topo_sin_mensajes(2026, "localidad_a")
  poblacion <- stats::aggregate(NUM_HAB ~ CVEGEO, data = localidades, FUN = max)
  expect_identical(nrow(poblacion), 4L)
  expect_identical(sum(poblacion$NUM_HAB), 863893L + 21407L + 1385629L)
  presas <- topo_sin_mensajes(2026, "presa_l")
  caja <- sf::st_as_sfc(sf::st_bbox(c(xmin = -102.45, ymin = 21.8, xmax = -102.25, ymax = 22.2), crs = sf::st_crs(presas)))
  expect_identical(presas[sf::st_sf(geometry = caja), ]$ID, c(101L, 102L))
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  expect_no_error(plot(sf::st_geometry(presas)))
})

# Consulta ---------------------------------------------------------------------------------------------------

test_that("bases_importinegi() lista cada edici\u00f3n con sus capas", {
  bases <- bases_importinegi("sig_topo")
  expect_identical(bases$year, c(2023L, 2023L, 2024L, 2025L, 2026L))
  expect_identical(bases$base, c("1:50 000", "1:250 000", "1:50 000", "1:50 000", "1:50 000"))
  expect_identical(bases$cobertura, c("nacional", "nacional", "nacional", "nacional y por entidad", "nacional"))
  expect_identical(lengths(strsplit(bases$tablas, ", ", fixed = TRUE)), c(93L, 66L, 95L, 95L, 95L))
  expect_equal(bases$tamano_mb, c(1616.8, 1513.1, 13135.6, 13683.8, 13163.7))
  expect_true("presa_l" %in% strsplit(bases$tablas[5], ", ", fixed = TRUE)[[1]])
})

test_that("una edici\u00f3n nueva se ofrece sin cambiar el c\u00f3digo", {
  registro <- registro_paquete()
  ultima <- function(tabla) tabla$year == 2026
  local_registro(
    topo_productos = agregar_filas(registro$topo_productos, ultima(registro$topo_productos), year = 2027L),
    topo_capas = agregar_filas(registro$topo_capas, ultima(registro$topo_capas), year = 2027L)
  )
  expect_identical(topo_capa("presa", topo_edicion(2027, 50000))$capa, "presa_l")
  expect_identical(utils::tail(bases_importinegi("sig_topo")$year, 1), 2027L)
  expect_match(topo_error(2028, "presa_l"), "2023, 2024, 2025, 2026, 2027. Son los de la escala 1:50 000", fixed = TRUE)
  # Si cambia de forma, dice que version del paquete la lee (regla D-14)
  versiones <- data.frame(funcion = "sig_topo", year = 2027L, detalle = "1:50 000", version = "99.0.0", stringsAsFactors = FALSE)
  local_registro(
    topo_productos = agregar_filas(registro$topo_productos, ultima(registro$topo_productos), year = 2027L),
    topo_capas = agregar_filas(registro$topo_capas, ultima(registro$topo_capas), year = 2027L),
    versiones = versiones[names(registro$versiones)]
  )
  expect_error(sig_topo(2027, "presa_l"), "necesita la versi\u00f3n 99.0.0 de importinegi", fixed = TRUE)
})
