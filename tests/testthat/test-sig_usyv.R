# Las muestras de fixtures/usyv las genera data-raw/muestras_usyv.R.

# Mensajes de una llamada a sig_usyv(), sin el salto de linea final.
mensajes_usyv <- function(...) {
  sub("\n$", "", testthat::capture_messages(sig_usyv(...)))
}

# Mensaje final de cada serie.
aviso_usyv <- function(serie) {
  lambert <- "C\u00f3nica Conforme de Lambert (en metros)"
  albers <- "C\u00f3nica Equivalente de Albers (en metros)"
  inicio <- "Proyecci\u00f3n cartogr\u00e1fica de la capa: "
  switch(
    serie,
    I = ,
    II = paste0(
      "El archivo declara su proyecci\u00f3n cartogr\u00e1fica en un formato que sf no reconoce. Se asign\u00f3 la que declara: ",
      lambert, ", sobre el elipsoide GRS80; el archivo no declara el datum."
    ),
    III = ,
    IV = ,
    V = ,
    VI = paste0(inicio, lambert, ", con datum ITRF92. Equivale a EPSG:6362."),
    VII = paste0(inicio, albers, "; el archivo no declara el datum."),
    VIII = paste0(inicio, albers, ", con datum ITRF92.")
  )
}

# Capas de las muestras: una o varias de cada serie.
muestras_usyv <- list(
  list(1985, "vegetacion", "I"), list(1993, "vegetacion", "II"), list(1993, "nomadismo", "II"),
  list(1993, "especies", "II"), list(1993, "cultivos", "II"), list(1993, "actividades", "II"),
  list(2002, "vegetacion", "III"), list(2002, "aspecto_matorral", "III"), list(2002, "nomadismo", "III"),
  list(2002, "cobertura_arborea", "III"),
  list(2002, "erosion", "III"), list(2002, "especies", "III"), list(2002, "actividades_pecuarias", "III"),
  list(2002, "lineas_importancia_ecologica", "III"), list(2007, "vegetacion", "IV"),
  list(2007, "actividades_pecuarias", "IV"), list(2011, "vegetacion", "V"), list(2014, "union", "VI"),
  list(2014, "vegetacion", "VI"), list(2014, "cultivos", "VI"), list(2018, "union", "VII"), list(2023, "union", "VIII")
)

# Series y capas ------------------------------------------------------------------------

test_that("el registro tiene las ocho series con su a\u00f1o base y sus capas", {
  usyv_capas <- registro_paquete()$usyv_capas
  ediciones <- usyv_ediciones()
  expect_identical(ediciones$serie, c("I", "II", "III", "IV", "V", "VI", "VII", "VIII"))
  expect_identical(ediciones$year, c(1985L, 1993L, 2002L, 2007L, 2011L, 2014L, 2018L, 2023L))
  expect_identical(ediciones[c("serie", "year")], usyv_series())
  expect_identical(unique(ediciones$formato), "shp")
  # Del catalogo del INEGI: la serie VII lleva su año base como edicion
  expect_identical(ediciones$edicion, c(1992L, 2001L, 2005L, 2009L, 2013L, 2017L, 2018L, 2026L))
  # De 206 MB a 1.2 GB
  expect_equal(round(range(ediciones$bytes) / 1024^2), c(206, 1228))
  # El tamaño de la serie II es el del servidor: el servicio dice 13.82 MB
  expect_equal(round(ediciones$bytes[2] / 1024^2, 2), 319.39)

  vocabulario <- usyv_vocabulario()
  expect_identical(nrow(vocabulario), 16L)
  expect_identical(anyDuplicated(vocabulario$capa), 0L)
  expect_identical(nrow(usyv_capas), 62L)
  expect_identical(anyDuplicated(usyv_capas[, c("year", "capa")]), 0L)
  expect_true(all(usyv_capas$capa %in% vocabulario$capa))
  por_serie <- lapply(ediciones$year, function(year) usyv_capas_edicion(year)$capa)
  temas <- setdiff(vocabulario$capa, c("union", "erosion", "actividades"))
  expect_identical(por_serie[[1]], "vegetacion")
  expect_identical(por_serie[[2]], c("vegetacion", "nomadismo", "especies", "cultivos", "actividades"))
  expect_setequal(por_serie[[3]], c(temas, "erosion"))
  expect_identical(por_serie[[4]], temas)
  expect_identical(por_serie[[5]], temas)
  expect_identical(por_serie[[6]], c("union", temas))
  expect_identical(por_serie[[7]], "union")
  expect_identical(por_serie[[8]], "union")
})

test_that("de la serie VI se ofrece la capa uni\u00f3n del Conjunto Nacional de 2017, no la de 2016", {
  usyv_productos <- registro_paquete()$usyv_productos
  usyv_capas <- registro_paquete()$usyv_capas
  # Decision del autor (24 de diciembre de 2026)
  serie <- usyv_edicion(2014)
  expect_identical(serie$clave, "889463598459")
  expect_identical(serie$edicion, 2017L)
  expect_identical(usyv_capas$archivo[usyv_capas$year == 2014 & usyv_capas$capa == "union"], "usv250s6_union")
  expect_identical(usyv_excluidos(), "889463173359")
  expect_false(any(usyv_excluidos() %in% usyv_productos$clave))
  # Quien la pide por su año recibe la explicacion
  expect_error(
    sig_usyv(2016, "union"),
    paste0(
      "`year = 2016` no est\u00e1 disponible. En 2016, el INEGI public\u00f3 aparte la capa uni\u00f3n de la serie VI, que esta ",
      "funci\u00f3n no descarga; la del Conjunto Nacional de 2017 se pide con `year = 2014` y `capa = \"union\"`."
    ),
    fixed = TRUE
  )
})

test_that("sig_usyv() exige el a\u00f1o y lista los disponibles", {
  disponibles <- paste(
    "A\u00f1os disponibles en sig_usyv(): 1985, 1993, 2002, 2007, 2011, 2014, 2018, 2023.",
    "Son los a\u00f1os base de las series I a VIII."
  )
  # La forma comun de los errores de `year`
  expect_error(sig_usyv(), paste("Falta indicar el a\u00f1o en `year` (un solo valor).", disponibles), fixed = TRUE)
  expect_error(sig_usyv(capa = "union"), "Falta indicar el a\u00f1o en `year`")
  expect_error(sig_usyv(NULL, "union"), "Falta indicar el a\u00f1o en `year`")
  expect_error(sig_usyv(NA, "union"), "Falta indicar el a\u00f1o en `year`")
  expect_error(sig_usyv(c(2014, 2018), "union"), "Falta indicar el a\u00f1o en `year` \\(un solo valor\\)")
  expect_error(sig_usyv(2020, "union"), paste("`year = 2020` no est\u00e1 disponible.", disponibles), fixed = TRUE)
  expect_error(sig_usyv("vegetacion", 2014), paste("`year = \"vegetacion\"` no es un a\u00f1o.", disponibles), fixed = TRUE)
  expect_error(sig_usyv(2018.5, "union"), "`year = 2018.5` no es un a\u00f1o.", fixed = TRUE)
  expect_error(sig_usyv(TRUE, "union"), "`year = TRUE` no es un a\u00f1o")
  # El año se puede escribir como texto
  expect_identical(usyv_edicion("2018")$serie, "VII")
  expect_identical(usyv_edicion(1985)$serie, "I")
})

test_that("un a\u00f1o de edici\u00f3n se explica con el a\u00f1o base de su serie", {
  casos <- list(
    c(1992, "I", 1985), c(2001, "II", 1993), c(2005, "III", 2002), c(2009, "IV", 2007), c(2013, "V", 2011),
    c(2017, "VI", 2014), c(2021, "VII", 2018), c(2026, "VIII", 2023)
  )
  for (caso in casos) {
    expect_error(
      sig_usyv(as.numeric(caso[1]), "union"),
      paste0(
        "`year = ", caso[1], "` no est\u00e1 disponible. En ", caso[1], ", el INEGI public\u00f3 la serie ", caso[2],
        ", que se pide con su a\u00f1o base: `year = ", caso[3], "`. A\u00f1os disponibles en sig_usyv(): 1985,"
      ),
      fixed = TRUE
    )
  }
  # Otro año no lleva la nota
  expect_identical(usyv_nota_year(2020), "")
})

test_that("el n\u00famero de una serie se explica con su a\u00f1o base", {
  for (escrito in list("VII", "vii", "serie VII", "Serie 7", 7, "7")) {
    expect_error(
      sig_usyv(escrito, "union"),
      paste0(
        "`year = ", comillas(escrito), "` no es un a\u00f1o. La serie VII se pide con su a\u00f1o base: `year = 2018`. ",
        "A\u00f1os disponibles en sig_usyv(): 1985, 1993,"
      ),
      fixed = TRUE
    )
  }
  expect_identical(usyv_year_de_serie(1), 1985L)
  expect_identical(usyv_year_de_serie("viii"), 2023L)
  # Lo que no nombra una serie sigue el error comun
  for (ajeno in list(9, 0, 99, "IX", 2018, "2018", TRUE, NULL, NA, c(1, 2), "union")) {
    expect_identical(usyv_year_de_serie(ajeno), NA_integer_)
  }
  expect_error(sig_usyv(9, "union"), "`year = 9` no es un a\u00f1o. A\u00f1os disponibles", fixed = TRUE)
})

test_that("sig_usyv() exige la capa y lista las de la serie", {
  expect_error(
    sig_usyv(2014),
    "Debes indicar la capa en `capa`. Capas de la serie VI \\(2014\\): \"union\".*, \"vegetacion\".*, \"agricultura\""
  )
  expect_error(sig_usyv(2018, NULL), "Debes indicar la capa en `capa`. Capas de la serie VII \\(2018\\): \"union\"")
  expect_error(
    sig_usyv(2014, "bosques"), "`capa = \"bosques\"` no es una opci\u00f3n v\u00e1lida. Capas de la serie VI \\(2014\\): \"union\""
  )
  expect_error(sig_usyv(2014, 3), "`capa` debe ser el nombre de una capa, entre comillas")
  expect_error(sig_usyv(2014, c("union", "vegetacion")), "Falta indicar el argumento `capa`")
  expect_error(sig_usyv(2014, NA_character_), "Falta indicar el argumento `capa`")
})

test_that("la lista de capas da el tama\u00f1o de cada una cuando se conoce", {
  usyv_capas <- registro_paquete()$usyv_capas
  expect_identical(usyv_lista_capas(2018), "\"union\" (278 MB)")
  capas <- usyv_capas
  capas$bytes[capas$year == 2018] <- NA
  local_registro(usyv_capas = capas)
  expect_identical(usyv_lista_capas(2018), "\"union\"")
})

test_that("`capa` no distingue may\u00fasculas, acentos, espacios ni guiones bajos", {
  edicion <- usyv_edicion(2014)
  expect_identical(usyv_capa("UNION", edicion), "union")
  expect_identical(usyv_capa("Uni\u00f3n", edicion), "union")
  expect_identical(usyv_capa("Vegetaci\u00f3n", edicion), "vegetacion")
  expect_identical(usyv_capa(" altura vegetacion ", edicion), "altura_vegetacion")
  expect_identical(usyv_capa("Sitios importancia ecol\u00f3gica", edicion), "sitios_importancia_ecologica")
  for (serie in usyv_ediciones()$year) {
    for (capa in usyv_capas_edicion(serie)$capa) {
      expect_identical(usyv_capa(capa, usyv_edicion(serie)), capa, info = paste(serie, capa))
    }
  }
})

test_that("una capa que no existe en la serie se explica", {
  usyv_capas <- registro_paquete()$usyv_capas
  expect_error(
    sig_usyv(2018, "vegetacion"),
    "La serie VII \\(2018\\) no tiene la capa \"vegetacion\", que el INEGI publica en las series I a VI. Capas de esa serie: \"union\""
  )
  expect_error(sig_usyv(2018, "vegetacion"), "bases_importinegi\\(\"sig_usyv\"\\) lista las capas de todas las series[.]$")
  expect_error(sig_usyv(2011, "union"), "que el INEGI publica en las series VI a VIII[.]")
  expect_error(sig_usyv(2007, "erosion"), "que el INEGI publica en la serie III[.]")
  expect_error(sig_usyv(1985, "agricultura"), "que el INEGI publica en las series III a VI[.]")
  # Las actividades pecuarias y forestales estan juntas solo en la serie II
  for (capa in c("actividades_pecuarias", "actividades_forestales")) {
    expect_error(
      sig_usyv(1993, capa),
      "En la serie II (1993), el INEGI publica juntas las actividades pecuarias y las forestales: usa `capa = \"actividades\"`.",
      fixed = TRUE
    )
  }
  expect_error(
    sig_usyv(2014, "actividades"),
    paste0(
      "En la serie VI (2014), el INEGI publica por separado las actividades pecuarias y las forestales: usa ",
      "`capa = \"actividades_pecuarias\"` o `capa = \"actividades_forestales\"`."
    ),
    fixed = TRUE
  )
  expect_error(sig_usyv(2018, "actividades"), "que el INEGI publica en la serie II[.]")
  # Series que no son seguidas
  capas <- usyv_capas[!(usyv_capas$year %in% c(1993, 2007) & usyv_capas$capa == "vegetacion"), ]
  local_registro(usyv_capas = capas)
  expect_identical(usyv_series_con("vegetacion"), "las series I, III, V y VI")
  capas <- capas[!(capas$year %in% c(2011, 2014) & capas$capa == "vegetacion"), ]
  local_registro(usyv_capas = capas)
  expect_identical(usyv_series_con("vegetacion"), "las series I y III")
})

test_that("bases_importinegi() lista las series de Uso del Suelo y Vegetaci\u00f3n", {
  usyv <- bases_importinegi("sig_usyv")
  expect_identical(nrow(usyv), 8L)
  expect_identical(usyv$year, usyv_series()$year)
  expect_identical(usyv$base, paste("serie", c("I", "II", "III", "IV", "V", "VI", "VII", "VIII")))
  expect_identical(unique(usyv$proyecto), "sig_usyv")
  expect_true(all(is.na(usyv$modulo)))
  expect_identical(unique(usyv$cobertura), "nacional")
  expect_identical(unique(usyv$formato), "shp")
  expect_equal(usyv$tamano_mb, c(205.7, 319.4, 1227.6, 1008.6, 848, 1053.8, 293.5, 589.6))
  for (i in seq_len(nrow(usyv))) {
    expect_match(usyv$descripcion[i], paste0("Serie ", usyv_series()$serie[i], ". "), fixed = TRUE)
    # `tablas` son las capas, como se escriben en `capa`
    for (capa in strsplit(usyv$tablas[i], ", ", fixed = TRUE)[[1]]) {
      expect_identical(usyv_capa(capa, usyv_edicion(usyv$year[i])), capa, info = paste(usyv$year[i], capa))
    }
  }
  expect_identical(usyv$tablas[usyv$year == 2023], "union")
  expect_identical(bases_importinegi("usyv"), usyv)
  # Va despues de la Red Nacional de Caminos
  proyectos <- unique(bases_importinegi()$proyecto)
  expect_identical(proyectos[match("sig_rnc", proyectos) + 0:1], c("sig_rnc", "sig_usyv"))
})

# Descarga por capa -------------------------------------------------------------------------

test_that("descarga solo los archivos de la capa pedida", {
  servidor <- usyv_local()
  local_mocked_bindings(zip_tamano_cola = function() 1500)
  producto <- muestra("usyv/producto_702825007022_s.zip")
  indice <- zip_indice_local(producto)
  partes <- indice[grepl("us250s3v[.]", indice$nombre), ]
  expect_identical(nrow(partes), 4L)
  antes <- descargas_sig(servidor)
  mensajes <- testthat::capture_messages(vegetacion <- sig_usyv(2002, "vegetacion"))
  despues <- descargas_sig(servidor)
  esperar_un_mapa(vegetacion)
  expect_match(
    mensajes[1],
    "Descargando la capa \"vegetacion\" de Uso del Suelo y Vegetaci\u00f3n, serie III \\(1 KB; es una parte de 702825007022_s[.]zip\\)"
  )
  expect_length(mensajes, 2)
  # El indice, en dos solicitudes porque aqui no cabe en la primera, y los
  # archivos de la capa, que son contiguos. Nunca el producto completo.
  expect_lte(despues$solicitudes - antes$solicitudes, 3)
  expect_lt(despues$bytes - antes$bytes, file.size(producto))
  # La capa, como la publica el INEGI
  expect_identical(names(vegetacion), c("CLAVE", "TIP_INFO", "TIP_ECOV", "TIP_VEG", "DESVEG", "FASE_VS", "GEOMETRY"))
  expect_identical(attr(vegetacion, "sf_column"), "GEOMETRY")
  expect_identical(vegetacion$CLAVE, c("BP", "MX", "PI"))
  expect_s3_class(sf::st_geometry(vegetacion), "sfc_POLYGON")
  expect_match(attr(vegetacion, "fuente"), "/tematicas/uso_suelo/1_250_000/serie_III/702825007022_s[.]zip$")
  # Las coordenadas son las del archivo: no se transforman
  expect_equal(as.numeric(sf::st_bbox(vegetacion)), c(2400000, 1100000, 2460000, 1120000))

  # Otra capa de la misma serie: el indice ya se tiene
  erosion <- suppressMessages(sig_usyv(2002, "erosion"))
  esperar_un_mapa(erosion)
  expect_identical(descargas_sig(servidor)$solicitudes, despues$solicitudes + 1)
})

test_that("los archivos de una capa pueden no ocupar un solo tramo del zip", {
  servidor <- usyv_local()
  indice <- zip_indice_local(muestra("usyv/producto_889463598459_s.zip"))
  # La serie VI trae otros archivos entre los de la capa union
  ajenos <- indice[grepl("usv250s6_union[.](sbn|sbx|shp[.]xml)$", indice$nombre), ]
  expect_identical(nrow(ajenos), 3L)
  partes <- usyv_archivos_capa(indice, "usv250s6_union")
  expect_setequal(partes$extension, c("cpg", "dbf", "prj", "shp", "shx"))
  capa <- suppressMessages(sig_usyv(2014, "union"))
  esperar_un_mapa(capa)
  expect_identical(names(capa), c("OBJECTID", "CVE_UNION", "DESCRIPCIO", "GEOMETRY"))
  copia <- file.path(tempdir(), "importinegi", "usyv", "usyv_2014_union.zip")
  expect_setequal(utils::unzip(copia, list = TRUE)$Name, paste0("union.", c("cpg", "dbf", "prj", "shp", "shx")))
})

test_that("la capa descargada se conserva durante la sesi\u00f3n", {
  servidor <- usyv_local()
  primera <- suppressMessages(sig_usyv(2018, "union"))
  antes <- descargas_sig(servidor)$solicitudes
  expect_identical(
    mensajes_usyv(2018, "union"), c("Usando la copia local de la capa \"union\" de 2018.", aviso_usyv("VII"))
  )
  expect_identical(suppressMessages(sig_usyv(2018, "Uni\u00f3n")), primera)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
  # No quedan archivos sueltos en la carpeta temporal
  expect_length(list.files(tempdir(), pattern = "[.]tramo$"), 0)
  expect_identical(list.files(file.path(tempdir(), "importinegi", "usyv")), "usyv_2018_union.zip")
})

test_that("con importinegi.cache = TRUE las capas se conservan entre sesiones", {
  servidor <- usyv_local()
  carpeta <- withr::local_tempdir()
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = carpeta)
  expect_identical(usyv_ruta_local("x.zip"), file.path(carpeta, "usyv", "x.zip"))
  capa <- suppressMessages(sig_usyv(2023, "union"))
  expect_true(es_zip(file.path(carpeta, "usyv", "usyv_2023_union.zip")))
  # En otra sesion no hay nada en la memoria, y no hace falta el servidor
  memoria_borrar()
  antes <- descargas_sig(servidor)$solicitudes
  suppressMessages(
    expect_message(otra <- sig_usyv(2023, "union"), "Usando la copia local de la capa \"union\" de 2023")
  )
  expect_identical(otra, capa)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
})

test_that("un producto incompleto o con otra forma se reporta", {
  servidor <- usyv_local()
  # Una capa del registro que la muestra no trae
  expect_error(
    suppressMessages(sig_usyv(2007, "agricultura")),
    "702825007023_s[.]zip no tiene la estructura esperada: no contiene la capa \"agricultura\""
  )
  # Una capa sin uno de sus archivos
  archivos <- usyv_archivos_capa
  local_mocked_bindings(usyv_archivos_capa = function(indice, archivo) {
    partes <- archivos(indice, archivo)
    partes[partes$extension != "shx", ]
  })
  expect_error(suppressMessages(sig_usyv(2007, "vegetacion")), "no contiene completa la capa \"vegetacion\"")
})

test_that("un producto que el INEGI ya no publica se reporta", {
  usyv_productos <- registro_paquete()$usyv_productos
  servidor <- usyv_local()
  productos <- usyv_productos
  productos$ruta[productos$year == 2018] <- sub("889463842781", "000000000000", productos$ruta[productos$year == 2018])
  local_registro(usyv_productos = productos)
  expect_error(suppressMessages(sig_usyv(2018, "union")), "El INEGI no tiene publicado el archivo .*000000000000_s[.]zip")
})

test_that("una copia da\u00f1ada no se conserva", {
  servidor <- usyv_local()
  suppressMessages(sig_usyv(2018, "union"))
  copia <- file.path(tempdir(), "importinegi", "usyv", "usyv_2018_union.zip")
  # Se trunca el DBF dentro de la copia: el zip sigue siendo valido, pero su
  # contenido no se puede extraer completo
  fuente <- zip_fuente_local(muestra("usyv/producto_889463842781_s.zip"))
  partes <- usyv_ubicar(fuente, 2018, "union")
  partes$comprimido[partes$extension == "dbf"] <- partes$comprimido[partes$extension == "dbf"] - 30
  zip_fuente_empacar(fuente, partes, paste0("union.", partes$extension), copia)
  expect_error(
    suppressMessages(sig_usyv(2018, "union")),
    "La capa \"union\" de 2018 lleg\u00f3 incompleta o da\u00f1ada \\(.*\\)[.] Intenta de nuevo[.]"
  )
  expect_false(file.exists(copia))
  # La siguiente llamada la descarga otra vez
  suppressMessages(expect_message(capa <- sig_usyv(2018, "union"), "Descargando la capa \"union\""))
  esperar_un_mapa(capa)
})

test_that("avisa antes de las descargas de m\u00e1s de 50 MB, con el tama\u00f1o que da el \u00edndice", {
  servidor <- usyv_local()
  local_mocked_bindings(rnc_limite_aviso = function() 100)
  mensajes <- mensajes_usyv(2023, "union")
  expect_identical(
    mensajes[1],
    paste(
      "La capa \"union\" de 2023 pesa 1 KB y ocupa 4 KB en el disco mientras se lee: la descarga y la lectura pueden",
      "tardar varios minutos."
    )
  )
  expect_match(mensajes[2], "^Descargando la capa \"union\" de Uso del Suelo y Vegetaci\u00f3n, serie VIII")
  # Con la capa ya descargada no hay aviso
  expect_false(any(grepl("en el disco mientras se lee", mensajes_usyv(2023, "union"))))
  # Tampoco debajo del limite
  local_mocked_bindings(rnc_limite_aviso = function() 50 * 1024^2)
  expect_match(mensajes_usyv(2014, "union")[1], "^Descargando la capa")
})

test_that("si el servidor no permite descargar una parte, se descarga el producto completo", {
  servidor <- usyv_local()
  atender_rango(servidor, FALSE)
  producto <- muestra("usyv/producto_889463598459_s.zip")
  antes <- descargas_sig(servidor)
  mensajes <- testthat::capture_messages(capa <- sig_usyv(2014, "union"))
  despues <- descargas_sig(servidor)
  esperar_un_mapa(capa)
  expect_match(
    mensajes[1],
    "El servidor del INEGI no permiti\u00f3 descargar solo la capa: se descarg\u00f3 el archivo completo de la serie VI \\(5 KB\\), que se conserva durante la sesi\u00f3n de R"
  )
  # Una sola descarga, del producto completo
  expect_identical(despues$solicitudes - antes$solicitudes, 1)
  expect_identical(despues$bytes - antes$bytes, file.size(producto))
  completo <- file.path(tempdir(), "importinegi", "usyv", "889463598459_s.zip")
  expect_identical(unname(tools::md5sum(completo)), unname(tools::md5sum(producto)))
  # Las demas capas de la serie salen de esa copia, sin otra descarga
  mensajes <- testthat::capture_messages(cultivos <- sig_usyv(2014, "cultivos"))
  expect_match(mensajes[1], "Usando la copia local de 889463598459_s[.]zip")
  expect_identical(descargas_sig(servidor)$solicitudes, despues$solicitudes)
  # El resultado es el mismo que con la descarga por capa
  atender_rango(servidor, TRUE)
  unlink(file.path(tempdir(), "importinegi", "usyv"), recursive = TRUE)
  memoria_borrar()
  expect_identical(suppressMessages(sig_usyv(2014, "union")), capa)
  expect_identical(suppressMessages(sig_usyv(2014, "cultivos")), cultivos)
  expect_false(file.exists(completo))
})

# Contenido ----------------------------------------------------------------------------------

test_that("sig_usyv() devuelve siempre una sola capa, con los nombres en may\u00fasculas y su proyecci\u00f3n", {
  servidor <- usyv_local()
  for (caso in muestras_usyv) {
    etiqueta <- paste(caso[[1]], caso[[2]])
    mensajes <- testthat::capture_messages(capa <- sig_usyv(caso[[1]], caso[[2]]))
    esperar_un_mapa(capa)
    expect_gt(nrow(capa), 0, label = etiqueta)
    expect_identical(names(capa), toupper(names(capa)), info = etiqueta)
    expect_identical(names(capa)[ncol(capa)], "GEOMETRY", info = etiqueta)
    expect_match(attr(capa, "fuente"), "/geografia/tematicas/uso_suelo/.*_s[.]zip$", info = etiqueta)
    # Un solo mensaje describe la proyeccion
    expect_identical(sub("\n$", "", mensajes[length(mensajes)]), aviso_usyv(caso[[3]]), info = etiqueta)
    expect_identical(sum(grepl("proyecci\u00f3n cartogr\u00e1fica", mensajes, ignore.case = TRUE)), 1L, info = etiqueta)
    parametros <- crs_parametros(sf::st_crs(capa))
    expect_identical(parametros$proj, if (caso[[3]] %in% c("VII", "VIII")) "aea" else "lcc", info = etiqueta)
    expect_identical(parametros$x_0, "2500000", info = etiqueta)
    # El texto es UTF-8 valido
    texto <- sf::st_drop_geometry(capa)
    texto <- texto[vapply(texto, is.character, logical(1))]
    expect_true(all(vapply(texto, function(x) all(validUTF8(x[!is.na(x)])), logical(1))), info = etiqueta)
  }
  # El aviso es un mensaje: se puede omitir
  expect_silent(suppressMessages(sig_usyv(2018, "union")))
})

test_that("las capas son pol\u00edgonos, puntos o l\u00edneas", {
  servidor <- usyv_local()
  tipo <- function(year, capa) as.character(unique(sf::st_geometry_type(suppressMessages(sig_usyv(year, capa)))))
  expect_identical(tipo(2014, "union"), "POLYGON")
  expect_identical(tipo(2014, "cultivos"), "POINT")
  expect_identical(tipo(2002, "lineas_importancia_ecologica"), "LINESTRING")
  # La letra "a" del INEGI son puntos en la serie II y poligonos desde la III
  expect_identical(tipo(1993, "actividades"), "POINT")
  expect_identical(tipo(2002, "aspecto_matorral"), "POLYGON")
})

test_that("los nombres mezclados de la serie VIII quedan en may\u00fasculas", {
  servidor <- usyv_local()
  capa <- suppressMessages(sig_usyv(2023, "union"))
  expect_identical(
    names(capa),
    c("CVE_UNION", "TIP_INFO", "TIP_ECOV", "TIP_VEG", "FASE_VS", "TIP_CUL1", "DESC_", "CVE_NOM", "CVE_EST", "ASPECTO", "GEOMETRY")
  )
  # La capa sigue sirviendo con sf: se filtra, se elige una columna y se combina
  expect_identical(nrow(capa[capa$CVE_UNION == "TA", ]), 1L)
  expect_identical(names(capa["TIP_VEG"]), c("TIP_VEG", "GEOMETRY"))
  expect_identical(nrow(rbind(capa, capa)), 6L)
  expect_identical(names(sf::st_drop_geometry(capa)), setdiff(names(capa), "GEOMETRY"))
})

test_that("un campo repetido en el archivo se devuelve con otro nombre", {
  servidor <- usyv_local()
  cobertura <- suppressMessages(sig_usyv(2002, "cobertura_arborea"))
  expect_identical(names(cobertura), c("US250S3D_", "US250S3D_O", "US250S3D_O.1", "COB_ARB", "GEOMETRY"))
  expect_equal(cobertura$US250S3D_O, c(11, 12))
  expect_equal(cobertura$US250S3D_O.1, c(21, 22))
})

test_that("\"No aplicable\", \"No aplica\", \"N/A\" y \"NULL\" se devuelven como NA; las dem\u00e1s marcas se conservan", {
  servidor <- usyv_local()
  expect_identical(usyv_marcas(), c("N/A", "NO APLICA", "NO APLICABLE"))
  vegetacion <- suppressMessages(sig_usyv(2014, "vegetacion"))
  # Con mayusculas o minusculas
  expect_identical(vegetacion$TIP_ECOV, c("Bosque de coniferas", NA, NA))
  # "No disponible" y "Ninguno" se conservan
  expect_identical(vegetacion$DESVEG, c("Primario", "No disponible", NA))
  expect_identical(vegetacion$FASE_VS, c("Ninguno", "Arbustiva", NA))
  capa <- suppressMessages(sig_usyv(2023, "union"))
  expect_identical(capa$ASPECTO, c(NA, NA, "Subinerme"))
  expect_true(all(is.na(capa$DESC_)))
  expect_identical(capa$CVE_NOM, c(NA, NA, "TN"))
  expect_identical(capa$TIP_CUL1, c(NA, "Anual", NA))
  expect_identical(suppressMessages(sig_usyv(2002, "erosion"))$GRADO, c("Fuerte", NA))
  antigua <- suppressMessages(sig_usyv(1985, "vegetacion"))
  expect_identical(antigua$VEG_SEC, c(NA, "NINGUNA", "ARBUSTIVA"))
  # `ENTIDAD` es la clase del poligono, no la entidad federativa
  expect_identical(antigua$ENTIDAD, c("BOSQUE", "AREA AGRICOLA", "SELVA"))
  # Las marcas de sig_mg() y sig_rnc() no cambian
  expect_identical(marcas_no_aplica(), c("N/A", "NO APLICA"))
})

test_that("el texto se lee bien en todas las codificaciones de las series", {
  servidor <- usyv_local()
  # Serie II: Latin-1, con la pagina de codigos 0x57
  expect_identical(suppressMessages(sig_usyv(1993, "cultivos"))$CULTIVO, c("Ma\u00edz", "Ca\u00f1a de az\u00facar", "Frijol"))
  expect_identical(suppressMessages(sig_usyv(1993, "especies"))$ESPECIE, c("Encino ro\u00f1oso", "Pi\u00f1\u00f3n"))
  # Serie V: Latin-1, con la pagina 0x59
  expect_identical(
    suppressMessages(sig_usyv(2011, "vegetacion"))$TIP_VEG,
    c("Bosque de oyamel", "Matorral xer\u00f3filo", "Vegetaci\u00f3n hal\u00f3fila")
  )
  # Serie VI en adelante: UTF-8, con .cpg
  capa <- suppressMessages(sig_usyv(2014, "union"))
  expect_identical(capa$DESCRIPCIO[2], "Vegetaci\u00f3n secundaria arbustiva de bosque de pino")
  expect_identical(Encoding(capa$DESCRIPCIO[2]), "UTF-8")
  # Serie IV: declara una pagina de codigos de DOS, pero su texto es ASCII
  pecuarias <- suppressMessages(sig_usyv(2007, "actividades_pecuarias"))
  expect_identical(pecuarias$GANADO, c("Bovino", "Ovino"))
  # El nombre de la columna es el del INEGI
  expect_true("LOGITUD" %in% names(pecuarias))
})

test_that("la coma decimal de los campos num\u00e9ricos se lee como punto", {
  servidor <- usyv_local()
  expect_no_warning(nomadismo <- suppressMessages(sig_usyv(2002, "nomadismo")))
  expect_identical(nomadismo$AREA, c(2.08e11, 171213.53, 10140180))
  expect_identical(nomadismo$NOMA_ID, c(2, 25439, NA))
  # Las comas del texto no cambian
  expect_identical(nomadismo$NOMA_AGR, c("Nomadismo agricola, apreciable", NA, NA))
  # Leido con sf, el archivo da otros numeros
  carpeta <- withr::local_tempdir()
  utils::unzip(file.path(tempdir(), "importinegi", "usyv", "usyv_2002_nomadismo.zip"), exdir = carpeta)
  leer <- function() suppressWarnings(sf::st_read(file.path(carpeta, "nomadismo.shp"), quiet = TRUE))
  expect_identical(leer()$AREA, c(2, 171213, 10140180))
  # Solo se toca el archivo que las trae, y una sola vez
  dbf <- file.path(carpeta, "nomadismo.dbf")
  antes <- readBin(dbf, "raw", file.size(dbf))
  expect_true(dbf_coma_decimal(dbf))
  despues <- readBin(dbf, "raw", file.size(dbf))
  expect_length(despues, length(antes))
  expect_true(all(antes[antes != despues] == charToRaw(",")) && all(despues[antes != despues] == charToRaw(".")))
  expect_identical(sum(antes != despues), 5L)
  expect_false(dbf_coma_decimal(dbf))
  expect_identical(leer()$AREA, c(2.08e11, 171213.53, 10140180))
  # Un archivo sin campos numericos, o que no es un DBF, queda igual
  suppressMessages(sig_usyv(2002, "vegetacion"))
  utils::unzip(file.path(tempdir(), "importinegi", "usyv", "usyv_2002_vegetacion.zip"), exdir = carpeta)
  otro <- file.path(carpeta, "vegetacion.dbf")
  antes <- tools::md5sum(otro)
  expect_false(dbf_coma_decimal(otro))
  expect_identical(tools::md5sum(otro), antes)
  corto <- file.path(carpeta, "corto.dbf")
  writeBin(as.raw(1:9), corto)
  expect_false(dbf_coma_decimal(corto))
})

test_that("los puntos sin coordenadas v\u00e1lidas quedan con la geometr\u00eda vac\u00eda y se avisa cu\u00e1ntos son", {
  servidor <- usyv_local()
  mensajes <- mensajes_usyv(2002, "especies")
  expect_length(mensajes, 3)
  expect_identical(
    mensajes[2],
    paste0(
      "2 de los 5 puntos de la capa no tienen coordenadas v\u00e1lidas en el archivo del INEGI: se conservan con sus ",
      "datos y con la geometr\u00eda vac\u00eda."
    )
  )
  especies <- suppressMessages(sig_usyv(2002, "especies"))
  expect_identical(sf::st_is_empty(especies), c(FALSE, FALSE, TRUE, TRUE, FALSE))
  # Con sus datos, y los demas puntos en su lugar
  expect_identical(especies$ESPECIE1, c("57.6", "73", "242.2", "272.37", "3"))
  expect_equal(unname(sf::st_coordinates(especies[c(1, 2, 5), ])[, "X"]), 2400000 + c(1, 2, 5) * 5000)
  expect_identical(names(especies), c("CLAVE_CONJ", "ESPECIE1", "PTOVERIF", "LONGITUD", "GEOMETRY"))
  expect_identical(attr(especies, "sf_column"), "GEOMETRY")
  expect_match(attr(especies, "fuente"), "serie_III/702825007022_s[.]zip$")
  # La capa se dibuja, se transforma y se guarda. Leido con sf, el archivo no
  expect_equal(as.numeric(sf::st_bbox(especies)), c(2405000, 1110000, 2425000, 1110000))
  dibujar <- function(capa) {
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    plot(sf::st_geometry(capa))
  }
  expect_no_error(dibujar(especies))
  expect_true(all(is.finite(sf::st_bbox(sf::st_transform(especies, 4326)))))
  carpeta <- withr::local_tempdir()
  sf::st_write(especies, file.path(carpeta, "salida.shp"), quiet = TRUE)
  expect_identical(sum(sf::st_is_empty(sf::st_read(file.path(carpeta, "salida.shp"), quiet = TRUE))), 2L)
  utils::unzip(file.path(tempdir(), "importinegi", "usyv", "usyv_2002_especies.zip"), exdir = carpeta)
  cruda <- sf::st_read(file.path(carpeta, "especies.shp"), quiet = TRUE)
  expect_false(all(is.finite(sf::st_bbox(cruda))))
  expect_error(dibujar(cruda))
})

test_that("las dem\u00e1s capas conservan la geometr\u00eda del archivo", {
  usyv_local()
  # Sin avisos, y sin tocar el objeto
  capa <- suppressMessages(sig_usyv(2014, "cultivos"))
  expect_message(igual <- usyv_vaciar_puntos(capa), NA)
  expect_identical(igual, capa)
  union <- suppressMessages(sig_usyv(2018, "union"))
  expect_message(igual <- usyv_vaciar_puntos(union), NA)
  expect_identical(igual, union)
  # Un punto que ya venia vacio no se cuenta
  capa <- sf::st_sf(A = 1:2, GEOMETRY = sf::st_sfc(sf::st_point(c(1, 2)), sf::st_point(), crs = 6362))
  expect_message(igual <- usyv_vaciar_puntos(capa), NA)
  expect_identical(igual, capa)
  vacios <- sf::st_sf(A = 1L, GEOMETRY = sf::st_sfc(sf::st_point(), crs = 6362))
  expect_message(igual <- usyv_vaciar_puntos(vacios), NA)
  expect_identical(igual, vacios)
  # Uno solo, y en una capa grande
  capa <- sf::st_sf(A = 1:1200, GEOMETRY = sf::st_sfc(c(rep(list(sf::st_point(c(1, 2))), 1199), list(sf::st_point(c(3, -Inf)))), crs = 6362))
  expect_message(
    sin_uno <- usyv_vaciar_puntos(capa),
    "^1 de los 1,200 puntos de la capa no tiene coordenadas v\u00e1lidas en el archivo del INEGI: se conserva con sus datos"
  )
  expect_identical(which(sf::st_is_empty(sin_uno)), 1200L)
  expect_identical(sf::st_crs(sin_uno), sf::st_crs(capa))
})

# Proyeccion cartografica -----------------------------------------------------------------------

test_that("en las series I y II se asigna la proyecci\u00f3n que declara el archivo", {
  servidor <- usyv_local()
  capa <- suppressMessages(sig_usyv(1985, "vegetacion"))
  crs <- sf::st_crs(capa)
  expect_false(is.na(crs))
  # Los parametros de la proyeccion del INEGI, sin datum
  expect_true(crs_es_ccl_inegi(crs_parametros(crs)))
  expect_identical(crs_datum(crs), NA_character_)
  # Las coordenadas no cambian
  expect_equal(as.numeric(sf::st_bbox(capa)), c(2400000, 1100000, 2460000, 1120000))
  # Leido con sf, el archivo queda sin proyeccion
  carpeta <- withr::local_tempdir()
  utils::unzip(file.path(tempdir(), "importinegi", "usyv", "usyv_1985_vegetacion.zip"), exdir = carpeta)
  expect_true(is.na(sf::st_crs(sf::st_read(file.path(carpeta, "vegetacion.shp"), quiet = TRUE))))
  # Se puede transformar, y cae en Mexico
  geograficas <- sf::st_bbox(sf::st_transform(capa, 4326))
  expect_true(geograficas[["xmin"]] > -103.2 && geograficas[["xmax"]] < -102)
  expect_true(geograficas[["ymin"]] > 21 && geograficas[["ymax"]] < 23)
})

test_that("una capa sin proyecci\u00f3n declarada se devuelve sin ella, con un aviso", {
  servidor <- usyv_local()
  local_mocked_bindings(crs_texto_proj = function(prj) NULL)
  mensajes <- testthat::capture_messages(capa <- sig_usyv(1985, "vegetacion"))
  esperar_un_mapa(capa)
  expect_true(is.na(sf::st_crs(capa)))
  expect_match(
    mensajes[length(mensajes)],
    "no declara la proyecci\u00f3n cartogr\u00e1fica de esta capa: se devuelve sin ella. La secci\u00f3n \"Proyecci\u00f3n cartogr\u00e1fica\" de [?]sig_usyv"
  )
})

test_that("Lambert y Albers no son intercambiables: hay que transformar", {
  servidor <- usyv_local()
  de_2014 <- suppressMessages(sig_usyv(2014, "union"))
  de_2018 <- suppressMessages(sig_usyv(2018, "union"))
  # El primer cuadro tiene las mismas coordenadas en las dos muestras
  esquina <- function(capa) sf::st_coordinates(capa)[1, c("X", "Y")]
  expect_equal(esquina(de_2014), esquina(de_2018))
  transformada <- sf::st_transform(de_2014, sf::st_crs(de_2018))
  expect_identical(sf::st_crs(transformada), sf::st_crs(de_2018))
  expect_gt(max(abs(esquina(transformada) - esquina(de_2018))), 1000)
})

test_that("los pol\u00edgonos que tocan una entidad se eligen como en los ejemplos, sin otros paquetes", {
  usyv_local()
  usos <- suppressMessages(sig_usyv(2018, "union"))
  # Una "entidad" con la proyeccion de sig_mg() sobre el primer poligono
  zona <- sf::st_transform(sf::st_buffer(sf::st_centroid(sf::st_geometry(usos)[1]), 500), 6372)
  zona <- sf::st_sf(NOMGEO = "Colima", geometry = zona)
  # Sin transformarla, sf no las compara
  expect_error(usos[zona, ], "st_crs")
  zona <- sf::st_transform(zona, sf::st_crs(usos))
  tocan <- usos[zona, ]
  expect_s3_class(tocan, "sf")
  expect_identical(tocan$CLAVE, usos$CLAVE[1])
  # La seleccion de los ejemplos es la de sf: no necesita dplyr, como st_filter()
  ayuda <- paste(deparse(body(getS3method("[", "sf", envir = asNamespace("sf")))), collapse = "\n")
  expect_false(grepl("dplyr", ayuda, fixed = TRUE))
})
