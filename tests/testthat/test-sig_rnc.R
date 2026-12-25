# Las muestras de fixtures/rnc las genera data-raw/muestras_rnc.R.

# Mensajes de una llamada a sig_rnc(), sin el salto de linea final.
mensajes_rnc <- function(...) {
  sub("\n$", "", testthat::capture_messages(sig_rnc(...)))
}

aviso_rnc <- paste(
  "La capa no tiene proyecci\u00f3n cartogr\u00e1fica: sus coordenadas son geogr\u00e1ficas (longitud y latitud, en grados),",
  "con datum ITRF2008. Equivale a EPSG:6365."
)

# Ediciones y capas ---------------------------------------------------------------------

test_that("el registro tiene las 13 ediciones de la Red Nacional de Caminos y sus capas", {
  rnc_capas <- registro_paquete()$rnc_capas
  ediciones <- rnc_ediciones()
  expect_identical(ediciones$year, 2014:2026)
  expect_identical(ediciones$formato, rep(c("shp", "gpkg"), c(11L, 2L)))
  expect_identical(ediciones$titulo, paste("Red Nacional de Caminos. RNC.", 2014:2026))
  expect_true(all(grepl("^/contenidos/productos/.*/geografia/caminos/.*[.]zip$", ediciones$ruta)))
  expect_identical(anyDuplicated(ediciones$clave), 0L)
  # De 152 a 910 MB
  expect_equal(round(range(ediciones$bytes) / 1024^2), c(152, 1127))

  vocabulario <- rnc_vocabulario()
  expect_identical(nrow(vocabulario), 13L)
  expect_identical(vocabulario$capa[vocabulario$tabla], c("tarifas", "tred_localidad", "tred_sitio_de_interes"))
  # Trece capas por edicion; doce en 2014, que no tiene tred_localidad
  expect_identical(nrow(rnc_capas), 168L)
  expect_true(all(rnc_capas$capa %in% vocabulario$capa))
  expect_identical(anyDuplicated(rnc_capas[, c("year", "capa")]), 0L)
  for (year in 2015:2026) {
    expect_identical(rnc_capas_edicion(year)$capa, vocabulario$capa, info = year)
  }
  expect_identical(rnc_capas_edicion(2014)$capa, setdiff(vocabulario$capa, "tred_localidad"))
  # El tamaño de cada capa se conoce en las ediciones en shapefile; en el
  # GeoPackage todas las capas estan en un solo archivo
  shp <- rnc_capas[rnc_capas$year <= 2024, ]
  expect_false(anyNA(shp$bytes))
  expect_true(all(shp$bytes > 0 & shp$bytes_sin_comprimir >= shp$bytes))
  expect_true(all(is.na(rnc_capas$bytes[rnc_capas$year >= 2025])))
  # La red vial es casi todo el producto: entre 79 % y 89 %
  vial <- shp$bytes[shp$capa == "red_vial"] / ediciones$bytes[match(shp$year[shp$capa == "red_vial"], ediciones$year)]
  expect_true(all(vial > 0.78 & vial < 0.9))
  # Ninguna otra capa pasa de 54 MB
  expect_lt(max(shp$bytes[shp$capa != "red_vial"]), 54 * 1024^2)
  # Las capas de una edicion suman menos que su producto
  for (year in 2014:2024) {
    expect_lt(sum(shp$bytes[shp$year == year]), ediciones$bytes[ediciones$year == year])
  }
})

test_that("sig_rnc() exige el a\u00f1o y lista los disponibles", {
  disponibles <- "A\u00f1os disponibles en sig_rnc(): 2014, 2015, 2016, 2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024, 2025, 2026."
  # La forma comun de los errores de `year`
  expect_error(sig_rnc(), paste("Falta indicar el a\u00f1o en `year` (un solo valor).", disponibles), fixed = TRUE)
  expect_error(sig_rnc(capa = "puente"), "Falta indicar el a\u00f1o en `year`")
  expect_error(sig_rnc(NULL, "puente"), "Falta indicar el a\u00f1o en `year`")
  expect_error(sig_rnc(2013, "puente"), paste("`year = 2013` no est\u00e1 disponible.", disponibles), fixed = TRUE)
  expect_error(sig_rnc(2027, "puente"), "`year = 2027` no est\u00e1 disponible")
  expect_error(sig_rnc("dos mil", "puente"), paste("`year = \"dos mil\"` no es un a\u00f1o.", disponibles), fixed = TRUE)
  # Un año con decimales no se trunca
  expect_error(sig_rnc(2024.5, "puente"), "`year = 2024.5` no es un a\u00f1o.", fixed = TRUE)
  expect_error(sig_rnc(c(2023, 2024), "puente"), "Falta indicar el a\u00f1o en `year` \\(un solo valor\\)")
  expect_error(sig_rnc(NA, "puente"), "Falta indicar el a\u00f1o en `year`")
  # El año se puede escribir como texto
  expect_identical(rnc_edicion("2024")$clave, "794551132166")
  expect_identical(rnc_edicion(2014)$formato, "shp")
  expect_identical(rnc_edicion(2025)$formato, "gpkg")
  expect_identical(rnc_edicion(2026)$formato, "gpkg")
  expect_identical(rnc_edicion(2026)$clave, "794551207567")
})

test_that("sig_rnc() exige la capa y lista las de la edicion con su tama\u00f1o", {
  expect_error(
    sig_rnc(2024),
    "Debes indicar la capa en `capa`. Capas de la edici\u00f3n 2024: \"red_vial\" \\(591 MB\\), \"union\" \\(54 MB\\), \"transbordador\" \\(7 KB\\)"
  )
  expect_error(sig_rnc(2024, NULL), "Debes indicar la capa en `capa`")
  # En el GeoPackage no se conoce el tamaño de cada capa
  expect_error(sig_rnc(2025), "Capas de la edici\u00f3n 2025: \"red_vial\", \"union\", \"transbordador\"")
  expect_error(sig_rnc(2024, "caminos"), "`capa = \"caminos\"` no es una opci\u00f3n v\u00e1lida. Capas de la edici\u00f3n 2024: \"red_vial\"")
  expect_error(sig_rnc(2024, 3), "`capa` debe ser el nombre de una capa, entre comillas")
  expect_error(sig_rnc(2024, c("puente", "union")), "Falta indicar el argumento `capa`")
  expect_error(sig_rnc(2024, NA_character_), "Falta indicar el argumento `capa`")
  # Nombres que traian la ayuda y la viñeta de las funciones anteriores
  expect_error(sig_rnc(2019, "runion"), "no es una opci\u00f3n v\u00e1lida")
  expect_error(sig_rnc(2019, "red_localidad"), "no es una opci\u00f3n v\u00e1lida")
})

test_that("`capa` no distingue mayusculas, acentos, espacios ni guiones bajos", {
  edicion <- rnc_edicion(2024)
  expect_identical(rnc_capa("puente", edicion), "puente")
  expect_identical(rnc_capa("PUENTE", edicion), "puente")
  expect_identical(rnc_capa("Sitio de inter\u00e9s", edicion), "sitio_de_interes")
  expect_identical(rnc_capa("sitio_de_interes", edicion), "sitio_de_interes")
  expect_identical(rnc_capa(" Red Vial ", edicion), "red_vial")
  expect_identical(rnc_capa("TRed_Sitio_de_Interes", edicion), "tred_sitio_de_interes")
  expect_identical(rnc_capa("poste de referencia", edicion), "poste_de_referencia")
  for (capa in rnc_vocabulario()$capa) {
    expect_identical(rnc_capa(capa, edicion), capa)
  }
})

test_that("la capa de uniones se llama \"union\" en todas las ediciones", {
  expect_identical(rnc_capa("union", rnc_edicion(2014)), "union")
  expect_identical(rnc_capa("union", rnc_edicion(2025)), "union")
  # El nombre del INEGI desde 2025 no es una opcion: el error dice cual usar
  for (year in c(2024, 2025, 2026)) {
    expect_error(
      sig_rnc(year, "union_p"),
      "`capa = \"union_p\"` es el nombre que el INEGI le da a la capa de uniones desde 2025. En sig_rnc\\(\\) esa capa se llama \"union\" en todas las ediciones: usa capa = \"union\""
    )
  }
  expect_error(sig_rnc(2025, "Union P"), "usa capa = \"union\"")
  expect_identical(rnc_nombres_inegi("union"), c("union", "union_p"))
  expect_identical(rnc_nombres_inegi("puente"), "puente")
})

test_that("una capa que no existe en la edicion se explica", {
  expect_error(
    sig_rnc(2014, "tred_localidad"),
    "La edici\u00f3n 2014 de la Red Nacional de Caminos no tiene la capa \"tred_localidad\", que existe desde 2015. Capas de esa edici\u00f3n: \"red_vial\" \\(132 MB\\)"
  )
  expect_error(sig_rnc(2014, "tred_localidad"), "bases_importinegi\\(\"sig_rnc\"\\) lista las capas de todas las ediciones")
  expect_identical(rnc_capa("tred_localidad", rnc_edicion(2015)), "tred_localidad")
})

test_that("bases_importinegi() lista las ediciones de la Red Nacional de Caminos", {
  rnc <- bases_importinegi("sig_rnc")
  expect_identical(nrow(rnc), 13L)
  expect_identical(rnc$year, 2014:2026)
  expect_identical(unique(rnc$proyecto), "sig_rnc")
  expect_identical(unique(rnc$base), "rnc")
  expect_true(all(is.na(rnc$modulo)))
  expect_identical(unique(rnc$cobertura), "nacional")
  expect_identical(rnc$formato, rep(c("shp", "gpkg"), c(11L, 2L)))
  expect_identical(rnc$descripcion[11], "Red Nacional de Caminos. RNC. 2024")
  expect_equal(rnc$tamano_mb, c(152.1, 154.3, 187.5, 239.9, 380.7, 471, 492.9, 507.7, 564.4, 600.7, 686.5, 909.5, 1126.5))
  # `tablas` son las capas, como se escriben en `capa`
  expect_identical(strsplit(rnc$tablas[rnc$year == 2025], ", ", fixed = TRUE)[[1]], rnc_vocabulario()$capa)
  expect_false(grepl("tred_localidad", rnc$tablas[rnc$year == 2014], fixed = TRUE))
  expect_false(any(grepl("union_p", rnc$tablas, fixed = TRUE)))
  for (i in seq_len(nrow(rnc))) {
    edicion <- rnc_edicion(rnc$year[i])
    for (capa in strsplit(rnc$tablas[i], ", ", fixed = TRUE)[[1]]) {
      expect_identical(rnc_capa(capa, edicion), capa, info = paste(rnc$year[i], capa))
    }
  }
  expect_identical(bases_importinegi("sig_rnc", 2024)$tablas, rnc$tablas[11])
  # Va despues del Marco Geoestadistico
  proyectos <- unique(bases_importinegi()$proyecto)
  expect_identical(proyectos[match("sig_mg", proyectos) + 0:1], c("sig_mg", "sig_rnc"))
  expect_error(bases_importinegi("sig_caminos"), "Proyectos disponibles: .*\"sig_mg\", \"sig_rnc\"")
})

# Descarga por capa (de 2014 a 2024) -----------------------------------------------------

test_that("descarga solo los archivos de la capa pedida", {
  servidor <- rnc_local()
  local_mocked_bindings(zip_tamano_cola = function() 3000)
  producto <- muestra("rnc/producto_794551132166_s.zip")
  indice <- zip_indice_local(producto)
  capa <- indice[grepl("/puente[.]", indice$nombre), ]
  antes <- descargas_sig(servidor)
  mensajes <- testthat::capture_messages(puentes <- sig_rnc(2024, "puente"))
  despues <- descargas_sig(servidor)
  esperar_un_mapa(puentes)
  expect_match(
    mensajes[1],
    "Descargando la capa \"puente\" de la Red Nacional de Caminos 2024 \\(1 KB; es una parte de 794551132166_s[.]zip\\)"
  )
  # Dos solicitudes parciales: el indice del producto y los cinco archivos de
  # la capa, que son contiguos. Nunca el producto completo.
  expect_identical(despues$solicitudes - antes$solicitudes, 2)
  expect_identical(despues$bytes - antes$bytes, 3000 + sum(capa$fin - capa$posicion))
  expect_lt(despues$bytes - antes$bytes, file.size(producto))
  # La capa, como la publica el INEGI
  expect_identical(names(puentes), c("ID_PUENTE", "NOMBRE", "TIPO", "GEOMETRY"))
  expect_identical(attr(puentes, "sf_column"), "GEOMETRY")
  expect_identical(puentes$NOMBRE, c("R\u00edo Lerma", "El Zapote", "Ca\u00f1ada"))
  expect_identical(Encoding(puentes$NOMBRE[1]), "UTF-8")
  expect_s3_class(sf::st_geometry(puentes), "sfc_POINT")
  expect_match(attr(puentes, "fuente"), "/geografia/caminos/2024/794551132166_s[.]zip$")
  # Las coordenadas son las que declara el archivo: no se transforman
  expect_true(sf::st_is_longlat(puentes))
  expect_equal(unname(sf::st_bbox(puentes)[c("xmin", "ymin")]), c(-99.3, 19.1))

  # Otra capa de la misma edicion: el indice ya se tiene
  expect_message(uniones <- sig_rnc(2024, "union"), "Descargando la capa \"union\"")
  esperar_un_mapa(uniones)
  expect_identical(uniones$ID_UNION, 1:4)
  expect_identical(descargas_sig(servidor)$solicitudes, despues$solicitudes + 1)
})

test_that("la capa descargada se conserva durante la sesion", {
  servidor <- rnc_local()
  primera <- suppressMessages(sig_rnc(2024, "puente"))
  antes <- descargas_sig(servidor)$solicitudes
  mensajes <- mensajes_rnc(2024, "puente")
  expect_identical(mensajes, c("Usando la copia local de la capa \"puente\" de 2024.", aviso_rnc))
  expect_identical(suppressMessages(sig_rnc(2024, "PUENTE")), primera)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
  # Lo que se conserva es un zip pequeño con los archivos de la capa
  copia <- file.path(tempdir(), "importinegi", "rnc", "rnc_2024_puente.zip")
  expect_true(es_zip(copia))
  expect_setequal(utils::unzip(copia, list = TRUE)$Name, paste0("puente.", c("cpg", "dbf", "prj", "shp", "shx")))
  expect_false(file.exists(file.path(tempdir(), "importinegi", "rnc", "794551132166_s.zip")))
  # No quedan archivos sueltos de la capa en la carpeta temporal
  expect_length(list.files(tempdir(), pattern = "[.]tramo$"), 0)
})

test_that("con importinegi.cache = TRUE las capas se conservan entre sesiones", {
  servidor <- rnc_local()
  carpeta <- withr::local_tempdir()
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = carpeta)
  expect_identical(rnc_ruta_local("x.zip"), file.path(carpeta, "rnc", "x.zip"))
  puentes <- suppressMessages(sig_rnc(2024, "puente"))
  expect_true(es_zip(file.path(carpeta, "rnc", "rnc_2024_puente.zip")))
  expect_false(file.exists(file.path(tempdir(), "importinegi", "rnc", "rnc_2024_puente.zip")))
  # En otra sesion no hay nada en la memoria, y no hace falta el servidor
  memoria_borrar()
  antes <- descargas_sig(servidor)$solicitudes
  expect_message(otra <- sig_rnc(2024, "puente"), "Usando la copia local de la capa \"puente\" de 2024")
  expect_identical(otra, puentes)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
})

test_that("al terminar describe las coordenadas de la capa, no las de las tablas", {
  servidor <- rnc_local()
  # De 2020 a 2024, el INEGI usa el nombre del sistema EPSG:6365
  mensajes <- mensajes_rnc(2024, "puente")
  expect_identical(mensajes[length(mensajes)], aviso_rnc)
  # De 2014 a 2019 usa un nombre propio, del que sf no reconoce el codigo
  # EPSG: el aviso lo indica de todos modos
  mensajes <- testthat::capture_messages(puentes <- sig_rnc(2014, "puente"))
  expect_identical(sub("\n$", "", mensajes[length(mensajes)]), aviso_rnc)
  expect_false(identical(sf::st_crs(puentes)$epsg, 6365L))
  # 2025: el codigo viene en el GeoPackage
  mensajes <- testthat::capture_messages(puentes <- sig_rnc(2025, "puente"))
  expect_identical(sub("\n$", "", mensajes[length(mensajes)]), aviso_rnc)
  expect_identical(sf::st_crs(puentes)$epsg, 6365L)
  # Un solo aviso por llamada
  expect_identical(sum(grepl("proyecci\u00f3n cartogr\u00e1fica", mensajes)), 1L)
  # Las tablas sin geometria no tienen coordenadas
  for (year in c(2014, 2024, 2025)) {
    expect_false(any(grepl("proyecci\u00f3n cartogr\u00e1fica|coordenadas", mensajes_rnc(year, "tarifas"))), info = year)
  }
  # El aviso es un mensaje: se puede omitir
  expect_silent(suppressMessages(sig_rnc(2024, "puente")))
})

test_that("una capa sin coordenadas declaradas se devuelve sin ellas, con un aviso", {
  servidor <- rnc_local()
  leer <- marcogeo_leer
  local_mocked_bindings(marcogeo_leer = function(shp, ...) sf::st_set_crs(leer(shp, ...), NA))
  mensajes <- testthat::capture_messages(puentes <- sig_rnc(2024, "puente"))
  esperar_un_mapa(puentes)
  expect_true(is.na(sf::st_crs(puentes)))
  expect_match(
    mensajes[length(mensajes)],
    "no declara las coordenadas de esta capa: se devuelve sin esa declaraci\u00f3n. La secci\u00f3n \"Proyeccion cartografica\" de [?]sig_rnc"
  )
})

# Valores ---------------------------------------------------------------------------------

test_that("\"N/A\" y \"NULL\" se devuelven como NA y \"N/D\" se conserva", {
  servidor <- rnc_local()
  vial <- suppressMessages(sig_rnc(2024, "red_vial"))
  esperar_un_mapa(vial)
  expect_s3_class(sf::st_geometry(vial), "sfc_LINESTRING")
  expect_identical(
    names(vial),
    c("ID_RED", "TIPO_VIAL", "NOMBRE", "ADMINISTRA", "JURISDI", "UNION_INI", "UNION_FIN", "LONGITUD", "GEOMETRY")
  )
  # "N/A" en la administracion y la jurisdiccion de las calles, tambien con
  # minusculas y espacios
  expect_identical(vial$ADMINISTRA, c("Federal", NA, "Municipal", "Federal", NA, "Municipal"))
  expect_identical(vial$JURISDI, c("33", NA, "09", "33", NA, "09"))
  # "N/D" (no disponible) se conserva como texto; "N/A" dentro de un texto mas
  # largo no cuenta
  expect_identical(
    vial$NOMBRE,
    c("M\u00e9xico - Quer\u00e9taro", "Ni\u00f1os H\u00e9roes", "N/D", "M\u00e9xico - Quer\u00e9taro", "Ni\u00f1os H\u00e9roes", "Acceso N/A")
  )
  # El texto "NULL", como en todo el paquete
  expect_identical(vial$TIPO_VIAL, c("Carretera", "Calle", "Camino", NA, "Calle", "Camino"))
  # Las columnas conservan su tipo y las claves, sus ceros
  expect_type(vial$ID_RED, "integer")
  expect_type(vial$LONGITUD, "double")
  expect_type(vial$JURISDI, "character")
  expect_equal(vial$LONGITUD[2], 201)

  cruces <- suppressMessages(sig_rnc(2024, "transbordador"))
  expect_identical(cruces$NOMBRE, c("N/D", "Tlacojalpan", "Boca del R\u00edo"))
  # En las tablas, en los shapefiles de 2014 y en el GeoPackage
  expect_identical(suppressMessages(sig_rnc(2024, "tarifas"))$NOMBRE_ENT, c("Palmillas", "N/D"))
  expect_identical(suppressMessages(sig_rnc(2014, "red_vial"))$DESC_SUP, c("Asfalto", "Terracer\u00eda", NA))
  expect_identical(suppressMessages(sig_rnc(2025, "red_vial"))$ADMINISTRA, c("Federal", NA, "Municipal", "Federal"))
  expect_identical(suppressMessages(sig_rnc(2025, "tarifas"))$NOMBRE_ENT, c("Palmillas", "N/D"))
  # Los identificadores de las maniobras prohibidas son texto
  maniobras <- suppressMessages(sig_rnc(2024, "maniobra_prohibida"))
  expect_identical(maniobras$ID_RED1, c("000000001", "000000002"))
  expect_identical(maniobras$ID_RED2, c("000000002", NA))
})

test_that("\"No Aplica\" tambien se devuelve como NA; \"No Disponible\" y \"Ninguno\" se conservan", {
  servidor <- rnc_local()
  expect_identical(rnc_marcas(), marcas_no_aplica())
  leer <- rnc_leer_shp
  local_mocked_bindings(rnc_leer_shp = function(...) {
    datos <- leer(...)
    datos$NOMBRE[1:3] <- c("No Aplica", "NO DISPONIBLE", "No aplica en este tramo")
    datos$ADMINISTRA[1] <- "Ninguno"
    datos
  })
  vial <- suppressMessages(sig_rnc(2024, "red_vial"))
  esperar_un_mapa(vial)
  expect_identical(vial$NOMBRE[1:3], c(NA, "NO DISPONIBLE", "No aplica en este tramo"))
  expect_identical(vial$ADMINISTRA[1:2], c("Ninguno", NA))
})

# Tablas sin geometria -------------------------------------------------------------------

test_that("las tablas sin geometria se devuelven como data.frame", {
  servidor <- rnc_local()
  producto <- zip_indice_local(muestra("rnc/producto_794551132166_s.zip"))
  antes <- descargas_sig(servidor)
  expect_message(tarifas <- sig_rnc(2024, "tarifas"), "Descargando la capa \"tarifas\"")
  despues <- descargas_sig(servidor)
  expect_identical(class(tarifas), "data.frame")
  expect_identical(names(tarifas), c("ID_PLAZA", "ID_PLAZA_E", "NOMBRE_SAL", "NOMBRE_ENT", "T_AUTO", "FECHA_ACT"))
  expect_identical(tarifas$T_AUTO, c(98, 61.5))
  expect_match(attr(tarifas, "fuente"), "/geografia/caminos/2024/794551132166_s[.]zip$")
  # Solo se descarga el DBF de la tabla
  tabla <- producto[producto$nombre == "conjunto_de_datos/tarifas.dbf", ]
  expect_identical(despues$bytes - antes$bytes, file.size(muestra("rnc/producto_794551132166_s.zip")) + tabla$fin - tabla$posicion)
  relacion <- suppressMessages(sig_rnc(2024, "tred_localidad"))
  expect_identical(class(relacion), "data.frame")
  expect_identical(names(relacion), c("ID_RED", "ID_LOC"))
  expect_identical(relacion$ID_RED, c(1L, 2L, 2L))
  expect_identical(relacion$ID_LOC, c(1L, 1L, 2L))
  expect_identical(attr(relacion, "fuente"), attr(tarifas, "fuente"))
})

test_that("la tabla de tarifas se lee bien aunque su DBF declare otra codificacion", {
  servidor <- rnc_local()
  # El texto esta en UTF-8 en todas las ediciones. En 2014 y en 2016, el DBF
  # declara una pagina de codigos de Windows; en 2024 no declara ninguna
  for (year in c(2014, 2016, 2024, 2025)) {
    tarifas <- suppressMessages(sig_rnc(year, "tarifas"))
    expect_identical(tarifas$NOMBRE_SAL, c("Tepotzotl\u00e1n", "Torre\u00f3n"), info = year)
    expect_identical(Encoding(tarifas$NOMBRE_SAL), c("UTF-8", "UTF-8"), info = year)
    expect_true(all(validUTF8(tarifas$NOMBRE_SAL)), info = year)
  }
  # Leida con sf, como hacian las funciones anteriores, la de 2014 sale dañada
  carpeta <- withr::local_tempdir()
  utils::unzip(file.path(tempdir(), "importinegi", "rnc", "rnc_2014_tarifas.zip"), exdir = carpeta)
  expect_identical(dbf_codificacion(file.path(carpeta, "tarifas.dbf")), "CP1252")
  con_sf <- suppressWarnings(sf::st_read(file.path(carpeta, "tarifas.dbf"), quiet = TRUE, stringsAsFactors = FALSE))
  expect_false(identical(con_sf$NOMBRE_SAL[2], "Torre\u00f3n"))
})

# Formas de los productos ------------------------------------------------------------------

test_that("2014: capas en dos carpetas, con el nombre en la pagina de codigos de DOS y mayusculas mezcladas", {
  servidor <- rnc_local()
  indice <- zip_indice_local(muestra("rnc/producto_702825278724_s.zip"))
  # La carpeta de los mapas no tiene un nombre que R pueda usar
  expect_true(any(is.na(indice$original)))
  expect_true("producto/informaci_n espacial/Red_Vial.shp" %in% indice$nombre)
  expect_true("producto/informaci_n espacial/red_vial.dbf" %in% indice$nombre)
  # Un archivo con el nombre de la capa y otra extension no es de la capa
  expect_true("producto/metadatos/red_vial.txt" %in% indice$nombre)
  partes <- rnc_archivos_capa(indice, "red_vial")
  expect_setequal(partes$extension, c("dbf", "prj", "shp", "shx"))

  expect_message(vial <- sig_rnc(2014, "red_vial"), "pesa 132 MB \\(486 MB sin comprimir\\)")
  esperar_un_mapa(vial)
  # En 2014, la red vial tiene ademas la columna DESC_SUP
  expect_identical(utils::tail(names(vial), 2), c("DESC_SUP", "GEOMETRY"))
  expect_identical(vial$NOMBRE[1:2], c("M\u00e9xico - Quer\u00e9taro", "Ni\u00f1os H\u00e9roes"))
  # Los archivos se guardan con el nombre de la capa, en minusculas
  copia <- file.path(tempdir(), "importinegi", "rnc", "rnc_2014_red_vial.zip")
  expect_setequal(utils::unzip(copia, list = TRUE)$Name, paste0("red_vial.", c("dbf", "prj", "shp", "shx")))

  # Los puentes traen coordenada Z
  puentes <- suppressMessages(sig_rnc(2014, "puente"))
  esperar_un_mapa(puentes)
  expect_identical(as.character(unique(sf::st_geometry_type(puentes))), "POINT")
  expect_identical(ncol(sf::st_coordinates(puentes)), 3L)
  expect_equal(unname(sf::st_coordinates(puentes)[, "Z"]), c(2001, 2002, 2003))
  # Las tablas estan en otra carpeta
  sitios <- suppressMessages(sig_rnc(2014, "tred_sitio_de_interes"))
  expect_identical(sitios$ID_PI, c(7L, 9L))
  expect_identical(class(sitios), "data.frame")
})

test_that("2016: capas en un zip guardado sin comprimir dentro del producto", {
  servidor <- rnc_local()
  local_mocked_bindings(zip_tamano_cola = function() 900)
  producto <- muestra("rnc/producto_702825219000_s.zip")
  antes <- descargas_sig(servidor)
  localidades <- suppressMessages(sig_rnc(2016, "localidad"))
  despues <- descargas_sig(servidor)
  esperar_un_mapa(localidades)
  # La clave de la localidad se llama CVE_GEO de 2014 a 2024 y conserva sus ceros
  expect_identical(names(localidades), c("ID_LOC", "NOMBRE", "CVE_GEO", "GEOMETRY"))
  expect_identical(localidades$CVE_GEO, c("090150001", "110200001"))
  expect_identical(localidades$NOMBRE, c("Ciudad de M\u00e9xico", "Le\u00f3n de los Aldama"))
  # Cuatro solicitudes parciales: el indice del producto, el encabezado del
  # zip interno, su indice y los archivos de la capa. El zip interno no se
  # descarga completo.
  expect_identical(despues$solicitudes - antes$solicitudes, 4)
  expect_lt(despues$bytes - antes$bytes, file.size(producto))
  # Otra capa: solo sus archivos
  plazas <- suppressMessages(sig_rnc(2016, "plaza_cobro"))
  esperar_un_mapa(plazas)
  expect_identical(plazas$NOMBRE, c("Tepotzotl\u00e1n", "Palmillas"))
  expect_identical(descargas_sig(servidor)$solicitudes, despues$solicitudes + 1)
  # Una capa que el producto no trae
  expect_error(
    suppressMessages(sig_rnc(2016, "puente")),
    "702825219000_s[.]zip no tiene la estructura esperada: no contiene la capa \"puente\""
  )
})

test_that("2017: los archivos de una capa no ocupan un solo tramo del zip", {
  servidor <- rnc_local()
  local_mocked_bindings(zip_tamano_cola = function() 700)
  indice <- zip_indice_local(muestra("rnc/producto_889463171836_s.zip"))
  ajenos <- indice[grepl("estructura[.](sbn|sbx|shp[.]xml)$", indice$nombre), ]
  expect_identical(nrow(ajenos), 3L)
  partes <- rnc_archivos_capa(indice, "estructura")
  expect_setequal(partes$extension, c("dbf", "prj", "shp", "shx"))
  antes <- descargas_sig(servidor)
  estructuras <- suppressMessages(sig_rnc(2017, "estructura"))
  despues <- descargas_sig(servidor)
  esperar_un_mapa(estructuras)
  expect_identical(estructuras$TIPO, c("Puente", "T\u00fanel"))
  # El indice y tres tramos: dbf y prj, shp, y shx. Lo que hay entre ellos
  # (.sbn, .sbx y .shp.xml) no se descarga.
  expect_identical(despues$solicitudes - antes$solicitudes, 4)
  expect_identical(despues$bytes - antes$bytes, 700 + sum(partes$fin - partes$posicion))
})

test_that("un producto incompleto o con otra forma se reporta", {
  servidor <- rnc_local()
  # Producto que no esta en el servidor
  expect_error(
    suppressMessages(sig_rnc(2019, "puente")),
    "El INEGI no tiene publicado el archivo .*caminos/2019/889463776086_s[.]zip"
  )
  # Capa sin uno de sus archivos
  archivos <- rnc_archivos_capa
  sin_shx <- function(indice, capa) {
    partes <- archivos(indice, capa)
    partes[partes$extension != "shx", ]
  }
  fuente <- zip_fuente_local(muestra("rnc/producto_794551132166_s.zip"))
  local_mocked_bindings(rnc_archivos_capa = sin_shx)
  expect_error(rnc_ubicar(fuente, "puente"), "no contiene completa la capa \"puente\"")
  expect_error(rnc_ubicar(fuente, "puente", exigir = FALSE), "no contiene completa la capa \"puente\"")
})

test_that("rnc_ubicar() devuelve NULL, si se le pide, cuando la capa no esta", {
  fuente <- zip_fuente_local(muestra("rnc/producto_794551132166_s.zip"))
  expect_null(rnc_ubicar(fuente, "localidad", exigir = FALSE))
  expect_error(rnc_ubicar(fuente, "localidad"), "no contiene la capa \"localidad\"")
  partes <- rnc_ubicar(fuente, "tarifas")
  expect_identical(partes$extension, "dbf")
  expect_identical(basename(partes$nombre), "tarifas.dbf")
  # Dentro del zip interno de 2016, sin extraerlo
  interna <- rnc_ubicar(zip_fuente_local(muestra("rnc/producto_702825219000_s.zip")), "tred_localidad")
  expect_identical(interna$nombre, "tred_localidad.dbf")
  expect_null(rnc_ubicar(zip_fuente_local(muestra("rnc/producto_702825219000_s.zip")), "puente", exigir = FALSE))
})

test_that("una copia da\u00f1ada no se conserva", {
  servidor <- rnc_local()
  suppressMessages(sig_rnc(2024, "puente"))
  copia <- file.path(tempdir(), "importinegi", "rnc", "rnc_2024_puente.zip")
  # Se trunca el DBF dentro de la copia: el zip sigue siendo valido, pero su
  # contenido no se puede extraer completo
  fuente <- zip_fuente_local(muestra("rnc/producto_794551132166_s.zip"))
  partes <- rnc_ubicar(fuente, "puente")
  partes$comprimido[partes$extension == "dbf"] <- partes$comprimido[partes$extension == "dbf"] - 30
  zip_fuente_empacar(fuente, partes, paste0("puente.", partes$extension), copia)
  expect_error(
    suppressMessages(sig_rnc(2024, "puente")),
    "La capa \"puente\" de 2024 lleg\u00f3 incompleta o da\u00f1ada \\(.*\\)[.] Intenta de nuevo[.]"
  )
  expect_false(file.exists(copia))
  # La siguiente llamada la descarga otra vez
  expect_message(puentes <- sig_rnc(2024, "puente"), "Descargando la capa \"puente\"")
  esperar_un_mapa(puentes)
})

# Avisos de tamaño ---------------------------------------------------------------------------

test_that("avisa antes de las descargas de mas de 50 MB", {
  rnc_capas <- registro_paquete()$rnc_capas
  servidor <- rnc_local()
  # La red vial de 2024 pesa 591 MB; las uniones, 54 MB
  mensajes <- mensajes_rnc(2024, "red_vial")
  expect_identical(
    mensajes[1],
    "La capa \"red_vial\" de 2024 pesa 591 MB (2.5 GB sin comprimir): la descarga y la lectura pueden tardar varios minutos."
  )
  expect_match(mensajes[2], "^Descargando la capa \"red_vial\"")
  expect_match(mensajes_rnc(2024, "union")[1], "La capa \"union\" de 2024 pesa 54 MB \\(148 MB sin comprimir\\)")
  # Las demas capas no llevan aviso
  expect_match(mensajes_rnc(2024, "transbordador")[1], "^Descargando la capa \"transbordador\"")
  # Con la capa ya descargada tampoco
  expect_false(any(grepl("pesa 591 MB", mensajes_rnc(2024, "red_vial"))))
  expect_identical(rnc_limite_aviso(), 50 * 1024^2)
  grandes <- rnc_capas[which(rnc_capas$bytes > rnc_limite_aviso()), ]
  expect_identical(sort(unique(grandes$capa)), c("red_vial", "union"))
  expect_identical(grandes$year[grandes$capa == "union"], 2024L)
})

# Servidor que no atiende las solicitudes parciales --------------------------------------------

test_that("si el servidor no permite descargar una parte, se descarga el producto completo", {
  servidor <- rnc_local()
  atender_rango(servidor, FALSE)
  producto <- muestra("rnc/producto_794551132166_s.zip")
  antes <- descargas_sig(servidor)
  mensajes <- testthat::capture_messages(puentes <- sig_rnc(2024, "puente"))
  despues <- descargas_sig(servidor)
  esperar_un_mapa(puentes)
  expect_identical(puentes$NOMBRE, c("R\u00edo Lerma", "El Zapote", "Ca\u00f1ada"))
  expect_match(
    mensajes[1],
    "El servidor del INEGI no permiti\u00f3 descargar solo la capa: se descarg\u00f3 el archivo completo de la edici\u00f3n 2024 \\(6 KB\\), que se conserva durante la sesi\u00f3n de R"
  )
  # Una sola descarga, del producto completo
  expect_identical(despues$solicitudes - antes$solicitudes, 1)
  expect_identical(despues$bytes - antes$bytes, file.size(producto))
  completo <- file.path(tempdir(), "importinegi", "rnc", "794551132166_s.zip")
  expect_identical(unname(tools::md5sum(completo)), unname(tools::md5sum(producto)))
  expect_false(file.exists(paste0(completo, ".parcial")))
  # Las demas capas de la edicion salen de esa copia, sin otra descarga
  mensajes <- testthat::capture_messages(tarifas <- sig_rnc(2024, "tarifas"))
  expect_match(mensajes[1], "Usando la copia local de 794551132166_s[.]zip")
  expect_identical(tarifas$NOMBRE_SAL, c("Tepotzotl\u00e1n", "Torre\u00f3n"))
  expect_identical(descargas_sig(servidor)$solicitudes, despues$solicitudes)
  # El resultado es el mismo que con la descarga por capa
  atender_rango(servidor, TRUE)
  unlink(file.path(tempdir(), "importinegi", "rnc"), recursive = TRUE)
  memoria_borrar()
  expect_identical(suppressMessages(sig_rnc(2024, "puente")), puentes)
  expect_false(file.exists(completo))
})

test_that("sin solicitudes parciales tambien se leen los productos con zip interno y los de 2014", {
  servidor <- rnc_local()
  atender_rango(servidor, FALSE)
  localidades <- suppressMessages(sig_rnc(2016, "localidad"))
  esperar_un_mapa(localidades)
  expect_identical(localidades$CVE_GEO, c("090150001", "110200001"))
  vial <- suppressMessages(sig_rnc(2014, "red_vial"))
  esperar_un_mapa(vial)
  expect_identical(nrow(vial), 3L)
  expect_identical(suppressMessages(sig_rnc(2014, "tarifas"))$NOMBRE_SAL, c("Tepotzotl\u00e1n", "Torre\u00f3n"))
})

# GeoPackage (2025) ---------------------------------------------------------------------------

test_that("2025: todas las capas estan en un GeoPackage, que se descarga una vez", {
  servidor <- rnc_local()
  producto <- muestra("rnc/producto_794551163030_gpk.zip")
  antes <- descargas_sig(servidor)
  mensajes <- testthat::capture_messages(uniones <- sig_rnc(2025, "union"))
  despues <- descargas_sig(servidor)
  esperar_un_mapa(uniones)
  expect_match(
    mensajes[1],
    "En 2025, el INEGI publica todas las capas de la Red Nacional de Caminos en un solo archivo GeoPackage: se descarga completo \\(910 MB\\) y se conserva durante la sesi\u00f3n de R"
  )
  expect_match(mensajes[2], "Descargando 794551163030_gpk[.]zip \\(910 MB\\)")
  expect_match(mensajes[3], "Descomprimiendo rnc2025[.]gpkg \\(164 KB\\)")
  # Una descarga, del producto completo
  expect_identical(despues$solicitudes - antes$solicitudes, 1)
  expect_identical(despues$bytes - antes$bytes, file.size(producto))
  # La capa "union" es la que el INEGI llama union_p; la geometria se llama geom
  # sf llama "geom" a la geometria del GeoPackage; la funcion la devuelve como
  # en las demas ediciones
  expect_identical(names(uniones), c("ID_UNION", "CALIREPR", "GEOMETRY"))
  expect_identical(attr(uniones, "sf_column"), "GEOMETRY")
  expect_identical(uniones$ID_UNION, 1:5)
  expect_s3_class(sf::st_geometry(uniones), "sfc_POINT")
  expect_match(attr(uniones, "fuente"), "/geografia/caminos/2025/794551163030_gpk[.]zip$")
  # Se conserva el GeoPackage, no el zip
  carpeta <- file.path(tempdir(), "importinegi", "rnc")
  expect_identical(list.files(carpeta), "rnc_2025.gpkg")
  expect_identical(file.size(file.path(carpeta, "rnc_2025.gpkg")), 167936)

  # Las demas capas no repiten la descarga
  mensajes <- testthat::capture_messages(localidades <- sig_rnc(2025, "localidad"))
  expect_match(mensajes[1], "Usando la copia local del GeoPackage de 2025")
  esperar_un_mapa(localidades)
  # La clave de la localidad se llama CVEGEO en 2025
  expect_identical(names(localidades), c("ID_LOC", "NOMBRE", "CVEGEO", "GEOMETRY"))
  expect_identical(localidades$CVEGEO, c("090150001", "110200001"))
  vial <- suppressMessages(sig_rnc(2025, "red_vial"))
  esperar_un_mapa(vial)
  expect_s3_class(sf::st_geometry(vial), "sfc_LINESTRING")
  # Las tablas son tablas de atributos: se devuelven como data.frame, sin advertencias
  expect_no_warning(tarifas <- suppressMessages(sig_rnc(2025, "tarifas")))
  expect_identical(class(tarifas), "data.frame")
  expect_identical(tarifas$T_AUTO, c(98, 61.5))
  expect_identical(suppressMessages(sig_rnc(2025, "tred_localidad"))$ID_LOC, c(1L, 1L, 2L))
  expect_identical(descargas_sig(servidor)$solicitudes, despues$solicitudes)
})

test_that("2025: una capa que el GeoPackage no trae, o un producto sin GeoPackage, se reporta", {
  servidor <- rnc_local()
  expect_error(
    suppressMessages(sig_rnc(2025, "estructura")),
    "El archivo GeoPackage de 2025 no tiene la estructura esperada: no contiene la capa \"estructura\". Contiene: \"red_vial\", \"union_p\""
  )
  # Producto sin archivo GeoPackage: el de otra edicion
  unlink(file.path(tempdir(), "importinegi", "rnc"), recursive = TRUE)
  edicion <- rnc_edicion(2025)
  edicion$ruta <- rnc_edicion(2024)$ruta
  expect_error(
    suppressMessages(rnc_gpkg(edicion)),
    "794551132166_s[.]zip no tiene la estructura esperada: no contiene un archivo GeoPackage"
  )
  expect_length(list.files(file.path(tempdir(), "importinegi", "rnc")), 0)
})

test_that("sig_rnc() devuelve siempre una sola capa", {
  servidor <- rnc_local()
  for (caso in list(
    list(2014, "red_vial"), list(2014, "puente"), list(2016, "localidad"), list(2017, "estructura"),
    list(2024, "transbordador"), list(2024, "maniobra_prohibida"), list(2025, "puente"), list(2025, "union")
  )) {
    mapa <- suppressMessages(sig_rnc(caso[[1]], caso[[2]]))
    esperar_un_mapa(mapa)
    expect_gt(nrow(mapa), 0)
    expect_true(sf::st_is_longlat(mapa))
  }
  for (caso in list(list(2014, "tarifas"), list(2016, "tred_localidad"), list(2017, "tred_sitio_de_interes"), list(2025, "tarifas"))) {
    tabla <- suppressMessages(sig_rnc(caso[[1]], caso[[2]]))
    expect_identical(class(tabla), "data.frame")
    expect_false(any(vapply(tabla, inherits, logical(1), what = "sfc")))
  }
})
