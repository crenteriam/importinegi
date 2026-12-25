# Pruebas en vivo de sig_rnc(): descargan archivos reales del INEGI. Solo corren
# con IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# La forma de los productos se reviso el 28 de noviembre de 2026 en el indice de
# los 12 zip del INEGI, en los encabezados de sus DBF, en sus archivos .prj y
# .cpg y en el esquema del GeoPackage de 2025, sin descargar los productos; la
# edicion 2026, que el INEGI publico el 15 de diciembre de 2026, se leyo completa
# el 18 de diciembre.
# Estas pruebas leen capas completas y comprueban lo que quedo por confirmar:
#
#   - que el servidor del INEGI atiende la descarga por capa desde R: un
#     archivo comprimido dentro de un zip, pedido con una solicitud parcial;
#   - que cada llamada devuelve una sola capa: un objeto de clase sf en los
#     mapas y un data.frame en las tablas;
#   - que el texto llega como UTF-8 valido, tambien en la tabla de tarifas;
#   - que no quedan "NULL" ni las marcas de marcas_no_aplica() como texto, y
#     que "N/D" se conserva;
#   - que el aviso de las coordenadas es el mismo en las tres
#     escrituras que usa el INEGI;
#   - que las capas y los tamaños del registro del paquete son los del indice
#     de cada producto.
#
# Ademas de comprobar el resultado, escriben en el registro de la ejecucion lo
# que encontraron: filas, columnas, geometria y cuantas celdas eran una marca
# de dato faltante.
#
# En los pull requests corren las capas pequeñas de las 11 ediciones en
# shapefile: menos de 5 MB de descarga. La opcion rnc_completo del flujo agrega
# la capa mas grande de una edicion (la red vial de 2014, 132 MB) y los
# GeoPackage de 2025 (910 MB, 2.2 GB descomprimido) y de 2026 (1.1 GB, 2.7 GB
# descomprimido); no corre en los pull requests.

rnc_completo <- function() {
  skip_if_not(
    identical(Sys.getenv("IMPORTINEGI_RNC_COMPLETO"), "true"),
    "La red vial y los GeoPackage de 2025 y 2026 solo corren con IMPORTINEGI_RNC_COMPLETO=true"
  )
}

aviso_rnc_en_vivo <- paste0(
  "La capa no tiene proyecci\u00f3n cartogr\u00e1fica: sus coordenadas son geogr\u00e1ficas (longitud y latitud, en grados), ",
  "con datum ITRF2008. Equivale a EPSG:6365."
)

# Llama a la funcion y guarda sus mensajes.
capa_en_vivo <- function(year, mapa) {
  mensajes <- character()
  resultado <- withCallingHandlers(
    sig_rnc(year, mapa),
    message = function(m) {
      mensajes <<- c(mensajes, sub("\n$", "", conditionMessage(m)))
      invokeRestart("muffleMessage")
    }
  )
  list(capa = resultado, mensajes = mensajes)
}

# Celdas de texto que son una marca de dato faltante, por columna, en los
# archivos tal como los publica el INEGI: sirve para saber donde las usa. El
# archivo se lee sin convertir su texto, que en algunas capas no esta en UTF-8
# (los transbordadores y los puentes de 2014 estan en la pagina de codigos de
# Windows): las funciones de texto de R se detienen con esas celdas. Una marca
# solo tiene caracteres ASCII, asi que se busca en las celdas que si son
# UTF-8; las demas se cuentan aparte, para saber en que codificacion publica
# el INEGI cada capa.
marcas_en_archivo <- function(year, mapa) {
  if (year > 2024) {
    return("(no se revisa en el GeoPackage)")
  }
  carpeta <- withr::local_tempdir()
  utils::unzip(rnc_ruta_local(paste0("rnc_", year, "_", mapa, ".zip")), exdir = carpeta)
  crudo <- foreign::read.dbf(file.path(carpeta, paste0(mapa, ".dbf")), as.is = TRUE)
  marcas_en_tabla(crudo)
}

marcas_en_tabla <- function(crudo) {
  texto <- names(crudo)[vapply(crudo, is.character, logical(1))]
  legibles <- lapply(crudo[texto], function(x) x[!is.na(x) & validUTF8(x)])
  cuentas <- vapply(legibles, function(x) sum(toupper(trimws(x)) %in% c("NULL", marcas_no_aplica())), numeric(1))
  cuentas <- cuentas[cuentas > 0]
  otras <- sum(vapply(crudo[texto], function(x) sum(!validUTF8(x[!is.na(x)])), numeric(1)))
  paste0(
    if (length(cuentas) == 0) "ninguna" else paste0(names(cuentas), "=", cuentas, collapse = ", "),
    "; celdas del archivo que no son UTF-8: ", otras
  )
}

# Comprueba una capa descargada y la describe en el registro de la ejecucion.
revisar_capa <- function(year, mapa, resultado) {
  etiqueta <- paste(year, mapa)
  capa <- resultado$capa
  tabla <- rnc_vocabulario()$tabla[rnc_vocabulario()$capa == mapa]
  expect_gt(nrow(capa), 0, label = paste(etiqueta, "filas"))
  expect_match(attr(capa, "fuente"), "^https://www[.]inegi[.]org[.]mx/.*/geografia/caminos/", info = etiqueta)
  avisos <- grep("proyecci\u00f3n cartogr\u00e1fica", resultado$mensajes, value = TRUE)
  if (tabla) {
    expect_identical(class(capa), "data.frame", info = etiqueta)
    expect_length(avisos, 0)
    datos <- capa
    geometria <- "sin geometria"
  } else {
    # Siempre un solo mapa
    esperar_un_mapa(capa)
    expect_identical(avisos, aviso_rnc_en_vivo, info = etiqueta)
    expect_true(isTRUE(sf::st_is_longlat(capa)), info = etiqueta)
    # Dentro de Mexico, en longitud y latitud
    caja <- sf::st_bbox(capa)
    expect_true(
      caja[["xmin"]] > -119.5 && caja[["xmax"]] < -86 && caja[["ymin"]] > 14 && caja[["ymax"]] < 33.5,
      info = paste(etiqueta, paste(round(caja, 2), collapse = " "))
    )
    expect_identical(attr(capa, "sf_column"), "GEOMETRY", info = etiqueta)
    datos <- sf::st_drop_geometry(capa)
    geometria <- paste0(
      paste(unique(as.character(sf::st_geometry_type(capa))), collapse = "/"),
      if (ncol(sf::st_coordinates(utils::head(capa, 1))) > 2 && mapa %in% c("puente", "poste_de_referencia")) " con Z",
      "; epsg de sf: ", sf::st_crs(capa)$epsg
    )
  }
  # Los nombres de las columnas son los del INEGI: en mayusculas
  expect_identical(names(datos), toupper(names(datos)), info = etiqueta)
  texto <- names(datos)[vapply(datos, is.character, logical(1))]
  validos <- vapply(datos[texto], function(x) all(validUTF8(x)), logical(1))
  expect_true(all(validos), info = paste(etiqueta, "texto no valido en:", paste(texto[!validos], collapse = ", ")))
  # Con la codificacion equivocada, cada acento sale como dos caracteres: una
  # A con tilde seguida de otro que no es ASCII
  revueltos <- vapply(datos[texto], function(x) any(grepl("\u00c3[^ -~]", x[validUTF8(x)]), na.rm = TRUE), logical(1))
  expect_false(any(revueltos), info = paste(etiqueta, "acentos revueltos en:", paste(texto[revueltos], collapse = ", ")))
  # El texto "NULL" y las marcas de "no aplica" llegan como NA
  quedan <- vapply(datos[texto], function(x) any(toupper(trimws(x)) %in% c("NULL", marcas_no_aplica()), na.rm = TRUE), logical(1))
  expect_false(any(quedan), info = paste(etiqueta, "marcas en:", paste(texto[quedan], collapse = ", ")))
  conservadas <- sum(vapply(datos[texto], function(x) sum(toupper(trimws(x)) %in% c("N/D", "NO DISPONIBLE")), numeric(1)))
  con_acento <- unique(unlist(lapply(datos[texto], function(x) utils::head(grep("[^ -~]", x, value = TRUE), 2))))
  cat(
    "[en vivo] rnc ", etiqueta, ": ", nrow(capa), " filas; ", paste(names(datos), collapse = ","), "; ", geometria,
    "; N/D conservadas: ", conservadas,
    "; marcas en el archivo: ", marcas_en_archivo(year, mapa), "; acentos: ",
    if (length(con_acento) > 0) paste(utils::head(con_acento, 3), collapse = " | ") else "(ninguno)", "\n", sep = ""
  )
  invisible(capa)
}

shp_en_vivo <- function() {
  ediciones <- rnc_ediciones()
  ediciones$year[ediciones$formato == "shp"]
}

test_that("en vivo: el registro de la Red Nacional de Caminos coincide con el indice de cada producto", {
  rnc_capas <- registro_paquete()$rnc_capas
  rnc_productos <- registro_paquete()$rnc_productos
  en_vivo()
  memoria_borrar()
  # No descarga ningun producto: de cada uno lee solo su indice
  capas <- suppressMessages(rnc_registro_capas(rnc_productos))
  capas <- capas[order(capas$year, match(capas$capa, rnc_vocabulario()$capa)), ]
  registro <- rnc_capas[order(rnc_capas$year, match(rnc_capas$capa, rnc_vocabulario()$capa)), ]
  rownames(capas) <- NULL
  rownames(registro) <- NULL
  expect_identical(capas, registro)
  cat("[en vivo] rnc registro: ", nrow(capas), " capas de ", length(unique(capas$year)), " ediciones\n", sep = "")
})

test_that("en vivo: sig_rnc() descarga una capa de cada edicion en shapefile sin descargar el producto", {
  en_vivo()
  for (year in shp_en_vivo()) {
    for (mapa in c("transbordador", "plaza_cobro")) {
      resultado <- capa_en_vivo(year, mapa)
      revisar_capa(year, mapa, resultado)
      # La descarga fue por capa: el producto completo no esta en la copia local
      expect_false(file.exists(rnc_ruta_local(basename(rnc_edicion(year)$ruta))), info = paste(year, mapa))
      expect_true(es_zip(rnc_ruta_local(paste0("rnc_", year, "_", mapa, ".zip"))), info = paste(year, mapa))
      expect_false(any(grepl("no permiti\u00f3 descargar solo la capa", resultado$mensajes)), info = paste(year, mapa))
    }
  }
  # Los transbordadores son lineas; las plazas de cobro, puntos
  cruces <- suppressMessages(sig_rnc(2024, "transbordador"))
  expect_true(all(sf::st_geometry_type(cruces) %in% c("LINESTRING", "MULTILINESTRING")))
  expect_true(all(c("ID_TRANS", "NOMBRE", "TIPO", "LONGITUD") %in% names(cruces)))
  plazas <- suppressMessages(sig_rnc(2024, "plaza_cobro"))
  expect_true(all(sf::st_geometry_type(plazas) == "POINT"))
  # Registros que reporta el INEGI: 39 transbordadores en 2014 y 1,369 plazas de cobro en 2024
  expect_identical(nrow(suppressMessages(sig_rnc(2014, "transbordador"))), 39L)
  expect_identical(nrow(plazas), 1369L)
  # "N/D" (no disponible) se conserva como texto: 27 nombres de transbordadores
  # y 39 de plazas de cobro de 2024
  expect_identical(sum(trimws(cruces$NOMBRE) == "N/D", na.rm = TRUE), 27L)
  expect_identical(sum(trimws(plazas$NOMBRE) == "N/D", na.rm = TRUE), 39L)
})

test_that("en vivo: las tablas sin geometria y el texto de la tabla de tarifas", {
  en_vivo()
  # 2014 y 2021: el DBF declara una pagina de codigos de Windows; 2022 y 2024:
  # no declara ninguna. El texto esta en UTF-8 en todas
  for (year in c(2014, 2021, 2022, 2024)) {
    resultado <- capa_en_vivo(year, "tarifas")
    tarifas <- revisar_capa(year, "tarifas", resultado)
    expect_true(all(c("ID_PLAZA", "NOMBRE_SAL", "NOMBRE_ENT") %in% names(tarifas)), info = year)
    nombres <- c(tarifas$NOMBRE_SAL, tarifas$NOMBRE_ENT)
    # Con la codificacion equivocada, los acentos salen como dos caracteres
    expect_false(any(grepl("\u00c3", nombres, fixed = TRUE)), info = year)
    expect_true(any(grepl("[\u00e1\u00e9\u00ed\u00f3\u00fa\u00f1]", nombres)), info = year)
  }
  # La relacion entre la red vial y las localidades existe desde 2015
  relacion <- revisar_capa(2015, "tred_localidad", capa_en_vivo(2015, "tred_localidad"))
  expect_identical(names(relacion), c("ID_RED", "ID_LOC"))
  sitios <- revisar_capa(2014, "tred_sitio_de_interes", capa_en_vivo(2014, "tred_sitio_de_interes"))
  expect_identical(names(sitios), c("ID_RED", "ID_PI"))
})

test_that("en vivo: las formas particulares de 2014, 2016, 2017 y 2022", {
  en_vivo()
  # 2014: carpeta con el nombre en la pagina de codigos de DOS, mayusculas
  # mezcladas y puentes con coordenada Z
  puentes <- revisar_capa(2014, "puente", capa_en_vivo(2014, "puente"))
  expect_identical(ncol(sf::st_coordinates(puentes)), 3L)
  expect_identical(nrow(puentes), 13367L)
  sitios <- revisar_capa(2014, "sitio_de_interes", capa_en_vivo(2014, "sitio_de_interes"))
  expect_identical(nrow(sitios), 11267L)
  # Desde 2015, los puentes no tienen coordenada Z
  expect_identical(ncol(sf::st_coordinates(suppressMessages(sig_rnc(2015, "puente")))), 2L)
  # 2016 y 2022: las capas estan en un zip guardado sin comprimir dentro del producto
  revisar_capa(2016, "estructura", capa_en_vivo(2016, "estructura"))
  estructuras <- revisar_capa(2022, "estructura", capa_en_vivo(2022, "estructura"))
  expect_identical(nrow(estructuras), 17249L)
  # 2017: los archivos de una capa no son contiguos en el zip
  revisar_capa(2017, "estructura", capa_en_vivo(2017, "estructura"))
  # La clave de la localidad tiene 9 digitos y se llama CVE_GEO hasta 2024
  localidades <- revisar_capa(2015, "localidad", capa_en_vivo(2015, "localidad"))
  expect_true("CVE_GEO" %in% names(localidades))
  expect_type(localidades$CVE_GEO, "character")
  expect_gt(mean(grepl("^[0-9]{9}$", localidades$CVE_GEO)), 0.99)
  # Los identificadores de las maniobras prohibidas son texto
  maniobras <- revisar_capa(2024, "maniobra_prohibida", capa_en_vivo(2024, "maniobra_prohibida"))
  expect_type(maniobras$ID_RED1, "character")
})

test_that("en vivo: la red vial de una edicion, con su aviso de tama\u00f1o", {
  en_vivo()
  rnc_completo()
  resultado <- capa_en_vivo(2014, "red_vial")
  expect_match(resultado$mensajes[1], "La capa \"red_vial\" de 2014 pesa 132 MB")
  vial <- revisar_capa(2014, "red_vial", resultado)
  expect_identical(nrow(vial), 619672L)
  expect_true(all(c("ID_RED", "ADMINISTRA", "JURISDI", "UNION_INI", "UNION_FIN", "LONGITUD", "DESC_SUP") %in% names(vial)))
  expect_true(all(sf::st_geometry_type(vial) %in% c("LINESTRING", "MULTILINESTRING")))
})

# Lee un GeoPackage completo, salvo la red vial. `tamano` es el texto del aviso
# de descarga; `uniones` y `localidades`, las filas de esas capas.
revisar_gpkg <- function(year, tamano, uniones, localidades) {
  resultado <- capa_en_vivo(year, "puente")
  expect_match(
    resultado$mensajes[1],
    paste0("En ", year, ", el INEGI publica todas las capas de la Red Nacional de Caminos en un solo archivo GeoPackage: se descarga completo (", tamano, ")"),
    fixed = TRUE
  )
  puentes <- revisar_capa(year, "puente", resultado)
  expect_identical(nrow(puentes), 13395L)
  expect_identical(sf::st_crs(puentes)$epsg, 6365L)
  # Las demas capas salen de la copia local, salvo la red vial (4.3 millones
  # de segmentos en 2025 y 5.6 en 2026), que no se lee aqui
  for (mapa in setdiff(rnc_vocabulario()$capa, c("puente", "red_vial"))) {
    resultado <- capa_en_vivo(year, mapa)
    expect_match(resultado$mensajes[1], paste("Usando la copia local del GeoPackage de", year), info = mapa)
    revisar_capa(year, mapa, resultado)
  }
  # La capa de uniones es la que el INEGI llama union_p
  expect_identical(nrow(suppressMessages(sig_rnc(year, "union"))), uniones)
  expect_true("union_p" %in% sf::st_layers(rnc_ruta_local(paste0("rnc_", year, ".gpkg")))$name)
  # La clave de la localidad se llama CVEGEO desde 2025
  localidades_leidas <- suppressMessages(sig_rnc(year, "localidad"))
  expect_true("CVEGEO" %in% names(localidades_leidas))
  expect_identical(nrow(localidades_leidas), localidades)
  # El GeoPackage ocupa de 2.2 a 2.7 GB: no se conserva para las pruebas que siguen
  unlink(rnc_ruta_local(paste0("rnc_", year, ".gpkg")))
}

test_that("en vivo: el GeoPackage de 2025", {
  en_vivo()
  rnc_completo()
  revisar_gpkg(2025, "910 MB", 3343663L, 295211L)
})

test_that("en vivo: el GeoPackage de 2026", {
  en_vivo()
  rnc_completo()
  revisar_gpkg(2026, "1.1 GB", 4199185L, 294488L)
})
