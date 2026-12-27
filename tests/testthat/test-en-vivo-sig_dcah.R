# Pruebas en vivo de sig_dcah(): descargan archivos reales del INEGI. Solo corren
# con IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# La forma y el contenido de las cuatro ediciones se revisaron el 25 de diciembre de
# 2026 en los archivos del INEGI, sin leer ninguno con sf. Estas pruebas leen las
# capas con la funcion y comprueban:
#
#   - que el servidor del INEGI atiende la descarga de una parte de cada zip;
#   - que cada capa es un solo objeto de clase sf, con las columnas que describe la
#     ayuda y el texto en UTF-8, con cualquiera de las tres maneras en que el INEGI
#     declara (o no) la codificacion;
#   - que las cifras de la ayuda y de la viñeta son las de los archivos: los
#     asentamientos, las localidades y los municipios de cada edicion, los codigos
#     postales "00000", las claves CVEGEO que no coinciden, los poligonos que sf
#     considera no validos y la memoria;
#   - que la proyeccion es la del Marco Geoestadistico, que el INEGI declara con otros
#     nombres en la edicion de 2025;
#   - que los ejemplos funcionan;
#   - que el registro del paquete coincide con los servicios del INEGI y con el
#     indice de cada zip.
#
# En los pull requests corren Colima en las cuatro ediciones, Jalisco y la capa de
# todo el pais de 2026 (47 MB). La opcion dcah_completo del flujo lee las 132 capas
# (300 MB) y compara la de todo el pais con las de las entidades.

dcah_completo <- function() {
  skip_if_not(
    identical(Sys.getenv("IMPORTINEGI_DCAH_COMPLETO"), "true"),
    "Las 132 capas de la Delimitacion de Colonias solo se leen con IMPORTINEGI_DCAH_COMPLETO=true"
  )
}

# Cifras de las capas de todo el pais, contadas en los archivos del INEGI.
cifras_dcah <- data.frame(
  year = 2023:2026,
  asentamientos = c(68071L, 75516L, 79775L, 85485L),
  localidades = c(7672L, 12579L, 14110L, 16354L),
  municipios = c(1047L, 1132L, 1205L, 1278L),
  sin_codigo = c(32416L, 35823L, 33622L, 24048L),
  irregulares = c(0L, 0L, 0L, 9L)
)

columnas_dcah_en_vivo <- c(
  "CVEGEO", "CVE_ENT", "CVE_MUN", "CVE_LOC", "CVE_ASEN", "CP", "FECHA_ACT", "INSTITUCIO", "NOM_ASEN", "TIPO"
)
claves_dcah <- c("CVE_ENT", "CVE_MUN", "CVE_LOC", "CVE_ASEN")
llave_dcah <- function(capa) do.call(paste0, unname(as.list(sf::st_drop_geometry(capa)[claves_dcah])))

# Llama a la funcion y guarda sus mensajes y el tiempo.
capa_dcah_en_vivo <- function(...) {
  mensajes <- character()
  segundos <- system.time(
    capa <- withCallingHandlers(
      sig_dcah(...),
      message = function(m) {
        mensajes <<- c(mensajes, sub("\n$", "", conditionMessage(m)))
        invokeRestart("muffleMessage")
      }
    )
  )[["elapsed"]]
  list(capa = capa, mensajes = mensajes, segundos = segundos)
}

# Comprueba una capa descargada, la describe en el registro de la ejecucion y
# devuelve sus cifras.
revisar_dcah <- function(etiqueta, year, resultado) {
  capa <- resultado$capa
  mensajes <- resultado$mensajes
  esperar_un_mapa(capa)
  expect_identical(attr(capa, "sf_column"), "GEOMETRY", info = etiqueta)
  expect_false(any(sf::st_is_empty(capa)), info = etiqueta)
  expect_true(all(sf::st_geometry_type(capa) %in% c("POLYGON", "MULTIPOLYGON")), info = etiqueta)
  expect_false(inherits(sf::st_geometry(capa), "sfc_GEOMETRY"), info = etiqueta)
  datos <- sf::st_drop_geometry(capa)
  expect_identical(names(datos)[seq_along(columnas_dcah_en_vivo)], columnas_dcah_en_vivo, info = etiqueta)
  propias <- datos[columnas_dcah_en_vivo]
  expect_true(all(vapply(propias, is.character, logical(1))), info = etiqueta)
  expect_false(anyNA(datos), info = etiqueta)
  # Texto valido, sin acentos dañados y con alguno
  valores <- unique(unlist(lapply(propias[c("NOM_ASEN", "TIPO", "INSTITUCIO")], unique), use.names = FALSE))
  expect_true(all(validUTF8(valores)), info = etiqueta)
  danados <- grep("\u00c3[^ -~]|\ufffd", valores, value = TRUE)
  expect_identical(danados, character(), info = etiqueta)
  letras <- "[\u00c1\u00c9\u00cd\u00d3\u00da\u00d1\u00e1\u00e9\u00ed\u00f3\u00fa\u00f1]"
  con_acento <- grep(letras, valores, value = TRUE)
  expect_gt(length(con_acento), 10)
  # Las cuatro claves juntas identifican a cada asentamiento
  llave <- llave_dcah(capa)
  expect_identical(anyDuplicated(llave), 0L, info = etiqueta)
  # Dentro de Mexico, en metros
  caja <- sf::st_bbox(capa)
  expect_true(
    caja[["xmin"]] > 900000 && caja[["xmax"]] < 4200000 && caja[["ymin"]] > 300000 && caja[["ymax"]] < 2500000,
    info = etiqueta
  )
  cifras <- list(
    asentamientos = nrow(capa), localidades = length(unique(substr(llave, 1, 9))),
    municipios = length(unique(substr(llave, 1, 5))), sin_codigo = sum(datos$CP == "00000"),
    irregulares = sum(datos$CVEGEO != llave)
  )
  # Los mensajes
  numero <- function(valor) format(valor, big.mark = ",")
  cobertura <- paste0(
    "^La capa tiene ", numero(cifras$asentamientos), " asentamientos de ", numero(cifras$municipios), " municipios[.]"
  )
  expect_match(mensajes, cobertura, all = FALSE, info = etiqueta)
  irregulares <- sum(grepl("una clave `CVEGEO` que no coincide", mensajes))
  expect_identical(irregulares, min(cifras$irregulares, 1L), info = etiqueta)
  expect_identical(
    mensajes[length(mensajes)],
    paste(
      "Proyecci\u00f3n cartogr\u00e1fica de la capa: C\u00f3nica Conforme de Lambert (en metros), con datum ITRF2008.",
      "Equivale a EPSG:6372."
    ),
    info = etiqueta
  )
  # La descarga fue solo de la capa
  expect_false(any(grepl("no acept\u00f3 la descarga parcial", mensajes)), info = etiqueta)
  tropiezos <- grep("^No se complet\u00f3", mensajes, value = TRUE)
  cat(
    "[en vivo] dcah ", etiqueta, ": ", paste(names(cifras), unlist(cifras), sep = "=", collapse = ", "), "; ",
    paste(names(datos), collapse = ","), "; ", sf::st_crs(capa)$input, "; tipos: ",
    paste(utils::head(names(sort(table(datos$TIPO), decreasing = TRUE)), 5), collapse = " | "), "; acentos: ",
    paste(utils::head(con_acento, 3), collapse = " | "), "; ", round(resultado$segundos), " s\n", sep = ""
  )
  if (length(tropiezos) > 0) {
    cat(paste0("[en vivo] dcah ", etiqueta, ", aviso: ", tropiezos, "\n"), sep = "")
  }
  cifras
}

test_that("EN VIVO: el registro de la Delimitaci\u00f3n de Colonias coincide con el INEGI", {
  dcah_productos <- registro_paquete()$dcah_productos
  dcah_archivos <- registro_paquete()$dcah_archivos
  en_vivo()
  memoria_borrar()
  productos <- suppressMessages(dcah_registro_productos())
  expect_identical(productos, dcah_productos, ignore_attr = TRUE)
  # No descarga ningun archivo: de cada uno lee solo su indice
  archivos <- suppressMessages(dcah_registro_archivos(productos))
  direccion <- c("year", "entidad", "ruta")
  expect_identical(archivos[direccion], dcah_archivos[direccion], ignore_attr = TRUE)
  expect_identical(archivos, dcah_archivos, ignore_attr = TRUE)
  cat("[en vivo] dcah registro: ", nrow(archivos), " archivos de ", nrow(productos), " ediciones; ", sep = "")
  mb <- function(x) paste(round(range(x) / 1024^2, 2), collapse = " a ")
  for (year in productos$year) {
    propios <- archivos[archivos$year == year, ]
    cat(year, ": todo el pais, ", round(propios$bytes_capa[1] / 1024^2, 1), " MB; por entidad, de ",
        mb(propios$bytes_capa[-1]), " MB. ", sep = "")
  }
  cat("\n")
})

test_that("EN VIVO: Colima en las cuatro ediciones", {
  en_vivo()
  skip_if_not_installed("sf")
  # Las dos maneras en que el Marco Geoestadistico declara la misma proyeccion
  marco <- list(
    una = sf::st_crs(suppressMessages(sig_mg(2025, "entidades", estado = "Colima"))),
    otra = sf::st_crs(suppressMessages(sig_mg(2024, "entidades", estado = "Colima")))
  )
  expect_false(marco$una == marco$otra)
  municipios <- suppressMessages(sig_mg(2025, "municipios", estado = "Colima"))
  for (year in 2023:2026) {
    resultado <- capa_dcah_en_vivo(year, "Colima")
    cifras <- revisar_dcah(paste(year, "Colima"), year, resultado)
    capa <- resultado$capa
    expect_identical(unique(capa$CVE_ENT), "06")
    expect_length(names(capa), 11)
    if (year == 2026) {
      expect_identical(cifras[1:3], list(asentamientos = 1056L, localidades = 167L, municipios = 10L))
    }
    # La edicion de 2025 usa una y las demas, la otra
    expect_identical(sf::st_crs(capa) == marco$una, year != 2025, info = year)
    expect_identical(sf::st_crs(capa) == marco$otra, year == 2025, info = year)
    # st_transform() no cambia las coordenadas
    for (destino in marco) {
      expect_equal(sf::st_coordinates(sf::st_transform(capa, destino)), sf::st_coordinates(capa), tolerance = 1e-9, info = year)
    }
    # Los asentamientos caen en el municipio de su clave, salvo unos 25 de la
    # frontera entre Colima (002) y Villa de Alvarez (010), que forman una sola
    # ciudad: el catastro de uno entrego colonias que en el Marco Geoestadistico
    # estan en el otro. En todo el pais son 140 de los 85,485 de 2026
    puntos <- suppressWarnings(sf::st_point_on_surface(sf::st_make_valid(sf::st_transform(capa, sf::st_crs(municipios)))))
    dentro <- sf::st_drop_geometry(sf::st_join(puntos, municipios["CVE_MUN"]))
    expect_false(anyNA(dentro$CVE_MUN.y), info = year)
    en_otro <- dentro[which(dentro$CVE_MUN.x != dentro$CVE_MUN.y), ]
    expect_true(all(c(en_otro$CVE_MUN.x, en_otro$CVE_MUN.y) %in% c("002", "010")), info = year)
    expect_lt(nrow(en_otro), 40)
    # No se descargo el zip completo
    carpeta <- file.path(getOption("importinegi.cache_dir"), "dcah")
    expect_true(file.exists(file.path(carpeta, paste0("dcah_", year, "_06.zip"))))
    expect_false(file.exists(file.path(carpeta, paste0(year, "_06_colima.zip"))))
  }
})

test_that("EN VIVO: la capa de todo el pa\u00eds de 2026 es como la describen la ayuda y la vi\u00f1eta", {
  en_vivo()
  skip_if_not_installed("sf")
  resultado <- capa_dcah_en_vivo(2026)
  cifras <- revisar_dcah("2026 nacional", 2026, resultado)
  expect_identical(cifras, as.list(cifras_dcah[cifras_dcah$year == 2026, -1]), ignore_attr = TRUE)
  capa <- resultado$capa
  # Unos 140 MB, ya leida
  memoria <- as.numeric(utils::object.size(capa)) / 1024^2
  expect_true(memoria > 125 && memoria < 155, label = paste(round(memoria), "MB"))
  # Cerca de 100 poligonos no validos, que se corrigen como dice la ayuda
  no_validos <- which(!sf::st_is_valid(capa))
  expect_true(length(no_validos) > 80 && length(no_validos) < 120, label = paste(length(no_validos), "no validos"))
  expect_true(all(sf::st_is_valid(sf::st_make_valid(capa[no_validos, ]))))
  # Una CVEGEO repetida; el Estado de Mexico y Veracruz, muy incompletos
  expect_identical(sum(duplicated(capa$CVEGEO)), 1L)
  municipios <- tapply(capa$CVE_MUN, capa$CVE_ENT, function(x) length(unique(x)))
  expect_length(municipios, 32)
  expect_identical(as.integer(municipios[c("15", "30")]), c(17L, 12L))
  # Mayusculas y minusculas
  expect_true(all(c("Colonia", "Fraccionamiento", "Ninguno") %in% capa$TIPO))
  cat("[en vivo] dcah 2026 nacional: ", round(memoria), " MB en memoria; ", length(no_validos), " poligonos no validos; ",
      sum(capa$NOM_ASEN == "Ninguno"), " sin nombre\n", sep = "")
})

test_that("EN VIVO: los ejemplos de la ayuda y de la vi\u00f1eta", {
  en_vivo()
  skip_if_not_installed("sf")
  jalisco <- suppressMessages(sig_dcah(2026, estado = "Jalisco"))
  expect_identical(nrow(jalisco), 8269L)
  guadalajara <- jalisco[jalisco$CVE_MUN == "039", ]
  esperar_un_mapa(guadalajara)
  expect_gt(nrow(guadalajara), 100)
  expect_true("Colonia" %in% names(table(guadalajara$TIPO)))
  # Dos de cada tres no tienen codigo postal; los de Guadalajara lo tienen todos
  con_codigo <- jalisco[jalisco$CP != "00000", ]
  expect_false("00000" %in% con_codigo$CP)
  expect_true(nrow(con_codigo) > 1000 && nrow(con_codigo) < nrow(jalisco), label = paste(nrow(con_codigo), "con codigo"))
  # El punto esta en el centro de Guadalajara
  punto <- sf::st_sfc(sf::st_point(c(-103.347, 20.677)), crs = 4326)
  punto <- sf::st_transform(punto, sf::st_crs(guadalajara))
  hallado <- guadalajara[punto, ]
  expect_gte(nrow(hallado), 1)
  # El nombre del municipio, sin perder ningun asentamiento
  municipios <- sf::st_drop_geometry(suppressMessages(sig_mg(2025, "municipios", estado = "Jalisco")))
  unida <- merge(jalisco, municipios[, c("CVE_ENT", "CVE_MUN", "NOMGEO")])
  esperar_un_mapa(unida)
  expect_identical(nrow(unida), nrow(jalisco))
  expect_identical(unique(unida$NOMGEO[unida$CVE_MUN == "039"]), "Guadalajara")
  cat("[en vivo] dcah ejemplos: ", nrow(jalisco), " asentamientos en Jalisco, ", nrow(con_codigo), " con codigo postal; ",
      nrow(guadalajara), " en Guadalajara; el punto esta en ", paste(hallado$TIPO, hallado$NOM_ASEN, collapse = " y "),
      "\n", sep = "")
})

test_that("EN VIVO: las 132 capas, y la de todo el pa\u00eds contra las de las entidades", {
  en_vivo()
  dcah_completo()
  skip_if_not_installed("sf")
  marco <- sf::st_drop_geometry(suppressMessages(sig_mg(2025, "municipios")))
  por_entidad <- table(marco$CVE_ENT)
  expect_identical(sum(por_entidad), 2478L)
  primera <- NULL
  for (year in 2023:2026) {
    nacional <- capa_dcah_en_vivo(year)
    cifras <- revisar_dcah(paste(year, "nacional"), year, nacional)
    expect_identical(cifras, as.list(cifras_dcah[cifras_dcah$year == year, -1]), ignore_attr = TRUE, info = year)
    entidades <- capa_dcah_en_vivo(year, estado = 1:32)
    revisar_dcah(paste(year, "32 entidades"), year, entidades)
    nacional <- nacional$capa
    entidades <- entidades$capa
    # Solo la capa de todo el pais de 2024 trae otras columnas
    extra <- setdiff(names(nacional), c(columnas_dcah_en_vivo, "GEOMETRY"))
    expect_identical(extra, if (year == 2024) c("SHAPE_LENG", "SHAPE_AREA") else character(), info = year)
    expect_identical(names(entidades), c(columnas_dcah_en_vivo, "GEOMETRY"), info = year)
    # Los mismos registros, con los mismos atributos y la misma geometria
    nacional <- nacional[order(llave_dcah(nacional)), ]
    entidades <- entidades[order(llave_dcah(entidades)), ]
    for (columna in columnas_dcah_en_vivo) {
      expect_identical(nacional[[columna]], entidades[[columna]], info = paste(year, columna))
    }
    vertices <- function(capa) unname(sf::st_coordinates(capa)[, 1:2])
    expect_equal(vertices(nacional), vertices(entidades), tolerance = 1e-9, info = year)
    no_validos <- sum(!sf::st_is_valid(nacional))
    completas <- tapply(nacional$CVE_MUN, nacional$CVE_ENT, function(x) length(unique(x)))
    completas <- sum(completas[names(por_entidad)] == por_entidad, na.rm = TRUE)
    if (year == 2023) {
      primera <- nacional
    }
    if (year == 2026) {
      # Lo que dicen la ayuda y la viñeta
      expect_identical(completas, 14L)
      siguen <- intersect(llave_dcah(primera), llave_dcah(nacional))
      expect_identical(length(siguen), 67024L)
    }
    cat("[en vivo] dcah ", year, ": ", no_validos, " poligonos no validos; ", completas,
        " entidades con asentamientos en todos sus municipios\n", sep = "")
    rm(nacional, entidades)
    gc()
  }
})
