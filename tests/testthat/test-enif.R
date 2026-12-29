# Pruebas de enif(). Los archivos de muestra (fixtures/enif) son inventados y tienen la
# forma de los cinco zip del INEGI; los genera data-raw/muestras_enif.R. El servidor local
# los entrega en las rutas reales del registro del paquete. En todas las ediciones hay tres
# viviendas (dos de la Ciudad de Mexico y una de Jalisco), cuatro hogares y ocho residentes.
# En cada hogar se elige a una persona de 18 a 70 años y, desde 2021, de 18 y mas: el hogar
# de una residente de 75 años no tiene persona elegida hasta 2018.

enif_silencio <- function(...) {
  suppressMessages(enif(...))
}

years_enif <- c(2012L, 2015L, 2018L, 2021L, 2024L)
hasta_2018_enif <- c("viviendas", "residentes", "modulo")
desde_2021_enif <- c("viviendas", "hogares", "residentes", "modulo")
tablas_enif <- list(
  "2012" = hasta_2018_enif, "2015" = hasta_2018_enif, "2018" = hasta_2018_enif, "2021" = desde_2021_enif,
  "2024" = desde_2021_enif
)

# Mensajes de una llamada, sin el de la descarga.
avisos_enif <- function(...) {
  mensajes <- testthat::capture_messages(enif(...))
  sub("\n$", "", mensajes[!grepl("^Descargando ", mensajes)])
}

# Las columnas de una tabla, sin sus atributos.
enif_columnas <- function(datos) {
  lapply(stats::setNames(names(datos), names(datos)), function(nombre) datos[[nombre]])
}

# Ediciones del registro ---------------------------------------------------------------

test_that("el registro tiene las cinco ediciones de la ENIF, con su descriptor", {
  withr::local_options(importinegi.registro_archivos = NULL)
  ediciones <- encuesta_ediciones("enif")
  expect_identical(ediciones$year, years_enif)
  expect_false(anyNA(ediciones))
  expect_identical(unique(ediciones$base), "microdatos")
  # Desde 2021 no hay DBF
  expect_identical(ediciones$formato, rep(c("dbf", "csv"), c(3, 2)))
  raiz <- "https://www.inegi.org.mx/contenidos/programas/enif/"
  expect_identical(ediciones$url, paste0(raiz, years_enif, "/microdatos/", c(
    "bases_enif2012_dbf.zip", "enif_2015_bd_dbf.zip", "enif_2018_bd_dbf.zip", "enif_2021_bd_csv.zip", "enif_2024_bd_csv.zip"
  )))
  expect_identical(ediciones$descriptor, paste0(raiz, c(
    "2012/doc/fd_enif2012.xlsx", "2015/doc/enif_2015_fd.xlsx", "2018/microdatos/enif_2018_fd.xlsx",
    "2021/microdatos/enif_2021_fd_pdf.zip", "2024/microdatos/enif_2024_fd.xlsx"
  )))
  archivos <- registro_paquete()$archivos
  expect_identical(sum(archivos$proyecto == "enif"), 16L)
})

test_that("cada edicion tiene sus tablas, con su llave y sus archivos", {
  tablas <- encuesta_tablas("enif")
  expect_identical(split(tablas$tabla, tablas$year), tablas_enif)
  # 21 archivos: la persona elegida viene en varios hasta 2018
  archivos <- lapply(tablas$archivos, encuesta_partes)
  expect_length(unlist(archivos), 21)
  expect_identical(lengths(archivos)[tablas$tabla == "modulo"], c(2L, 3L, 2L, 1L, 1L))
  expect_true(all(lengths(archivos)[tablas$tabla != "modulo"] == 1))
  # El INEGI solo publica la entidad en 2024, en las viviendas
  expect_identical(tablas$entidad, ifelse(tablas$year < 2024, NA, ifelse(tablas$tabla == "viviendas", "ENT", "viviendas")))
  # El nombre que el INEGI da a un archivo es siempre el de la misma tabla
  pares <- unique(data.frame(archivo = unlist(archivos), tabla = rep(tablas$tabla, lengths(archivos))))
  expect_identical(anyDuplicated(pares$archivo), 0L)
  expect_false(any(pares$archivo %in% tablas$tabla))
})

# Argumentos ---------------------------------------------------------------------------

test_that("enif() valida el a\u00f1o sin descargar", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  disponibles <- "A\u00f1os disponibles en enif(): 2012, 2015, 2018, 2021, 2024."
  sello <- paste0("Registro consultado: ", registro_generado(), ".")
  expect_error(enif(), paste("Falta indicar el a\u00f1o en `year` (un solo valor).", disponibles), fixed = TRUE)
  expect_error(enif(2020), paste("`year = 2020` no est\u00e1 disponible.", disponibles, sello), fixed = TRUE)
  expect_error(enif("modulo"), paste("`year = \"modulo\"` no es un a\u00f1o.", disponibles), fixed = TRUE)
})

test_that("enif() valida la entidad y la tabla sin descargar", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  expect_error(enif(2024, "Atlantis"), "No se reconoce la entidad `estado = \"Atlantis\"`.", fixed = TRUE)
  expect_error(
    enif(2024, "modulo"),
    "`estado = \"modulo\"` no es una entidad. \"modulo\" es una tabla: escr\u00edbela con `tabla = \"modulo\"`.", fixed = TRUE
  )
  opciones <- "Tablas de enif(2024): \"viviendas\", \"hogares\", \"residentes\", \"modulo\"."
  for (valor in list(NA, 3, character())) {
    expect_error(
      enif(2024, tabla = valor), paste("`tabla` debe ser el nombre de una o varias tablas.", opciones), fixed = TRUE
    )
  }
  expect_error(enif(2024, tabla = "usuarios"), paste("`tabla = \"usuarios\"` no es una tabla de la ENIF.", opciones), fixed = TRUE)
  expect_identical(encuesta_validar_tabla(c("MODULO", " hogares", "Modulo"), "enif", 2024L), c("modulo", "hogares"))
})

test_that("hasta 2018 no hay tabla de hogares, y el error dice con que se cuentan", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  # Con su nombre o con el del INEGI
  for (year in c(2012, 2015, 2018)) {
    for (escrita in c("hogares", "THOGAR")) {
      expect_error(enif(year, tabla = escrita), paste0(
        "La tabla \"hogares\" no existe en la edici\u00f3n ", year, ": existe en 2021 y 2024. En ", year, ", el INEGI no la ",
        "publica: los hogares se cuentan con \"residentes\". Tablas de enif(", year, "): \"viviendas\", \"residentes\", \"modulo\"."
      ), fixed = TRUE)
    }
  }
})

test_that("el nombre que el INEGI da a un archivo se reconoce en todas las ediciones", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  se_llama <- function(year, escrita, nombre) {
    expect_error(enif(year, tabla = escrita), paste0(
      "`tabla = \"", escrita, "\"` es el nombre que el INEGI da al archivo de esa tabla. En el paquete, esa tabla se llama \"",
      nombre, "\". Tablas de enif(", year, "): "
    ), fixed = TRUE)
  }
  se_llama(2024, "TSDEM", "residentes")
  se_llama(2024, "tmodulo", "modulo")
  # En 2012, el archivo no se llama como dice su descriptor: valen los dos nombres
  for (escrita in c("TSDEM", "stsdem_e2")) se_llama(2012, escrita, "residentes")
  for (escrita in c("TVIVIENDA", "stvivienda_e2")) se_llama(2012, escrita, "viviendas")
  # Las partes del cuestionario no se piden aparte
  partes <- list(
    "2012" = "\"stmodulo1_e2\" y \"stmodulo2_e2\"", "2015" = "\"tmodulo1\", \"tmodulo2\" y \"tmodulo3\"",
    "2018" = "\"tmodulo\" y \"tmodulo2\""
  )
  for (year in names(partes)) {
    for (escrita in c("tmodulo2", if (year == "2012") "stmodulo1_e2")) {
      expect_error(enif(year, tabla = escrita), paste0(
        "`tabla = \"", escrita, "\"` no se pide aparte: el INEGI publica la tabla de la persona elegida en ", partes[[year]],
        ", y enif() los une. Usa `tabla = \"modulo\"`. Tablas de enif(", year, "): "
      ), fixed = TRUE)
    }
  }
  expect_error(enif(2024, tabla = "tmodulo2"), "`tabla = \"tmodulo2\"` no es una tabla de la ENIF.", fixed = TRUE)
})

# Tablas -------------------------------------------------------------------------------

test_that("enif() devuelve las tablas de cada edicion en una lista", {
  servidor <- censo_local()
  factores <- list(
    "2012" = list(viviendas = "FAC_VIV", residentes = c("FAC_VIV", "FAC_PER"), modulo = c("FAC_VIV", "FAC_PER")),
    "2015" = list(viviendas = "FACTOR", residentes = "FACTOR", modulo = c("FACTOR", "FAC_PER")),
    "2018" = list(viviendas = "FAC_VIV", residentes = "FAC_HOG", modulo = "FAC_PER"),
    "2021" = list(viviendas = "FAC_VIV", hogares = "FAC_HOG", residentes = "FAC_HOG", modulo = "FAC_ELE"),
    "2024" = list(viviendas = "FAC_VIV", hogares = "FAC_HOG", residentes = "FAC_HOG", modulo = "FAC_PER")
  )
  for (year in years_enif) {
    antes <- descargas_encuesta(servidor, "enif")
    expect_no_warning(tablas <- enif_silencio(year))
    expect_identical(descargas_encuesta(servidor, "enif") - antes, 1L, info = year)
    nombres <- tablas_enif[[as.character(year)]]
    expect_named(tablas, nombres)
    filas <- c(viviendas = 3L, hogares = 4L, residentes = 8L, modulo = if (year >= 2021) 4L else 3L)
    expect_identical(vapply(tablas, nrow, integer(1)), filas[nombres], info = year)
    llaves <- attr(tablas, "llave")
    expect_match(attr(tablas, "fuente"), paste0("/enif/", year, "/microdatos/(bases_enif|enif_)", year, "(_bd)?_(dbf|csv)[.]zip$"))
    expect_match(attr(tablas, "descriptor"), paste0("/enif/", year, "/(microdatos|doc)/(fd_enif|enif_)", year, "(_fd|_fd_pdf)?[.](zip|xlsx)$"))
    for (nombre in nombres) {
      datos <- tablas[[nombre]]
      donde <- paste(year, nombre)
      expect_identical(class(datos), "data.frame", info = donde)
      expect_identical(names(datos), toupper(names(datos)), info = donde)
      expect_identical(anyDuplicated(names(datos)), 0L, info = donde)
      expect_identical(.row_names_info(datos), -nrow(datos), info = donde)
      # La llave identifica cada fila
      expect_identical(attr(datos, "llave"), llaves[[nombre]], info = donde)
      expect_identical(anyDuplicated(datos[llaves[[nombre]]]), 0L, info = donde)
      # Los factores de expansion son numeros en todas; lo demas es texto, salvo el estrato de 2012
      numericas <- names(datos)[vapply(datos, is.numeric, logical(1))]
      expect_setequal(numericas, c(factores[[as.character(year)]][[nombre]], if (year == 2012) "ESTRATO"))
      expect_true(all(vapply(datos[setdiff(names(datos), numericas)], is.character, logical(1))), info = donde)
    }
    # Con el orden en que se piden
    expect_named(enif_silencio(year, tabla = c("modulo", "viviendas")), c("modulo", "viviendas"))
    expect_identical(enif_silencio(year, tabla = "residentes"), tablas$residentes, ignore_attr = c("fuente", "descriptor"))
  }
  expect_message(enif(2024), "Descargando enif_2024_bd_csv.zip (3 MB)", fixed = TRUE)
})

test_that("enif() une las partes del cuestionario de la persona elegida y lo avisa", {
  censo_local()
  partes <- list(
    "2012" = "dos archivos: \"stmodulo1_e2\" y \"stmodulo2_e2\"",
    "2015" = "tres archivos: \"tmodulo1\", \"tmodulo2\" y \"tmodulo3\"",
    "2018" = "dos archivos: \"tmodulo\" y \"tmodulo2\""
  )
  ultima <- c("2012" = "P10_12_1C", "2015" = "P10_1", "2018" = "P9_1")
  for (year in names(partes)) {
    expect_identical(avisos_enif(year, tabla = "modulo"), paste0(
      "El INEGI publica la tabla de la persona elegida de la ENIF de ", year, " en ", partes[[year]], ". enif() los une en una ",
      "sola tabla, \"modulo\", con una fila por persona."
    ))
    # En 2012 vienen en distinto orden: cada persona conserva sus datos
    modulo <- enif_silencio(year, tabla = "modulo")
    expect_identical(modulo[[ultima[[year]]]], if (year == "2018") c("2", "1", "1") else c("4", "3", "1"), info = year)
    expect_identical(modulo$P3_1, c("5", "1", "2"), info = year)
    expect_equal(modulo$FAC_PER, c(120, 210, 310), info = year)
    expect_identical(avisos_enif(year, tabla = c("viviendas", "residentes")), character())
  }
  for (year in c(2021, 2024)) expect_identical(avisos_enif(year), character())
})

test_that("la persona elegida se une con las demas tablas por la llave", {
  censo_local()
  for (year in years_enif) {
    tablas <- enif_silencio(year)
    llave <- attr(tablas, "llave")
    # Hasta 2015, su renglon es R_SEL; en las demas, N_REN, como en los residentes
    persona <- if (year <= 2015) "R_SEL" else "N_REN"
    expect_identical(llave$modulo, c(llave$residentes[1:3], persona), info = year)
    residentes <- merge(tablas$modulo[llave$modulo], tablas$residentes, by.x = llave$modulo, by.y = llave$residentes)
    expect_identical(nrow(residentes), nrow(tablas$modulo), info = year)
    # Desde 2021 hay personas de 71 años y mas
    expect_setequal(residentes$EDAD, c("38", "25", "45", if (year >= 2021) "75"))
    expect_true(all(do.call(paste, tablas$modulo[llave$viviendas]) %in% do.call(paste, tablas$viviendas[llave$viviendas])))
  }
  # En 2012, su cuestionario no trae el sexo ni la edad; en 2024, la edad se llama EDAD_V
  expect_false(any(c("SEXO", "EDAD") %in% names(enif_silencio(2012, tabla = "modulo"))))
  expect_identical(enif_silencio(2024, tabla = "modulo")$EDAD_V, c("38", "25", "75", "45"))
})

test_that("el texto llega en UTF-8 y las celdas vacias, como NA", {
  censo_local()
  modulo <- enif_silencio(2015, tabla = "modulo")
  expect_identical(modulo$P6_6A, c("EMPE\u00d1AR\u00cdA LA TELEVISI\u00d3N", NA, "LE PEDIR\u00cdA A SU T\u00cdO"))
  expect_identical(modulo$P12_5_6A, c(NA, "S\u00d3LO CON SU ESPOSO", NA))
  # Desde 2021, la escolaridad de los residentes es solo la de la jefa o el jefe del hogar
  for (year in c(2021, 2024)) {
    residentes <- enif_silencio(year, tabla = "residentes")
    expect_identical(is.na(residentes$NIV), c(FALSE, TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, TRUE), info = year)
  }
  expect_identical(enif_silencio(2012, tabla = "viviendas")$P1_3, c(NA, "02", NA))
})

# Entidades ----------------------------------------------------------------------------

test_that("`estado` conserva las filas de las entidades pedidas en 2024", {
  censo_local()
  todas <- enif_silencio(2024)
  jalisco <- enif_silencio(2024, estado = "Jalisco")
  expect_identical(vapply(jalisco, nrow, integer(1)), c(viviendas = 1L, hogares = 1L, residentes = 2L, modulo = 1L))
  # Las tablas sin la entidad la toman de su vivienda
  vivienda <- todas$viviendas$LLAVEVIV[todas$viviendas$ENT == "14"]
  for (nombre in names(todas)) {
    propias <- todas[[nombre]][todas[[nombre]]$LLAVEVIV == vivienda, ]
    rownames(propias) <- NULL
    expect_identical(enif_columnas(jalisco[[nombre]]), enif_columnas(propias), info = nombre)
  }
  # Tambien si no se piden las viviendas, y la tabla no cambia de columnas
  expect_identical(enif_silencio(2024, "jal", "modulo"), jalisco$modulo, ignore_attr = TRUE)
  expect_identical(enif_silencio(2024, estado = c("cdmx", 14)), todas)
  expect_identical(enif_silencio(2024, estado = "nacional"), todas)
  expect_identical(avisos_enif(2024, "jal", "modulo"), paste0(
    "El INEGI publica la ENIF de 2024 en un solo archivo nacional: se descarga ese archivo (3 MB) y se conservan las filas de ",
    "Jalisco."
  ))
})

test_that("antes de 2024, `estado` devuelve todo el pais y lo avisa", {
  censo_local()
  for (year in c(2012, 2015, 2018, 2021)) {
    expect_identical(enif_silencio(year, estado = "Jalisco"), enif_silencio(year), info = year)
    expect_identical(avisos_enif(year, "Jalisco", "viviendas"), paste0(
      "El INEGI no publica la entidad federativa en la ENIF de ", year, ": se devuelve completa, con todo el pa\u00eds. `estado` ",
      "no puede elegir sus filas."
    ))
    expect_identical(avisos_enif(year, "nacional", "viviendas"), character())
  }
})

# Archivos -----------------------------------------------------------------------------

test_that("enif() no deja archivos temporales y lee una edicion que el registro agrega", {
  censo_local()
  antes <- list.files(tempdir(), pattern = "^importinegi_")
  de_2024 <- enif_silencio(2024)
  expect_identical(list.files(tempdir(), pattern = "^importinegi_"), antes)
  actual <- registro_paquete()
  archivos <- actual$archivos[actual$archivos$proyecto == "enif" & actual$archivos$edicion %in% 2024, ]
  # La carpeta cambia; el archivo se llama igual, porque el servidor local solo tiene ese
  for (columna in c("ruta", "url")) archivos[[columna]] <- sub("/2024/", "/2027/", archivos[[columna]], fixed = TRUE)
  archivos$edicion <- 2027L
  local_registro(
    archivos = rbind(actual$archivos, archivos),
    enif_bases = agregar_filas(actual$enif_bases, actual$enif_bases$year == 2024, year = 2027L),
    enif_tablas = agregar_filas(actual$enif_tablas, actual$enif_tablas$year == 2024, year = 2027L)
  )
  de_2027 <- enif_silencio(2027)
  for (nombre in names(de_2024)) {
    expect_identical(enif_columnas(de_2027[[nombre]]), enif_columnas(de_2024[[nombre]]), info = nombre)
  }
  expect_identical(nrow(enif_silencio(2027, "Jalisco", "residentes")), 2L)
  expect_error(enif(2030), "2021, 2024, 2027. Registro consultado", fixed = TRUE)
})

# bases_importinegi() ------------------------------------------------------------------

test_that("bases_importinegi() lista las ediciones de la ENIF", {
  withr::local_options(importinegi.registro_archivos = NULL)
  bases <- bases_importinegi("enif")
  expect_identical(bases$year, years_enif)
  expect_identical(unique(bases$base), "microdatos")
  expect_identical(bases$tablas, unname(vapply(tablas_enif, paste, "", collapse = ", ")))
  expect_identical(bases$descripcion, paste("Encuesta Nacional de Inclusi\u00f3n Financiera", years_enif))
  expect_identical(bases$formato, rep(c("dbf", "csv"), c(3, 2)))
  expect_equal(bases$tamano_mb, c(0.5, 1.2, 1.2, 1.9, 3))
})
