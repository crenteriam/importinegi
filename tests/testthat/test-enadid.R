# Pruebas de enadid(). Los archivos de muestra (fixtures/enadid) son inventados y tienen
# la forma de los seis zip del INEGI; los genera data-raw/muestras_enadid.R. El servidor
# local los entrega en las rutas reales del registro del paquete. En todas las ediciones
# hay tres viviendas (dos de la Ciudad de Mexico y una de Jalisco), cuatro hogares, ocho
# residentes, cuatro mujeres de 15 a 54 años, cinco embarazos y tres migrantes; en 1992 y
# 1997, ademas, tres defunciones y un jefe del hogar que vive en otro lugar.

enadid_silencio <- function(...) {
  suppressMessages(enadid(...))
}

years_enadid <- c(1992L, 1997L, 2009L, 2014L, 2018L, 2023L)
comunes_enadid <- c("hogares", "residentes", "mujeres", "embarazos", "migrantes")
de_1997_enadid <- c("penultimo_embarazo", "anticonceptivos", "uniones")
tablas_enadid <- list(
  "1992" = c(comunes_enadid, "defunciones"), "1997" = c(comunes_enadid, "defunciones", de_1997_enadid),
  "2009" = comunes_enadid, "2014" = c("viviendas", comunes_enadid), "2018" = c("viviendas", comunes_enadid),
  "2023" = c("viviendas", comunes_enadid)
)
filas_enadid <- c(
  viviendas = 3L, hogares = 4L, residentes = 8L, mujeres = 4L, embarazos = 5L, migrantes = 3L, defunciones = 3L,
  penultimo_embarazo = 2L, anticonceptivos = 3L, uniones = 2L
)

# Mensajes de una llamada, sin el de la descarga.
avisos_enadid <- function(...) {
  mensajes <- testthat::capture_messages(enadid(...))
  sub("\n$", "", mensajes[!grepl("^Descargando ", mensajes)])
}

# Las columnas de una tabla, sin sus atributos.
enadid_columnas <- function(datos) {
  lapply(stats::setNames(names(datos), names(datos)), function(nombre) datos[[nombre]])
}

# Ediciones del registro ---------------------------------------------------------------

test_that("el registro tiene las seis ediciones de la ENADID, con su descriptor", {
  withr::local_options(importinegi.registro_archivos = NULL)
  ediciones <- encuesta_ediciones("enadid")
  expect_identical(ediciones$year, years_enadid)
  expect_false(anyNA(ediciones))
  expect_identical(unique(ediciones$base), "microdatos")
  # El DBF de 2023 corto una columna: se lee el CSV
  expect_identical(ediciones$formato, rep(c("dbf", "csv"), c(5, 1)))
  raiz <- "https://www.inegi.org.mx/contenidos/programas/enadid/"
  expect_identical(ediciones$url, paste0(
    raiz, years_enadid, "/microdatos/base_datos_enadid", c("92", "97", "09", "14", "18", "23"), "_", ediciones$formato, ".zip"
  ))
  # En 2018, la pagina tiene ademas los archivos de una prueba estadistica, con su propio
  # descriptor
  expect_identical(ediciones$descriptor, paste0(raiz, c(
    "1992/doc/fd_enadid92_pdf.zip", "1997/doc/fd_enadid97_pdf.zip", "2009/doc/fd_enadid09.pdf", "2014/doc/fd_enadid14.xlsx",
    "2018/doc/fd_enadid18.xlsx", "2023/microdatos/fd_enadid23.xlsx"
  )))
  archivos <- registro_paquete()$archivos
  expect_identical(sum(archivos$proyecto == "enadid"), 20L)
})

test_that("cada edicion tiene sus tablas, con su llave y sus archivos", {
  tablas <- encuesta_tablas("enadid")
  expect_identical(split(tablas$tabla, tablas$year), tablas_enadid)
  # 44 archivos: las mujeres son dos en todas las ediciones
  archivos <- lapply(tablas$archivos, encuesta_partes)
  expect_length(unlist(archivos), 44)
  expect_identical(lengths(archivos) == 2, tablas$tabla == "mujeres")
  expect_identical(tablas$entidad, ifelse(tablas$year == 1992, "IENT", "ENT"))
  # El nombre que el INEGI da a un archivo es siempre el de la misma tabla
  pares <- unique(data.frame(archivo = unlist(archivos), tabla = rep(tablas$tabla, lengths(archivos))))
  expect_identical(anyDuplicated(pares$archivo), 0L)
  expect_false(any(pares$archivo %in% tablas$tabla))
})

# Argumentos ---------------------------------------------------------------------------

test_that("enadid() valida el a\u00f1o sin descargar", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  disponibles <- "A\u00f1os disponibles en enadid(): 1992, 1997, 2009, 2014, 2018, 2023."
  sello <- paste0("Registro consultado: ", registro_generado(), ".")
  expect_error(enadid(), paste("Falta indicar el a\u00f1o en `year` (un solo valor).", disponibles), fixed = TRUE)
  expect_error(enadid(2020), paste("`year = 2020` no est\u00e1 disponible.", disponibles, sello), fixed = TRUE)
  expect_error(enadid(2006), paste(
    "`year = 2006` no est\u00e1 disponible. El INEGI no publica los archivos de esa edici\u00f3n, que levant\u00f3 el Instituto",
    "Nacional de Salud P\u00fablica.", disponibles, sello
  ), fixed = TRUE)
  expect_error(enadid("mujeres"), "`year = \"mujeres\"` no es un a\u00f1o")
})

test_that("enadid() valida la entidad y la tabla sin descargar", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  expect_error(enadid(2023, "Atlantis"), "No se reconoce la entidad `estado = \"Atlantis\"`.", fixed = TRUE)
  expect_error(
    enadid(2023, "mujeres"),
    "`estado = \"mujeres\"` no es una entidad. \"mujeres\" es una tabla: escr\u00edbela con `tabla = \"mujeres\"`.", fixed = TRUE
  )
  opciones <- "Tablas de enadid(2023): \"viviendas\", \"hogares\", \"residentes\", \"mujeres\", \"embarazos\", \"migrantes\"."
  for (valor in list(NA, 3, character())) {
    expect_error(
      enadid(2023, tabla = valor), paste("`tabla` debe ser el nombre de una o varias tablas.", opciones), fixed = TRUE
    )
  }
  expect_error(enadid(2023, tabla = "sdem"), paste("`tabla = \"sdem\"` no es una tabla de la ENADID.", opciones), fixed = TRUE)
  # Una tabla de otras ediciones, con su nombre o con el del INEGI
  for (escrita in c("defunciones", "Mortalidad")) {
    expect_error(enadid(2023, tabla = escrita), paste(
      "La tabla \"defunciones\" no existe en la edici\u00f3n 2023: existe en 1992 y 1997.", opciones
    ), fixed = TRUE)
  }
  for (year in c(1992, 1997, 2009)) {
    expect_error(enadid(year, tabla = "viviendas"), paste0(
      "La tabla \"viviendas\" no existe en la edici\u00f3n ", year, ": existe en 2014, 2018 y 2023. En ", year,
      ", el INEGI publica los datos de la vivienda en la tabla \"hogares\". Tablas de enadid(", year, "): \"hogares\", "
    ), fixed = TRUE)
  }
  # El nombre que el INEGI da a un archivo
  expect_error(enadid(2023, tabla = "TSDEM"), paste(
    "`tabla = \"TSDEM\"` es el nombre que el INEGI da al archivo de esa tabla. En el paquete, esa tabla se llama",
    "\"residentes\".", opciones
  ), fixed = TRUE)
  expect_error(enadid(2023, tabla = "tmujer2"), paste(
    "`tabla = \"tmujer2\"` no se pide aparte: el INEGI publica la tabla de mujeres en \"tmujer1\" y \"tmujer2\", y enadid()",
    "los une. Usa `tabla = \"mujeres\"`.", opciones
  ), fixed = TRUE)
  # En 1992 es parte de las mujeres; en 1997 hay ademas una tabla con la historia
  expect_error(enadid(1992, tabla = "anticoncepcion"), "Usa `tabla = \"mujeres\"`. Tablas de enadid(1992)", fixed = TRUE)
  expect_error(enadid(1997, tabla = "anticoncepci\u00f3n"), paste(
    "Usa `tabla = \"mujeres\"`. La historia de uso de anticonceptivos est\u00e1 en la tabla \"anticonceptivos\".",
    "Tablas de enadid(1997)"
  ), fixed = TRUE)
  expect_identical(
    encuesta_validar_tabla(c("MUJERES", " penultimo embarazo", "Mujeres"), "enadid", 1997L), c("mujeres", "penultimo_embarazo")
  )
})

# Tablas -------------------------------------------------------------------------------

test_that("enadid() devuelve las tablas de cada edicion en una lista", {
  servidor <- censo_local()
  factores <- list(
    "1992" = c("FVIV", "FMUJ", "FMUJ", "FVIV"), "1997" = c("FAC_VIV", "FAC_MUJ", "FAC_MUJ", "FAC_VIV"),
    "2009" = c("FAC_VIV", "FAC_MUJER", "FAC_MUJER", "FAC_VIV"), "2014" = c("FAC_VIV", "FAC_PER", "FAC_PER", "FAC_VIV"),
    "2018" = c("FAC_VIV", "FAC_PER", "FAC_PER", "FAC_VIV"), "2023" = c("FAC_VIV", "FAC_MOD", "FAC_PER", "FAC_HOG")
  )
  for (year in years_enadid) {
    antes <- descargas_encuesta(servidor, "enadid")
    expect_no_warning(tablas <- enadid_silencio(year))
    expect_identical(descargas_encuesta(servidor, "enadid") - antes, 1L, info = year)
    nombres <- tablas_enadid[[as.character(year)]]
    expect_named(tablas, nombres)
    expect_identical(vapply(tablas, nrow, integer(1)), filas_enadid[nombres], info = year)
    llaves <- attr(tablas, "llave")
    expect_match(attr(tablas, "fuente"), paste0("/enadid/", year, "/microdatos/base_datos_enadid[0-9]{2}_(dbf|csv)[.]zip$"))
    expect_match(attr(tablas, "descriptor"), paste0("/enadid/", year, "/(microdatos|doc)/fd_enadid[0-9]{2}(_pdf)?[.](zip|pdf|xlsx)$"))
    factor <- factores[[as.character(year)]]
    for (nombre in nombres) {
      datos <- tablas[[nombre]]
      donde <- paste(year, nombre)
      expect_identical(class(datos), "data.frame", info = donde)
      expect_identical(names(datos), toupper(names(datos)), info = donde)
      expect_identical(anyDuplicated(names(datos)), 0L, info = donde)
      expect_identical(.row_names_info(datos), -nrow(datos), info = donde)
      expect_identical(attr(datos, "llave"), llaves[[nombre]], info = donde)
      # La llave identifica cada fila, salvo en tres tablas, donde es la del hogar
      sin_llave <- donde %in% c("1992 migrantes", "1992 defunciones", "2009 migrantes")
      expect_identical(anyDuplicated(datos[llaves[[nombre]]]) > 0, sin_llave, info = donde)
      if (sin_llave) expect_identical(llaves[[nombre]], llaves$hogares, info = donde)
      # Los factores de expansion son numeros en todas; lo demas es texto
      del_hogar <- nombre %in% c("viviendas", "hogares", "residentes")
      suyo <- if (del_hogar) factor[1] else if (nombre == "mujeres") factor[2] else if (nombre %in% c("migrantes", "defunciones")) factor[4] else factor[3]
      numericas <- names(datos)[vapply(datos, is.numeric, logical(1))]
      expect_setequal(numericas, c(suyo, if (year == 2009 && nombre %in% c("mujeres", "embarazos")) "IND_MUJ_OK"))
      expect_true(all(vapply(datos[setdiff(names(datos), numericas)], is.character, logical(1))), info = donde)
    }
  }
  expect_message(enadid(2023), "Descargando base_datos_enadid23_csv.zip (42.8 MB)", fixed = TRUE)
})

test_that("enadid() une las dos partes del cuestionario de la mujer y lo avisa", {
  censo_local()
  archivos <- list(
    "1992" = c("fecundidad_1", "anticoncepcion"), "1997" = c("e97cmu", "e97smu"), "2009" = c("tr_cmu", "tr_smi"),
    "2014" = c("tmmujer1", "tmmujer2"), "2018" = c("tmujer1", "tmujer2"), "2023" = c("tmujer1", "tmujer2")
  )
  edad <- c("1992" = "P9_2", "1997" = "P9_2A", "2009" = "P5_2_1", "2014" = "P5_2", "2018" = "P5_2_1", "2023" = "P5_2_1")
  segunda <- c("1992" = "P11_12A", "1997" = "P13_1A", "2009" = "P8_21", "2014" = "P9_10", "2018" = "P9_13", "2023" = "P9_13")
  for (year in names(archivos)) {
    mensajes <- avisos_enadid(year, tabla = "mujeres")
    expect_identical(tail(mensajes, 1), paste0(
      "El INEGI publica la tabla de mujeres de la ENADID de ", year, " en dos archivos: \"", archivos[[year]][1], "\" y \"",
      archivos[[year]][2], "\". enadid() los une en una sola tabla, \"mujeres\", con una fila por mujer."
    ))
    expect_length(mensajes, if (year == "2023") 2 else 1)
    # En 2009, 2018 y 2023 vienen en distinto orden: cada mujer conserva sus datos
    mujeres <- enadid_silencio(year, tabla = "mujeres")
    expect_identical(mujeres[[edad[[year]]]], c("38", "16", "25", "44"), info = year)
    expect_true(segunda[[year]] %in% names(mujeres), info = year)
    if ("EDAD_MUJ" %in% names(mujeres)) expect_identical(mujeres$EDAD_MUJ, c("038", "016", "025", "044"), info = year)
    expect_length(avisos_enadid(year, tabla = c("hogares", "embarazos")), if (year == "2023") 1 else 0)
  }
})

test_that("enadid() dice que los residentes de 1992 y 1997 incluyen jefes que viven en otro lugar", {
  censo_local()
  aviso <- function(year, columna) {
    paste0(
      "La tabla \"residentes\" de la ENADID de ", year, " incluye a un jefe del hogar que vive en otro lugar, y el INEGI no lo ",
      "cuenta en la poblaci\u00f3n. Para calcularla, quita las filas en que `", columna, "` es \"1\" o \"2\": ver ?enadid."
    )
  }
  expect_identical(avisos_enadid(1992, tabla = "residentes"), aviso(1992, "P3_5"))
  expect_identical(avisos_enadid(1997, tabla = "residentes"), aviso(1997, "P3_6"))
  expect_identical(tail(avisos_enadid(1992), 1), aviso(1992, "P3_5"))
  # Se cuentan en lo que se devuelve: ese hogar es de Jalisco
  expect_identical(tail(avisos_enadid(1997, "Jalisco", "residentes"), 1), aviso(1997, "P3_6"))
  expect_length(avisos_enadid(1997, "cdmx", "residentes"), 1)
  expect_identical(avisos_enadid(1992, tabla = "hogares"), character())
  expect_identical(avisos_enadid(2009, tabla = "residentes"), character())
  # Las filas se conservan
  residentes <- enadid_silencio(1992, tabla = "residentes")
  expect_identical(sum(!residentes$P3_5 %in% c("1", "2")), 7L)
  # Con varios, en plural
  varios <- residentes[rep(which(residentes$P3_5 == "2"), 1324), ]
  en_plural <- "incluye a 1,324 jefes del hogar que viven en otro lugar, y el INEGI no los cuenta en la poblaci\u00f3n."
  expect_message(enadid_avisar_jefes(varios, "residentes", 1992), en_plural, fixed = TRUE)
  # Los miles llevan coma tambien donde la coma es el signo decimal, sin advertencias
  withr::local_options(OutDec = ",")
  expect_no_warning(expect_message(enadid_avisar_jefes(varios, "residentes", 1992), en_plural, fixed = TRUE))
})

test_that("el texto llega en UTF-8, las celdas vacias, como NA, y la nota de 2023, en su atributo", {
  censo_local()
  # Los DBF de 1992 y 1997 usan la pagina 850 y no la declaran
  expect_identical(
    enadid_silencio(1997, tabla = "mujeres")$P12_11D,
    c("T\u00c9 DE RUDA Y OR\u00c9GANO", NA, "\u00d3VULOS, SEG\u00daN LA SE\u00d1ORA", NA)
  )
  expect_identical(
    enadid_silencio(1992, tabla = "mujeres")$P11_12C, c("T\u00c9 DE RUDA Y OR\u00c9GANO", NA, "\u00d3VULOS, SEG\u00daN LA SE\u00d1", NA)
  )
  # Los datos de la vivienda vienen solo en su primer hogar hasta 2009
  expect_identical(is.na(enadid_silencio(2009, tabla = "hogares")$P1_1), c(FALSE, FALSE, TRUE, FALSE))
  mensajes <- testthat::capture_messages(tablas <- enadid(2023))
  expect_match(mensajes, "Nota del INEGI sobre los archivos de la ENADID de 2023:\n.*actualiz\u00f3 la tabla TMujer1", all = FALSE)
  expect_match(attr(tablas, "nota"), "actualiz\u00f3 la tabla TMujer1")
  expect_identical(tablas$mujeres$P8_1_14C, c("19", NA, "19", NA))
  expect_null(attr(enadid_silencio(2018), "nota"))
})

# Entidades ----------------------------------------------------------------------------

test_that("`estado` conserva las filas de las entidades pedidas en todas las ediciones", {
  censo_local()
  de_jalisco <- c(
    viviendas = 1L, hogares = 1L, residentes = 2L, mujeres = 1L, embarazos = 2L, migrantes = 2L, defunciones = 0L,
    penultimo_embarazo = 1L, anticonceptivos = 0L, uniones = 2L
  )
  for (year in years_enadid) {
    todas <- enadid_silencio(year)
    jalisco <- enadid_silencio(year, estado = "Jalisco")
    expect_identical(vapply(jalisco, nrow, integer(1)), de_jalisco[names(todas)], info = year)
    entidad <- if (year == 1992) "IENT" else "ENT"
    for (nombre in names(todas)) {
      propias <- todas[[nombre]][todas[[nombre]][[entidad]] == "14", ]
      rownames(propias) <- NULL
      expect_identical(enadid_columnas(jalisco[[nombre]]), enadid_columnas(propias), info = paste(year, nombre))
    }
    expect_identical(enadid_silencio(year, estado = c("cdmx", 14)), todas, info = year)
    expect_identical(enadid_silencio(year, estado = "nacional"), todas, info = year)
  }
  expect_match(avisos_enadid(2018, "jal", "hogares"), paste0(
    "El INEGI publica la ENADID de 2018 en un solo archivo nacional: se descarga ese archivo (28.8 MB) y se conservan las ",
    "filas de Jalisco."
  ), fixed = TRUE)
})

# Archivos -----------------------------------------------------------------------------

test_that("enadid() no deja archivos temporales y lee una edicion que el registro agrega", {
  censo_local()
  antes <- list.files(tempdir(), pattern = "^importinegi_")
  de_2023 <- enadid_silencio(2023)
  expect_identical(list.files(tempdir(), pattern = "^importinegi_"), antes)
  actual <- registro_paquete()
  archivos <- actual$archivos[actual$archivos$proyecto == "enadid" & actual$archivos$edicion %in% 2023, ]
  for (columna in c("ruta", "url")) archivos[[columna]] <- gsub("2023", "2028", archivos[[columna]], fixed = TRUE)
  archivos$edicion <- 2028L
  local_registro(
    archivos = rbind(actual$archivos, archivos),
    enadid_bases = agregar_filas(actual$enadid_bases, actual$enadid_bases$year == 2023, year = 2028L),
    enadid_tablas = agregar_filas(actual$enadid_tablas, actual$enadid_tablas$year == 2023, year = 2028L)
  )
  de_2028 <- enadid_silencio(2028)
  for (nombre in names(de_2023)) {
    expect_identical(enadid_columnas(de_2028[[nombre]]), enadid_columnas(de_2023[[nombre]]), info = nombre)
  }
  expect_identical(nrow(enadid_silencio(2028, "Jalisco", "residentes")), 2L)
  expect_error(enadid(2033), "2018, 2023, 2028. Registro consultado", fixed = TRUE)
})

# bases_importinegi() ------------------------------------------------------------------

test_that("bases_importinegi() lista las ediciones de la ENADID", {
  withr::local_options(importinegi.registro_archivos = NULL)
  bases <- bases_importinegi("enadid")
  expect_identical(bases$year, years_enadid)
  expect_identical(unique(bases$base), "microdatos")
  expect_identical(bases$tablas, unname(vapply(tablas_enadid, paste, "", collapse = ", ")))
  expect_identical(bases$descripcion, paste("Encuesta Nacional de la Din\u00e1mica Demogr\u00e1fica", years_enadid))
  expect_identical(bases$formato, rep(c("dbf", "csv"), c(5, 1)))
  expect_equal(bases$tamano_mb, c(8.8, 13.6, 20.9, 21.1, 28.8, 42.8))
})
