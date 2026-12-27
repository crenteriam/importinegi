# Pruebas de enut(). Los archivos de muestra (fixtures/enut) son inventados y
# tienen la forma de los cinco zip del INEGI; los genera
# data-raw/muestras_enut.R. El servidor local los entrega en las rutas reales
# del registro del paquete. En todas las ediciones hay tres viviendas (dos de la
# Ciudad de Mexico y una de Jalisco), cuatro hogares, ocho residentes y seis
# personas de 12 años o mas; en las bases de poblacion indigena, dos viviendas,
# dos hogares, tres residentes y dos personas de 12 años o mas.

enut_silencio <- function(...) {
  suppressMessages(enut(...))
}

# Las columnas de una tabla, sin sus atributos.
enut_columnas <- function(datos) {
  lapply(stats::setNames(names(datos), names(datos)), function(nombre) datos[[nombre]])
}

ruta_enut <- function(servidor, archivo) {
  servidor$url(paste0("/contenidos/programas/enut/", archivo))
}

# Las siete bases que publica el INEGI, con sus tablas.
bases_enut <- function() {
  list(
    list(year = 2002, base = "general", tablas = c("hogar", "sdem", "modulo", "noresidentes")),
    list(
      year = 2009, base = "general",
      tablas = c("vivienda", "hogar", "sdem", "modulo", "cuidados", "noresidentes")
    ),
    list(year = 2014, base = "general", tablas = c("vivienda", "hogar", "sdem", "modulo", "noresidentes")),
    list(year = 2014, base = "indigena", tablas = c("vivienda", "hogar", "sdem", "modulo", "noresidentes")),
    list(year = 2019, base = "general", tablas = c("vivienda", "hogar", "sdem", "modulo")),
    list(year = 2019, base = "indigena", tablas = c("vivienda", "hogar", "sdem", "modulo")),
    list(year = 2024, base = "general", tablas = c("vivienda", "hogar", "sdem", "modulo", "var_crea"))
  )
}

# Pone una muestra en una carpeta que sirve como copia local, con el nombre del zip
# de la edicion `year`: enut() la lee sin descargar nada. Sirve para leer una
# muestra a la que le falta algo o la de otra edicion.
con_muestra <- function(archivo, year, entorno = parent.frame()) {
  withr::local_options(
    importinegi.base = "http://127.0.0.1:9", importinegi.cache = TRUE,
    importinegi.cache_dir = withr::local_tempdir(.local_envir = entorno), importinegi.registro_archivos = NULL,
    .local_envir = entorno
  )
  destino <- ruta_cache(enut_elegir(year)$url)
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  file.copy(muestra(file.path("enut", archivo)), destino)
  invisible(destino)
}

# Ediciones del registro ---------------------------------------------------------------

test_that("el registro tiene las cinco ediciones de la ENUT, con su descriptor", {
  withr::local_options(importinegi.registro_archivos = NULL)
  ediciones <- encuesta_ediciones("enut")
  expect_named(ediciones, c("year", "base", "titulo", "formato", "url", "tamano", "bytes", "descriptor"))
  expect_false(anyNA(ediciones))
  # Una fila por edicion y base: las dos de 2014 vienen en el mismo zip, y las de 2019
  expect_identical(ediciones$year, c(2002L, 2009L, 2014L, 2014L, 2019L, 2019L, 2024L))
  expect_identical(ediciones$base, c("general", "general", "general", "indigena", "general", "indigena", "general"))
  generales <- ediciones[ediciones$base == "general", ]
  expect_identical(ediciones$url[ediciones$base == "indigena"], generales$url[generales$year %in% c(2014, 2019)])
  # El INEGI anota el zip de 2019 con el formato "zip": el del archivo es CSV
  expect_identical(generales$formato, c("dbf", "dbf", "dbf", "csv", "csv"))
  archivos <- registro_paquete()$archivos
  expect_identical(archivos$formato[archivos$id_archivo %in% "295892"], "zip")
  raiz <- "https://www.inegi.org.mx/contenidos/programas/enut/"
  expect_identical(generales$url, paste0(raiz, c(
    "2002/microdatos/enut_2002_dbf.zip", "2009/microdatos/enut_2009_dbf.zip", "2014/microdatos/bd_enut14_dbf.zip",
    "2019/microdatos/enut_2019_bd_csv.zip", "2024/microdatos/enut_2024_bd_csv.zip"
  )))
  expect_identical(generales$descriptor, paste0(raiz, c(
    "2002/doc/descripcion.pdf", "2009/doc/fd_enut09.pdf", "2014/doc/fd_enut14.xls", "2019/microdatos/enut_2019_fd.xlsx",
    "2024/microdatos/enut_2024_fd.xlsx"
  )))
  # Son los tama\u00f1os que publica el INEGI (el zip de 2019 pesa hoy 10.6 MB)
  expect_identical(generales$tamano, c("2.54 MB", "5.01 MB", "5.36 MB", "9.34 MB", "17.1 MB"))
  # El registro tiene ademas los diagramas de 2019 y 2024
  propias <- archivos[archivos$proyecto == "enut", ]
  expect_identical(nrow(propias), 12L)
  expect_identical(as.vector(table(propias$edicion)), c(2L, 2L, 2L, 3L, 3L))
})

test_that("cada base tiene sus tablas, con su llave y sus archivos", {
  tablas <- encuesta_tablas("enut")
  expect_named(tablas, c("year", "base", "tabla", "archivos", "lugar", "llave", "entidad"))
  for (caso in bases_enut()) {
    propias <- tablas[tablas$year == caso$year & tablas$base == caso$base, ]
    expect_identical(propias$tabla, caso$tablas, info = paste(caso$year, caso$base))
  }
  expect_identical(nrow(tablas), sum(lengths(lapply(bases_enut(), `[[`, "tablas"))))
  # 38 archivos: el modulo de 2009 son dos y el de cada base de 2014, tres
  expect_length(unlist(lapply(tablas$archivos, encuesta_partes)), 38)
  # `estado` solo elige filas donde el INEGI publica la entidad
  sin_entidad <- unique(paste(tablas$year, tablas$base)[is.na(tablas$entidad)])
  expect_identical(sin_entidad, c("2014 general", "2014 indigena", "2019 indigena"))
  expect_false(anyNA(tablas$entidad[!paste(tablas$year, tablas$base) %in% sin_entidad]))
})

# Argumentos ---------------------------------------------------------------------------

test_that("enut() valida el a\u00f1o sin descargar", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  disponibles <- "A\u00f1os disponibles en enut(): 2002, 2009, 2014, 2019, 2024."
  expect_error(enut(), paste("Falta indicar el a\u00f1o en `year` (un solo valor).", disponibles), fixed = TRUE)
  expect_error(enut(NA), "Falta indicar el a\u00f1o en `year`")
  expect_error(enut(c(2019, 2024)), "Falta indicar el a\u00f1o en `year`")
  sello <- paste0("Registro consultado: ", registro_generado(), ".")
  expect_error(enut(2020), paste("`year = 2020` no est\u00e1 disponible.", disponibles, sello), fixed = TRUE)
  expect_error(enut(1998), "`year = 1998` no est\u00e1 disponible")
  expect_error(enut("dos mil"), "`year = \"dos mil\"` no es un a\u00f1o")
  expect_error(enut(2019.5), "`year = 2019.5` no es un a\u00f1o")
  expect_identical(enut_elegir("2019")$year, 2019L)
})

test_that("enut() valida la base sin descargar", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  opciones <- "Bases de enut(2019): \"general\", \"indigena\". Consulta todas con bases_importinegi(\"enut\")."
  expect_error(
    enut(2019, "tradicional"), paste("`base = \"tradicional\"` no es una base de datos.", opciones), fixed = TRUE
  )
  for (valor in list(NULL, NA, 3, c("general", "indigena"))) {
    expect_error(
      enut(2019, valor), paste("`base` debe ser el nombre de una base de datos (un solo valor).", opciones), fixed = TRUE
    )
  }
  # Sin distinguir mayusculas ni acentos
  for (valor in c("indigena", "INDIGENA", " Ind\u00edgena ")) {
    expect_identical(enut_validar_base(valor, 2019L), "indigena")
  }
  expect_identical(enut_validar_base("General", 2002L), "general")
  expect_error(enut(2024, "tradicional"), "no es una base de datos. Bases de enut(2024): \"general\". Consulta", fixed = TRUE)
  # La base de poblacion indigena solo existe en dos ediciones
  expect_error(
    enut(2009, "indigena"),
    "La base \"indigena\" no existe en la edici\u00f3n 2009: el INEGI la publica en 2014 y 2019.", fixed = TRUE
  )
  expect_error(
    enut(2024, "indigena"), paste(
      "La base \"indigena\" no existe en la edici\u00f3n 2024: el INEGI la publica en 2014 y 2019. En 2024, la muestra de",
      "poblaci\u00f3n ind\u00edgena forma parte de la base \"general\"."
    ), fixed = TRUE
  )
})

test_that("enut() dice en que argumento va un valor que cayo en otro", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  # Una tabla en `base`, con el nombre del paquete o con el del INEGI
  expect_error(
    enut(2024, "modulo"),
    "`base = \"modulo\"` no es una base de datos. \"modulo\" es una tabla: enut(2024, tabla = \"modulo\").", fixed = TRUE
  )
  expect_error(enut(2019, "TSDEM"), "\"sdem\" es una tabla: enut(2019, tabla = \"sdem\").", fixed = TRUE)
  # Una entidad en `base`
  expect_error(
    enut(2024, "Jalisco"),
    "`base = \"Jalisco\"` no es una base de datos. \"Jalisco\" es una entidad: enut(2024, estado = \"Jalisco\").",
    fixed = TRUE
  )
  expect_error(
    enut(2024, "nacional"), "\"nacional\" es un valor de `estado`: enut(2024, estado = \"nacional\").", fixed = TRUE
  )
  # Una tabla en `estado`
  expect_error(
    enut(2024, estado = "sdem"),
    "`estado = \"sdem\"` no es una entidad. \"sdem\" es una tabla: escr\u00edbela con `tabla = \"sdem\"`.", fixed = TRUE
  )
  expect_error(enut(2002, estado = c("Jalisco", "hogares")), "\"hogar\" es una tabla: escr\u00edbela con", fixed = TRUE)
  # Una base en `tabla`
  expect_error(
    enut(2019, tabla = "indigena"),
    "`tabla = \"indigena\"` no es una tabla. Es una base de datos: escr\u00edbela con `base = \"indigena\"`.", fixed = TRUE
  )
})

test_that("enut() valida la entidad sin descargar, tambien donde no puede elegir filas", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  for (year in c(2002, 2014, 2024)) {
    expect_error(enut(year, estado = "Atlantida"), "No se reconoce la entidad")
    expect_error(enut(year, estado = 40), "no es una clave de entidad v\u00e1lida")
    expect_error(enut(year, estado = c("nacional", "Jalisco")), "ya incluye a todas las entidades y no se combina con otras")
    expect_error(enut(year, estado = NA), "`estado` debe ser una o varias entidades")
  }
})

test_that("enut() valida la tabla sin descargar", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  de_2024 <- "Tablas de enut(2024): \"vivienda\", \"hogar\", \"sdem\", \"modulo\", \"var_crea\"."
  expect_error(
    enut(2024, tabla = "ingresos"), paste("`tabla = \"ingresos\"` no es una tabla de la ENUT.", de_2024), fixed = TRUE
  )
  for (valor in list(3, character(), NA_character_, c("sdem", NA))) {
    expect_error(
      enut(2024, tabla = valor), paste("`tabla` debe ser el nombre de una o varias tablas.", de_2024), fixed = TRUE
    )
  }
  # Una tabla que existe en otras ediciones
  expect_error(
    enut(2024, tabla = "cuidados"),
    paste("La tabla \"cuidados\" no existe en la edici\u00f3n 2024: existe en 2009.", de_2024), fixed = TRUE
  )
  expect_error(
    enut(2002, tabla = "vivienda"), "no existe en la edici\u00f3n 2002: existe en 2009, 2014, 2019 y 2024.", fixed = TRUE
  )
  expect_error(
    enut(2019, tabla = c("sdem", "var_crea", "noresidentes")), paste(
      "La tabla \"var_crea\" no existe en la edici\u00f3n 2019: existe en 2024. La tabla \"noresidentes\" no existe en la",
      "edici\u00f3n 2019: existe en 2002, 2009 y 2014."
    ), fixed = TRUE
  )
  # Los nombres del INEGI no se aceptan: el error dice el del paquete
  expect_error(
    enut(2019, tabla = "TMODULO"), paste(
      "`tabla = \"TMODULO\"` es el nombre que el INEGI da al archivo de esa tabla. En el paquete, esa tabla se llama",
      "\"modulo\"."
    ), fixed = TRUE
  )
  expect_error(enut(2002, tabla = "poblacion"), "En el paquete, esa tabla se llama \"sdem\"", fixed = TRUE)
  expect_error(enut(2009, tabla = "TModulo2"), "En el paquete, esa tabla se llama \"modulo\"", fixed = TRUE)
  # Los del paquete, sin distinguir mayusculas, espacios ni guiones y sin repetir
  expect_identical(enut_validar_tabla(c("VAR_CREA", " Sdem", "var crea"), 2024L, "general"), c("var_crea", "sdem"))
  expect_identical(enut_validar_tabla("No_Residentes", 2002L, "general"), "noresidentes")
  expect_identical(enut_validar_tabla(NULL, 2019L, "indigena"), c("vivienda", "hogar", "sdem", "modulo"))
})

# Tablas -------------------------------------------------------------------------------

test_that("enut() devuelve todas las tablas de cada base en una lista", {
  servidor <- censo_local()
  esperadas <- list(
    general = c(vivienda = 3L, hogar = 4L, sdem = 8L, modulo = 6L, cuidados = 3L, noresidentes = 1L, var_crea = 6L),
    indigena = c(vivienda = 2L, hogar = 2L, sdem = 3L, modulo = 2L, noresidentes = 1L)
  )
  for (caso in bases_enut()) {
    etiqueta <- paste(caso$year, caso$base)
    antes <- descargas_encuesta(servidor, "enut")
    tablas <- enut_silencio(caso$year, base = caso$base)
    expect_identical(descargas_encuesta(servidor, "enut") - antes, 1L, info = etiqueta)
    expect_type(tablas, "list")
    expect_named(tablas, caso$tablas)
    filas <- esperadas[[caso$base]][caso$tablas]
    if (caso$year == 2002) {
      # El modulo tiene una fila por residente, de cualquier edad
      filas[c("modulo", "noresidentes")] <- c(8L, 3L)
    } else if (caso$year == 2009) {
      filas["noresidentes"] <- 2L
    }
    expect_identical(vapply(tablas, nrow, integer(1)), filas, info = etiqueta)
    fuente <- enut_elegir(caso$year)$url
    llaves <- attr(tablas, "llave")
    expect_named(llaves, caso$tablas)
    expect_identical(attr(tablas, "fuente"), fuente, info = etiqueta)
    for (nombre in names(tablas)) {
      datos <- tablas[[nombre]]
      donde <- paste(etiqueta, nombre)
      expect_identical(class(datos), "data.frame", info = donde)
      expect_identical(names(datos), toupper(names(datos)), info = donde)
      expect_identical(anyDuplicated(names(datos)), 0L, info = donde)
      expect_identical(.row_names_info(datos), -nrow(datos), info = donde)
      # La llave identifica cada fila
      expect_true(all(llaves[[nombre]] %in% names(datos)), info = donde)
      expect_identical(anyDuplicated(datos[llaves[[nombre]]]), 0L, info = donde)
      # Atributos: la direccion del archivo, la del descriptor y la llave
      expect_setequal(names(attributes(datos)), c("names", "row.names", "class", "fuente", "descriptor", "llave"))
      expect_identical(attr(datos, "fuente"), fuente, info = donde)
      expect_identical(attr(datos, "descriptor"), attr(tablas, "descriptor"), info = donde)
      expect_identical(attr(datos, "llave"), llaves[[nombre]], info = donde)
      # Los factores de expansion son numeros en todas las ediciones
      factores <- grep("^(FACTOR|FAC_[A-Z]+)$", names(datos), value = TRUE)
      expect_identical(length(factores) > 0, !(caso$year == 2014 && nombre == "noresidentes"), info = donde)
      expect_true(all(vapply(datos[factores], is.numeric, logical(1))), info = donde)
    }
  }
  expect_identical(attr(tablas, "fuente"), ruta_enut(servidor, "2024/microdatos/enut_2024_bd_csv.zip"))
  expect_identical(attr(tablas, "descriptor"), ruta_enut(servidor, "2024/microdatos/enut_2024_fd.xlsx"))
  expect_message(enut(2002), "Descargando enut_2002_dbf.zip (2.54 MB)", fixed = TRUE)
})

test_that("la ENUT 2002 se lee con sus dos columnas con \u00f1 y con sus tiempos como numeros", {
  censo_local()
  tablas <- enut_silencio(2002)
  hogar <- tablas$hogar
  expect_named(hogar, c("FOLIO", "TAMA\u00d1O_LOC", "CLASE_HOG", "TAMA\u00d1O", "INGTOT", "FACTOR"))
  # Los nombres estan en UTF-8 en cualquier configuracion regional
  expect_identical(charToRaw(names(hogar)[4]), as.raw(c(0x54, 0x41, 0x4d, 0x41, 0xc3, 0x91, 0x4f)))
  expect_identical(hogar[["TAMA\u00d1O_LOC"]], c("1", "1", "1", "2"))
  expect_identical(hogar[["TAMA\u00d1O"]], c(3L, 2L, 1L, 2L))
  expect_identical(hogar$FOLIO, c("0910010", "0910020", "0910021", "1410050"))
  expect_identical(hogar$INGTOT, c(9903.55, 16178.87, 267283.58, 1200))
  # Una fila por residente: los menores de 12 años no tienen tiempos
  modulo <- tablas$modulo
  expect_identical(modulo$NR, c("01", "02", "03", "01", "02", "01", "01", "02"))
  expect_identical(modulo$T5A, c(40.5, 0, NA, 48.25, 5, 0, 36, NA))
  expect_identical(attr(tablas, "llave"), list(
    hogar = "FOLIO", sdem = c("FOLIO", "NR"), modulo = c("FOLIO", "NR"), noresidentes = c("FOLIO", "PERSONA")
  ))
})

test_that("enut() une los archivos en que el INEGI divide el modulo de 2009 y el de 2014", {
  censo_local()
  modulo <- enut_silencio(2009, tabla = "modulo")
  llave <- c("CONTROL", "VIV_SEL", "HOGAR", "N_REN")
  expect_identical(attr(modulo, "llave"), llave)
  # Las columnas que se repiten en los dos archivos quedan una sola vez
  expect_named(modulo, c(llave, "P4_1", paste0("P5_1_1_", 2:5), "LOC", "EST_DIS", "UPM_DIS", "REGION", "MUN", "FAC_PER",
                         paste0("P5_8_", 1:5)))
  expect_identical(modulo$P5_1_1_2, modulo$P5_8_2)

  # En la base general de 2014, las personas vienen en otro orden en cada archivo
  modulo <- enut_silencio(2014, tabla = "modulo")
  expect_named(modulo, c(llave, paste0("P6_1_1_", 1:4), "TLOC", "UPM_DIS", "EDIS", "FAC_PER", paste0("P6_7_1_", 1:4),
                         paste0("P6_14_1_", 1:4)))
  expect_identical(modulo$P6_1_1_1, c("07", "14", "21", "28", "35", "02"))
  for (k in 1:4) {
    expect_identical(modulo[[paste0("P6_7_1_", k)]], modulo[[paste0("P6_1_1_", k)]])
    expect_identical(modulo[[paste0("P6_14_1_", k)]], modulo[[paste0("P6_1_1_", k)]])
  }
  # Los factores de la base general de 2014 vienen como texto en el DBF ("0470")
  expect_identical(modulo$FAC_PER, c(111L, 112L, 211L, 212L, 221L, 311L))
  # NUM_PER esta en blanco en las dos bases de 2014
  expect_true(all(is.na(enut_silencio(2014, tabla = "hogar")$NUM_PER)))
})

test_that("enut() avisa que une los archivos del modulo, y solo entonces", {
  censo_local()
  avisos <- function(...) {
    mensajes <- testthat::capture_messages(enut(...))
    sub("\n$", "", mensajes[grepl("El INEGI publica la tabla", mensajes)])
  }
  de_2009 <- paste0(
    "El INEGI publica la tabla de uso del tiempo de la ENUT de 2009 en dos archivos: \"tmodulo1\" y \"tmodulo2\". ",
    "enut() los une en una sola tabla, \"modulo\", con una fila por persona."
  )
  de_2014 <- paste0(
    "El INEGI publica la tabla de uso del tiempo de la ENUT de 2014 en tres archivos: \"tmodulo1\", \"tmodulo2\" y ",
    "\"tmodulo3\". enut() los une en una sola tabla, \"modulo\", con una fila por persona."
  )
  expect_identical(avisos(2009), de_2009)
  expect_identical(avisos(2009, estado = "Jalisco", tabla = c("sdem", "modulo")), de_2009)
  expect_identical(avisos(2014), de_2014)
  expect_identical(avisos(2014, "indigena", tabla = "modulo"), de_2014)
  # Ni en las demas ediciones ni si no se devuelve el modulo (regla A-11)
  for (year in c(2002, 2019, 2024)) {
    expect_identical(avisos(year), character(), info = year)
  }
  expect_identical(avisos(2009, tabla = c("hogar", "sdem", "cuidados")), character())
})

test_that("encuesta_unir() se detiene si los archivos no tienen las mismas personas", {
  parte <- data.frame(ID = c("1", "2", "3"), F = c(10L, 20L, 30L), A = c("a", "b", "c"), stringsAsFactors = FALSE)
  otra <- data.frame(ID = c("3", "1", "2"), F = c(30L, 10L, 20L), B = c("z", "x", "y"), stringsAsFactors = FALSE)
  expect_identical(encuesta_unir(list(parte, otra), "ID", "modulo", "enut"), cbind(parte, B = c("x", "y", "z")))
  # Falta una persona, sobra una o hay una repetida
  mensaje <- "Los archivos en que el INEGI divide la tabla \"modulo\" no tienen las mismas personas"
  expect_error(encuesta_unir(list(parte, otra[-1, ]), "ID", "modulo", "enut"), mensaje, fixed = TRUE)
  expect_error(encuesta_unir(list(parte[-1, ], otra), "ID", "modulo", "enut"), mensaje, fixed = TRUE)
  repetida <- parte
  repetida$ID[2] <- "1"
  expect_error(encuesta_unir(list(repetida, otra), "ID", "modulo", "enut"), mensaje, fixed = TRUE)
  # Una columna repetida con los mismos numeros, de otro tipo: no hay nada que advertir
  otra$F <- as.numeric(otra$F)
  expect_no_warning(unida <- encuesta_unir(list(parte, otra), "ID", "modulo", "enut"))
  expect_identical(unida$F, parte$F)
  # Con otros valores: se conserva la del primer archivo, con una advertencia
  otra$F[1] <- 31
  expect_warning(
    unida <- encuesta_unir(list(parte, otra), "ID", "modulo", "enut"),
    "Tabla \"modulo\": los valores de \"F\" no son los mismos en todos los archivos", fixed = TRUE
  )
  expect_identical(unida$F, parte$F)
})

test_that("las columnas conservan el tipo que declara el INEGI", {
  censo_local()
  # Todo es texto, con sus ceros a la izquierda, salvo los factores
  for (caso in bases_enut()[-1]) {
    tablas <- enut_silencio(caso$year, base = caso$base)
    for (nombre in names(tablas)) {
      otras <- tablas[[nombre]][!grepl("^FAC_", names(tablas[[nombre]]))]
      expect_true(all(vapply(otras, is.character, logical(1))), info = paste(caso$year, caso$base, nombre))
    }
  }
  # `tablas` es la edicion de 2024. Los CSV del INEGI llevan unos factores con
  # comillas y otros sin ellas
  expect_identical(tablas$sdem$EDAD, c("40", "38", "08", "25", "13", "70", "33", "05"))
  expect_identical(tablas$sdem$FAC_HOG, c(110L, 110L, 110L, 210L, 210L, 220L, 310L, 310L))
  expect_identical(tablas$modulo$P6_1_1_1, c("40", "35", "99", "42", "38", "36"))
  expect_identical(tablas$var_crea$ACTIV_PROD_SIN_CP[1:2], c("048.25000000000000000", "062.50000000000000000"))
  # En la base general de 2019, FAC_PER viene en blanco en casi todos los
  # residentes que no estan en el modulo; en los demas, es cero
  de_2019 <- enut_silencio(2019)
  expect_identical(de_2019$sdem$FAC_PER, c(111L, 112L, NA, 211L, 212L, 221L, 311L, 0L))
  expect_identical(enut_silencio(2019, "indigena", tabla = "sdem")$FAC_PER, c(111L, 0L, 211L))
  expect_identical(de_2019$vivienda$FAC_VIV, c(100L, 200L, 300L))
  # Las celdas en blanco son NA
  expect_true(all(is.na(de_2019$hogar$P2_4A_1)))
})

test_that("`tabla` elige las tablas que se devuelven", {
  servidor <- censo_local()
  todas <- enut_silencio(2024)
  # Una tabla: un data.frame
  antes <- descargas_encuesta(servidor, "enut")
  modulo <- enut_silencio(2024, tabla = "modulo")
  expect_identical(descargas_encuesta(servidor, "enut") - antes, 1L)
  expect_s3_class(modulo, "data.frame")
  expect_identical(modulo, todas$modulo)
  # Varias: una lista, en el orden en que se pidieron
  varias <- enut_silencio(2024, tabla = c("var_crea", "HOGAR"))
  expect_named(varias, c("var_crea", "hogar"))
  expect_identical(varias$hogar, todas$hogar)
  expect_identical(attr(varias, "llave"), attr(todas, "llave")[c("var_crea", "hogar")])
  # El a\u00f1o tambien se acepta como texto
  expect_identical(enut_silencio("2024", tabla = "modulo"), modulo)
})

# Base de poblacion indigena -----------------------------------------------------------

test_that("`base` elige la base de poblacion indigena y avisa que no se combina con la general", {
  servidor <- censo_local()
  for (year in c(2014, 2019)) {
    mensajes <- testthat::capture_messages(indigena <- enut(year, base = "indigena"))
    expect_true(any(grepl(paste(
      "La base de poblaci\u00f3n ind\u00edgena de", year, "tiene sus propios factores de expansi\u00f3n y repite viviendas de",
      "la base general: no se debe apilar ni unir con ella."
    ), mensajes, fixed = TRUE)))
    # La nota del INEGI es de la base general
    expect_false(any(grepl("Nota del INEGI", mensajes)))
    expect_null(attr(indigena, "nota"))
    general <- enut_silencio(year)
    expect_named(indigena, names(general))
    expect_identical(attr(indigena, "fuente"), attr(general, "fuente"))
    expect_identical(attr(indigena, "llave"), attr(general, "llave"))
    expect_false(any(grepl("ind\u00edgena", testthat::capture_messages(enut(year)))))
  }
  # Cada base se lee de su carpeta, aunque los archivos se llamen igual
  expect_identical(indigena$vivienda$UPM, c("0001601", "0000007"))
  expect_identical(general$vivienda$UPM, c("0001201", "0001201", "0002102"))
  # Tres de sus cuatro CSV empiezan con la marca de orden de bytes
  expect_identical(vapply(indigena, function(datos) names(datos)[1], character(1), USE.NAMES = FALSE), rep("UPM", 4))
  expect_false(any(c("CVE_ENT", "TLOC") %in% names(indigena$modulo)))
  expect_identical(enut_silencio(2019, "Ind\u00edgena", tabla = "sdem"), indigena$sdem)
})

# Nota del INEGI -----------------------------------------------------------------------

test_that("enut() muestra y conserva la nota de las bases generales de 2014 y 2019", {
  censo_local()
  for (year in c(2014, 2019)) {
    mensajes <- testthat::capture_messages(tablas <- enut(year, tabla = c("vivienda", "hogar")))
    nota <- attr(tablas, "nota")
    expect_match(nota, "^NOTA: \\(muestra\\) Se reemplazaron los archivos de base de datos .* estimaciones de poblaci\u00f3n")
    expect_true(any(mensajes == paste0("Nota del INEGI sobre los archivos de la ENUT de ", year, ":\n", nota, "\n")))
    expect_identical(attr(enut_silencio(year, tabla = "vivienda"), "nota"), nota)
  }
  for (year in c(2002, 2009, 2024)) {
    mensajes <- testthat::capture_messages(tablas <- enut(year))
    expect_false(any(grepl("Nota del INEGI", mensajes)))
    expect_null(attr(tablas, "nota"))
  }
})

# Entidades ----------------------------------------------------------------------------

test_that("`estado` conserva las filas de las entidades donde el INEGI publica la entidad", {
  servidor <- censo_local()
  de_jalisco <- c(vivienda = 1L, hogar = 1L, sdem = 2L, modulo = 1L, cuidados = 0L, noresidentes = 0L, var_crea = 1L)
  tamanos <- c("2002" = "2.54 MB", "2009" = "5.01 MB", "2019" = "9.34 MB", "2024" = "17.1 MB")
  for (year in c(2002, 2009, 2019, 2024)) {
    todas <- enut_silencio(year)
    antes <- descargas_encuesta(servidor, "enut")
    mensajes <- testthat::capture_messages(jalisco <- enut(year, estado = "Jalisco"))
    expect_identical(descargas_encuesta(servidor, "enut") - antes, 1L)
    expect_true(any(grepl(paste0(
      "El INEGI publica la ENUT de ", year, " en un solo archivo nacional: se descarga ese archivo (",
      tamanos[[as.character(year)]], ") y se conservan las filas de Jalisco."
    ), mensajes, fixed = TRUE)))
    expect_named(jalisco, names(todas))
    filas <- de_jalisco[names(todas)]
    if (year == 2002) {
      filas[c("modulo", "noresidentes")] <- c(2L, 1L)
    }
    expect_identical(vapply(jalisco, nrow, integer(1)), filas, info = year)
    for (nombre in names(jalisco)) {
      donde <- paste(year, nombre)
      # Son las ultimas filas de cada tabla; no se agrega ninguna columna
      ultimas <- utils::tail(todas[[nombre]], filas[[nombre]])
      expect_identical(enut_columnas(jalisco[[nombre]]), enut_columnas(ultimas), info = donde)
      expect_identical(.row_names_info(jalisco[[nombre]]), -filas[[nombre]], info = donde)
      expect_identical(attr(jalisco[[nombre]], "llave"), attr(todas[[nombre]], "llave"), info = donde)
    }
    # Por su clave, o varias a la vez
    expect_identical(enut_silencio(year, estado = 14), jalisco)
    expect_identical(enut_silencio(year, estado = c("cdmx", "jal")), todas)
    # Sin `estado` o con todo el pais no hay aviso
    mensajes <- testthat::capture_messages(nacional <- enut(year, estado = "nacional"))
    expect_false(any(grepl("archivo nacional", mensajes)))
    expect_identical(nacional, todas)
  }
  # Una entidad sin filas en la muestra
  colima <- enut_silencio(2024, estado = "Colima", tabla = "sdem")
  expect_identical(nrow(colima), 0L)
  expect_named(colima, names(todas$sdem))
})

test_that("en 2019, los hogares y los residentes toman la entidad de su vivienda", {
  censo_local()
  todas <- enut_silencio(2019)
  expect_false("CVE_ENT" %in% c(names(todas$hogar), names(todas$sdem)))
  # Aunque no se pida la tabla de viviendas
  sdem <- enut_silencio(2019, estado = "Jalisco", tabla = "sdem")
  expect_identical(sdem$UPM, rep("0002102", 2))
  expect_identical(enut_columnas(sdem), enut_columnas(enut_silencio(2019, estado = "Jalisco")$sdem))
  tablas <- enut_silencio(2019, estado = "cdmx", tabla = c("sdem", "hogar"))
  expect_named(tablas, c("sdem", "hogar"))
  expect_identical(vapply(tablas, nrow, integer(1)), c(sdem = 6L, hogar = 3L))
  # Con la tabla de viviendas, en cualquier orden, tambien se eligen sus filas
  tablas <- enut_silencio(2019, estado = "Jalisco", tabla = c("hogar", "vivienda"))
  expect_named(tablas, c("hogar", "vivienda"))
  expect_identical(tablas$vivienda$CVE_ENT, "14")
  expect_identical(nrow(tablas$hogar), 1L)
})

test_that("donde el INEGI no publica la entidad, enut() devuelve la base completa y lo avisa", {
  censo_local()
  casos <- list(
    list(2014, "general", "base general"), list(2014, "indigena", "base de poblaci\u00f3n ind\u00edgena"),
    list(2019, "indigena", "base de poblaci\u00f3n ind\u00edgena")
  )
  for (caso in casos) {
    todas <- enut_silencio(caso[[1]], base = caso[[2]])
    mensajes <- testthat::capture_messages(jalisco <- enut(caso[[1]], base = caso[[2]], estado = "Jalisco"))
    aviso <- paste0(
      "El INEGI no publica la entidad federativa en la ", caso[[3]], " de la ENUT de ", caso[[1]],
      ": se devuelve completa, con todo el pa\u00eds. `estado` no puede elegir sus filas."
    )
    expect_true(any(grepl(aviso, mensajes, fixed = TRUE)), info = aviso)
    expect_false(any(grepl("se conservan las filas", mensajes)))
    expect_identical(jalisco, todas)
    # Si se pide todo el pais, el resultado es el que se pidio: no hay aviso
    mensajes <- testthat::capture_messages(enut(caso[[1]], base = caso[[2]], estado = "nacional"))
    expect_false(any(grepl("no publica la entidad", mensajes)))
  }
})

# Archivos -----------------------------------------------------------------------------

test_that("enut() no deja archivos temporales", {
  censo_local()
  antes <- list.files(tempdir(), pattern = "^importinegi_")
  for (caso in bases_enut()) {
    enut_silencio(caso$year, base = caso$base, estado = "Jalisco")
  }
  expect_identical(list.files(tempdir(), pattern = "^importinegi_"), antes)
})

test_that("enut() dice que le falta al zip cuando el INEGI cambia sus archivos", {
  con_muestra("enut_2024_sin_modulo.zip", 2024)
  expect_error(enut_silencio(2024), paste0(
    "El archivo enut_2024_bd_csv.zip no contiene \"tmodulo.csv\". Contiene: .*\"tvivienda.csv\".*",
    "https://github.com/crenteriam/importinegi/issues"
  ))
  # Las demas tablas se leen
  expect_identical(nrow(enut_silencio(2024, tabla = "sdem")), 8L)
  # Un archivo que no es un zip
  roto <- withr::local_tempfile(fileext = ".zip")
  writeLines("no es un zip", roto)
  expect_error(encuesta_contenido(roto), "No se pudo leer el contenido de")
})

test_that("enut() dice que falta una carpeta, un zip interno o una columna", {
  con_muestra("enut_2019_incompleto.zip", 2019)
  expect_error(
    enut_silencio(2019, base = "indigena"),
    "no contiene \"tvivienda.csv\" en la carpeta \"enut_2019_indigena\". Contiene: nada", fixed = TRUE
  )
  # La tabla se lee; con `estado` hace falta la columna de la entidad
  expect_true("ENTIDAD" %in% names(enut_silencio(2019, tabla = "vivienda")))
  expect_error(
    enut_silencio(2019, tabla = "sdem", estado = "Jalisco"), "Una tabla de la ENUT no tiene la columna \"CVE_ENT\"",
    fixed = TRUE
  )
  con_muestra("enut_2002_sin_trabajo.zip", 2002)
  expect_error(enut_silencio(2002), "El archivo enut_2002_dbf.zip no contiene \"trabajo_02.zip\"", fixed = TRUE)
  expect_identical(nrow(enut_silencio(2002, tabla = "hogar")), 4L)
})

test_that("enut() avisa cuando el INEGI o el registro no tienen el archivo", {
  servidor <- censo_local()
  archivos <- registro_paquete()$archivos
  de_la_enut <- archivos$proyecto == "enut"
  # Un zip que el servidor no tiene: el INEGI responde con una pagina
  movido <- archivos
  cual <- which(de_la_enut & archivos$edicion %in% 2009L & archivos$formato == "dbf")
  movido$ruta[cual] <- "/programas/enut/2009/otra/enut_2009"
  withr::local_options(importinegi.registro_archivos = movido)
  expect_error(enut_silencio(2009), "El INEGI no tiene publicado el archivo .*2009/otra/enut_2009_dbf.zip")
  # Registro sin una edicion, sin descriptores o sin la ENUT
  withr::local_options(importinegi.registro_archivos = archivos[!(de_la_enut & archivos$edicion %in% 2002L), ])
  expect_error(
    enut(2002), "`year = 2002` no est\u00e1 disponible. A\u00f1os disponibles en enut(): 2009, 2014, 2019, 2024.",
    fixed = TRUE
  )
  withr::local_options(importinegi.registro_archivos = archivos[!grepl("Descriptor", archivos$titulo), ])
  expect_identical(attr(enut_silencio(2024, tabla = "hogar"), "descriptor"), NA_character_)
  withr::local_options(importinegi.registro_archivos = archivos[!de_la_enut, ])
  expect_error(enut(2024), "El registro de bases de datos no tiene los archivos de la ENUT")
  expect_identical(nrow(encuesta_bases("enut")), 0L)
  expect_named(encuesta_bases("enut"), names(enoe_bases()))
})

# Lo que cambia en el registro, sin una version nueva del paquete ------------------------
#
# test-registro-ediciones.R comprueba que enut() ofrece la edicion siguiente (regla
# D-12). Aqui se leen sus datos.

# Agrega al registro del paquete una edicion de la ENUT con la forma de otra.
# `...` son los valores que cambian en sus tablas.
con_edicion_nueva <- function(viejo, nuevo, ..., entorno = parent.frame()) {
  actual <- registro_paquete()
  archivos <- actual$archivos[actual$archivos$proyecto == "enut" & actual$archivos$edicion %in% viejo, ]
  for (columna in c("ruta", "url")) {
    archivos[[columna]] <- gsub(viejo, nuevo, archivos[[columna]], fixed = TRUE)
  }
  archivos$edicion <- as.integer(nuevo)
  local_registro(
    archivos = rbind(actual$archivos, archivos),
    enut_bases = agregar_filas(actual$enut_bases, actual$enut_bases$year == viejo, year = as.integer(nuevo)),
    enut_tablas = agregar_filas(actual$enut_tablas, actual$enut_tablas$year == viejo, year = as.integer(nuevo), ...),
    entorno = entorno
  )
}

test_that("enut() lee una edicion que el registro agrega", {
  censo_local()
  de_2024 <- enut_silencio(2024)
  con_edicion_nueva(2024, 2029)
  con_muestra("enut_2024_bd_csv.zip", 2029)
  mensajes <- testthat::capture_messages(tablas <- enut(2029))
  expect_match(mensajes[1], "enut_2029_bd_csv.zip", fixed = TRUE)
  expect_named(tablas, names(de_2024))
  for (nombre in names(tablas)) {
    expect_identical(enut_columnas(tablas[[nombre]]), enut_columnas(de_2024[[nombre]]), info = nombre)
  }
  expect_identical(attr(tablas, "llave"), attr(de_2024, "llave"))
  expect_match(attr(tablas, "fuente"), "/programas/enut/2029/microdatos/enut_2029_bd_csv[.]zip$")
  expect_match(attr(tablas, "descriptor"), "/programas/enut/2029/microdatos/enut_2029_fd[.]xlsx$")
  expect_identical(nrow(enut_silencio(2029, estado = "Jalisco", tabla = "sdem")), 2L)
  # Los errores tambien la conocen
  expect_error(enut(2020), "2019, 2024, 2029. Registro consultado", fixed = TRUE)
  expect_error(enut(2009, tabla = "var_crea"), "no existe en la edici\u00f3n 2009: existe en 2024 y 2029.", fixed = TRUE)
  expect_error(enut(2029, "indigena"), "el INEGI la publica en 2014 y 2019.", fixed = TRUE)
})

test_that("enut() lee una edicion con las bases, los nombres y las llaves de 2019", {
  censo_local()
  con_edicion_nueva(2019, 2029)
  con_muestra("enut_2019_bd_csv.zip", 2029)
  # Los hogares toman la entidad de su vivienda, con la llave que dice el registro
  tablas <- enut_silencio(2029, estado = "Jalisco", tabla = c("hogar", "modulo"))
  expect_identical(vapply(tablas, nrow, integer(1)), c(hogar = 1L, modulo = 1L))
  expect_identical(nrow(enut_silencio(2029, "indigena", tabla = "vivienda")), 2L)
  expect_error(enut(2024, "indigena"), "el INEGI la publica en 2014, 2019 y 2029. En 2024, la muestra", fixed = TRUE)
  esperados <- c(2002L, 2009L, 2014L, 2014L, 2019L, 2019L, 2024L, 2029L, 2029L)
  expect_identical(encuesta_bases("enut")$year, esperados)
})

test_that("la entidad de la vivienda se toma con la llave y la columna del registro", {
  viviendas <- list(
    datos = data.frame(V1 = c("1", "1", "2"), V2 = c("a", "b", "a"), ENTIDAD = c("0900", "1400", "14"), stringsAsFactors = FALSE),
    llave = c("V1", "V2"), entidad = "ENTIDAD"
  )
  hogares <- data.frame(V2 = c("a", "b", "b", "a"), V1 = c("2", "1", "1", "1"), H = 1:4, stringsAsFactors = FALSE)
  expect_identical(encuesta_filtrar(hogares, "14", "vivienda", "enut", viviendas)$H, 1:3)
  expect_identical(encuesta_filtrar(hogares, "09", "vivienda", "enut", viviendas)$H, 4L)
  expect_identical(encuesta_filtrar(viviendas$datos, "14", "ENTIDAD", "enut")$V2, c("b", "a"))
  expect_error(
    encuesta_filtrar(hogares["H"], "14", "vivienda", "enut", viviendas), "no tiene las columnas \"V1\", \"V2\"",
    fixed = TRUE
  )
})

test_that("enut() descarga una base que el registro agrega y la nombra como el registro", {
  censo_local()
  actual <- registro_paquete()
  de_2019 <- function(tabla) tabla$year == 2019 & tabla$base == "indigena"
  local_registro(
    enut_bases = agregar_filas(
      actual$enut_bases, de_2019(actual$enut_bases), base = "afromexicana", titulo = "Base de poblaci\u00f3n afromexicana"
    ),
    enut_tablas = agregar_filas(actual$enut_tablas, de_2019(actual$enut_tablas), base = "afromexicana")
  )
  bases <- bases_importinegi("enut", 2019)
  expect_identical(bases$base, c("general", "indigena", "afromexicana"))
  expect_identical(bases$descripcion[3], "Base de poblaci\u00f3n afromexicana")
  mensajes <- testthat::capture_messages(vivienda <- enut(2019, "Afromexicana", "Jalisco", "vivienda"))
  expect_true(any(grepl("en la base \"afromexicana\" de la ENUT de 2019: se devuelve completa", mensajes, fixed = TRUE)))
  expect_identical(vivienda$UPM, c("0001601", "0000007"))
  expect_error(enut(2019, "otra"), "Bases de enut(2019): \"general\", \"indigena\", \"afromexicana\".", fixed = TRUE)
})

test_that("otro archivo del INEGI en una edicion no cambia el que se descarga", {
  actual <- registro_paquete()
  antes <- encuesta_ediciones("enut")
  zip <- actual$archivos[actual$archivos$proyecto == "enut" & actual$archivos$formato == "csv", ]
  expect_identical(nrow(zip), 1L)
  # Los mismos datos en DBF, y un zip de tabulados en CSV
  otro <- rbind(
    transform(zip, formato = "dbf", sufijo = "_dbf.zip"),
    transform(zip, ruta = "/programas/enut/2024/tabulados/enut_2024_tabulados")
  )
  local_registro(archivos = rbind(actual$archivos, otro))
  expect_identical(encuesta_ediciones("enut"), antes)
  # Con dos que pueden ser, la edicion no se ofrece: armar.R se detiene y lo dice
  local_registro(archivos = rbind(actual$archivos, zip))
  expect_false(2024L %in% encuesta_ediciones("enut")$year)
})

test_that("una edicion o una base que pide otra version del paquete se dice", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9")
  pide <- function(year, detalle) data.frame(funcion = "enut", year = year, detalle = detalle, version = "99.1.0")
  local_registro(versiones = pide(2024L, ""))
  expect_error(enut(2024), "La edici\u00f3n 2024 de enut() necesita la versi\u00f3n 99.1.0 de importinegi", fixed = TRUE)
  expect_message(bases <- bases_importinegi("enut"), "enut() 2024 (desde la versi\u00f3n 99.1.0)", fixed = TRUE)
  expect_false(2024L %in% bases$year)
  local_registro(versiones = pide(2019L, "indigena"))
  expect_error(enut(2019, "indigena"), "La edici\u00f3n 2019 (indigena) de enut() necesita la versi\u00f3n 99.1.0", fixed = TRUE)
  expect_identical(suppressMessages(bases_importinegi("enut", 2019))$base, "general")
})

test_that("con la copia local, enut() no vuelve a descargar la edicion", {
  servidor <- censo_local()
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = withr::local_tempdir())
  antes <- descargas_encuesta(servidor, "enut")
  primera <- enut_silencio(2019, tabla = "modulo")
  expect_message(segunda <- enut(2019, tabla = "modulo"), "Usando la copia local de enut_2019_bd_csv.zip")
  expect_identical(descargas_encuesta(servidor, "enut") - antes, 1L)
  expect_identical(segunda, primera)
})

# Ejemplos de la ayuda y de la vi\u00f1eta -----------------------------------------------

test_that("las tablas se unen y se usan como dicen la ayuda y la vineta", {
  censo_local()
  # 2019: la llave tiene el mismo nombre en las dos tablas
  tablas19 <- enut_silencio(2019, tabla = c("sdem", "modulo"))
  llave19 <- attr(tablas19$modulo, "llave")
  personas19 <- merge(tablas19$modulo, tablas19$sdem[, c(llave19, "PAREN")], by = llave19)
  expect_identical(nrow(personas19), 6L)
  expect_identical(personas19$PAREN, c("1", "2", "1", "3", "1", "1"))
  # 2024: la llave de la persona se llama LLAVESDE en `sdem` y LLAVEMOD en `modulo`
  tablas24 <- enut_silencio(2024)
  personas24 <- merge(tablas24$modulo, tablas24$sdem[, c("LLAVESDE", "PAREN")], by.x = "LLAVEMOD", by.y = "LLAVESDE")
  expect_identical(personas24$PAREN, personas19$PAREN)

  # Tiempo dedicado a dormir: una persona no lo especifico (99)
  modulo24 <- tablas24$modulo
  dormir24 <- sapply(modulo24[, c("P6_1_1_1", "P6_1_1_2", "P6_1_1_3", "P6_1_1_4")], as.numeric)
  dormir24[which(dormir24[, 2] == 99), ] <- NA
  horas24 <- dormir24[, 1] + dormir24[, 2] / 60 + dormir24[, 3] + dormir24[, 4] / 60
  expect_equal(horas24, c(56, 50.5, NA, 60.5, 52.25, 53.75))
  expect_equal(weighted.mean(horas24, modulo24$FAC_PER, na.rm = TRUE),
               sum(c(56, 50.5, 60.5, 52.25, 53.75) * c(111, 112, 212, 221, 311)) / 967)

  # Tiempos calculados por el INEGI: promedio de quienes trabajaron. Las personas
  # de `var_crea` son las de `modulo`, en otro orden
  tiempos24 <- tablas24$var_crea
  expect_setequal(tiempos24$LLAVEMOD, modulo24$LLAVEMOD)
  expect_false(identical(tiempos24$LLAVEMOD, modulo24$LLAVEMOD))
  tiempos24$TRABAJO <- as.numeric(tiempos24$ACTIV_PROD_SIN_CP)
  trabajaron24 <- tiempos24[which(tiempos24$TRABAJO > 0), ]
  expect_identical(nrow(trabajaron24), 5L)
  mujeres24 <- trabajaron24[trabajaron24$SEXO == "2", ]
  expect_equal(weighted.mean(mujeres24$TRABAJO, mujeres24$FAC_PER), (48.25 * 112 + 12 * 221) / 333)
})

# bases_importinegi() ------------------------------------------------------------------

test_that("bases_importinegi() lista las bases de la ENUT", {
  withr::local_options(importinegi.registro_archivos = NULL)
  bases <- bases_importinegi("enut")
  casos <- bases_enut()
  expect_identical(nrow(bases), 7L)
  expect_identical(unique(bases$proyecto), "enut")
  expect_identical(bases$year, as.integer(vapply(casos, `[[`, numeric(1), "year")))
  expect_identical(bases$base, vapply(casos, `[[`, character(1), "base"))
  expect_identical(bases$tablas, vapply(casos, function(caso) paste(caso$tablas, collapse = ", "), character(1)))
  expect_identical(unique(bases$descripcion), c("Base general (muestra nacional)", "Base de poblaci\u00f3n ind\u00edgena"))
  expect_identical(bases$descripcion == "Base de poblaci\u00f3n ind\u00edgena", bases$base == "indigena")
  expect_true(all(is.na(bases$modulo)))
  expect_identical(unique(bases$cobertura), "nacional")
  expect_identical(bases$formato, c(rep("dbf", 4), rep("csv", 3)))
  # El zip de la edicion contiene las dos bases de 2014 y las dos de 2019
  expect_equal(bases$tamano_mb, c(2.5, 5, 5.4, 5.4, 9.3, 9.3, 17.1))
  # Cada fila es una llamada valida
  for (i in seq_len(nrow(bases))) {
    tablas <- strsplit(bases$tablas[i], ", ", fixed = TRUE)[[1]]
    expect_identical(enut_validar_base(bases$base[i], bases$year[i]), bases$base[i])
    expect_identical(enut_validar_tabla(tablas, bases$year[i], bases$base[i]), tablas)
  }
})
