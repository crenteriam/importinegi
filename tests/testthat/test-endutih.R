# Pruebas de endutih(). Los archivos de muestra (fixtures/endutih) son inventados y
# tienen la forma de los 11 zip del INEGI; los genera data-raw/muestras_endutih.R.
# El servidor local los entrega en las rutas reales del registro del paquete. En
# todas las ediciones hay tres viviendas (dos de la Ciudad de Mexico y una de
# Jalisco), cuatro hogares, ocho residentes y cuatro usuarios, uno por hogar; en
# 2016, ademas, un residente cuyo hogar no esta en las otras tablas.

endutih_silencio <- function(...) {
  suppressMessages(endutih(...))
}

tablas_endutih <- c("viviendas", "hogares", "residentes", "usuarios")

# Mensajes de una llamada, sin el de la descarga.
avisos_endutih <- function(...) {
  mensajes <- testthat::capture_messages(endutih(...))
  sub("\n$", "", mensajes[!grepl("^Descargando ", mensajes)])
}

# Las columnas de una tabla, sin sus atributos.
endutih_columnas <- function(datos) {
  lapply(stats::setNames(names(datos), names(datos)), function(nombre) datos[[nombre]])
}

# Pone la muestra de una edicion en el lugar de la de otra, en una carpeta que
# sirve como copia local: endutih() la lee sin descargar nada.
con_muestra_endutih <- function(archivo, year, entorno = parent.frame()) {
  withr::local_options(
    importinegi.base = "http://127.0.0.1:9", importinegi.cache = TRUE,
    importinegi.cache_dir = withr::local_tempdir(.local_envir = entorno), importinegi.registro_archivos = NULL,
    .local_envir = entorno
  )
  ediciones <- encuesta_ediciones("endutih")
  destino <- ruta_cache(ediciones$url[ediciones$year == year])
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  file.copy(muestra(file.path("endutih", archivo)), destino)
  invisible(destino)
}

# Ediciones del registro ---------------------------------------------------------------

test_that("el registro tiene las 11 ediciones de la ENDUTIH, con su descriptor", {
  withr::local_options(importinegi.registro_archivos = NULL)
  ediciones <- encuesta_ediciones("endutih")
  expect_identical(ediciones$year, 2015:2025)
  expect_false(anyNA(ediciones))
  expect_identical(unique(ediciones$base), "microdatos")
  expect_identical(unique(ediciones$formato), "dbf")
  # La carpeta cambio de "dutih" a "endutih" en 2023, y el archivo, en 2022
  raiz <- "https://www.inegi.org.mx/contenidos/programas/"
  expect_identical(ediciones$url, paste0(
    raiz, rep(c("dutih", "endutih"), c(8, 3)), "/", 2015:2025, "/microdatos/", rep(c("dutih", "endutih"), c(7, 4)),
    2015:2025, "_bd_dbf.zip"
  ))
  # El descriptor de 2016 esta en otra carpeta y el titulo del de 2025 viene mal escrito
  expect_identical(ediciones$descriptor[c(1, 2, 8, 11)], paste0(raiz, c(
    "dutih/2015/microdatos/dutih2015_fd.xlsx", "dutih/2016/doc/dutih2016_fd.xlsx",
    "dutih/2022/microdatos/FD_ENDUTIH2022.xlsx", "endutih/2025/microdatos/fd_endutih2025.xlsx"
  )))
  archivos <- registro_paquete()$archivos
  propias <- archivos[archivos$proyecto == "endutih", ]
  expect_identical(nrow(propias), 22L)
  expect_identical(propias$titulo[propias$edicion == 2025 & propias$formato == "xlsx"], "Descriptor de archvios (FD)")
})

test_that("cada edicion tiene sus cuatro tablas, con su llave y sus archivos", {
  tablas <- encuesta_tablas("endutih")
  expect_identical(tablas$year, rep(2015:2025, each = 4))
  expect_identical(tablas$tabla, rep(tablas_endutih, 11))
  # 50 archivos: los usuarios son dos desde 2020
  archivos <- lapply(tablas$archivos, encuesta_partes)
  expect_length(unlist(archivos), 50)
  expect_identical(lengths(archivos) == 2, tablas$tabla == "usuarios" & tablas$year >= 2020)
  # El INEGI no publica la entidad en 2019
  expect_identical(unique(tablas$year[is.na(tablas$entidad)]), 2019L)
  expect_identical(is.na(tablas$entidad), tablas$year == 2019)
  # Las tablas de una edicion
  de_2025 <- encuesta_tablas("endutih", list(year = 2025, base = "microdatos"))
  expect_identical(de_2025$archivos, c("ti25viv", "ti25hog", "ti25res", "ti25usu ti25usu2"))
})

# Argumentos ---------------------------------------------------------------------------

test_that("endutih() valida el a\u00f1o sin descargar", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  disponibles <- paste0("A\u00f1os disponibles en endutih(): ", paste(2015:2025, collapse = ", "), ".")
  expect_error(endutih(), paste("Falta indicar el a\u00f1o en `year` (un solo valor).", disponibles), fixed = TRUE)
  expect_error(endutih(NULL), "Falta indicar el a\u00f1o en `year`")
  expect_error(endutih(2024:2025), "Falta indicar el a\u00f1o en `year`")
  sello <- paste0("Registro consultado: ", registro_generado(), ".")
  expect_error(endutih(2014), paste("`year = 2014` no est\u00e1 disponible.", disponibles, sello), fixed = TRUE)
  expect_error(endutih(2025.5), "`year = 2025.5` no es un a\u00f1o")
  expect_error(endutih("usuarios"), "`year = \"usuarios\"` no es un a\u00f1o")
})

test_that("endutih() valida la entidad sin descargar", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  expect_error(endutih(2025, "Atlantis"), "No se reconoce la entidad `estado = \"Atlantis\"`.", fixed = TRUE)
  expect_error(endutih(2025, "todas"), "Para todo el pa\u00eds usa `estado = \"nacional\"`.", fixed = TRUE)
  expect_error(
    endutih(2025, c("nacional", "Jalisco")), "`estado = \"nacional\"` ya incluye a todas las entidades", fixed = TRUE
  )
  # Una tabla en el lugar de la entidad, con su nombre o con el del INEGI
  expect_error(
    endutih(2025, "usuarios"),
    "`estado = \"usuarios\"` no es una entidad. \"usuarios\" es una tabla: escr\u00edbela con `tabla = \"usuarios\"`.",
    fixed = TRUE
  )
  expect_error(endutih(2025, "ti25hog"), "\"hogares\" es una tabla: escr\u00edbela con `tabla = \"hogares\"`", fixed = TRUE)
})

test_that("endutih() valida la tabla sin descargar", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  opciones <- "Tablas de endutih(2025): \"viviendas\", \"hogares\", \"residentes\", \"usuarios\"."
  for (valor in list(NA, 3, character())) {
    expect_error(
      endutih(2025, tabla = valor), paste("`tabla` debe ser el nombre de una o varias tablas.", opciones), fixed = TRUE
    )
  }
  expect_error(
    endutih(2025, tabla = "sdem"), paste("`tabla = \"sdem\"` no es una tabla de la ENDUTIH.", opciones), fixed = TRUE
  )
  # El nombre que el INEGI da a un archivo no se acepta, pero el error dice cual es la tabla
  expect_error(endutih(2025, tabla = "ti25hog"), paste(
    "`tabla = \"ti25hog\"` es el nombre que el INEGI da al archivo de esa tabla. En el paquete, esa tabla se llama",
    "\"hogares\".", opciones
  ), fixed = TRUE)
  expect_error(endutih(2015, tabla = "TIC_2015_Vivendas"), "esa tabla se llama \"viviendas\"", fixed = TRUE)
  # Uno de los dos archivos de usuarios, de esa edicion o de otra, con su nombre completo o corto
  for (escrita in c("ti25usu2", "ti25usu", "usuarios2", "tic_2020_usuarios2")) {
    expect_error(endutih(2025, tabla = escrita), paste0(
      "`tabla = \"", escrita, "\"` no se pide aparte: el INEGI publica la tabla de usuarios en \"ti25usu\" y \"ti25usu2\", ",
      "y endutih() los une. Usa `tabla = \"usuarios\"`. ", opciones
    ), fixed = TRUE)
  }
  # Antes de 2020 no existe
  expect_error(endutih(2019, tabla = "usuarios2"), "`tabla = \"usuarios2\"` no es una tabla de la ENDUTIH.", fixed = TRUE)
  expect_error(endutih(2025, tabla = c("usuarios", "personas", "sdem")), paste(
    "`tabla = \"personas\"` no es una tabla de la ENDUTIH. `tabla = \"sdem\"` no es una tabla de la ENDUTIH.", opciones
  ), fixed = TRUE)
  # Sin distinguir mayusculas ni espacios, y sin repetir
  expect_identical(encuesta_validar_tabla(c("USUARIOS", " hogares", "Usuarios"), "endutih", 2025L), c("usuarios", "hogares"))
  expect_identical(encuesta_validar_tabla(NULL, "endutih", 2015L), tablas_endutih)
})

# Tablas -------------------------------------------------------------------------------

test_that("endutih() devuelve las cuatro tablas de cada edicion en una lista", {
  servidor <- censo_local()
  for (year in 2015:2025) {
    antes <- descargas_encuesta(servidor, "endutih")
    expect_no_warning(tablas <- endutih_silencio(year))
    expect_identical(descargas_encuesta(servidor, "endutih") - antes, 1L, info = year)
    expect_named(tablas, tablas_endutih)
    filas <- c(viviendas = 3L, hogares = 4L, residentes = if (year == 2016) 9L else 8L, usuarios = 4L)
    expect_identical(vapply(tablas, nrow, integer(1)), filas, info = year)
    llaves <- attr(tablas, "llave")
    expect_named(llaves, tablas_endutih)
    expect_match(attr(tablas, "fuente"), paste0("/", year, "/microdatos/(en)?dutih", year, "_bd_dbf[.]zip$"))
    expect_match(attr(tablas, "descriptor"), paste0("/", year, "/(microdatos|doc)/.*", year, ".*[.]xlsx$"))
    for (nombre in tablas_endutih) {
      datos <- tablas[[nombre]]
      donde <- paste(year, nombre)
      expect_identical(class(datos), "data.frame", info = donde)
      expect_identical(names(datos), toupper(names(datos)), info = donde)
      expect_identical(anyDuplicated(names(datos)), 0L, info = donde)
      # La columna interna de Visual FoxPro no es un dato
      expect_false(any(grepl("NULLFLAGS", names(datos))), info = donde)
      expect_identical(.row_names_info(datos), -nrow(datos), info = donde)
      expect_true(all(llaves[[nombre]] %in% names(datos)), info = donde)
      expect_identical(anyDuplicated(datos[llaves[[nombre]]]), 0L, info = donde)
      expect_setequal(names(attributes(datos)), c("names", "row.names", "class", "fuente", "descriptor", "llave"))
      expect_identical(attr(datos, "llave"), llaves[[nombre]], info = donde)
      # El factor de expansion y, desde 2020, la edad son numeros; lo demas es texto
      factor <- if (nombre == "usuarios") {
        "FAC_PER"
      } else if (year <= 2016) {
        "FACTOR"
      } else {
        c(viviendas = if (year == 2017) "FACTOR" else "FAC_VIV", hogares = "FAC_HOG",
          residentes = if (year < 2020) "FAC_HOG" else "FAC_HOGAR")[[nombre]]
      }
      numericas <- names(datos)[vapply(datos, is.numeric, logical(1))]
      expect_setequal(numericas, c(factor, if (year >= 2020) intersect("EDAD", names(datos))))
      expect_true(all(vapply(datos[setdiff(names(datos), numericas)], is.character, logical(1))), info = donde)
    }
  }
  expect_message(endutih(2025), "Descargando endutih2025_bd_dbf.zip (8.6 MB)", fixed = TRUE)
})

test_that("las llaves tienen los nombres que el INEGI usa en cada edicion", {
  censo_local()
  persona <- c("2015" = "NREN", "2016" = "NREN", "2017" = "N_REN", "2018" = "NUM_REN", "2019" = "NUMREN", "2020" = "NUM_REN",
               "2025" = "NUM_REN")
  for (year in names(persona)) {
    llaves <- attr(endutih_silencio(year), "llave")
    vivienda <- c(if (year == "2016") "UPM_DIS" else "UPM", "VIV_SEL")
    expect_identical(llaves$viviendas, vivienda, info = year)
    expect_identical(llaves$hogares, c(vivienda, "HOGAR"), info = year)
    expect_identical(llaves$residentes, c(vivienda, "HOGAR", persona[[year]]), info = year)
    en_usuarios <- if (year == "2015") "NRENELEGI" else persona[[year]]
    expect_identical(llaves$usuarios, c(vivienda, "HOGAR", en_usuarios), info = year)
  }
})

test_that("endutih() une los dos archivos de usuarios desde 2020, aunque vengan en distinto orden", {
  censo_local()
  de_2019 <- endutih_silencio(2019, tabla = "usuarios")
  for (year in 2020:2025) {
    usuarios <- endutih_silencio(year, tabla = "usuarios")
    propias <- if (year >= 2024) c("CVE_ENT", "CVEGEO", "ESTATUS") else "ENT"
    # Las columnas que se repiten en los dos quedan una sola vez, en el lugar del primero
    expect_named(usuarios, c(
      "UPM", "VIV_SEL", "HOGAR", "NUM_REN", "EDAD", "P6_1", "P7_1", "FAC_PER", "UPM_DIS", "EST_DIS", "DOMINIO", "TLOC",
      "ESTRATO", "PAREN", "SEXO", propias, "P8_1", "P8_2A", "P8_3"
    ))
    # Cada persona conserva sus respuestas: solo la de 70 años no usa celular
    expect_identical(usuarios$EDAD, c(38L, 25L, 70L, 33L), info = year)
    expect_identical(usuarios$P7_1, c("1", "1", "2", "1"), info = year)
    expect_identical(usuarios$P8_1, usuarios$P7_1, info = year)
    expect_identical(is.na(usuarios$P8_2A), usuarios$P7_1 == "1", info = year)
    expect_identical(usuarios$FAC_PER, de_2019$FAC_PER, info = year)
  }
})

test_that("endutih() avisa que une los dos archivos de usuarios, y solo entonces", {
  censo_local()
  aviso <- function(year, archivos) {
    paste0(
      "El INEGI publica la tabla de usuarios de la ENDUTIH de ", year, " en dos archivos: ", archivos,
      ". endutih() los une en una sola tabla, \"usuarios\", con una fila por persona."
    )
  }
  expect_identical(avisos_endutih(2025), aviso(2025, "\"ti25usu\" y \"ti25usu2\""))
  for (year in 2020:2024) {
    archivos <- paste0("\"tic_", year, "_usuarios\" y \"tic_", year, "_usuarios2\"")
    expect_identical(avisos_endutih(year, tabla = c("hogares", "usuarios")), aviso(year, archivos))
  }
  # Ni antes de 2020 ni si no se devuelve la tabla (regla A-11)
  for (year in 2015:2019) {
    expect_identical(avisos_endutih(year), character(), info = year)
  }
  expect_identical(avisos_endutih(2025, tabla = c("viviendas", "hogares", "residentes")), character())
})

test_that("una sola tabla se devuelve como data.frame y varias, en el orden pedido", {
  censo_local()
  todas <- endutih_silencio(2025)
  usuarios <- endutih_silencio(2025, tabla = "usuarios")
  expect_identical(class(usuarios), "data.frame")
  expect_identical(usuarios, todas$usuarios)
  varias <- endutih_silencio(2025, tabla = c("usuarios", "HOGARES"))
  expect_named(varias, c("usuarios", "hogares"))
  expect_identical(varias$hogares, todas$hogares)
  expect_identical(names(attr(varias, "llave")), names(varias))
  expect_identical(endutih_silencio("2025", tabla = "usuarios"), usuarios)
})

test_that("el texto llega en UTF-8 y las celdas vacias, como NA", {
  censo_local()
  # Los DBF de 2015 a 2018 y tres de 2025 no declaran su pagina de codigos
  abierta <- "Se le hace dif\u00edcil, a\u00fan no aprende"
  casos <- list(c("2015", "P6_2E"), c("2017", "P8_13_8E"), c("2018", "P8_14A"), c("2019", "P8_14A"), c("2020", "P8_2A"),
                c("2024", "P8_2A"), c("2025", "P8_2A"))
  for (caso in casos) {
    respuestas <- endutih_silencio(caso[1], tabla = "usuarios")[[caso[2]]]
    expect_identical(respuestas, c(NA, NA, abierta, NA), info = caso[1])
  }
  hogares <- endutih_silencio(2025, tabla = "hogares")
  expect_identical(hogares$P4_3A, c(NA, NA, "Prefiere salir a la ca\u00f1ada", NA))
  # Las claves conservan sus ceros a la izquierda. HOGAR se escribe de dos formas
  expect_identical(hogares$UPM, c("0100007", "0100007", "0100007", "0200003"))
  expect_identical(hogares$HOGAR, c("01", "01", "02", "01"))
  expect_identical(endutih_silencio(2024, tabla = "hogares")$HOGAR, c("1", "1", "2", "1"))
  # La edad es texto hasta 2019 y numero desde 2020
  expect_identical(endutih_silencio(2019, tabla = "residentes")$EDAD, c("40", "38", "08", "25", "13", "70", "33", "05"))
  expect_identical(endutih_silencio(2020, tabla = "residentes")$EDAD, c(40L, 38L, 8L, 25L, 13L, 70L, 33L, 5L))
})

test_that("en 2016 hay residentes cuyo hogar no esta en las otras tablas", {
  censo_local()
  tablas <- endutih_silencio(2016)
  llave <- attr(tablas$hogares, "llave")
  sin_hogar <- !enoe_clave(tablas$residentes, llave) %in% enoe_clave(tablas$hogares, llave)
  expect_identical(which(sin_hogar), 9L)
  # Su vivienda si esta, y con ella, su entidad
  jalisco <- endutih_silencio(2016, estado = "Jalisco")
  expect_identical(vapply(jalisco, nrow, integer(1)), c(viviendas = 1L, hogares = 1L, residentes = 3L, usuarios = 1L))
})

# Entidades ----------------------------------------------------------------------------

test_that("`estado` conserva las filas de las entidades pedidas", {
  censo_local()
  for (year in setdiff(2015:2025, 2019)) {
    todas <- endutih_silencio(year)
    jalisco <- endutih_silencio(year, estado = "Jalisco")
    filas <- c(viviendas = 1L, hogares = 1L, residentes = if (year == 2016) 3L else 2L, usuarios = 1L)
    expect_identical(vapply(jalisco, nrow, integer(1)), filas, info = year)
    for (nombre in tablas_endutih) {
      # Son las filas de la vivienda de Jalisco, sin cambios
      upm <- if (year == 2016) "UPM_DIS" else "UPM"
      propias <- todas[[nombre]][todas[[nombre]][[upm]] == max(todas[[nombre]][[upm]]), ]
      rownames(propias) <- NULL
      expect_identical(endutih_columnas(jalisco[[nombre]]), endutih_columnas(propias), info = paste(year, nombre))
      expect_identical(.row_names_info(jalisco[[nombre]]), -nrow(propias))
    }
    expect_identical(endutih_silencio(year, estado = c("cdmx", 14)), todas, info = year)
    expect_identical(endutih_silencio(year, estado = "nacional"), todas, info = year)
    expect_identical(nrow(endutih_silencio(year, estado = "Colima", tabla = "hogares")), 0L, info = year)
  }
  expect_match(avisos_endutih(2025, "jal", "hogares"), paste0(
    "El INEGI publica la ENDUTIH de 2025 en un solo archivo nacional: se descarga ese archivo (8.6 MB) y se conservan ",
    "las filas de Jalisco."
  ), fixed = TRUE)
})

test_that("los residentes de 2015 y 2016 toman la entidad de su vivienda, que no se devuelve si no se pide", {
  censo_local()
  for (year in 2015:2016) {
    residentes <- endutih_silencio(year, estado = "Jalisco", tabla = "residentes")
    expect_identical(class(residentes), "data.frame", info = year)
    expect_false("ENT" %in% names(residentes))
    expect_identical(residentes, endutih_silencio(year, estado = "Jalisco")$residentes, info = year)
    tablas <- endutih_silencio(year, estado = "cdmx", tabla = c("residentes", "viviendas"))
    expect_named(tablas, c("residentes", "viviendas"))
    expect_identical(vapply(tablas, nrow, integer(1)), c(residentes = 6L, viviendas = 2L), info = year)
  }
})

test_that("en 2019, el INEGI no publica la entidad: endutih() devuelve todo el pais y lo avisa", {
  censo_local()
  expect_identical(avisos_endutih(2019, "Jalisco"), paste0(
    "El INEGI no publica la entidad federativa en la ENDUTIH de 2019: se devuelve completa, con todo el pa\u00eds. ",
    "`estado` no puede elegir sus filas."
  ))
  expect_identical(endutih_silencio(2019, "Jalisco"), endutih_silencio(2019))
  # Si se pide todo el pais, no hay nada que avisar
  expect_identical(avisos_endutih(2019, "nacional"), character())
})

# Archivos -----------------------------------------------------------------------------

test_that("endutih() no deja archivos temporales y respeta la copia local", {
  servidor <- censo_local()
  antes <- list.files(tempdir(), pattern = "^importinegi_")
  for (year in c(2016, 2018, 2020, 2025)) {
    endutih_silencio(year, estado = "Jalisco")
  }
  expect_identical(list.files(tempdir(), pattern = "^importinegi_"), antes)
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = withr::local_tempdir())
  antes <- descargas_encuesta(servidor, "endutih")
  primera <- endutih_silencio(2025, tabla = "hogares")
  expect_message(segunda <- endutih(2025, tabla = "hogares"), "Usando la copia local de endutih2025_bd_dbf.zip")
  expect_identical(descargas_encuesta(servidor, "endutih") - antes, 1L)
  expect_identical(segunda, primera)
})

test_that("endutih() dice que le falta al zip cuando el INEGI cambia sus archivos", {
  # El zip de 2022 en el lugar del de 2023: no tiene los archivos que dice el registro
  con_muestra_endutih("endutih2022_bd_dbf.zip", 2023)
  expect_error(endutih_silencio(2023), paste0(
    "El archivo endutih2023_bd_dbf.zip no contiene \"tic_2023_viviendas.dbf\". Contiene: .*\"tic_2022_viviendas.dbf\".*",
    "https://github.com/crenteriam/importinegi/issues"
  ))
})

test_that("endutih() avisa cuando el INEGI o el registro no tienen el archivo", {
  censo_local()
  archivos <- registro_paquete()$archivos
  de_la_encuesta <- archivos$proyecto == "endutih"
  movido <- archivos
  movido$ruta[de_la_encuesta & archivos$edicion %in% 2020L & archivos$formato == "dbf"] <-
    "/programas/dutih/2020/microdatos/dutih2020v2_bd"
  withr::local_options(importinegi.registro_archivos = movido)
  # Otro nombre de archivo: la edicion no se ofrece hasta que se corrige en el registro
  expect_error(endutih(2020), "`year = 2020` no est\u00e1 disponible", fixed = TRUE)
  movido$ruta[de_la_encuesta & archivos$edicion %in% 2020L & archivos$formato == "dbf"] <-
    "/programas/dutih/2020/microdatos/endutih2020_bd"
  withr::local_options(importinegi.registro_archivos = movido)
  expect_error(endutih_silencio(2020), "El INEGI no tiene publicado el archivo .*2020/microdatos/endutih2020_bd_dbf.zip")
  withr::local_options(importinegi.registro_archivos = archivos[!grepl("Descriptor", archivos$titulo), ])
  expect_identical(attr(endutih_silencio(2025, tabla = "hogares"), "descriptor"), NA_character_)
  withr::local_options(importinegi.registro_archivos = archivos[!de_la_encuesta, ])
  expect_error(endutih(2025), "El registro de bases de datos no tiene los archivos de la ENDUTIH")
  expect_identical(nrow(encuesta_bases("endutih")), 0L)
})

test_that("endutih() lee una edicion que el registro agrega", {
  # test-registro-ediciones.R comprueba que la ofrece (regla D-12); aqui se leen sus datos
  censo_local()
  de_2025 <- endutih_silencio(2025)
  actual <- registro_paquete()
  archivos <- actual$archivos[actual$archivos$proyecto == "endutih" & actual$archivos$edicion %in% 2025, ]
  archivos$ruta <- gsub("2025", "2026", archivos$ruta, fixed = TRUE)
  archivos$url <- gsub("2025", "2026", archivos$url, fixed = TRUE)
  archivos$edicion <- 2026L
  local_registro(
    archivos = rbind(actual$archivos, archivos),
    endutih_bases = agregar_filas(actual$endutih_bases, actual$endutih_bases$year == 2025, year = 2026L),
    endutih_tablas = agregar_filas(actual$endutih_tablas, actual$endutih_tablas$year == 2025, year = 2026L)
  )
  con_muestra_endutih("endutih2025_bd_dbf.zip", 2026)
  mensajes <- testthat::capture_messages(tablas <- endutih(2026))
  expect_match(mensajes, "de la ENDUTIH de 2026 en dos archivos: \"ti25usu\" y \"ti25usu2\"", fixed = TRUE, all = FALSE)
  for (nombre in tablas_endutih) {
    expect_identical(endutih_columnas(tablas[[nombre]]), endutih_columnas(de_2025[[nombre]]), info = nombre)
  }
  expect_match(attr(tablas, "descriptor"), "/programas/endutih/2026/microdatos/fd_endutih2026[.]xlsx$")
  expect_identical(nrow(endutih_silencio(2026, estado = "Jalisco", tabla = "residentes")), 2L)
  expect_error(endutih(2027), "2024, 2025, 2026. Registro consultado", fixed = TRUE)
})

test_that("una edicion que pide otra version del paquete se dice", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9")
  local_registro(versiones = data.frame(funcion = "endutih", year = 2025L, detalle = "", version = "99.1.0"))
  expect_error(
    endutih(2025), "La edici\u00f3n 2025 de endutih() necesita la versi\u00f3n 99.1.0 de importinegi", fixed = TRUE
  )
  expect_message(bases <- bases_importinegi("endutih"), "endutih() 2025 (desde la versi\u00f3n 99.1.0)", fixed = TRUE)
  expect_identical(bases$year, 2015:2024)
})

# Ejemplos de la ayuda y de la vi\u00f1eta -----------------------------------------------

test_that("las tablas se unen y se usan como dicen la ayuda y la vineta", {
  censo_local()
  tablas25 <- endutih_silencio(2025)
  usuarios25 <- tablas25$usuarios
  # Porcentaje de usuarios de internet, con el factor de expansion
  expect_identical(usuarios25$FAC_PER, c(112L, 211L, 221L, 311L))
  expect_equal(100 * weighted.mean(usuarios25$P7_1 == "1", usuarios25$FAC_PER), 100 * (112 + 211 + 311) / 855)
  # Por sexo
  mujeres25 <- usuarios25[usuarios25$SEXO == "2", ]
  expect_equal(100 * weighted.mean(mujeres25$P7_1 == "1", mujeres25$FAC_PER), 100 * (112 + 211) / 544)
  # A cada persona, la conexion a internet de su hogar
  llave25 <- attr(tablas25$hogares, "llave")
  personas25 <- merge(usuarios25, tablas25$hogares[, c(llave25, "P4_4")], by = llave25)
  expect_identical(nrow(personas25), 4L)
  expect_identical(personas25$P4_4, c("1", "1", "2", "1"))
  # En 2015, el sexo y la edad de la persona que respondio estan en los residentes, y su
  # renglon tiene otro nombre
  tablas15 <- endutih_silencio(2015)
  expect_false(any(c("SEXO", "EDAD") %in% names(tablas15$usuarios)))
  llaves15 <- attr(tablas15, "llave")
  personas15 <- merge(
    tablas15$usuarios, tablas15$residentes[, c(llaves15$residentes, "SEXO", "EDAD")],
    by.x = llaves15$usuarios, by.y = llaves15$residentes
  )
  expect_identical(personas15$SEXO, c("2", "2", "2", "1"))
  expect_identical(personas15$EDAD, c("38", "25", "70", "33"))
})

# bases_importinegi() ------------------------------------------------------------------

test_that("bases_importinegi() lista las ediciones de la ENDUTIH", {
  withr::local_options(importinegi.registro_archivos = NULL)
  bases <- bases_importinegi("endutih")
  expect_identical(bases$year, 2015:2025)
  expect_identical(unique(bases$base), "microdatos")
  expect_identical(unique(bases$tablas), paste(tablas_endutih, collapse = ", "))
  expect_identical(bases$descripcion, paste(
    "Encuesta Nacional sobre Disponibilidad y Uso de Tecnolog\u00edas de la Informaci\u00f3n en los Hogares", 2015:2025
  ))
  expect_true(all(is.na(bases$modulo)))
  expect_identical(unique(bases$cobertura), "nacional")
  expect_identical(unique(bases$formato), "dbf")
  # El INEGI no actualizo el tamaño de los archivos que reemplazo en 2022 (2015 a 2018)
  expect_equal(bases$tamano_mb, c(10, 13.9, 21.4, 13.5, 2.9, 9.6, 9, 9.3, 9.4, 8.4, 8.6))
  # Cada fila es una llamada valida
  for (i in seq_len(nrow(bases))) {
    tablas <- strsplit(bases$tablas[i], ", ", fixed = TRUE)[[1]]
    expect_identical(encuesta_validar_tabla(tablas, "endutih", bases$year[i]), tablas)
  }
})
