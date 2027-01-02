# Pruebas de enasem(). Los archivos de muestra (fixtures/enasem) son inventados y tienen la
# forma de los tres zip del INEGI; los genera data-raw/muestras_enasem.R. El servidor local
# los entrega en las rutas reales del registro del paquete. En todas las ediciones hay tres
# hogares, cuatro personas vivas y dos fallecidas; en 2018 y 2024, uno de los hogares es de
# la muestra nueva.

enasem_silencio <- function(...) {
  suppressMessages(enasem(...))
}

years_enasem <- c(2018L, 2021L, 2024L)
completas_enasem <- c(
  "personas", "hogares", "residentes", "residentes_nueva_muestra", "hijos", "hijos_nueva_muestra", "hijos_fallecidos",
  "fallecidas", "variables_creadas", "maestro"
)
tablas_enasem <- list(
  "2018" = completas_enasem, "2021" = setdiff(completas_enasem, grep("nueva_muestra|hijos_f", completas_enasem, value = TRUE)),
  "2024" = completas_enasem
)

# Mensajes de una llamada, sin el de la descarga.
avisos_enasem <- function(...) {
  mensajes <- testthat::capture_messages(enasem(...))
  sub("\n$", "", mensajes[!grepl("^Descargando ", mensajes)])
}

# Las columnas de una tabla, sin sus atributos.
enasem_columnas <- function(datos) {
  lapply(stats::setNames(names(datos), names(datos)), function(nombre) datos[[nombre]])
}

enasem_personas <- function(datos) paste(datos$CUNICAH, datos$NP)

# Ediciones del registro ---------------------------------------------------------------

test_that("el registro tiene las tres ediciones de la ENASEM, con su descriptor", {
  withr::local_options(importinegi.registro_archivos = NULL)
  ediciones <- encuesta_ediciones("enasem")
  expect_identical(ediciones$year, years_enasem)
  expect_false(anyNA(ediciones))
  expect_identical(unique(ediciones$formato), "csv")
  raiz <- paste0("https://www.inegi.org.mx/contenidos/programas/enasem/", years_enasem, "/microdatos/enasem_", years_enasem)
  expect_identical(ediciones$url, paste0(raiz, "_bd_csv.zip"))
  expect_identical(ediciones$descriptor, paste0(raiz, "_fd.xlsx"))
  expect_identical(sum(registro_paquete()$archivos$proyecto == "enasem"), 13L)
})

test_that("cada edicion tiene sus tablas, con sus archivos y sin entidad", {
  tablas <- encuesta_tablas("enasem")
  expect_identical(split(tablas$tabla, tablas$year), tablas_enasem)
  archivos <- lapply(tablas$archivos, encuesta_partes)
  expect_length(unlist(archivos), 29)
  expect_identical(anyDuplicated(unlist(archivos)), 0L)
  expect_identical(tablas$year[lengths(archivos) == 2], c(2018L, 2021L))
  expect_identical(unique(tablas$tabla[lengths(archivos) == 2]), "fallecidas")
  expect_true(all(is.na(tablas$entidad)))
})

# Argumentos ---------------------------------------------------------------------------

test_that("enasem() valida el a\u00f1o sin descargar, y dice donde estan las rondas anteriores", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  disponibles <- "A\u00f1os disponibles en enasem(): 2018, 2021, 2024."
  expect_error(enasem(), paste("Falta indicar el a\u00f1o en `year` (un solo valor).", disponibles), fixed = TRUE)
  expect_error(enasem(2020), paste("`year = 2020` no est\u00e1 disponible.", disponibles), fixed = TRUE)
  for (year in c(2001, 2003, 2012, 2015)) {
    expect_error(enasem(year), paste0(
      "`year = ", year, "` no est\u00e1 disponible. El INEGI no publica los archivos de esa ronda: est\u00e1n en el sitio del ",
      "proyecto, https://enasem.org, que pide una cuenta. ", disponibles
    ), fixed = TRUE)
  }
})

test_that("enasem() valida la tabla sin descargar", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  for (valor in list(NA, 3, character())) {
    expect_error(enasem(2024, valor), "`tabla` debe ser el nombre de una o varias tablas.", fixed = TRUE)
  }
  expect_error(enasem(2024, "usuarios"), "`tabla = \"usuarios\"` no es una tabla de la ENASEM. Tablas de enasem(2024): ", fixed = TRUE)
  # En 2021 no se agrego muestra
  for (nombre in setdiff(completas_enasem, tablas_enasem[["2021"]])) {
    expect_error(enasem(2021, nombre), paste0(
      "La tabla \"", nombre, "\" no existe en la edici\u00f3n 2021: existe en 2018 y 2024. En 2021 no se agreg\u00f3 muestra. ",
      "Tablas de enasem(2021): "
    ), fixed = TRUE)
  }
  # Una entidad no se puede elegir
  for (valor in c("Jalisco", "cdmx")) {
    expect_error(enasem(2024, valor), paste0(
      "`tabla = \"", valor, "\"` es una entidad federativa, y no se puede elegir: el INEGI no publica la entidad en la ENASEM."
    ), fixed = TRUE)
  }
})

test_that("el nombre que el INEGI da a un archivo se reconoce", {
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  # En 2024, con su prefijo o sin el
  for (escrita in c("sect_g_j_k", "TR_ENASEM24_SECT_G_J_K")) {
    expect_error(enasem(2024, escrita), paste0(
      "`tabla = \"", escrita, "\"` es el nombre que el INEGI da al archivo de esa tabla. En el paquete, esa tabla se llama ",
      "\"hogares\"."
    ), fixed = TRUE)
  }
  expect_error(enasem(2018, "SECT_SG_SJ_2018"), paste0(
    "`tabla = \"SECT_SG_SJ_2018\"` no se pide aparte: el INEGI publica la tabla de personas fallecidas en ",
    "\"sect_sa_sb_sc_sd_se_sh_si_2018\" y \"sect_sg_sj_2018\", y enasem() los une. Usa `tabla = \"fallecidas\"`."
  ), fixed = TRUE)
})

# Tablas -------------------------------------------------------------------------------

test_that("enasem() devuelve las tablas de cada edicion en una lista", {
  servidor <- censo_local()
  for (year in years_enasem) {
    antes <- descargas_encuesta(servidor, "enasem")
    expect_no_warning(tablas <- enasem_silencio(year))
    expect_identical(descargas_encuesta(servidor, "enasem") - antes, 1L, info = year)
    expect_named(tablas, tablas_enasem[[as.character(year)]])
    expect_match(attr(tablas, "fuente"), paste0("/enasem/", year, "/microdatos/enasem_", year, "_bd_csv[.]zip$"))
    expect_match(attr(tablas, "descriptor"), paste0("/enasem/", year, "/microdatos/enasem_", year, "_fd[.]xlsx$"))
    for (nombre in names(tablas)) {
      datos <- tablas[[nombre]]
      donde <- paste(year, nombre)
      expect_identical(class(datos), "data.frame", info = donde)
      expect_identical(names(datos), toupper(names(datos)), info = donde)
      # La llave identifica cada fila que tiene numero de registro
      llave <- attr(datos, "llave")
      expect_identical(llave, attr(tablas, "llave")[[nombre]], info = donde)
      expect_identical(anyDuplicated(stats::na.omit(datos[llave])), 0L, info = donde)
      # Los factores de expansion son numeros; lo demas, texto
      numericas <- vapply(datos, is.numeric, logical(1))
      expect_identical(unname(numericas), startsWith(names(datos), "FACTOR"), info = donde)
      expect_true(all(vapply(datos[!numericas], is.character, logical(1))), info = donde)
      expect_false(any(vapply(datos[!numericas], function(x) any(trimws(x) != x | x == "", na.rm = TRUE), logical(1))))
    }
    expect_named(enasem_silencio(year, c("maestro", "Personas")), c("maestro", "personas"))
    expect_identical(enasem_silencio(year, "hogares"), tablas$hogares, ignore_attr = c("fuente", "descriptor"))
  }
  expect_identical(enasem_silencio(2024, "personas")$AA8B_A_24[1], "PEQUE\u00d1O COMERCIO")
})

test_that("enasem() une los dos archivos de las personas fallecidas y lo avisa", {
  censo_local()
  for (year in c(2018, 2021)) {
    expect_identical(avisos_enasem(year, "fallecidas"), paste0(
      "El INEGI publica la tabla de personas fallecidas de la ENASEM de ", year, " en dos archivos: ",
      "\"sect_sa_sb_sc_sd_se_sh_si_", year, "\" y \"sect_sg_sj_", year, "\". enasem() los une en una sola tabla, ",
      "\"fallecidas\", con una fila por persona."
    ))
  }
  # En 2021 vienen en distinto orden: cada persona conserva sus datos
  for (year in years_enasem) {
    fallecidas <- enasem_silencio(year, "fallecidas")
    aa <- substr(year, 3, 4)
    expect_identical(enasem_personas(fallecidas), c("01257 010", "01301 020"), info = year)
    expect_identical(fallecidas[[paste0("SA1_", aa)]], c("1", "2"), info = year)
    expect_identical(fallecidas[[paste0("SG1_", aa)]], c("1", "2"), info = year)
    expect_identical(anyDuplicated(names(fallecidas)), 0L)
  }
  expect_identical(avisos_enasem(2024, "fallecidas"), character())
  expect_identical(avisos_enasem(2018, "personas"), character())
})

test_that("las llaves de 2021 recuperan sus ceros, y las tablas y las ediciones se unen", {
  censo_local()
  de_cada_edicion <- lapply(years_enasem, function(year) {
    tablas <- enasem_silencio(year)
    personas <- enasem_personas(tablas$personas)
    expect_setequal(personas, enasem_personas(tablas$variables_creadas))
    expect_true(all(c(personas, enasem_personas(tablas$fallecidas)) %in% enasem_personas(tablas$maestro)))
    expect_false(any(enasem_personas(tablas$fallecidas) %in% personas))
    subhogar <- paste0("SUBHOG_", substr(year, 3, 4))
    for (nombre in intersect(c("personas", "variables_creadas"), names(tablas))) {
      hogar <- do.call(paste, tablas[[nombre]][c("CUNICAH", subhogar)])
      expect_true(all(hogar %in% do.call(paste, tablas$hogares[c("CUNICAH", subhogar)])), info = paste(year, nombre))
    }
    expect_identical(tablas$maestro$SUBHOG_01, rep("00", 7))
    personas
  })
  expect_identical(de_cada_edicion[[1]], de_cada_edicion[[2]])
  expect_identical(de_cada_edicion[[1]], de_cada_edicion[[3]])
})

test_that("enasem_ajustar() no cambia una llave completa, vacia o que no es un numero", {
  datos <- data.frame(CUNICAH = c("1", "20220", NA, "A1"), NP = c("10", "010", NA, ""), SUBHOG_21 = c("1", "00", NA, "11"), P1 = "1")
  expect_identical(enasem_ajustar(datos), data.frame(
    CUNICAH = c("00001", "20220", NA, "A1"), NP = c("010", "010", NA, ""), SUBHOG_21 = c("01", "00", NA, "11"), P1 = "1"
  ))
})

test_that("en los hijos fallecidos, un mensaje dice cuantas filas son de un hijo", {
  censo_local()
  expect_identical(avisos_enasem(2024, "hijos_fallecidos"), paste0(
    "En la tabla \"hijos_fallecidos\" de la ENASEM de 2024, solo 2 de las 5 filas son de una hija o un hijo que muri\u00f3. ",
    "Para contarlos, conserva las que tienen n\u00famero de registro (`NB25_24`): ver ?enasem."
  ))
  expect_length(avisos_enasem(2024), 1)
  expect_identical(nrow(enasem_silencio(2024, "hijos_fallecidos")), 5L)
  expect_identical(avisos_enasem(2018, "hijos_fallecidos"), character())
  expect_identical(avisos_enasem(2024, "personas"), character())
})

# Archivos -----------------------------------------------------------------------------

test_that("enasem() no deja archivos temporales y lee una edicion que el registro agrega", {
  censo_local()
  antes <- list.files(tempdir(), pattern = "^importinegi_")
  de_2024 <- enasem_silencio(2024)
  expect_identical(list.files(tempdir(), pattern = "^importinegi_"), antes)
  actual <- registro_paquete()
  archivos <- actual$archivos[actual$archivos$proyecto == "enasem" & actual$archivos$edicion %in% 2024, ]
  # La carpeta cambia; el archivo se llama igual, porque el servidor local solo tiene ese
  for (columna in c("ruta", "url")) archivos[[columna]] <- sub("/2024/", "/2027/", archivos[[columna]], fixed = TRUE)
  archivos$edicion <- 2027L
  local_registro(
    archivos = rbind(actual$archivos, archivos),
    enasem_bases = agregar_filas(actual$enasem_bases, actual$enasem_bases$year == 2024, year = 2027L),
    enasem_tablas = agregar_filas(actual$enasem_tablas, actual$enasem_tablas$year == 2024, year = 2027L)
  )
  de_2027 <- enasem_silencio(2027)
  for (nombre in names(de_2024)) {
    expect_identical(enasem_columnas(de_2027[[nombre]]), enasem_columnas(de_2024[[nombre]]), info = nombre)
  }
})

# bases_importinegi() ------------------------------------------------------------------

test_that("bases_importinegi() lista las ediciones de la ENASEM", {
  withr::local_options(importinegi.registro_archivos = NULL)
  bases <- bases_importinegi("enasem")
  expect_identical(bases$year, years_enasem)
  expect_identical(bases$tablas, unname(vapply(tablas_enasem, paste, "", collapse = ", ")))
  expect_identical(bases$descripcion, paste("Encuesta Nacional sobre Salud y Envejecimiento en M\u00e9xico", years_enasem))
  expect_equal(bases$tamano_mb, c(8.4, 7.1, 11.4))
})
