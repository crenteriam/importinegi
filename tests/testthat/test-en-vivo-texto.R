# Pruebas en vivo del texto: descargan archivos reales del INEGI. Solo corren con
# IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# Son las bases en las que el INEGI publica texto danado y con las que se hizo
# R/utils-texto.R. Las pruebas de cada funcion comprueban ademas, con
# revisar_texto(), que en las demas bases no quede texto danado.

# Llama a una funcion del paquete sin mostrar sus mensajes.
leer_en_vivo <- function(funcion, ...) {
  suppressMessages(do.call(funcion, list(...)))
}

test_that("EN VIVO: los acentos que el INEGI publica danados se corrigen", {
  en_vivo()
  # Viviendas de 2005: estan en la pagina de codigos de DOS, y el DBF no lo dice
  chiapas <- leer_en_vivo("cpv_conteo", 2005, "viviendas", estado = "Chiapas")
  revisar_texto("2005 viviendas Chiapas", chiapas)
  expect_true(all(c("Chil\u00f3n", "Comit\u00e1n de Dom\u00ednguez", "Catazaj\u00e1") %in% chiapas$NOM_MUN))
  # Catalogos de 2015 en UTF-8, leidos como Windows y vueltos a guardar
  residuos <- gobierno_temas("cngmd", 2015)
  residuos <- residuos[residuos$modulo == "residuos", ]
  for (tema in residuos$archivo) {
    catalogos <- leer_en_vivo("cngmd", 2015, "residuos", tema = tema, tabla = "catalogos")
    revisar_texto(paste("2015 residuos", tema, "catalogos"), catalogos)
    entidades <- unlist(lapply(catalogos, function(x) grep("^Michoac", x[[ncol(x)]], value = TRUE)))
    expect_true(all(startsWith(as.character(entidades), "Michoac\u00e1n")), info = tema)
  }
})

test_that("EN VIVO: se pone la letra donde el INEGI dejo un signo", {
  en_vivo()
  con_letra <- function(x, letra) sum(grepl(letra, x, fixed = TRUE))
  # Un signo entre dos letras donde iba una enie o una u con dieresis
  quedan <- function(x) sum(grepl("[Gg][#%&$?\u00bf][EIei]|[AEIOUaeiou][#%&$?=][AEIOUaeiou]", x))
  casos <- list(
    list("ITER de 1990, Nuevo Leon", "NOM_LOC", "\u00d1", "cpv_censo", 1990, estado = "Nuevo Le\u00f3n"),
    list("ITER de 2000, San Luis Potosi", "NOM_LOC", "\u00dc", "cpv_censo", 2000, estado = "San Luis Potos\u00ed"),
    list("vialidades de 2020, Colima", "NOMVIAL", "\u00f1", "cpv_censo", 2020, "entorno", estado = "Colima", tabla = "vialidades")
  )
  if (requireNamespace("sf", quietly = TRUE)) {
    casos <- c(casos, list(
      list("localidades de la RNC de 2016", "NOMBRE", "\u00dc", "sig_rnc", 2016, "localidad"),
      list("puentes de la RNC de 2024", "NOMBRE", "\u00f1", "sig_rnc", 2024, "puente")
    ))
  }
  for (caso in casos) {
    datos <- do.call(leer_en_vivo, caso[-(1:3)])
    revisar_texto(caso[[1]], datos)
    nombres <- datos[[caso[[2]]]]
    cat("[en vivo] ", caso[[1]], ": ", con_letra(nombres, caso[[3]]), " nombres con la letra\n", sep = "")
    expect_gt(con_letra(nombres, caso[[3]]), 0, label = caso[[1]])
    expect_identical(quedan(nombres), 0L, info = caso[[1]])
  }
})

test_that("EN VIVO: las vialidades de 2020 no pierden la enie con que empieza una palabra", {
  en_vivo()
  esperadas <- list(
    Aguascalientes = "Norias la \u00d1orica",
    Oaxaca = c("\u00d1udee", "de \u00d1atipaa", "Yuku \u00d1uu Cue\u00f1i", "Ichi-Vee-\u00d1uu", "Binni Ra'\u00f1aa")
  )
  for (estado in names(esperadas)) {
    nombres <- leer_en_vivo("cpv_censo", 2020, "entorno", estado = estado, tabla = "vialidades")$NOMVIAL
    cat("[en vivo] vialidades de 2020, ", estado, ": ", sum(grepl("(^|[^A-Za-z])\u00d1|'\u00f1", nombres)), " nombres con esa letra\n", sep = "")
    expect_identical(setdiff(esperadas[[estado]], nombres), character(), info = estado)
    expect_identical(sum(grepl("(^|[^0-9A-Za-z?])[?][AEIOUaeiou]", nombres)), 0L, info = estado)
  }
})

test_that("EN VIVO: los servicios del Marco Geoestadistico con un signo quedan como el INEGI los publica en 2022", {
  en_vivo()
  skip_if_not_installed("sf")
  servicios <- function(...) sf::st_drop_geometry(leer_en_vivo("sig_mg", capa = "servicios_punto", ...))
  # Entidad, manzanas donde estan los cinco servicios y algunas de las ediciones que
  # los traen con un signo: "Ni#os", "Biling?e" (con otro signo antes de 2021) y
  # "Espa?a". Las dos primeras de 2018 no se leen aqui: el zip de cada entidad mide
  # mas de 100 MB
  casos <- list(
    list("Hidalgo", "1308400010173016", list(list(2017, "diciembre"), list(2020))),
    list("Oaxaca", c("2004000010022041", "2023400160011001", "2030700010128027"), list(list(2018, "diciembre"), list(2021))),
    list("Chihuahua", "0801700010697078", list(list(2021)))
  )
  for (caso in casos) {
    despues <- servicios(2022, estado = caso[[1]])
    for (edicion in caso[[3]]) {
      etiqueta <- paste(c("servicios de", caso[[1]], unlist(edicion)), collapse = " ")
      antes <- servicios(edicion[[1]], estado = caso[[1]], version = if (length(edicion) > 1) edicion[[2]])
      iguales <- vapply(caso[[2]], function(manzana) {
        ahora <- antes$NOMSERV[antes$CVEGEO == manzana]
        cat("[en vivo] ", etiqueta, ", manzana ", manzana, ": ", paste(ahora, collapse = " | "), "\n", sep = "")
        any(grepl("\u00f1|\u00fc", ahora) & ahora %in% despues$NOMSERV[despues$CVEGEO == manzana])
      }, logical(1))
      expect_true(all(iguales), info = etiqueta)
    }
  }
})

test_that("EN VIVO: la primera letra que perdieron algunas localidades de la RNC es la de las ediciones vecinas", {
  en_vivo()
  skip_if_not_installed("sf")
  nombres <- function(year) {
    datos <- sf::st_drop_geometry(leer_en_vivo("sig_rnc", year, "localidad"))
    stats::setNames(datos$NOMBRE, datos$CVE_GEO)[!duplicated(datos$CVE_GEO)]
  }
  palabras <- function(x) strsplit(x, "[] ()[,]+")[[1]]
  # Ni 2017 ni 2020 tienen ese problema
  vecinas <- list(nombres(2017), nombres(2020))
  for (year in 2018:2019) {
    etiqueta <- paste("localidades de la RNC de", year)
    ahora <- nombres(year)
    revisar_texto(etiqueta, data.frame(NOMBRE = ahora, stringsAsFactors = FALSE))
    # La misma capa, sin completar las palabras
    antes <- local({
      local_mocked_bindings(texto_poner_perdidas = identity)
      nombres(year)
    })
    expect_identical(names(antes), names(ahora))
    cambian <- names(ahora)[!is.na(ahora) & ahora != antes]
    expect_gt(length(cambian), 30)
    comparadas <- 0
    distintas <- character()
    for (clave in cambian) {
      nuevas <- setdiff(palabras(ahora[[clave]]), palabras(antes[[clave]]))
      # El nombre de la misma localidad en las otras dos ediciones
      suyos <- unique(unlist(lapply(vecinas, function(vecina) if (clave %in% names(vecina)) vecina[[clave]])))
      otras <- unlist(lapply(suyos, palabras))
      for (palabra in nuevas) {
        # La misma palabra en la otra edicion, con la letra que sea
        misma <- unique(otras[substring(otras, 2) == substring(palabra, 2)])
        comparadas <- comparadas + (length(misma) > 0)
        if (length(misma) > 0 && !palabra %in% misma) {
          distintas <- c(distintas, paste0(ahora[[clave]], " <> ", paste(misma, collapse = ", ")))
        }
      }
      cat("[en vivo] ", etiqueta, ": ", antes[[clave]], " -> ", ahora[[clave]],
          if (!ahora[[clave]] %in% suyos) paste0(" (en 2017 y 2020: ", if (is.null(suyos)) "no esta" else paste(suyos, collapse = " | "), ")"),
          "\n", sep = "")
    }
    cat("[en vivo] ", etiqueta, ": ", length(cambian), " nombres completados; ", comparadas, " palabras comparadas con 2017 y 2020\n", sep = "")
    expect_identical(distintas, character(), info = etiqueta)
    expect_gt(comparadas, 30)
  }
})

test_that("EN VIVO: un nombre con un espacio duro es igual al que no lo tiene", {
  en_vivo()
  # El municipio de Olinala lo trae al final en 2005 y no en 2010
  antes <- leer_en_vivo("cpv_conteo", 2005, estado = "Guerrero")
  despues <- leer_en_vivo("cpv_censo", 2010, estado = "Guerrero")
  cat("[en vivo] Olinala: ", sum(antes$NOM_MUN == "Olinal\u00e1"), " localidades en 2005 y ",
      sum(despues$NOM_MUN == "Olinal\u00e1"), " en 2010\n", sep = "")
  expect_gt(sum(antes$NOM_MUN == "Olinal\u00e1"), 100)
  # Los otros dos que cambian no son un problema de texto: Jose Azueta tomo el nombre
  # de Zihuatanejo de Azueta, y el INEGI escribe sin acento el otro en 2010
  expect_setequal(setdiff(antes$NOM_MUN, despues$NOM_MUN), c("Jos\u00e9 Azueta", "Jos\u00e9 Joaqu\u00edn de Herrera"))
})
