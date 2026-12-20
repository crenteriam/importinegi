# Pruebas en vivo de cntaippdpf(): descargan archivos reales del INEGI. Solo
# corren con IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# La forma de los archivos se reviso el 27 de noviembre de 2026 en el indice de
# los 186 zip y en sus diccionarios de datos; de las tablas solo se leyeron las
# que tienen contenido geografico y parte del registro de 2023. Estas pruebas
# leen los archivos completos: el tema mas pequeno de cada modulo y edicion (19
# descargas), el registro de datos estadisticos de 2023 y las tablas de los
# ejemplos de la ayuda. Ademas de comprobar el resultado, escriben en el
# registro de la ejecucion lo que no se pudo verificar sin descargar.

siglas_transparencia <- function(tabla, siglas = c("NSS", "ND", "NP")) {
  names(tabla)[vapply(tabla, function(x) is.character(x) && any(x %in% siglas), logical(1))]
}

# Tema de un modulo cuyo titulo contiene `texto`
tema_con <- function(year, modulo, texto) {
  temas <- gobierno_temas("cntaippdpf", year)
  temas <- temas[temas$modulo == modulo & grepl(texto, normalizar_texto(temas$tema), fixed = TRUE), ]
  expect_identical(nrow(temas), 1L, info = paste(year, modulo, texto))
  temas$base[1]
}

test_that("EN VIVO: el registro tiene los 186 temas de las seis ediciones del CNTAIPPDPF", {
  en_vivo()
  temas <- gobierno_temas("cntaippdpf")
  expect_identical(sort(unique(temas$year)), c(2016L, 2017L, 2019L, 2020L, 2021L, 2023L))
  expect_identical(as.integer(table(temas$year)), c(33L, 46L, 26L, 29L, 29L, 23L))
  expect_false(anyNA(temas))
  expect_true(all(temas$formato == "csv"))
  # Temas por modulo y edicion, como se contaron el 27 de noviembre de 2026.
  # Si un titulo de modulo no se reconoce, su tema no aparece y esta cuenta falla
  por_modulo <- table(temas$year, factor(temas$modulo, levels = gobierno_modulos("cntaippdpf")$modulo))
  expect_identical(as.integer(por_modulo[, "estructura"]), c(16L, 25L, 12L, 9L, 9L, 7L))
  expect_identical(as.integer(por_modulo[, "garantia"]), c(9L, 9L, 8L, 7L, 7L, 5L))
  expect_identical(as.integer(por_modulo[, "sujetos"]), c(8L, 12L, 6L, 13L, 13L, 10L))
  expect_identical(as.integer(por_modulo[, "registro"]), c(0L, 0L, 0L, 0L, 0L, 1L))
  # Un tema no se repite dentro de un modulo de una edicion (entre modulos si)
  expect_identical(anyDuplicated(temas[c("year", "modulo", "base")]), 0L)
  expect_identical(anyDuplicated(paste(temas$year, temas$modulo, normalizar_texto(temas$tema))), 0L)
  # La ruta de cada archivo coincide con la edicion que se toma del titulo
  expect_identical(sub("^.*/programas/cntaippdpf/([0-9]{4})/.*$", "\\1", temas$url), as.character(temas$year))
  registro <- registro_inegi()
  propias <- registro[registro$proyecto == "cntaippdpf", ]
  cat("[en vivo] registro: ", nrow(propias), " archivos; por formato: ",
      paste(names(table(propias$formato)), table(propias$formato), sep = "=", collapse = ", "), "\n", sep = "")
  expect_identical(sum(propias$formato == "csv"), 186L)
})

test_that("EN VIVO: cntaippdpf() lee el tema mas pequeno de cada modulo y edicion", {
  en_vivo()
  temas <- gobierno_temas("cntaippdpf")
  temas <- temas[temas$modulo != "registro", ]
  grupos <- split(temas, paste(temas$year, match(temas$modulo, gobierno_modulos("cntaippdpf")$modulo)))
  expect_identical(length(grupos), 18L)
  for (grupo in grupos) {
    tema <- grupo[which.min(grupo$bytes), ]
    etiqueta <- paste(tema$year, tema$modulo, tema$base)
    tablas <- tryCatch(suppressMessages(cntaippdpf(tema$year, tema$modulo, tema$archivo)), error = function(e) e)
    expect_false(inherits(tablas, "error"), info = paste(etiqueta, if (inherits(tablas, "error")) conditionMessage(tablas)))
    if (inherits(tablas, "error")) {
      cat("[en vivo] ", etiqueta, ": ERROR ", conditionMessage(tablas), "\n", sep = "")
      next
    }
    contenido <- gobierno_contenido(ruta_cache(tema$url), tema$formato, "cntaippdpf")
    siglas <- unlist(lapply(tablas, siglas_transparencia))
    cat("[en vivo] ", etiqueta, " (", tema$tamano, "): ", length(tablas), " tablas (",
        paste(utils::head(names(tablas), 4), collapse = ", "), if (length(tablas) > 4) ", ...", "); filas de ",
        min(vapply(tablas, nrow, integer(1))), " a ", max(vapply(tablas, nrow, integer(1))),
        "; columnas con NSS, ND o NP: ", length(siglas),
        "; archivos: ", paste(names(table(contenido$tipo)), table(contenido$tipo), sep = "=", collapse = ", "),
        if (any(grepl("\\", contenido$original, fixed = TRUE, useBytes = TRUE))) "; rutas con \\", "\n", sep = "")
    cat("[en vivo] ", etiqueta, " columnas de ", names(tablas)[1], ": ",
        paste(utils::head(names(tablas[[1]]), 10), collapse = ", "), "\n", sep = "")

    expect_gt(length(tablas), 0)
    expect_false(any(grepl("_cntaippdpf[0-9]+", names(tablas))), info = etiqueta)
    expect_identical(anyDuplicated(names(tablas)), 0L, info = etiqueta)
    for (nombre in names(tablas)) {
      expect_identical(names(tablas[[nombre]]), toupper(names(tablas[[nombre]])), info = paste(etiqueta, nombre))
    }
    texto <- as.character(unlist(lapply(tablas, function(tabla) unlist(tabla[vapply(tabla, is.character, logical(1))], use.names = FALSE))))
    expect_true(all(validUTF8(texto)), info = paste(etiqueta, "texto que no es UTF-8"))
    expect_false(any(texto %in% "NA"), info = paste(etiqueta, "queda la sigla NA"))
    expect_false(any(toupper(trimws(texto)) %in% c("N/A", "NO APLICA", "NULL")), info = paste(etiqueta, "queda una marca"))

    indice <- attr(tablas, "indice")
    expect_identical(indice$TABLA, names(tablas), info = etiqueta)
    if (tema$year >= 2020) {
      expect_false(all(is.na(indice$CONTENIDO)), info = paste(etiqueta, "indice sin contenido"))
      diccionario <- tryCatch(suppressMessages(cntaippdpf(tema$year, tema$modulo, tema$archivo, tabla = "diccionario")),
                              error = function(e) e)
      expect_false(inherits(diccionario, "error"),
                   info = paste(etiqueta, "diccionario:", if (inherits(diccionario, "error")) substr(conditionMessage(diccionario), 1, 300)))
      if (!inherits(diccionario, "error")) {
        expect_identical(setdiff(names(tablas), unique(diccionario$TABLA)), character(), info = paste(etiqueta, "tabla sin diccionario"))
      }
    } else {
      expect_true(all(is.na(indice$CONTENIDO)), info = paste(etiqueta, "indice con contenido antes de 2020"))
      expect_error(suppressWarnings(suppressMessages(cntaippdpf(tema$year, tema$modulo, tema$archivo, tabla = "diccionario"))),
                   "no es una tabla", info = etiqueta)
    }
  }
})

test_that("EN VIVO: el registro de datos estadisticos de 2023 se lee completo y sus tablas se unen", {
  en_vivo()
  antes <- Sys.time()
  registro <- suppressMessages(cntaippdpf(2023, "registro"))
  cat("[en vivo] registro 2023: ", round(as.numeric(difftime(Sys.time(), antes, units = "secs"))), " s; tablas: ",
      paste0(names(registro), "=", vapply(registro, nrow, integer(1)), "x", vapply(registro, ncol, integer(1)), collapse = ", "),
      "\n", sep = "")
  expect_setequal(names(registro), c("eds1_so", paste0("eds1_", 1:8)))
  # Filas que declara la Red Nacional de Metadatos
  expect_identical(nrow(registro$eds1_so), 854L)
  expect_identical(nrow(registro$eds1_1), 800L)
  expect_identical(nrow(registro$eds1_3), 24925L)
  expect_identical(nrow(registro$eds1_8), 305550L)
  # Memoria de la tabla mas grande, para decirla una vez en la ayuda y en la vineta
  cat("[en vivo] eds1_8 ocupa ", format(utils::object.size(registro$eds1_8), units = "MB"), " en memoria\n", sep = "")
  for (nombre in names(registro)) {
    identificador <- registro[[nombre]]$ID_SUJETO_OBLIGADO
    expect_type(identificador, "character")
    expect_true(all(grepl("^[0-9]{5}$", identificador[!is.na(identificador)])), info = nombre)
    cat("[en vivo] ", nombre, ": ", length(unique(identificador)), " sujetos obligados distintos en ", length(identificador),
        " filas; columnas de texto protegidas: ",
        paste(intersect(names(registro[[nombre]]), c("RAMO", "UNIDAD_RESPONSABLE", "FOLIO_SOLICITUD", "FOLIO_SOLICITUD_IMPUGNADA")),
              collapse = ", "), "\n", sep = "")
    for (columna in intersect(names(registro[[nombre]]), c("RAMO", "UNIDAD_RESPONSABLE", "FOLIO_SOLICITUD", "FOLIO_SOLICITUD_IMPUGNADA"))) {
      expect_type(registro[[nombre]][[columna]], "character")
    }
  }
  # Todas las tablas se unen con la lista de sujetos obligados
  sujetos <- registro$eds1_so$ID_SUJETO_OBLIGADO
  expect_identical(anyDuplicated(sujetos), 0L)
  for (nombre in setdiff(names(registro), "eds1_so")) {
    expect_true(all(registro[[nombre]]$ID_SUJETO_OBLIGADO %in% sujetos), info = nombre)
  }
  # Ejemplo de la ayuda: cada solicitud con el nombre y el tipo de su sujeto obligado
  solicitudes <- merge(registro$eds1_8, registro$eds1_so, by = "ID_SUJETO_OBLIGADO")
  expect_identical(nrow(solicitudes), nrow(registro$eds1_8))
  expect_true("MATERIA" %in% names(registro$eds1_8))
  # Folios: formato y relacion entre los recursos de revision y las solicitudes
  folios <- registro$eds1_8$FOLIO_SOLICITUD
  impugnados <- registro$eds1_3$FOLIO_SOLICITUD_IMPUGNADA
  cat("[en vivo] folio_solicitud: ", sum(!grepl("^[0-9]{15}$", folios)), " que no son 15 digitos; ",
      sum(grepl("^0", folios)), " con cero a la izquierda; duplicados: ", sum(duplicated(folios)),
      ". Folios impugnados que estan entre las solicitudes: ", sum(impugnados %in% folios), " de ", length(impugnados),
      "\n", sep = "")
  dos <- suppressMessages(cntaippdpf(2023, "registro", tabla = c("eds1_so", "eds1_8")))
  expect_named(dos, c("eds1_so", "eds1_8"))
  expect_identical(nrow(suppressMessages(cntaippdpf(2023, "registro", tabla = "indice"))), 9L)
  expect_gt(length(suppressMessages(cntaippdpf(2023, "registro", tabla = "catalogos"))), 0)
})

test_that("EN VIVO: las tablas con la ubicacion del Instituto y los ejemplos de la ayuda", {
  en_vivo()
  ubicacion <- suppressMessages(cntaippdpf(2023, "estructura", "estructura organizacional", tabla = "m1s3p1cp1"))
  expect_identical(ubicacion$ENTICVE1, "09")
  expect_identical(ubicacion$MUNICVE1, "003")
  expect_type(ubicacion$LATITUD1, "character")
  expect_type(ubicacion$LONGITU1, "character")
  cat("[en vivo] 2023 m1s3p1cp1: ", ubicacion$LATITUD1, " ", ubicacion$LONGITU1, "\n", sep = "")
  archivos <- suppressMessages(cntaippdpf(2023, "estructura", tema_con(2023, "estructura", "archivos"),
                                          tabla = c("m1s7p3", "m1s7p3cp3")))
  for (tabla in archivos) {
    expect_type(tabla$ENTICVE1, "character")
    expect_type(tabla$LATITUD1, "character")
    expect_true(all(is.na(tabla$ENTICVE1) | grepl("^[0-9]{2}$", tabla$ENTICVE1)))
  }
  # Coordenadas de 2020 (con dos puntos) y de 2021
  y2020 <- suppressMessages(cntaippdpf(2020, "estructura", tema_con(2020, "estructura", "archivos"), tabla = "m1p103"))
  y2021 <- suppressMessages(cntaippdpf(2021, "estructura", tema_con(2021, "estructura", "archivos"), tabla = "m1s7p3"))
  expect_type(y2020$LATITUD1, "character")
  expect_type(y2021$LATITUD1, "character")
  cat("[en vivo] coordenadas 2020: ", paste(y2020$LATITUD1, y2020$LONGITU1, collapse = "; "),
      "; 2021: ", paste(y2021$LATITUD1, y2021$LONGITU1, collapse = "; "), "\n", sep = "")
  # Ejemplos de la ayuda y de la vineta
  consejo <- suppressMessages(cntaippdpf(year = 2023, modulo = "estructura", tema = "consejo consultivo"))
  expect_true("m1s1p2" %in% names(consejo))
  expect_match(attr(consejo, "fuente"), "/programas/cntaippdpf/2023/")
  personal <- suppressMessages(cntaippdpf(2023, "sujetos", "unidad de transparencia", tabla = "m3s4p1cp"))
  expect_s3_class(personal, "data.frame")
  cat("[en vivo] m1s1p2: ", paste(names(consejo$m1s1p2), collapse = ", "), "; m3s4p1cp: ", nrow(personal), " filas\n", sep = "")
  # Nombres de tabla que cita la documentacion
  expect_true("denu_act" %in% unlist(lapply(gobierno_temas("cntaippdpf", 2019)$archivo, function(archivo) {
    tema <- gobierno_temas("cntaippdpf", 2019)
    tema <- tema[tema$archivo == archivo, ]
    names(suppressMessages(cntaippdpf(2019, tema$modulo, archivo)))
  })))
})
