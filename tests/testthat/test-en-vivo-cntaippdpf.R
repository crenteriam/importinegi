# Pruebas en vivo de cntaippdpf(): descargan archivos reales del INEGI. Solo
# corren con IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# El 20 de diciembre de 2026 se leyeron el indice de los 186 zip y sus 1,319
# tablas con otro programa, desde un navegador. Estas pruebas leen los archivos
# con el paquete: el tema mas pequeno de cada modulo y edicion (18 descargas),
# el registro de datos estadisticos de 2023 y las tablas que citan la ayuda y
# la vineta. Comprueban las cifras que da la documentacion y escriben en el
# registro de la ejecucion lo que falta por medir (la memoria de la tabla mas
# grande y las descripciones de los catalogos que quedan como NA).
#
# La lectura de los 186 temas se hace con data-raw/fidelidad.R (opcion
# "revision" de la misma tarea, con el valor gobierno:cntaippdpf).

# Columnas de texto de una tabla que traen alguna sigla de las que se conservan
siglas_transparencia <- function(tabla, siglas = c("NSS", "ND", "NP")) {
  names(tabla)[vapply(tabla, function(x) is.character(x) && any(x %in% siglas), logical(1))]
}

# Temas de un modulo cuyo titulo contiene `texto`: debe haber uno solo
tema_con <- function(year, modulo, texto) {
  temas <- gobierno_temas("cntaippdpf", year)
  temas <- temas[temas$modulo == modulo & grepl(texto, normalizar_texto(temas$tema), fixed = TRUE), ]
  expect_identical(nrow(temas), 1L, info = paste(year, modulo, texto))
  temas$base[1]
}

pedir <- function(...) suppressMessages(cntaippdpf(...))

test_that("EN VIVO: cntaippdpf() lee el tema mas pequeno de cada modulo y edicion", {
  en_vivo()
  temas <- gobierno_temas("cntaippdpf")
  temas <- temas[temas$modulo != "registro", ]
  grupos <- split(temas, paste(temas$year, match(temas$modulo, gobierno_modulos("cntaippdpf")$modulo)))
  expect_identical(length(grupos), 18L)
  for (grupo in grupos) {
    tema <- grupo[which.min(grupo$bytes), ]
    etiqueta <- paste(tema$year, tema$modulo, tema$base)
    tablas <- tryCatch(pedir(tema$year, tema$modulo, tema$archivo), error = function(e) e)
    expect_false(inherits(tablas, "error"), info = paste(etiqueta, if (inherits(tablas, "error")) conditionMessage(tablas)))
    if (inherits(tablas, "error")) {
      cat("[en vivo] ", etiqueta, ": ERROR ", conditionMessage(tablas), "\n", sep = "")
      next
    }
    contenido <- gobierno_contenido(ruta_cache(tema$url), tema$formato, "cntaippdpf")
    # Una etiqueta "No aplica" en un catalogo es el significado de un codigo:
    # se anota cuantas descripciones quedan como NA
    catalogos <- tryCatch(pedir(tema$year, tema$modulo, tema$archivo, tabla = "catalogos"), error = function(e) list())
    sin_descripcion <- vapply(catalogos, function(x) sum(is.na(x[[ncol(x)]])), integer(1))
    cat("[en vivo] ", etiqueta, " (", tema$tamano, "): ", length(tablas), " tablas (",
        paste(utils::head(names(tablas), 4), collapse = ", "), if (length(tablas) > 4) ", ...", "); filas de ",
        min(vapply(tablas, nrow, integer(1))), " a ", max(vapply(tablas, nrow, integer(1))),
        "; columnas con NSS, ND o NP: ", length(unlist(lapply(tablas, siglas_transparencia))),
        "; archivos: ", paste(names(table(contenido$tipo)), table(contenido$tipo), sep = "=", collapse = ", "),
        if (any(grepl("\\", contenido$original, fixed = TRUE, useBytes = TRUE))) "; rutas con \\",
        "; catalogos: ", length(catalogos), ", con descripciones NA: ",
        if (sum(sin_descripcion) > 0) paste(names(sin_descripcion)[sin_descripcion > 0], collapse = ", ") else "ninguno",
        "\n", sep = "")

    expect_gt(length(tablas), 0)
    expect_false(any(grepl("_cntaippdpf[0-9]+", names(tablas))), info = etiqueta)
    expect_identical(anyDuplicated(names(tablas)), 0L, info = etiqueta)
    for (nombre in names(tablas)) {
      expect_identical(names(tablas[[nombre]]), toupper(names(tablas[[nombre]])), info = paste(etiqueta, nombre))
    }
    texto <- revisar_texto(etiqueta, tablas)
    expect_false(any(texto %in% "NA"), info = paste(etiqueta, "queda la sigla NA"))
    expect_false(any(toupper(trimws(texto)) %in% c("", "N/A", "NO APLICA", "NO APLICABLE", "NULL")),
                 info = paste(etiqueta, "queda una marca"))
    revisar_texto(paste(etiqueta, "catalogos"), catalogos)

    indice <- attr(tablas, "indice")
    expect_identical(indice$TABLA, names(tablas), info = etiqueta)
    if (tema$year >= 2020) {
      expect_false(anyNA(indice$CONTENIDO), info = paste(etiqueta, "tabla sin descripcion en el indice"))
      diccionario <- tryCatch(pedir(tema$year, tema$modulo, tema$archivo, tabla = "diccionario"), error = function(e) e)
      expect_false(inherits(diccionario, "error"),
                   info = paste(etiqueta, "diccionario:", if (inherits(diccionario, "error")) substr(conditionMessage(diccionario), 1, 300)))
      if (!inherits(diccionario, "error")) {
        expect_identical(setdiff(names(tablas), unique(diccionario$TABLA)), character(), info = paste(etiqueta, "tabla sin diccionario"))
        revisar_texto(paste(etiqueta, "diccionario"), diccionario)
      }
    } else {
      # La descripcion de cada tabla sale del diccionario del tema
      expect_false(anyNA(indice$CONTENIDO), info = paste(etiqueta, "tabla sin descripcion en el diccionario"))
      # Hasta 2019 el diccionario es un documento: la funcion se detiene y lo
      # explica. Si R da ademas alguna advertencia al leerlo, se anota
      avisos <- character()
      error <- tryCatch(
        withCallingHandlers(
          pedir(tema$year, tema$modulo, tema$archivo, tabla = "diccionario"),
          warning = function(w) {
            avisos <<- c(avisos, conditionMessage(w))
            invokeRestart("muffleWarning")
          }
        ),
        error = function(e) e
      )
      expect_true(inherits(error, "error") && grepl("no es una tabla", conditionMessage(error)), info = etiqueta)
      if (length(avisos) > 0) {
        cat("[en vivo] ", etiqueta, ": advertencias al pedir el diccionario: ", substr(paste(avisos, collapse = " | "), 1, 300), "\n", sep = "")
      }
    }
  }
})

test_that("EN VIVO: el registro de datos estadisticos de 2023 se lee completo y sus tablas se unen", {
  en_vivo()
  antes <- Sys.time()
  registro <- pedir(2023, "registro")
  cat("[en vivo] registro 2023: ", round(as.numeric(difftime(Sys.time(), antes, units = "secs"))), " s; tablas: ",
      paste0(names(registro), "=", vapply(registro, nrow, integer(1)), "x", vapply(registro, ncol, integer(1)), collapse = ", "),
      "\n", sep = "")
  # Filas que declara la Red Nacional de Metadatos y que da la documentacion
  filas <- c(eds1_1 = 800L, eds1_2 = 555L, eds1_3 = 24925L, eds1_4 = 800L, eds1_5 = 152L, eds1_6 = 427L, eds1_7 = 841L,
             eds1_8 = 305550L, eds1_so = 854L)
  expect_setequal(names(registro), names(filas))
  expect_identical(vapply(registro, nrow, integer(1))[names(filas)], filas)
  # Memoria de la tabla mas grande: falta decirla en la ayuda y en la vineta
  cat("[en vivo] eds1_8 ocupa ", format(utils::object.size(registro$eds1_8), units = "MB"), " en memoria; el registro completo, ",
      format(utils::object.size(registro), units = "MB"), "\n", sep = "")

  # Los identificadores son texto en todas las tablas, y todas se unen con la
  # lista de sujetos obligados. Siete tienen una fila por sujeto obligado
  sujetos <- registro$eds1_so$ID_SUJETO_OBLIGADO
  for (nombre in names(registro)) {
    identificador <- registro[[nombre]]$ID_SUJETO_OBLIGADO
    expect_type(identificador, "character")
    expect_true(all(grepl("^[0-9]{5}$", identificador)), info = nombre)
    expect_true(all(identificador %in% sujetos), info = nombre)
    if (!nombre %in% c("eds1_3", "eds1_8")) {
      expect_identical(anyDuplicated(identificador), 0L, info = nombre)
    }
    for (columna in intersect(names(registro[[nombre]]), c("RAMO", "UNIDAD_RESPONSABLE", "FOLIO_SOLICITUD", "FOLIO_SOLICITUD_IMPUGNADA"))) {
      expect_type(registro[[nombre]][[columna]], "character")
    }
  }
  # Ejemplo de la ayuda: cada solicitud con el nombre del tipo de su sujeto obligado
  dos <- pedir(2023, "registro", tabla = c("eds1_so", "eds1_8"))
  expect_named(dos, c("eds1_so", "eds1_8"))
  tipos <- dos$eds1_so[, c("ID_SUJETO_OBLIGADO", "NOMBRE_TIPO_SUJETO_OBLIGADO")]
  solicitudes <- merge(dos$eds1_8, tipos, by = "ID_SUJETO_OBLIGADO")
  expect_identical(nrow(solicitudes), 305550L)
  expect_false(anyNA(solicitudes$NOMBRE_TIPO_SUJETO_OBLIGADO))
  expect_true("NOMBRE_SUJETO_OBLIGADO" %in% names(dos$eds1_8))
  # Ejemplo de la vineta: solicitudes por materia
  expect_identical(sort(unique(solicitudes$MATERIA)), 1:2)
  # Recursos de revision que impugnan una solicitud de eds1_8 (cifra de la vineta)
  folios <- registro$eds1_8$FOLIO_SOLICITUD
  impugnados <- registro$eds1_3$FOLIO_SOLICITUD_IMPUGNADA
  expect_identical(anyDuplicated(folios), 0L)
  expect_identical(sum(impugnados %in% folios), 22409L)
  expect_identical(nrow(pedir(2023, "registro", tabla = "indice")), 9L)
  catalogos <- pedir(2023, "registro", tabla = "catalogos")
  expect_gt(length(catalogos), 0)
  # El INEGI llama "No aplica" al codigo 0 de los 15 catalogos: se conserva
  for (nombre in names(catalogos)) {
    catalogo <- catalogos[[nombre]]
    expect_identical(catalogo$DESCRIP[catalogo[[1]] %in% 0], "No aplica", info = nombre)
  }
  sin_descripcion <- vapply(catalogos, function(x) sum(is.na(x[[ncol(x)]])), integer(1))
  cat("[en vivo] registro 2023: ", length(catalogos), " catalogos; con descripciones NA: ",
      if (sum(sin_descripcion) > 0) paste(names(sin_descripcion)[sin_descripcion > 0], collapse = ", ") else "ninguno", "\n", sep = "")
})

test_that("EN VIVO: las tablas que citan la ayuda y la vineta existen y dicen lo que se documenta", {
  en_vivo()
  # Ubicacion del Instituto (2023): claves de 2 y 3 digitos y coordenadas como texto
  ubicacion <- pedir(2023, "estructura", "estructura organizacional", tabla = "m1s3p1cp1")
  expect_identical(ubicacion$ENTICVE1, "09")
  expect_identical(ubicacion$MUNICVE1, "003")
  expect_identical(ubicacion$LATITUD1, "19.307624")
  expect_identical(ubicacion$LONGITU1, "-099.186492")
  archivos <- pedir(2023, "estructura", tema_con(2023, "estructura", "archivos"), tabla = c("m1s7p3", "m1s7p3cp3"))
  for (tabla in archivos) {
    expect_identical(tabla$ENTICVE1, c("09", NA))
    expect_identical(tabla$LATITUD1, c("19.307624", NA))
  }
  # Coordenadas de 2020, con dos puntos en lugar del punto decimal, y de 2021
  y2020 <- pedir(2020, "estructura", tema_con(2020, "estructura", "archivos"), tabla = "m1p103")
  y2021 <- pedir(2021, "estructura", tema_con(2021, "estructura", "archivos"), tabla = "m1s7p3")
  expect_identical(y2020$LATITUD1, c("19:307540", NA))
  expect_identical(y2021$LATITUD1, c("19.307540", NA))

  # Ejemplos con descarga
  consejo <- pedir(year = 2023, modulo = "estructura", tema = "consejo consultivo")
  expect_true("m1s1p2" %in% names(consejo))
  expect_match(attr(consejo, "fuente"), "/programas/cntaippdpf/2023/")
  personal <- pedir(2023, "sujetos", "unidad de transparencia", tabla = "m3s4p1cp")
  expect_identical(nrow(personal), 563L)
  # Nombres de tabla que se dan como ejemplo
  expect_true("denu_act" %in% names(pedir(2019, "garantia", "denuncias")))
  expect_true("m2p40" %in% names(pedir(2020, "garantia", "denuncias")))
  expect_true("m3s4p1" %in% names(pedir(2023, "sujetos", "unidad de transparencia")))
  cat("[en vivo] m1s1p2: ", nrow(consejo$m1s1p2), " filas; ", paste(names(consejo$m1s1p2), collapse = ", "), "\n", sep = "")
})

test_that("EN VIVO: las tablas que repiten sus totales son las que dicen la ayuda y la vineta", {
  en_vivo()
  # 2016: la tabla trae a las mismas personas en siete preguntas, y se avisa
  mensajes <- avisos(personal <- cntaippdpf(2016, "estructura", "recursos humanos", tabla = "rec_hum"))
  expect_length(mensajes, 1)
  expect_match(mensajes, "Es el caso de \"rec_hum\"[.] .* el cat\u00e1logo \"estructu\" la describe")
  totales <- vapply(split(personal$TT_PERSO, personal$ESTRUCTU), sum, numeric(1), na.rm = TRUE)
  cat("[en vivo] 2016 rec_hum: personas por pregunta: ", paste(names(totales), totales, sep = "=", collapse = ", "), "\n", sep = "")
  expect_equal(unname(totales[totales > 0]), rep(681, 7))
  # 2017 y 2019: una fila de total entre las categorias
  for (year in c(2017, 2019)) {
    expect_length(avisos(personal <- cntaippdpf(year, "estructura", tema_con(year, "estructura", "recursos humanos"), tabla = "perso_og")), 0)
    por_sexo <- stats::setNames(suppressWarnings(as.numeric(personal$TOTALCA1)), personal$SEXO)
    expect_equal(por_sexo[["3"]], sum(por_sexo[c("1", "2", "9")], na.rm = TRUE), info = paste(year, "perso_og"))
  }
})
