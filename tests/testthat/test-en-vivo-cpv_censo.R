# Pruebas en vivo de cpv_censo(): descargan archivos reales del INEGI. Solo corren
# con IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# De cada base se descarga el archivo de la entidad mas pequeña, para que la
# prueba sea rapida. Ademas de comprobar el resultado, cada prueba escribe en
# el registro de la ejecucion lo que encontro (contenido de cada zip, columnas
# y numero de filas), para detectar cambios del INEGI.

# Las utilidades comunes (en_vivo(), entidad_menor(), describir_zip(), ...) estan
# en helper-en-vivo.R.

years_censo <- function() {
  poblacion_programas()$censo$years
}

test_that("EN VIVO (informativo): bases del censo, del conteo y de la Encuesta Intercensal que tiene el registro del paquete", {
  en_vivo()
  bases <- poblacion_bases()
  for (i in seq_len(nrow(bases))) {
    archivos <- poblacion_archivos(bases$programa[i], bases$year[i], bases$base[i])
    cat("[en vivo] registro: ", bases$programa[i], " ", bases$year[i], " ", bases$base[i], ": ", nrow(archivos), " archivos",
        if (nrow(archivos) > 0) paste0(" (", paste(unique(archivos$formato), collapse = "/"), ", ",
                                       if ("00" %in% archivos$clave) "con" else "sin", " archivo nacional, ",
                                       tamano_texto(archivos$bytes), ")"),
        "\n", sep = "")
  }
  expect_gt(nrow(poblacion_archivos("censo", 2010L, "iter")), 0)
})

test_that("EN VIVO: cpv_censo() descarga el ITER de una entidad en cada censo", {
  en_vivo()
  for (year in years_censo()) {
    clave <- entidad_menor("censo", year, "iter")
    if (is.na(clave)) {
      cat("[en vivo] ", year, " iter: el registro no lo incluye\n", sep = "")
      next
    }
    describir_zip("censo", year, "iter", clave)
    mensajes <- testthat::capture_messages(todos <- cpv_censo(year, estado = clave, nivel = "todos"))
    describir_tabla(paste(year, "iter", clave, "nivel = todos"), todos)
    revisar_columnas(paste(year, "iter", clave), todos, mensajes)
    niveles <- poblacion_clasificar_nivel(todos, "iter")
    expect_false(is.null(niveles), info = paste(year, "claves geograficas"))
    if (is.null(niveles)) {
      cat("[en vivo] ", year, " iter: columnas ", paste(names(todos), collapse = ", "), "\n", sep = "")
      next
    }
    cat("[en vivo] ", year, " iter ", clave, " niveles: ",
        paste(names(table(niveles)), table(niveles), sep = "=", collapse = ", "), "\n", sep = "")
    expect_identical(sum(niveles == "entidad"), 1L, info = as.character(year))
    expect_gt(sum(niveles == "municipio"), 0)
    expect_gt(sum(niveles == "localidad"), 0)
    expect_identical(unique(todos[[columna_clave(todos, "ent")]]), clave, info = as.character(year))

    revisar_texto(paste(year, "iter", clave), todos)

    # Las localidades suman el total de la entidad; los agregados 9998 y 9999
    # (localidades de una y dos viviendas) repiten poblacion ya contada.
    poblacion <- grep("^POBTOT$|^P_TOTAL$|^POB_TOT$|^POBTOTAL$", names(todos), value = TRUE, ignore.case = TRUE)
    if (length(poblacion) > 0 && is.numeric(todos[[poblacion[1]]])) {
      valores <- todos[[poblacion[1]]]
      cat("[en vivo] ", year, " iter ", poblacion[1], ": entidad = ", sum(valores[niveles == "entidad"]),
          "; suma de municipios = ", sum(valores[niveles == "municipio"], na.rm = TRUE),
          "; suma de localidades = ", sum(valores[niveles == "localidad"], na.rm = TRUE),
          "; suma de agregados 9998/9999 = ", sum(valores[niveles == "agregado"], na.rm = TRUE), "\n", sep = "")
      expect_equal(sum(valores[niveles == "localidad"], na.rm = TRUE), sum(valores[niveles == "entidad"]), info = as.character(year))
      expect_equal(sum(valores[niveles == "municipio"], na.rm = TRUE), sum(valores[niveles == "entidad"]), info = as.character(year))
    } else {
      cat("[en vivo] ", year, " iter: no se identifico la columna de poblacion total. Columnas: ",
          paste(names(todos), collapse = ", "), "\n", sep = "")
    }

    # Por omision, solo localidades, y un aviso de cuantas filas se quitaron
    mensajes <- testthat::capture_messages(localidades <- cpv_censo(year, estado = clave))
    expect_identical(nrow(localidades), sum(niveles == "localidad"), info = as.character(year))
    revisar_aviso_nivel(paste(year, "iter", clave), mensajes, niveles, "localidad")
  }
})

test_that("EN VIVO: cpv_censo() descarga el archivo nacional del ITER", {
  en_vivo()
  # El archivo nacional mas pequeño es el de 1990
  mensajes <- testthat::capture_messages(nacional <- cpv_censo(1990, nivel = "todos"))
  describir_tabla("1990 iter nacional", nacional)
  revisar_columnas("1990 iter nacional", nacional, mensajes)
  niveles <- poblacion_clasificar_nivel(nacional, "iter")
  expect_false(is.null(niveles))
  cat("[en vivo] 1990 iter nacional niveles: ",
      paste(names(table(niveles)), table(niveles), sep = "=", collapse = ", "), "\n", sep = "")
  expect_identical(sum(niveles == "nacional"), 1L)
  expect_identical(sum(niveles == "entidad"), 32L)
  entidades <- unique(nacional[[columna_clave(nacional, "ent")]][niveles == "localidad"])
  expect_identical(sort(entidades), sprintf("%02d", 1:32))
})

test_that("EN VIVO: cpv_censo() descarga Aguascalientes por omision en las bases sin archivo nacional y en el entorno urbano", {
  en_vivo()
  mensajes <- testthat::capture_messages(entorno <- cpv_censo(2010, "entorno"))
  expect_match(mensajes[1], "No indicaste `estado`: se descargan los datos de Aguascalientes")
  expect_identical(unique(entorno[[columna_clave(entorno, "ent")]]), "01")
  # El entorno de 2020 tiene archivo nacional (129 MB), pero sin `estado` se
  # descarga Aguascalientes, como en 2010
  for (tabla in c("manzanas", "vialidades")) {
    mensajes <- testthat::capture_messages(entorno <- cpv_censo(2020, "entorno", tabla = tabla))
    expect_match(mensajes[1], "No indicaste `estado`: se descargan los datos de Aguascalientes. Para todo el pa\u00eds usa estado = \"nacional\" \\(archivo nacional de 129 MB\\)\\.")
    expect_false(any(grepl("memoria", mensajes)))
    expect_identical(unique(entorno[[columna_clave(entorno, "ent")]]), "01", info = tabla)
    describir_tabla(paste("2020 entorno por omision", tabla), entorno)
  }
})

test_that("EN VIVO: cpv_censo() combina la muestra de 2010 de Mexico con la de otra entidad", {
  en_vivo()
  # El archivo de Mexico trae `tam_loc` en minusculas y los demas, `TAM_LOC`
  expect_warning(
    mensajes <- testthat::capture_messages(
      migrantes <- cpv_censo(2010, "muestra", estado = c("Colima", "M\u00e9xico"), tabla = "migrantes")
    ),
    NA
  )
  describir_tabla("2010 muestra migrantes 06 y 15", migrantes)
  expect_identical(ncol(migrantes), 27L)
  expect_identical(names(migrantes), toupper(names(migrantes)))
  expect_true("TAM_LOC" %in% names(migrantes))
  expect_false(anyNA(migrantes$TAM_LOC))
  expect_identical(sort(unique(migrantes$ENT)), c("06", "15"))
  mexico <- suppressMessages(cpv_censo(2010, "muestra", estado = "M\u00e9xico", tabla = "migrantes"))
  expect_true("TAM_LOC" %in% names(mexico))
  expect_identical(nrow(mexico), sum(migrantes$ENT == "15"))
})

test_that("EN VIVO: cpv_censo() convierte las marcas del ITER y del AGEB de 2020 y devuelve la altitud como numero", {
  en_vivo()
  # Baja California: tiene "N/A" en REL_H_M y PROM_HNV, y altitudes bajo el
  # nivel del mar escritas como "00-2"
  expect_warning(iter <- suppressMessages(cpv_censo(2020, estado = "Baja California", nivel = "todos")), NA)
  describir_tabla("2020 iter 02", iter)
  expect_true(is.numeric(iter$REL_H_M))
  expect_true(is.numeric(iter$PROM_HNV))
  expect_true(is.integer(iter$ALTITUD))
  cat("[en vivo] 2020 iter 02: REL_H_M NA = ", sum(is.na(iter$REL_H_M)), "; PROM_HNV NA = ", sum(is.na(iter$PROM_HNV)),
      "; altitudes negativas = ", sum(iter$ALTITUD < 0, na.rm = TRUE), " (minima ", min(iter$ALTITUD, na.rm = TRUE),
      "); altitud NA = ", sum(is.na(iter$ALTITUD)), "\n", sep = "")
  expect_gt(sum(iter$ALTITUD < 0, na.rm = TRUE), 0)
  texto <- names(iter)[vapply(iter, is.character, logical(1))]
  expect_false(any(vapply(iter[texto], function(x) any(x %in% c("*", "N/D", "N/A")), logical(1))))
  # Las coordenadas siguen siendo texto
  expect_type(iter$LONGITUD, "character")
  # Con otra entidad, las mismas clases
  colima <- suppressMessages(cpv_censo(2020, estado = "Colima", nivel = "todos"))
  clases <- function(x) vapply(x, function(columna) class(columna)[1], character(1))
  expect_identical(clases(colima)[c("ALTITUD", "REL_H_M", "PROM_HNV")], clases(iter)[c("ALTITUD", "REL_H_M", "PROM_HNV")])
  # "N/D" pasa a NA: los indicadores son numero en las dos entidades, aunque solo
  # los archivos de Baja California traen la marca
  cat("[en vivo] 2020 iter: columnas de texto en Baja California = ", sum(clases(iter) == "character"),
      "; en Colima = ", sum(clases(colima) == "character"), "\n", sep = "")
  expect_identical(sum(clases(iter) == "character"), sum(clases(colima) == "character"))
  expect_true(is.integer(iter$P_0A2))
  expect_warning(ageb <- suppressMessages(cpv_censo(2020, "ageb", estado = "Colima", nivel = "todos")), NA)
  expect_true(is.numeric(ageb$REL_H_M))
  expect_true(is.numeric(ageb$PROM_HNV))
  cat("[en vivo] 2020 ageb 06: REL_H_M NA = ", sum(is.na(ageb$REL_H_M)), "; PROM_HNV NA = ", sum(is.na(ageb$PROM_HNV)), "\n", sep = "")
})

test_that("EN VIVO: cpv_censo() convierte \"NA\" en las localidades de 2010 y conserva \"NE\" y \"NDAI\"", {
  en_vivo()
  localidades <- suppressMessages(cpv_censo(2010, "localidades", estado = "Colima"))
  describir_tabla("2010 localidades 06", localidades)
  texto <- names(localidades)[vapply(localidades, is.character, logical(1))]
  cuenta <- function(marca) sum(vapply(localidades[texto], function(x) sum(x == marca, na.rm = TRUE), numeric(1)))
  cat("[en vivo] 2010 localidades 06: celdas con \"NA\" de texto = ", cuenta("NA"), "; \"N/A\" = ", cuenta("N/A"),
      "; \"NE\" = ", cuenta("NE"), "; \"NDAI\" = ", cuenta("NDAI"), "; \"*\" = ", cuenta("*"), "; NA = ", sum(is.na(localidades[texto])),
      "\n", sep = "")
  expect_identical(cuenta("NA"), 0)
  expect_identical(cuenta("N/A"), 0)
  expect_identical(cuenta("*"), 0)
  expect_gt(cuenta("NE") + cuenta("NDAI"), 0)
  expect_gt(sum(is.na(localidades[texto])), 0)
})

test_that("EN VIVO: cpv_censo() descarga los resultados por AGEB y manzana", {
  en_vivo()
  for (year in years_censo()) {
    clave <- entidad_menor("censo", year, "ageb")
    if (is.na(clave)) {
      next
    }
    describir_zip("censo", year, "ageb", clave)
    todos <- suppressMessages(cpv_censo(year, "ageb", estado = clave, nivel = "todos"))
    describir_tabla(paste(year, "ageb", clave, "nivel = todos"), todos)
    niveles <- poblacion_clasificar_nivel(todos, "ageb")
    expect_false(is.null(niveles), info = as.character(year))
    if (is.null(niveles)) {
      cat("[en vivo] ", year, " ageb: columnas ", paste(names(todos), collapse = ", "), "\n", sep = "")
      next
    }
    cat("[en vivo] ", year, " ageb ", clave, " niveles: ",
        paste(names(table(niveles)), table(niveles), sep = "=", collapse = ", "), "\n", sep = "")
    expect_identical(sum(niveles == "entidad"), 1L, info = as.character(year))
    for (nivel in c("municipio", "localidad", "ageb", "manzana")) {
      expect_gt(sum(niveles == nivel), 0)
    }
    revisar_texto(paste(year, "ageb", clave), todos)
    mensajes <- testthat::capture_messages(manzanas <- cpv_censo(year, "ageb", estado = clave))
    expect_identical(nrow(manzanas), sum(niveles == "manzana"), info = as.character(year))
    revisar_aviso_nivel(paste(year, "ageb", clave), mensajes, niveles, "manzana")
  }
})

test_that("EN VIVO: cpv_censo() descarga cada tabla de la muestra", {
  en_vivo()
  for (year in years_censo()) {
    clave <- entidad_menor("censo", year, "muestra")
    if (is.na(clave)) {
      cat("[en vivo] ", year, " muestra: el registro no la incluye\n", sep = "")
      next
    }
    describir_zip("censo", year, "muestra", clave)
    tablas <- names(poblacion_tablas("censo", year, "muestra"))
    if (is.null(tablas)) {
      muestra <- suppressMessages(cpv_censo(year, "muestra", estado = clave))
      describir_tabla(paste(year, "muestra", clave), muestra)
      revisar_texto(paste(year, "muestra", clave), muestra)
      expect_gt(nrow(muestra), 0)
      next
    }
    for (tabla in tablas) {
      muestra <- suppressMessages(cpv_censo(year, "muestra", estado = clave, tabla = tabla))
      etiqueta <- paste(year, "muestra", clave, tabla)
      describir_tabla(etiqueta, muestra)
      revisar_texto(etiqueta, muestra)
      expect_gt(nrow(muestra), 0)
      # El factor de expansion y la edad deben ser numericos
      for (columna in grep("^FACTOR$|^EDAD$|^MEDAD$", names(muestra), value = TRUE)) {
        expect_true(is.numeric(muestra[[columna]]), info = paste(etiqueta, columna))
      }
      texto <- names(muestra)[vapply(muestra, is.character, logical(1))]
      cat("[en vivo] ", etiqueta, " columnas de texto: ", paste(texto, collapse = ", "), "\n", sep = "")
    }
  }
})

test_that("EN VIVO: cpv_censo() descarga las localidades y el entorno urbano", {
  en_vivo()
  for (base in c("localidades", "entorno")) {
    for (year in years_censo()) {
      clave <- entidad_menor("censo", year, base)
      if (is.na(clave)) {
        next
      }
      describir_zip("censo", year, base, clave)
      tablas <- names(poblacion_tablas("censo", year, base)) %||% NA_character_
      for (tabla in tablas) {
        etiqueta <- paste(year, base, clave, if (!is.na(tabla)) tabla)
        datos <- suppressMessages(cpv_censo(year, base, estado = clave, tabla = if (!is.na(tabla)) tabla))
        describir_tabla(etiqueta, datos)
        revisar_texto(etiqueta, datos)
        expect_gt(nrow(datos), 0)
        expect_false(is.na(columna_clave(datos, "ent")), info = etiqueta)
        expect_false(is.na(columna_clave(datos, "mun")), info = etiqueta)
      }
    }
  }
})

test_that("EN VIVO: los archivos por entidad de la muestra de 2020 se pueden descomprimir con R y el nacional no", {
  en_vivo()
  # Solo se lee el indice de cada zip (una solicitud parcial por archivo)
  archivos <- poblacion_archivos("censo", 2020L, "muestra")
  expect_identical(archivos$clave, sprintf("%02d", 1:32))
  metodos <- lapply(archivos$url, function(url) zip_remoto_indice(url)$metodo)
  cat("[en vivo] 2020 muestra, metodos de compresion de los 32 zip por entidad: ",
      paste(names(table(unlist(metodos))), table(unlist(metodos)), sep = ":", collapse = " "), "\n", sep = "")
  expect_true(all(unlist(metodos) %in% c(0, 8)))
  expect_true(all(lengths(metodos) == 3))

  # El archivo nacional sigue en el registro. Si el INEGI lo publica de nuevo en
  # Deflate, esta prueba falla: entonces se quita de la columna
  # `ilegible` de data-raw/poblacion_bases.csv
  registro <- registro_inegi()
  nacional <- registro_url(registro)[basename(registro_url(registro)) %in% poblacion_zip_ilegibles()]
  expect_length(nacional, 1)
  indice <- zip_remoto_indice(nacional)
  cat("[en vivo] 2020 muestra, archivo nacional: ", paste0(indice$nombre, " (", zip_metodo(indice$metodo), ", ",
      round(indice$comprimido / 1024^2), " MB comprimido, ", round(indice$tamano / 1024^2), " MB)", collapse = "; "), "\n", sep = "")
  expect_true(all(indice$metodo == 9), info = "el archivo nacional ya no esta en Deflate64: revisar poblacion_zip_ilegibles()")
})

test_that("EN VIVO (medicion): la muestra del Censo 2020 de todo el pais se arma con las 32 entidades", {
  en_vivo()
  skip_if_not(identical(Sys.getenv("IMPORTINEGI_MEDIR_MEMORIA"), "true"), "La medicion solo corre con IMPORTINEGI_MEDIR_MEMORIA=true")
  # Descarga los 32 archivos (466 MB); las tablas de migrantes y de viviendas
  # caben en la memoria de la tarea
  invisible(gc(reset = TRUE))
  inicio <- Sys.time()
  expect_warning(
    mensajes <- testthat::capture_messages(migrantes <- cpv_censo(2020, "muestra", estado = "nacional", tabla = "migrantes")),
    NA
  )
  describir_tabla("2020 muestra migrantes nacional", migrantes)
  expect_true(any(grepl("Se descargar\u00e1n 32 archivos del INEGI", mensajes, fixed = TRUE)))
  expect_identical(sort(unique(migrantes$ENT)), sprintf("%02d", 1:32))
  expect_length(attr(migrantes, "fuente"), 32)
  viviendas <- suppressMessages(cpv_censo(2020, "muestra", estado = "nacional", tabla = "viviendas"))
  memoria <- gc()
  describir_tabla("2020 muestra viviendas nacional", viviendas)
  cat("[en vivo] 2020 muestra nacional: migrantes ", nrow(migrantes), " filas; viviendas ", nrow(viviendas), " filas, ",
      round(as.numeric(utils::object.size(viviendas)) / 1024^2), " MB; suma de FACTOR de las viviendas = ", sum(viviendas$FACTOR),
      "; maximo de memoria = ", round(sum(memoria[, 6])), " MB; ",
      round(as.numeric(difftime(Sys.time(), inicio, units = "mins")), 1), " min\n", sep = "")
  expect_identical(sort(unique(viviendas$ENT)), sprintf("%02d", 1:32))
  expect_false(anyNA(viviendas$FACTOR))
  # Viviendas particulares habitadas del Censo 2020: 35.2 millones
  expect_true(abs(sum(viviendas$FACTOR) - 35219141) / 35219141 < 0.01)
})

test_that("EN VIVO: cpv_censo() devuelve varias tablas de la muestra y del entorno con una sola descarga", {
  en_vivo()
  clave <- entidad_menor("censo", 2020L, "muestra")
  mensajes <- testthat::capture_messages(
    tablas <- cpv_censo(2020, "muestra", estado = clave, tabla = c("viviendas", "personas", "migrantes"))
  )
  expect_identical(sum(grepl("^Descargando |Usando la copia local", mensajes)), 1L)
  expect_named(tablas, c("viviendas", "personas", "migrantes"))
  for (nombre in names(tablas)) {
    sola <- suppressMessages(cpv_censo(2020, "muestra", estado = clave, tabla = nombre))
    expect_identical(tablas[[nombre]], sola, info = nombre)
  }
  expect_true(all(tablas$personas$ID_VIV %in% tablas$viviendas$ID_VIV))
  cat("[en vivo] 2020 muestra ", clave, ", tres tablas en una llamada: ",
      paste(names(tablas), vapply(tablas, nrow, integer(1)), sep = "=", collapse = ", "), "\n", sep = "")
  # Sin `tabla`, el aviso de la tabla por omision
  expect_message(
    cpv_censo(2010, "muestra", estado = entidad_menor("censo", 2010L, "muestra")),
    "No indicaste `tabla`: se descarga \"personas\""
  )
  entorno <- suppressMessages(cpv_censo(2020, "entorno", estado = "Colima", tabla = c("manzanas", "vialidades")))
  expect_named(entorno, c("manzanas", "vialidades"))
  expect_gt(nrow(entorno$vialidades), nrow(entorno$manzanas))
})
