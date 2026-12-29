# Pruebas en vivo de cngmd(): descargan archivos reales del INEGI. Solo
# corren con IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# La forma de los archivos se reviso el 22 de noviembre de 2026 en el indice de
# los zip, sin descargarlos. Estas pruebas leen los archivos completos: el tema
# mas pequeño de cada modulo y edicion (61 descargas) y los temas de los
# ejemplos de la ayuda. Ademas de comprobar el resultado, escriben en el
# registro de la ejecucion lo que encontraron.

# Columna con la clave del municipio de una tabla, o NA.
clave_municipio <- function(tabla, modulo = NULL) {
  columnas <- gobierno_columnas_clave(tabla, "cngmd", modulo)$municipio
  if (length(columnas) == 0) NA_character_ else columnas[1]
}

# Columnas de texto que contienen alguna de las siglas que se conservan.
con_siglas <- function(tabla) {
  names(tabla)[vapply(tabla, function(x) is.character(x) && any(x %in% c("NSS", "ND", "NP")), logical(1))]
}

test_that("EN VIVO: cngmd() lee el tema mas peque\u00f1o de cada modulo y edicion", {
  en_vivo()
  temas <- gobierno_temas("cngmd")
  grupos <- split(temas, paste(temas$year, match(temas$modulo, gobierno_modulos("cngmd")$modulo)))
  expect_identical(length(grupos), 61L)
  for (grupo in grupos) {
    tema <- grupo[which.min(grupo$bytes), ]
    etiqueta <- paste(tema$year, tema$modulo, tema$base)
    tablas <- tryCatch(suppressMessages(cngmd(tema$year, tema$modulo, tema$base)), error = function(e) e)
    expect_false(inherits(tablas, "error"), info = paste(etiqueta, if (inherits(tablas, "error")) conditionMessage(tablas)))
    if (inherits(tablas, "error")) {
      cat("[en vivo] ", etiqueta, ": ERROR ", conditionMessage(tablas), "\n", sep = "")
      next
    }
    contenido <- gobierno_contenido(ruta_cache(tema$url), tema$formato)
    claves <- vapply(tablas, clave_municipio, character(1), modulo = tema$modulo)
    siglas <- unlist(lapply(tablas, con_siglas))
    cat("[en vivo] ", etiqueta, " (", tema$tamano, ", ", tema$formato, "): ", length(tablas), " tablas (",
        paste(utils::head(names(tablas), 4), collapse = ", "), if (length(tablas) > 4) ", ...", "); filas de ",
        min(vapply(tablas, nrow, integer(1))), " a ", max(vapply(tablas, nrow, integer(1))),
        "; clave del municipio: ", paste(unique(claves), collapse = ", "),
        "; columnas con NSS, ND o NP: ", length(siglas),
        "; archivos: ", paste(names(table(contenido$tipo)), table(contenido$tipo), sep = "=", collapse = ", "),
        if (any(grepl("\\", contenido$original, fixed = TRUE, useBytes = TRUE))) "; rutas con \\", "\n", sep = "")
    for (nombre in names(tablas)[is.na(claves)]) {
      cat("[en vivo] ", etiqueta, " sin clave del municipio en ", nombre, ": ",
          paste(utils::head(names(tablas[[nombre]]), 8), collapse = ", "), "\n", sep = "")
    }

    expect_gt(length(tablas), 0)
    # Regla C-2: los nombres de las columnas se devuelven en mayusculas
    nombres <- unlist(lapply(tablas, names), use.names = FALSE)
    expect_identical(nombres, toupper(nombres), info = paste(etiqueta, "columnas que no estan en mayusculas"))
    expect_named(attr(tablas, "indice"), c("TABLA", "CONTENIDO"))
    expect_false(any(grepl("_cng[a-z]+[0-9]+$", names(tablas))), info = etiqueta)
    expect_identical(anyDuplicated(names(tablas)), 0L, info = etiqueta)
    for (nombre in names(tablas)[!is.na(claves)]) {
      valores <- tablas[[nombre]][[claves[[nombre]]]]
      expect_true(all(is.na(valores) | grepl("^[0-9]{5}$", valores)),
                  info = paste(etiqueta, nombre, paste(utils::head(unique(valores[!grepl("^[0-9]{5}$", valores)]), 5), collapse = " ")))
    }
    # En agua y residuos de 2011 quedan unos cuantos nombres sin arreglo: la letra ya
    # no esta en el archivo (leidos completos el 26 de diciembre de 2026)
    sin_arreglo <- if (tema$year == 2011) switch(tema$modulo, agua = 7, residuos = 9, 0) else 0
    texto <- revisar_texto(etiqueta, tablas, sin_arreglo)
    expect_false(any(texto %in% "NA"), info = paste(etiqueta, "queda la sigla NA"))
    expect_false(any(toupper(trimws(texto)) %in% c("N/A", "NO APLICA")), info = paste(etiqueta, "queda una marca de no aplica"))
    expect_false(any(!is.na(texto) & trimws(texto) == ""), info = paste(etiqueta, "queda una celda de solo espacios"))
    catalogos <- tryCatch(suppressMessages(cngmd(tema$year, tema$modulo, tema$base, tabla = "catalogos")), error = function(e) list())
    revisar_texto(paste(etiqueta, "catalogos"), catalogos)

    indice <- attr(tablas, "indice")
    expect_identical(indice$TABLA, names(tablas), info = etiqueta)
    if (tema$year >= 2021) {
      expect_false(all(is.na(indice$CONTENIDO)), info = paste(etiqueta, "indice sin contenido"))
      if (anyNA(indice$CONTENIDO)) {
        cat("[en vivo] ", etiqueta, " tablas que el indice no describe: ",
            paste(indice$TABLA[is.na(indice$CONTENIDO)], collapse = ", "), "\n", sep = "")
      }
      diccionario <- tryCatch(suppressMessages(cngmd(tema$year, tema$modulo, tema$base, tabla = "diccionario")),
                              error = function(e) e)
      expect_false(inherits(diccionario, "error"),
                   info = paste(etiqueta, "diccionario:", if (inherits(diccionario, "error")) substr(conditionMessage(diccionario), 1, 300)))
      if (inherits(diccionario, "error")) {
        filas <- contenido[contenido$tipo == "diccionario" | grepl("diccionario", contenido$ruta, ignore.case = TRUE), ]
        cat("[en vivo] ", etiqueta, " diccionario, archivos: ", paste(filas$ruta, collapse = " | "), "\n", sep = "")
        csv <- filas[grepl("[.]csv$", filas$ruta, ignore.case = TRUE), ]
        if (nrow(csv) > 0) {
          extraido <- gobierno_extraer(ruta_cache(tema$url), csv[1, ])
          cat("[en vivo] ", etiqueta, " diccionario, primeras lineas: ",
              paste(substr(readLines(extraido$archivos, n = 3, warn = FALSE), 1, 200), collapse = " // "), "\n", sep = "")
          unlink(extraido$carpeta, recursive = TRUE)
        }
      }
      if (!inherits(diccionario, "error")) {
        ajenas <- setdiff(unique(diccionario$TABLA), names(tablas))
        expect_identical(ajenas, character(), info = paste(etiqueta, "diccionario sin tabla"))
        revisar_texto(paste(etiqueta, "diccionario"), diccionario)
        cat("[en vivo] ", etiqueta, " diccionario: ", nrow(diccionario), " variables de ",
            length(unique(diccionario$TABLA)), " tablas; columnas: ", paste(names(diccionario), collapse = ", "), "\n", sep = "")
      }
    } else if (tema$year == 2019 || !tema$modulo %in% c("agua", "residuos")) {
      # Hasta 2019 la descripcion de cada tabla sale del diccionario del tema. En
      # agua y residuos, el diccionario casi nunca la trae antes de 2019
      expect_false(anyNA(indice$CONTENIDO), info = paste(etiqueta, "tabla sin descripcion en el diccionario"))
    }
  }
})

test_that("EN VIVO: los temas de los ejemplos tienen la forma documentada", {
  en_vivo()
  # Comisiones e iniciativas de los ayuntamientos, 2011: cinco tablas
  comision <- suppressMessages(cngmd(year = 2011, modulo = "ayuntamiento", tema = "comision"))
  expect_named(comision, c("act_ayun", "com_ayun", "com_tasu", "in_teasu", "ini_ayun"))
  clave <- clave_municipio(comision$act_ayun)
  expect_false(is.na(clave))
  describir_tabla("2011 comision act_ayun", comision$act_ayun)
  cat("[en vivo] 2011 comision: municipios en act_ayun = ", length(unique(comision$act_ayun[[clave]])), " (", clave, ")", "\n", sep = "")
  estructura <- suppressMessages(cngmd(year = 2011, modulo = "ayuntamiento", tema = "estructura"))
  cat("[en vivo] 2011 estructura: ", paste(names(estructura), collapse = ", "), "\n", sep = "")
  expect_gt(length(estructura), 0)

  # Ayuntamientos, 2025: una tabla por pregunta, con indice, catalogos y diccionario
  ayuntamientos <- suppressMessages(cngmd(2025, "ayuntamiento", "ayuntamientos"))
  expect_identical(length(ayuntamientos), 24L)
  expect_identical(names(ayuntamientos)[1:3], c("m1s1p1", "m1s1p2", "m1s1p3"))
  expect_identical(names(ayuntamientos)[24], "m1s1p19b")
  sindicas <- ayuntamientos$m1s1p3
  describir_tabla("2025 ayuntamientos m1s1p3", sindicas)
  expect_true(all(c("CVEGEO", "CVE_ENT", "CVE_MUN") %in% names(sindicas)))
  expect_true(all(grepl("^[0-9]{2}$", sindicas$CVE_ENT)) && all(grepl("^[0-9]{3}$", sindicas$CVE_MUN)))
  indice <- attr(ayuntamientos, "indice")
  expect_match(indice$CONTENIDO[indice$TABLA == "m1s1p3"], "^Personas s\u00edndicas")
  siglas <- lapply(ayuntamientos, con_siglas)
  cat("[en vivo] 2025 ayuntamientos: municipios en m1s1p1 = ", length(unique(ayuntamientos$m1s1p1$CVEGEO)),
      "; tablas con columnas de texto por NSS, ND o NP: ", sum(lengths(siglas) > 0), " de 24; en m1s1p3: ",
      paste(siglas$m1s1p3, collapse = ", "), "\n", sep = "")

  jalisco <- suppressMessages(cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = "m1s1p3", estado = "Jalisco"))
  expect_identical(unique(substr(jalisco$CVEGEO, 1, 2)), "14")
  expect_identical(nrow(jalisco), sum(sindicas$CVE_ENT == "14"))

  catalogos <- suppressMessages(cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = "catalogos"))
  expect_true("sexo_i" %in% names(catalogos))
  # Los catalogos se llaman como su columna, en minusculas; las columnas van en mayusculas
  codificadas <- names(catalogos)[toupper(names(catalogos)) %in% names(sindicas)]
  expect_gt(length(codificadas), 0)
  cat("[en vivo] 2025 ayuntamientos: ", length(catalogos), " catalogos (", paste(utils::head(names(catalogos), 8), collapse = ", "),
      ", ...); variables de m1s1p3 con catalogo: ", paste(codificadas, collapse = ", "), "\n", sep = "")
  for (variable in codificadas) {
    expect_identical(class(sindicas[[toupper(variable)]]), class(catalogos[[variable]][[1]]), info = variable)
  }

  # El tema tambien se elige con el nombre de su archivo
  integrantes <- suppressMessages(cngmd(2017, "ayuntamiento", "integrantes_ayuntami"))
  cat("[en vivo] 2017 integrantes_ayuntami: ", paste(names(integrantes), collapse = ", "), "\n", sep = "")
  expect_gt(length(integrantes), 0)

  # Agua potable de 2011: solo en DBF
  agua <- suppressMessages(cngmd(2011, "agua"))
  cat("[en vivo] 2011 agua (DBF): ", length(agua), " tablas (", paste(names(agua), collapse = ", "), "); clave: ",
      paste(unique(vapply(agua, clave_municipio, character(1), modulo = "agua")), collapse = ", "), "\n", sep = "")
  expect_gt(length(agua), 0)
  for (nombre in names(agua)) {
    vacias <- sum(rowSums(!is.na(agua[[nombre]])) == 0)
    cat("[en vivo] 2011 agua ", nombre, ": ", nrow(agua[[nombre]]), " filas (", vacias, " vacias) x ", ncol(agua[[nombre]]),
        " columnas: ", paste(utils::head(names(agua[[nombre]]), 8), collapse = ", "), "\n", sep = "")
  }
})

test_that("EN VIVO: en agua y residuos, la clave del municipio se reconoce y `estado` filtra", {
  en_vivo()
  # 2011 (DBF): la clave se llama FOLIO...; una tabla la guarda como numero
  agua <- suppressMessages(cngmd(2011, "agua"))
  claves <- vapply(agua, clave_municipio, character(1), modulo = "agua")
  expect_false(anyNA(claves))
  expect_true(all(grepl("^FOLIO", claves)))
  for (nombre in names(agua)) {
    valores <- agua[[nombre]][[claves[[nombre]]]]
    expect_true(all(is.na(valores) | grepl("^[0-9]{5}$", valores)), info = nombre)
  }
  expect_no_message(colima <- cngmd(2011, "agua", estado = "Colima"), message = "Sin clave")
  filas <- vapply(colima, nrow, integer(1))
  cat("[en vivo] 2011 agua, Colima: filas de ", min(filas), " a ", max(filas), " en ", length(colima), " tablas\n", sep = "")
  expect_true(all(filas < vapply(agua, nrow, integer(1))))
  for (nombre in names(colima)) {
    expect_true(all(substr(colima[[nombre]][[claves[[nombre]]]], 1, 2) == "06"), info = nombre)
  }

  # Acentos de los DBF de 2011: ya no quedan los signos de las conversiones equivocadas
  texto <- unlist(lapply(agua, function(tabla) unlist(tabla[vapply(tabla, is.character, logical(1))], use.names = FALSE)))
  raros <- sum(grepl("[\u221e\u2014\u2022\u201d\u2021\u00a5\u00b5\u00c3\u00c2]", texto))
  cat("[en vivo] 2011 agua: celdas con letras fuera de ASCII = ", sum(grepl("[^ -~]", texto)), "; con signos de conversiones equivocadas = ", raros, "\n", sep = "")
  expect_lt(raros, 40)
  expect_true(any(grepl("L\u00c1ZARO C\u00c1RDENAS", texto)))
  expect_true(any(grepl("COMISI\u00d3N", texto)))
  expect_true(any(grepl("[0-9]\u00b0[0-9]+\u00b4", texto)))

  # 2021 (folio como numero en el archivo) y 2023 (mnpio)
  for (year in c(2021, 2023)) {
    tema <- paste0("administracion_cngmd", year)
    todas <- suppressMessages(cngmd(year, "agua", tema))
    jalisco <- suppressMessages(cngmd(year, "agua", tema, estado = "Jalisco"))
    claves <- vapply(todas, clave_municipio, character(1), modulo = "agua")
    cat("[en vivo] ", year, " agua ", tema, ": clave ", paste(unique(claves), collapse = ", "), "; Jalisco: ",
        paste(names(jalisco), vapply(jalisco, nrow, integer(1)), sep = "=", collapse = ", "), "\n", sep = "")
    expect_false(anyNA(claves))
    for (nombre in names(todas)) {
      expect_type(todas[[nombre]][[claves[[nombre]]]], "character")
      valores <- todas[[nombre]][[claves[[nombre]]]]
      expect_true(all(is.na(valores) | grepl("^[0-9]{5}$", valores)), info = paste(year, nombre))
      expect_true(all(substr(jalisco[[nombre]][[claves[[nombre]]]], 1, 2) == "14"), info = paste(year, nombre))
      expect_lt(nrow(jalisco[[nombre]]), nrow(todas[[nombre]]))
    }
  }
})

test_that("EN VIVO: las tablas de residuos de 2019 con coma decimal se leen como numeros", {
  en_vivo()
  for (identificador in gobierno_tablas_coma()) {
    partes <- strsplit(identificador, "/", fixed = TRUE)[[1]]
    tabla <- suppressMessages(cngmd(2019, "residuos", partes[3], tabla = partes[4]))
    numericas <- vapply(tabla, is.numeric, logical(1))
    con_coma <- names(tabla)[vapply(tabla, function(x) is.character(x) && any(grepl("^-?[0-9]+,[0-9]+$", x)), logical(1))]
    cat("[en vivo] 2019 ", partes[4], ": ", nrow(tabla), " x ", ncol(tabla), "; columnas numericas = ", sum(numericas),
        "; de texto con algun numero con coma: ", paste(con_coma, collapse = ", "), "\n", sep = "")
    expect_true(all(con_coma %in% "SD_N_IN"), info = partes[4])
    if ("LATITUD" %in% names(tabla)) {
      expect_type(tabla$LATITUD, "double")
      cat("[en vivo] 2019 ", partes[4], ": latitud de ", min(tabla$LATITUD, na.rm = TRUE), " a ", max(tabla$LATITUD, na.rm = TRUE),
          "; longitud de ", min(tabla$LONGITUD, na.rm = TRUE), " a ", max(tabla$LONGITUD, na.rm = TRUE), "\n", sep = "")
      # El centro del pais queda entre los paralelos 14 y 33 y los meridianos 86 y 119 oeste
      expect_true(stats::median(tabla$LATITUD, na.rm = TRUE) > 14 && stats::median(tabla$LATITUD, na.rm = TRUE) < 33, info = partes[4])
      expect_true(stats::median(tabla$LONGITUD, na.rm = TRUE) < -86 && stats::median(tabla$LONGITUD, na.rm = TRUE) > -119, info = partes[4])
    }
  }
})

test_that("EN VIVO: el archivo cortado de 2019 da una advertencia en espa\u00f1ol", {
  en_vivo()
  expect_warning(
    fallecidos <- suppressMessages(cngmd(2019, "seguridad", "falleci_func_policial", tabla = "fallpoed")),
    "El archivo de la tabla \"fallpoed\" termina con un registro incompleto"
  )
  cat("[en vivo] 2019 fallpoed: ", nrow(fallecidos), " x ", ncol(fallecidos), "\n", sep = "")
  expect_identical(dim(fallecidos), c(12211L, 21L))
})

test_that("EN VIVO: los catalogos y el diccionario usan los nombres de las columnas, en mayusculas", {
  en_vivo()
  tablas <- suppressMessages(cngmd(2025, "ayuntamiento", "ayuntamientos"))
  catalogos <- suppressMessages(cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = "catalogos"))
  diccionario <- suppressMessages(cngmd(2025, "ayuntamiento", "ayuntamientos", tabla = "diccionario"))
  columnas <- unique(unlist(lapply(tablas, names), use.names = FALSE))
  expect_identical(columnas, toupper(columnas))
  # Los catalogos conservan su nombre en minusculas; sus columnas van en mayusculas
  expect_identical(names(catalogos), tolower(names(catalogos)))
  de_catalogos <- unlist(lapply(catalogos, names), use.names = FALSE)
  expect_identical(de_catalogos, toupper(de_catalogos))
  # Cada catalogo trae la columna que describe, con el mismo nombre que en las tablas
  con_su_columna <- vapply(names(catalogos), function(nombre) toupper(nombre) %in% names(catalogos[[nombre]]), logical(1))
  en_tablas <- toupper(names(catalogos)) %in% columnas
  cat("[en vivo] 2025 ayuntamientos: ", length(catalogos), " catalogos; con su columna: ", sum(con_su_columna),
      "; cuya columna esta en alguna tabla: ", sum(en_tablas), "\n", sep = "")
  expect_gt(sum(con_su_columna & en_tablas), 0)
  # El diccionario lista las variables con el nombre que tienen en las tablas
  expect_identical(names(diccionario)[1:2], c("TABLA", "COLUMNA"))
  expect_identical(diccionario$COLUMNA, toupper(diccionario$COLUMNA))
  en_su_tabla <- vapply(seq_len(nrow(diccionario)), function(i) {
    diccionario$COLUMNA[i] %in% names(tablas[[diccionario$TABLA[i]]])
  }, logical(1))
  cat("[en vivo] 2025 ayuntamientos: ", nrow(diccionario), " variables en el diccionario; en su tabla: ", sum(en_su_tabla), "\n", sep = "")
  expect_gt(mean(en_su_tabla), 0.95)
})

test_that("EN VIVO: las tablas que repiten sus totales son las que dicen la ayuda y la vineta", {
  en_vivo()
  # 2013 y 2015: la misma tabla trae a las mismas personas en seis preguntas, y se avisa
  personas <- c(`2013` = 944234, `2015` = 993583)
  for (year in names(personas)) {
    mensajes <- avisos(personal <- cngmd(year, "administracion", "recursos de las administraciones", tabla = "rec_huma"))
    expect_length(mensajes, 1)
    expect_match(mensajes, "Es el caso de \"rec_huma\"[.] .* el cat\u00e1logo \"estructu\" la describe")
    totales <- vapply(split(personal$TT_PERSO, personal$ESTRUCTU), sum, numeric(1), na.rm = TRUE)
    cat("[en vivo] ", year, " rec_huma: ", nrow(personal), " filas; personas por pregunta: ",
        paste(names(totales), totales, sep = "=", collapse = ", "), "\n", sep = "")
    expect_equal(unname(totales[totales > 0]), rep(personas[[year]], 6), info = paste(year, "rec_huma"))
  }
  catalogos <- suppressMessages(cngmd(2015, "administracion", "recursos de las administraciones", tabla = "catalogos"))
  expect_match(catalogos$estructu$DESCRIP[catalogos$estructu$ESTRUCTU == 210600], "seg\u00fan sexo y rango de edad")
  # 2017: una tabla por pregunta, con una fila de total entre las categorias
  expect_length(avisos(tablas <- cngmd(2017, "administracion", "Estructura organizacional y recursos humanos")), 0)
  tipos <- split(suppressWarnings(as.numeric(tablas$persinst$TOTALCA1)), tablas$persinst$ADM_CEPM)
  tipos <- vapply(tipos, sum, numeric(1), na.rm = TRUE)
  expect_equal(tipos[["3"]], sum(tipos[c("1", "2", "9")]))
})

test_that("EN VIVO: cngmd() avisa de los delitos que vienen con su total y con su desglose", {
  en_vivo()
  numeros <- function(x) suppressWarnings(as.numeric(x))
  sumar <- function(tabla, columna) sum(numeros(tabla[[columna]]), na.rm = TRUE)
  mensajes <- avisos_en_vivo(delitos <- cngmd(2025, "seguridad", "puestas a disposicion", tabla = "m3s2p13"))
  expect_length(mensajes, 1)
  expect_match(mensajes, "\"m3s2p13\", algunas claves de TIPDELIT_E vienen con su total y con su desglose")
  sin_desglose <- delitos[grepl("(00|999)$", delitos$TIPDELIT_E), ]
  total <- suppressMessages(cngmd(2025, "seguridad", "puestas a disposicion", tabla = "m3s2p12"))
  # Las cifras de la vineta: presuntos delitos de 2024, con la columna completa, sin el
  # desglose y en la tabla del total de cada municipio
  cifras <- c(sumar(delitos, "TOTALCA2"), sumar(sin_desglose, "TOTALCA2"), sumar(total[total$ANIOREFE_D == 2, ], "TOTALCA1"))
  cat("[en vivo] 2025 m3s2p13, presuntos delitos de 2024: ", paste(cifras, collapse = ", "), "\n", sep = "")
  expect_equal(cifras, c(302133, 200221, 200221))
  # En 2019 la columna se llama de otra forma
  mensajes <- avisos_en_vivo(delitos <- cngmd(2019, "seguridad", "presunta_infracdelito", tabla = "delfctip"))
  expect_match(mensajes, "algunas claves de TIPODELI vienen con su total y con su desglose")
  sin_desglose <- delitos[grepl("(00|999)$", delitos$TIPODELI), ]
  expect_equal(c(sumar(delitos, "TOTALCA1"), sumar(sin_desglose, "TOTALCA1")), c(835789, 582383))
  # Los incidentes de las llamadas de emergencia de 2021 tienen un nivel mas
  mensajes <- avisos_en_vivo(incidentes <- cngmd(2021, "seguridad", "centro_aten_sist_telef", tabla = "m3s1p100"))
  expect_match(mensajes, "TINCIEME_A vienen .* 10000 es la suma de 10100 a 19999[.] Para sumar, usa solo las que terminan en 0000[.]")
  de_arriba <- incidentes[incidentes$TINCIEME_A %% 10000 == 0, ]
  expect_equal(c(sumar(incidentes, "INEMRE2"), sumar(de_arriba, "INEMRE2")), c(9443527, 5058796))
  # Un total que no llega por poco a la suma de su desglose
  expect_length(avisos_en_vivo(cngmd(2021, "justicia", "proc_admin_deter", tabla = "m4s4p27")), 1)
  # Las mismas claves con respuestas de si o no: no hay nada que sumar y no se avisa
  expect_length(avisos_en_vivo(cngmd(2023, "seguridad", "unidades especializadas", tabla = "m3s1p80")), 0)
})

test_that("EN VIVO: cngmd() devuelve una sola vez cada fila de esta_geo, de 2015", {
  en_vivo()
  mensajes <- avisos_en_vivo(tabla <- cngmd(2015, "administracion", "act_estadis_geograficas", tabla = "esta_geo"))
  expect_match(mensajes, "el INEGI repite cada fila de \"esta_geo\"", all = FALSE)
  cat("[en vivo] 2015 esta_geo: ", nrow(tabla), " filas\n", sep = "")
  expect_identical(nrow(tabla), 17620L)
  # Los catalogos del tema, que en la 2.0.0 no se encontraban
  catalogos <- suppressMessages(cngmd(2015, "administracion", "act_estadis_geograficas", tabla = "catalogos"))
  expect_gt(length(catalogos), 0)
})
