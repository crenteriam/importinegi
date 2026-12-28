# Pruebas en vivo de cndhe(): descargan archivos reales del INEGI. Solo corren
# con IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# El 25 de diciembre de 2026 se leyeron los 174 zip de datos abiertos y las tablas
# de 2017 en DBF con otro programa, desde un navegador. Estas pruebas leen los
# archivos con el paquete: el tema mas pequeno de cada modulo y edicion (18
# descargas), las listas de municipios de 2020 y 2021 (tambien las de cndhf()), las
# tres tablas de 2017 que solo estan en los microdatos, las tablas con letras
# danadas de 2018 y 2019 y los ejemplos de la ayuda y de la vineta. Comparan el
# resultado con las cifras que se obtuvieron ese dia.
#
# La lectura de los 174 temas se hace con data-raw/fidelidad.R (opcion "revision"
# de la misma tarea, con el valor gobierno:cndhe).
#
# Las tablas traen nombres, telefonos y correos de servidoras y servidores
# publicos: aqui no se escribe ningun valor de texto en el registro.

pedir_cndhe <- function(...) suppressMessages(cndhe(...))

# Suma de todas las celdas con numeros de una lista de municipios, sin las claves
suma_lista <- function(tabla) {
  claves <- unlist(gobierno_columnas_clave(tabla, "cndhe"), use.names = FALSE)
  datos <- tabla[setdiff(names(tabla), c(claves, "MUNICIP1"))]
  sum(suppressWarnings(as.numeric(unlist(datos, use.names = FALSE))), na.rm = TRUE)
}

test_that("EN VIVO: cndhe() lee el tema mas pequeno de cada modulo y edicion", {
  en_vivo()
  temas <- gobierno_temas("cndhe")
  grupos <- split(temas, paste(temas$year, match(temas$modulo, gobierno_modulos("cndhe")$modulo)))
  expect_identical(length(grupos), 18L)
  informantes <- c(rep("ENTIDAD", 3), rep("ENTIDAD_A", 5), "CVEGEO")
  names(informantes) <- 2017:2025
  for (grupo in grupos) {
    tema <- grupo[which.min(grupo$bytes), ]
    etiqueta <- paste(tema$year, tema$modulo, tema$base)
    tablas <- tryCatch(pedir_cndhe(tema$year, tema$modulo, tema$archivo), error = function(e) e)
    expect_false(inherits(tablas, "error"), info = paste(etiqueta, if (inherits(tablas, "error")) conditionMessage(tablas)))
    if (inherits(tablas, "error")) {
      cat("[en vivo] ", etiqueta, ": ERROR ", conditionMessage(tablas), "\n", sep = "")
      next
    }
    contenido <- gobierno_contenido(ruta_cache(tema$url), tema$formato, "cndhe")
    cat("[en vivo] ", etiqueta, " (", tema$tamano, "): ", length(tablas), " tablas (",
        paste(utils::head(names(tablas), 4), collapse = ", "), if (length(tablas) > 4) ", ...", "); filas de ",
        min(vapply(tablas, nrow, integer(1))), " a ", max(vapply(tablas, nrow, integer(1))),
        "; columnas de texto: ", sum(vapply(tablas, function(x) sum(vapply(x, is.character, logical(1))), numeric(1))),
        " de ", sum(vapply(tablas, ncol, integer(1))),
        "; archivos: ", paste(names(table(contenido$tipo)), table(contenido$tipo), sep = "=", collapse = ", "),
        if (any(grepl("\\", contenido$original, fixed = TRUE, useBytes = TRUE))) "; rutas con \\", "\n", sep = "")

    expect_gt(length(tablas), 0)
    expect_false(any(grepl("_cndhe[0-9]+", names(tablas))), info = etiqueta)
    expect_identical(anyDuplicated(names(tablas)), 0L, info = etiqueta)
    for (nombre in names(tablas)) {
      tabla <- tablas[[nombre]]
      expect_identical(names(tabla), toupper(names(tabla)), info = paste(etiqueta, nombre))
      # La primera columna es la clave del organismo que informa, en 2 digitos
      expect_identical(names(tabla)[1], informantes[[as.character(tema$year)]], info = paste(etiqueta, nombre))
      expect_true(all(tabla[[1]] %in% sprintf("%02d", 1:32)), info = paste(etiqueta, nombre))
    }
    texto <- revisar_texto(etiqueta, tablas, mostrar = FALSE)
    expect_false(any(texto %in% "NA"), info = paste(etiqueta, "queda la sigla NA"))
    expect_false(any(toupper(trimws(texto)) %in% c("", "N/A", "NO APLICA", "NO APLICABLE", "NULL")),
                 info = paste(etiqueta, "queda una marca"))

    # El catalogo de entidades tiene las 32, con la clave de las tablas
    catalogos <- pedir_cndhe(tema$year, tema$modulo, tema$archivo, tabla = "catalogos")
    revisar_texto(paste(etiqueta, "catalogos"), catalogos)
    entidades <- catalogos[[c(entidad = "entidad", entidad_a = "entidad_a", cvegeo = "cve_ent")[[tolower(informantes[[as.character(tema$year)]])]]]]
    expect_true(all(sprintf("%02d", 1:32) %in% entidades[[1]]), info = etiqueta)
    nombres <- entidades[[ncol(entidades)]][match(c("15", "16", "19", "31"), entidades[[1]])]
    expect_true(all(startsWith(nombres, c("M\u00e9xico", "Michoac\u00e1n", "Nuevo Le\u00f3n", "Yucat\u00e1n"))), info = etiqueta)

    indice <- attr(tablas, "indice")
    expect_identical(indice$TABLA, names(tablas), info = etiqueta)
    if (tema$year >= 2020) {
      expect_false(anyNA(indice$CONTENIDO), info = paste(etiqueta, "tabla sin descripcion en el indice"))
      diccionario <- pedir_cndhe(tema$year, tema$modulo, tema$archivo, tabla = "diccionario")
      expect_setequal(unique(diccionario$TABLA), names(tablas))
      revisar_texto(paste(etiqueta, "diccionario"), diccionario)
      for (nombre in names(tablas)) {
        expect_setequal(diccionario$COLUMNA[diccionario$TABLA == nombre], names(tablas[[nombre]]))
      }
    } else {
      # Hasta 2019 la descripcion de cada tabla sale del diccionario del tema
      expect_false(anyNA(indice$CONTENIDO), info = paste(etiqueta, "tabla sin descripcion en el diccionario"))
      expect_error(suppressWarnings(pedir_cndhe(tema$year, tema$modulo, tema$archivo, tabla = "diccionario")),
                   "no es una tabla", info = etiqueta)
    }
  }
})

test_that("EN VIVO: las listas de municipios de 2020 y 2021 se unen sin perder ni repetir datos", {
  en_vivo()
  # Filas, municipios, suma de la primera columna de datos y suma de toda la tabla.
  # Las sumas son las de la tabla principal del INEGI, con su fila "Resto"
  esperado <- list(
    list(cndhe, 2020, "capacitaci\u00f3n", "m2p7", 2530L, 2466L, 37056, 9524048),
    list(cndhe, 2020, "hechos presuntamente violatorios", "m2p91", 2530L, 2466L, 287, 17243),
    list(cndhe, 2020, "hechos presuntamente violatorios", "m2p92", 2530L, 2466L, 1, 15098),
    list(cndhe, 2021, "capacitaci\u00f3n", "m2s1p7", 2532L, 2468L, 19862, 7692298),
    list(cndhe, 2021, "hechos violatorios", "m2s9p1", 2500L, 2468L, 8, 410),
    list(cndhe, 2021, "hechos violatorios", "m2s9p2", 2501L, 2468L, 0, 384),
    list(cndhe, 2021, "hechos violatorios", "m2s9p3", 2501L, 2468L, 0, 9),
    list(cndhf, 2021, "capacitaci\u00f3n", "m2s1p7", 2469L, 2468L, 2961, 5084221),
    list(cndhf, 2021, "hechos violatorios", "m2s9p1", 2470L, 2468L, 5, 71),
    list(cndhf, 2021, "hechos violatorios", "m2s9p2", 2470L, 2468L, 1, 107),
    list(cndhf, 2021, "hechos violatorios", "m2s9p3", 2470L, 2468L, 0, 0)
  )
  for (caso in esperado) {
    mensajes <- character()
    tabla <- withCallingHandlers(caso[[1]](caso[[2]], "proteccion", caso[[3]], tabla = caso[[4]]), message = function(m) {
      mensajes <<- c(mensajes, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
    etiqueta <- paste(if (identical(caso[[1]], cndhe)) "cndhe" else "cndhf", caso[[2]], caso[[4]])
    clave <- tabla[[grep("^UBICAGEO_", names(tabla))]]
    datos <- setdiff(names(tabla), c("ENTIDAD_A", grep("^UBICAGEO_", names(tabla), value = TRUE), "MUNICIP1"))
    municipal <- !substr(clave, 3, 5) %in% c("997", "998", "999")
    cat("[en vivo] ", etiqueta, ": ", nrow(tabla), " filas, ", ncol(tabla), " columnas, ", sum(municipal), " municipios, suma ",
        suma_lista(tabla), "\n", sep = "")
    expect_true(any(grepl("La fila \"Resto de los municipios\" se sustituye", mensajes, fixed = TRUE)), info = etiqueta)
    expect_identical(nrow(tabla), caso[[5]], info = etiqueta)
    expect_true(all(grepl("^[0-9]{5}$", clave)), info = etiqueta)
    expect_identical(length(unique(clave[municipal])), caso[[6]], info = etiqueta)
    expect_identical(sum(municipal), caso[[6]], info = etiqueta)
    expect_false(any(substr(clave, 3, 5) == "998"), info = etiqueta)
    expect_equal(sum(suppressWarnings(as.numeric(tabla[[datos[1]]])), na.rm = TRUE), caso[[7]], info = etiqueta)
    expect_equal(suma_lista(tabla), caso[[8]], info = etiqueta)
    if ("ENTIDAD_A" %in% names(tabla)) {
      expect_true(all(substr(clave[municipal], 1, 2) == tabla$ENTIDAD_A[municipal]), info = etiqueta)
    }
  }
  # En dos entidades el INEGI no reparte la fila "Resto": sus municipios dicen "NSS" y
  # las cantidades estan en la clave "no especificado" (lo dice la vineta)
  sin_desglose <- list(
    list(2020, "capacitaci\u00f3n", "m2p7", "TOTALCA1", 8, 42L, 5439),
    list(2021, "capacitaci\u00f3n", "m2s1p7", "TOTALCA1", 8, 42L, 9012),
    list(2020, "hechos presuntamente violatorios", "m2p91", "HECHVS1", 20, 545L, 340),
    list(2020, "hechos presuntamente violatorios", "m2p92", "INSHEC1", 20, 545L, 132)
  )
  for (caso in sin_desglose) {
    tabla <- pedir_cndhe(caso[[1]], "proteccion", caso[[2]], estado = caso[[5]], tabla = caso[[3]])
    etiqueta <- paste("cndhe", caso[[1]], caso[[3]], "entidad", caso[[5]])
    sin_dato <- sum(tabla[[caso[[4]]]] %in% "NSS")
    no_especificado <- suma_lista(tabla[endsWith(tabla[[grep("^UBICAGEO_", names(tabla))]], "997"), ])
    cat("[en vivo] ", etiqueta, ": ", sin_dato, " municipios con NSS, ", no_especificado, " en no especificado\n", sep = "")
    expect_true(sin_dato >= caso[[6]], info = etiqueta)
    expect_equal(no_especificado, caso[[7]], info = etiqueta)
  }
  # Los nombres de las columnas repartidas son los de las tablas "a", "b" y "c"
  hechos <- pedir_cndhe(2021, "proteccion", "hechos violatorios")
  expect_named(hechos, c("m2s9p1", "m2s9p2", "m2s9p3", "m2s9p4", "m2s9p5"))
  expect_identical(names(hechos$m2s9p2), c("ENTIDAD_A", "UBICAGEO_C", "MUNICIP1", paste0("HVICRF", 1:40), paste0("HVICOE", 1:16), paste0("HVICOM", 1:16)))
  diccionario <- pedir_cndhe(2021, "proteccion", "hechos violatorios", tabla = "diccionario")
  expect_identical(diccionario$COLUMNA[diccionario$TABLA == "m2s9p2"], names(hechos$m2s9p2))
  # En el CNDHF de 2020 las dos tablas siguen separadas, sin aviso
  expect_message(eventos <- cndhf(2020, "proteccion", "capacitaci\u00f3n", tabla = c("m2p7", "m2p7a")), "^Descargando |^Usando ")
  expect_identical(vapply(eventos, nrow, integer(1)), c(m2p7 = 28L, m2p7a = 2441L))
})

test_that("EN VIVO: las tablas de 2017 que faltan en los datos abiertos se leen de los microdatos", {
  en_vivo()
  esperado <- list(
    list("Estructura organizacional", "desccons", c(246L, 12L)),
    list("Recursos presupuestales", "presfunc", c(160L, 3L)),
    list("Ejercicio de funciones espec\u00edficas", "infoesta", c(109L, 2L))
  )
  for (caso in esperado) {
    tablas <- pedir_cndhe(2017, "estructura", caso[[1]])
    expect_true(caso[[2]] %in% names(tablas), info = caso[[2]])
    tabla <- tablas[[caso[[2]]]]
    cat("[en vivo] 2017 ", caso[[2]], ": ", nrow(tabla), "x", ncol(tabla), "; clases: ",
        paste(names(tabla), vapply(tabla, function(x) class(x)[1], character(1)), sep = "=", collapse = ", "), "\n", sep = "")
    expect_identical(dim(tabla), caso[[3]], info = caso[[2]])
    expect_identical(sort(unique(tabla$ENTIDAD)), sprintf("%02d", 1:32), info = caso[[2]])
    expect_length(attr(tablas, "fuente"), 2)
    expect_match(attr(tabla, "fuente"), "/microdatos/m1/.*_dbf[.]zip$")
    # Los catalogos de sus variables codificadas vienen con los datos abiertos
    catalogos <- pedir_cndhe(2017, "estructura", caso[[1]], tabla = "catalogos")
    con_catalogo <- intersect(names(catalogos), tolower(names(tabla)))
    expect_true("entidad" %in% con_catalogo, info = caso[[2]])
    for (variable in con_catalogo) {
      codigos <- unique(tabla[[toupper(variable)]])
      expect_identical(setdiff(codigos[!is.na(codigos)], catalogos[[variable]][[1]]), codigos[0], info = paste(caso[[2]], variable))
    }
  }
})

test_that("EN VIVO: no quedan letras danadas en los archivos de 2018 y 2019", {
  en_vivo()
  # Lo que deja el dano y no existe en espanol
  ajenas <- "[\u00df\u00dd\u00be\u00b1\u00cb\u00d0\u2550\u2534\u2554\u250c]"
  con_dano <- list(c("Estructura organizacional", "Recursos humanos", "funciones espec\u00edficas"),
                   c("Estructura organizacional", "Recursos humanos", "funciones espec\u00edficas", "control interno"))
  for (year in 2018:2019) {
    for (tema in con_dano[[year - 2017]]) {
      todo <- c(pedir_cndhe(year, "estructura", tema), pedir_cndhe(year, "estructura", tema, tabla = "catalogos"))
      texto <- unlist(lapply(todo, function(tabla) unlist(tabla[vapply(tabla, is.character, logical(1))], use.names = FALSE)), use.names = FALSE)
      texto <- unique(texto[!is.na(texto)])
      cat("[en vivo] ", year, " ", tema, ": ", length(texto), " textos distintos; con acentos o enies: ",
          sum(grepl("[\u00e1\u00e9\u00ed\u00f3\u00fa\u00f1\u00c1\u00c9\u00cd\u00d3\u00da\u00d1]", texto)), "; con letras ajenas: ",
          sum(grepl(ajenas, texto)), "\n", sep = "")
      expect_false(any(grepl(ajenas, texto)), info = paste(year, tema))
      expect_false(any(grepl("[a-z]\u00da|\u00da[a-z]", texto)), info = paste(year, tema))
    }
  }
  funciones <- pedir_cndhe(2019, "estructura", "funciones espec\u00edficas")
  areas <- unlist(funciones$funcespe[vapply(funciones$funcespe, is.character, logical(1))], use.names = FALSE)
  expect_true(any(grepl("COORDINACI\u00d3N", areas, fixed = TRUE)))
})

test_that("EN VIVO: las claves y las siglas son las que documenta la ayuda", {
  en_vivo()
  # 2023: la clave del municipio de m2s9p3, en 3 digitos en todas las filas
  hechos <- pedir_cndhe(2023, "proteccion", "hechos violatorios")
  expect_identical(nrow(hechos$m2s9p3), 2539L)
  for (nombre in c("m2s9p1", "m2s9p2cp", "m2s9p3")) {
    expect_true(all(grepl("^[0-9]{3}$", hechos[[nombre]]$MUNICVE1)), info = nombre)
  }
  # Los municipios de esa tabla son los de las demas
  municipios <- function(tabla) {
    unique(paste(tabla$ENTIDAD_A, tabla$MUNICVE1)[!tabla$MUNICIP1 %in% c("NO IDENTIFICADO", "NO ESPECIFICADO")])
  }
  expect_length(municipios(hechos$m2s9p1), 2475)
  expect_setequal(municipios(hechos$m2s9p3), municipios(hechos$m2s9p1))
  # 2025: un archivo del organismo de la Ciudad de Mexico esta en el Estado de Mexico
  archivos <- pedir_cndhe(2025, "estructura", "administraci\u00f3n de archivos", tabla = "m1s11p3")
  expect_identical(nrow(archivos), 64L)
  expect_identical(sum(archivos$CVEGEO != archivos$CVE_ENT), 1L)
  capital <- pedir_cndhe(2025, "estructura", "administraci\u00f3n de archivos", tabla = "m1s11p3", estado = "Ciudad de M\u00e9xico")
  expect_identical(sort(capital$CVE_ENT), c("09", "15"))
  expect_type(archivos$LATITUD1, "character")
  # 2024: sin informacion de Baja California Sur
  quejas <- pedir_cndhe(2024, "proteccion", "solicitudes de queja")
  for (nombre in names(quejas)) {
    tabla <- quejas[[nombre]]
    expect_true(any(tabla[tabla$ENTIDAD_A == "03", ] == "ND", na.rm = TRUE), info = nombre)
    expect_false(any(tabla[tabla$ENTIDAD_A != "03", ] == "ND", na.rm = TRUE), info = nombre)
  }
})

test_that("EN VIVO: los ejemplos de la ayuda y de la vineta dan lo que se documenta", {
  en_vivo()
  quejas <- pedir_cndhe(year = 2025, modulo = "proteccion", tema = "solicitudes de queja")
  expect_named(quejas, paste0("m2s3p", 1:4))
  # Total que publica el INEGI en sus tabulados
  expect_identical(sum(quejas$m2s3p1$FRECEPTT), 74372L)
  expect_type(quejas$m2s3p1$FRECEP2, "character")
  expect_identical(sum(suppressWarnings(as.numeric(quejas$m2s3p1$FRECEP2)), na.rm = TRUE), 1980)
  expect_match(attr(quejas, "fuente"), "/programas/cndhe/2025/")
  dos <- pedir_cndhe(2025, "proteccion", "solicitudes de queja", estado = c("Jalisco", "Nuevo Le\u00f3n"))
  expect_identical(dos$m2s3p1$CVEGEO, c("14", "19"))
  presupuesto <- pedir_cndhe(2025, "estructura", "recursos presupuestales", tabla = "m1s5p1")
  expect_identical(dim(presupuesto), c(32L, 5L))
  expect_equal(sum(presupuesto$PRESUP3), 2546143200)
  catalogos <- pedir_cndhe(2025, "estructura", "recursos presupuestales", tabla = "catalogos")
  con_nombre <- merge(presupuesto, catalogos$cve_ent, by = c("CVEGEO", "CVE_ENT"))
  expect_identical(nrow(con_nombre), 32L)
  expect_identical(con_nombre$NOM_ENT[which.max(con_nombre$PRESUP3)], "Ciudad de M\u00e9xico")
  consejos <- pedir_cndhe(2025, "estructura", "consejo consultivo", tabla = c("m1s1p1", "m1s1p2"))
  expect_named(consejos, c("m1s1p1", "m1s1p2"))
  expect_equal(sum(suppressWarnings(as.numeric(consejos$m1s1p2$HMNBVATT)), na.rm = TRUE), 214)
  # Tablas que se dan como ejemplo de nombre
  expect_true("soliquej" %in% names(pedir_cndhe(2017, "proteccion", "solicitudes de queja")))
})
