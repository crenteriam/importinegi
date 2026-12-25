# ce(): Censos Economicos. Las muestras (data-raw/muestras_ce.R) tienen datos
# inventados con la forma de los archivos del INEGI, en las dos ediciones de los
# datos abiertos.

# Todas las combinaciones de los elementos de un vector, tambien la vacia.
subconjuntos <- function(x) {
  unlist(lapply(0:length(x), function(n) utils::combn(x, n, simplify = FALSE)), recursive = FALSE)
}

# Registro -------------------------------------------------------------------------

test_that("el registro tiene los 297 archivos de las dos ediciones", {
  archivos <- ce_archivos()
  expect_identical(nrow(archivos), 297L)
  por_edicion <- table(archivos$scian, archivos$year)
  expect_identical(colnames(por_edicion), c("2004", "2009", "2014", "2019", "2024"))
  expect_true(all(por_edicion["2023", ] == 33))
  expect_identical(as.vector(por_edicion["2018", ]), c(33L, 33L, 33L, 33L, 0L))
  # Un archivo nacional y uno por entidad, sin repetidos
  claves <- split(archivos$clave, paste(archivos$scian, archivos$year))
  for (grupo in names(claves)) {
    expect_identical(claves[[grupo]], sprintf("%02d", 0:32), info = grupo)
  }
  # La entidad del nombre del archivo es la de la clave
  jalisco <- archivos[archivos$clave == "14", ]
  expect_identical(
    basename(jalisco$url[jalisco$year == 2019]),
    c("conjunto_de_datos_ce_jal_2019_csv.zip", "ce2019_jal_csv.zip")
  )
  expect_true(all(archivos$bytes > 0))
})

test_that("bases_importinegi() lista los censos por clasificador", {
  bases <- bases_importinegi("ce")
  expect_identical(nrow(bases), 9L)
  expect_identical(bases$year, rep(c(2004L, 2009L, 2014L, 2019L, 2024L), c(2, 2, 2, 2, 1)))
  # En cada censo va primero la edicion que se descarga por omision
  expect_identical(bases$base, c(rep(c("2023", "2018"), 4), "2023"))
  expect_identical(unique(bases$tablas), "resultados, catalogos, diccionario")
  expect_identical(unique(bases$cobertura), "nacional y por entidad")
  expect_identical(unique(bases$formato), "csv")
  # El tamaño es el del archivo nacional
  expect_true(all(bases$tamano_mb > 1 & bases$tamano_mb < 7))
  expect_identical(bases_importinegi("CE()"), bases)
  expect_identical(bases_importinegi("ce", 2024)$base, "2023")
  # Los valores de `base` y de `tablas` son los que acepta la funcion
  expect_identical(vapply(unique(bases$base), ce_validar_scian, integer(1), USE.NAMES = FALSE), c(2023L, 2018L))
  for (tabla in strsplit(bases$tablas[1], ", ", fixed = TRUE)[[1]]) {
    expect_identical(ce_validar_tabla(tabla), tabla)
  }
})

# Validacion -----------------------------------------------------------------------

test_that("ce() valida el censo y da la pista del a\u00f1o de los datos", {
  expect_error(ce(), "Falta indicar el a\u00f1o en `year`")
  expect_error(ce(2020), "`year = 2020` no est\u00e1 disponible. A\u00f1os disponibles en ce\\(\\): 2004, 2009, 2014, 2019, 2024")
  expect_error(ce(2023), "los datos de 2023 son los del censo de 2024", fixed = TRUE)
  expect_error(ce(2003), "los datos de 2003 son los del censo de 2004", fixed = TRUE)
  expect_error(ce(1999), "no publica datos abiertos de los censos anteriores a 2004", fixed = TRUE)
  expect_error(ce(2024.5), "no es un a\u00f1o")
  expect_error(ce(c(2019, 2024)), "un solo valor")
})

test_that("ce() valida el clasificador y que el censo est\u00e9 en esa edici\u00f3n", {
  expect_error(ce(2024, scian = 2018), "El censo de 2024 no est\u00e1 con el SCIAN 2018", fixed = TRUE)
  expect_error(ce(2024, scian = 2018), "Censos con `scian = 2018`: 2004, 2009, 2014, 2019.", fixed = TRUE)
  expect_error(ce(2014, scian = 2013), "`scian = 2013` no es una opci\u00f3n v\u00e1lida", fixed = TRUE)
  expect_error(ce(2014, scian = 2013), "2023 (edici\u00f3n de 2024) y 2018 (edici\u00f3n de 2019)", fixed = TRUE)
  # El año de la edicion en lugar del clasificador
  expect_error(ce(2014, scian = 2019), "La edici\u00f3n de 2019 usa el SCIAN 2018", fixed = TRUE)
  expect_error(ce(2014, scian = NA), "`scian` debe ser el a\u00f1o del clasificador")
  expect_error(ce(2014, scian = c(2018, 2023)), "un solo valor")
  for (escrito in list(2018, 2018L, "2018", "SCIAN 2018", "scian2018")) {
    expect_identical(ce_validar_scian(escrito), 2018L)
  }
  # Sin `scian`, la edicion que el registro señala para cada censo
  for (censo in c(2004, 2009, 2014, 2019, 2024)) {
    expect_identical(ce_validar_scian(NULL, censo), 2023L)
  }
})

test_that("ce() valida la entidad, con textos propios para \"nacional\" y \"todas\"", {
  expect_identical(ce_claves(NULL), "00")
  expect_identical(ce_claves("nacional"), "00")
  expect_identical(ce_claves(1:32), sprintf("%02d", 1:32))
  expect_identical(ce_claves(c("Jalisco", "cdmx", "9")), c("14", "09"))
  # El archivo nacional no trae a las entidades: el error comun no vale aqui
  combinada <- tryCatch(ce(2024, c("nacional", "Jalisco")), error = conditionMessage)
  expect_match(combinada, "son los totales del pa\u00eds, sin entidades, y se pide solo", fixed = TRUE)
  expect_no_match(combinada, "ya incluye", fixed = TRUE)
  todas <- tryCatch(ce(2024, "todas"), error = conditionMessage)
  expect_match(todas, "Las 32 entidades se piden con `estado = 1:32`", fixed = TRUE)
  expect_error(ce(2024, "Jalizco"), "\u00bfQuisiste decir \"Jalisco\"?", fixed = TRUE)
  expect_error(ce(2024, 33), "no es una clave de entidad v\u00e1lida")
  expect_error(ce(2024, NA), "`estado` debe ser")
  # En las demas funciones, el error comun no cambia
  expect_error(estados_claves(c("nacional", "Jalisco")), "ya incluye a todas las entidades", fixed = TRUE)
})

test_that("ce() valida la tabla y el nivel, y reconoce un nivel en otro argumento", {
  expect_error(ce(2024, tabla = "microdatos"), "`tabla = \"microdatos\"` no es una opci\u00f3n v\u00e1lida", fixed = TRUE)
  expect_error(ce(2024, tabla = c("catalogos", "diccionario")), "una sola opci\u00f3n")
  expect_error(ce(2024, tabla = NULL), "una sola opci\u00f3n")
  expect_identical(ce_validar_tabla("Cat\u00e1logos"), "catalogos")

  expect_error(ce(2024, "Jalisco", nivel = "localidad"), "`nivel = \"localidad\"` no es una opci\u00f3n v\u00e1lida", fixed = TRUE)
  expect_error(ce(2024, "Jalisco", nivel = 2), "`nivel` debe ser \"todos\" o uno o varios niveles", fixed = TRUE)
  expect_error(ce(2024, "Jalisco", nivel = c("todos", "clase")), "se pide solo", fixed = TRUE)
  expect_identical(ce_validar_nivel(c("Municipio", "SECTOR", "sector"), "14"), c("municipio", "sector"))
  expect_identical(ce_validar_nivel("Todos", "00"), "todos")

  # El archivo nacional no tiene niveles de area
  expect_error(ce(2024, nivel = c("municipio", "sector")), "El archivo nacional no trae entidades ni municipios", fixed = TRUE)
  expect_error(ce(2024, "nacional", nivel = "entidad"), "`nivel = \"entidad\"`, indica una o varias entidades", fixed = TRUE)

  expect_error(ce(2024, "sector"), "\"sector\" es un nivel: escr\u00edbelo con `nivel = \"sector\"`", fixed = TRUE)
  expect_error(ce(2024, "Jalisco", "Municipio"), "\"municipio\" es un nivel", fixed = TRUE)
})

test_that("ce() no descarga nada si un argumento no es v\u00e1lido", {
  servidor <- ce_local()
  expect_error(ce(2020))
  expect_error(ce(2024, "Jalizco"))
  expect_error(ce(2024, "ags", tabla = "otra"))
  expect_error(ce(2024, "ags", nivel = "otro"))
  expect_error(ce(2024, "ags", scian = 2018))
  expect_identical(descargas_sig(servidor)$solicitudes, 0)
})

# Lectura --------------------------------------------------------------------------

test_that("ce() lee el archivo nacional de la edici\u00f3n de 2024", {
  servidor <- ce_local()
  mensajes <- testthat::capture_messages(datos <- ce(2024))
  expect_match(mensajes, "El archivo nacional trae solo los totales del pa\u00eds", fixed = TRUE, all = FALSE)
  expect_match(mensajes, "Elige un desglose con `nivel`", fixed = TRUE, all = FALSE)

  expect_identical(class(datos), "data.frame")
  expect_identical(.row_names_info(datos) < 0, TRUE)
  expect_identical(ncol(datos), 107L)
  expect_identical(
    names(datos)[1:11],
    c("E03", "E04", "SECTOR", "SUBSECTOR", "RAMA", "SUBRAMA", "CLASE", "ID_ESTRATO", "CODIGO", "UE", "H001A")
  )
  # Las claves son texto y las cifras, numeros
  de_texto <- vapply(datos, is.character, logical(1))
  expect_identical(names(datos)[de_texto], intersect(names(datos), ce_identificacion()))
  expect_true(all(vapply(datos[!de_texto], is.double, logical(1))))
  # Los totales tienen las claves en NA; los sectores no conservan el espacio
  expect_true(all(is.na(datos$E03)) && all(is.na(datos$E04)))
  expect_identical(datos$CODIGO[1], "TOTAL DE SECTOR")
  expect_true(is.na(datos$SECTOR[1]))
  expect_setequal(unique(datos$SECTOR[!is.na(datos$SECTOR)]), c("11", "31-33", "46", "72"))
  expect_setequal(datos$CODIGO[nchar(datos$CODIGO) == 2], c("11", "46", "72"))
  expect_identical(datos$UE[1], 739)
  expect_identical(datos$H001A[1], 739 * 4)
  expect_identical(datos$A211A[1], -739 / 4)

  expect_identical(attr(datos, "fuente"), ce_archivos_url(2024, 2023, "00"))
})

test_that("ce() combina entidades y no repite descargas durante la sesi\u00f3n", {
  servidor <- ce_local()
  mensajes <- testthat::capture_messages(datos <- ce(2024, c("Aguascalientes", "col"), nivel = "todos"))
  expect_match(mensajes[1], "Se descargar\u00e1n los datos de 2 entidades \\(hasta .* en total\\)")
  # `nivel = "todos"` conserva todas las filas, sin el aviso
  expect_no_match(mensajes, "Elige un desglose", fixed = TRUE)
  expect_match(mensajes, "Descargando los datos de Colima del censo de 2024", fixed = TRUE, all = FALSE)
  expect_identical(nrow(datos), 504L)
  expect_identical(unique(datos$E03), c("01", "06"))
  expect_identical(unique(datos$E04), c(NA, "001", "002", "003"))
  expect_identical(attr(datos, "fuente"), ce_archivos_url(2024, 2023, c("01", "06")))
  total <- is.na(datos$E04) & datos$CODIGO == "TOTAL DE SECTOR" & is.na(datos$ID_ESTRATO)
  expect_identical(datos$UE[total], c(434, 305))

  # La misma entidad, con otro desglose, sale de la copia de la sesion
  antes <- descargas_sig(servidor)$solicitudes
  expect_message(uno <- ce(2024, "Colima", nivel = "sector"), "Usando la copia local de los datos de Colima")
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
  expect_identical(uno$CODIGO, c("11", "31-33", "46", "72"))

  # Las filas son las del archivo, en su orden, y las entidades, en el que se piden
  solo <- suppressMessages(ce(2024, "col"))
  expect_identical(nrow(solo), 250L)
  al_reves <- suppressMessages(ce(2024, c("col", "ags"), nivel = "total"))
  expect_identical(al_reves$E03, c("06", "01"))
})

test_that("ce() descarga solo la tabla, no la bit\u00e1cora ni el resto del zip", {
  servidor <- ce_local()
  suppressMessages(ce(2004, "ags", scian = 2018))
  enviados <- descargas_sig(servidor)
  # El final del zip, con su indice, y el tramo de la tabla
  expect_lte(enviados$solicitudes, 3)
  completo <- file.size(muestra("ce/ce2004_ags_csv.zip"))
  expect_lt(enviados$bytes, 0.75 * completo)
  guardados <- list.files(file.path(tempdir(), "importinegi", "ce"))
  expect_identical(guardados, "ce2004_ags_csv_resultados.zip")
  contenido <- utils::unzip(file.path(tempdir(), "importinegi", "ce", guardados), list = TRUE)
  expect_identical(contenido$Name, "resultados.csv")
})

test_that("ce() lee la edici\u00f3n de 2019, con sus dos formas de escribir las claves", {
  ce_local()
  # Censos de 2004 a 2014: tabuladores, y un espacio en la celda omitida
  datos <- suppressMessages(ce(2004, "ags", scian = 2018))
  expect_identical(dim(datos), c(230L, 186L))
  expect_identical(names(datos)[1:6], c("ENTIDAD", "MUNICIPIO", "CODIGO", "ID_ESTRATO", "UE", "A111A"))
  expect_identical(names(datos)[186], "A764A")
  expect_identical(unique(datos$ENTIDAD), "01")
  expect_identical(unique(datos$MUNICIPIO), c(NA, "001", "002", "003"))
  expect_identical(unique(datos$ID_ESTRATO), c(NA, "1", "2", "3", "4", "99"))
  expect_true(is.na(datos$CODIGO[1]))
  expect_identical(datos$UE[1], 434)
  expect_identical(datos$A111A[1], 434 * 3.5)
  # Censo de 2019: un espacio en las claves de los totales, y vacia la omitida
  otros <- suppressMessages(ce(2019, "col", scian = 2018))
  expect_identical(dim(otros), c(250L, 186L))
  expect_identical(names(otros), names(datos))
  expect_identical(unique(otros$ENTIDAD), "06")
  expect_identical(unique(otros$MUNICIPIO), c(NA, "001", "002", "003"))
  expect_true(is.na(otros$CODIGO[1]))
  for (tabla in list(datos, otros)) {
    de_texto <- vapply(tabla, is.character, logical(1))
    expect_identical(names(tabla)[de_texto], intersect(names(tabla), ce_identificacion()))
    # Las filas omitidas conservan las unidades y, si son dos o mas, los indicadores
    omitidas <- is.na(tabla$A111A)
    expect_true(any(omitidas))
    expect_identical(omitidas, tabla$UE <= 2)
    expect_identical(is.na(tabla$A112A), tabla$UE == 1)
  }
})

test_that("las dos ediciones de un censo tienen las mismas variables y cifras", {
  ce_local()
  vigente <- suppressMessages(ce(2004, "ags", nivel = c("municipio", "clase")))
  anterior <- suppressMessages(ce(2004, "ags", nivel = c("municipio", "clase"), scian = 2018))
  variables <- setdiff(names(vigente), ce_identificacion())
  expect_length(variables, 98)
  expect_identical(setdiff(variables, names(anterior)), character())
  llave <- function(datos, municipio) paste(datos[[municipio]], datos$CODIGO)
  orden <- match(llave(vigente, "E04"), llave(anterior, "MUNICIPIO"))
  expect_false(anyNA(orden))
  expect_identical(nrow(vigente), nrow(anterior))
  expect_equal(as.matrix(vigente[variables]), as.matrix(anterior[orden, variables]), ignore_attr = TRUE)
})

# Niveles --------------------------------------------------------------------------

test_that("`nivel` conserva el desglose pedido y deja en su total lo que no se nombra", {
  ce_local()
  colima <- function(nivel) suppressMessages(ce(2024, "Colima", nivel = nivel))
  sectores <- colima("sector")
  expect_identical(sectores$SECTOR, c("11", "31-33", "46", "72"))
  expect_true(all(is.na(sectores$E04)) && all(is.na(sectores$SUBSECTOR)) && all(is.na(sectores$ID_ESTRATO)))
  expect_identical(colima("municipio")$CODIGO, rep("TOTAL DE SECTOR", 3))
  expect_identical(colima("municipio")$E04, c("001", "002", "003"))
  expect_identical(colima("estrato")$ID_ESTRATO, c("1", "2", "3", "4"))
  # Los niveles de una dimension se juntan; los de otra se cruzan
  expect_identical(colima(c("entidad", "municipio"))$E04, c(NA, "001", "002", "003"))
  cruce <- colima(c("municipio", "clase"))
  expect_true(all(nchar(cruce$CLASE) == 6) && !anyNA(cruce$E04))
  expect_identical(anyDuplicated(cruce[c("E04", "CLASE")]), 0L)
  # El orden y la escritura no cambian el resultado
  expect_identical(colima(c("Clase", "MUNICIPIO")), cruce)
  # Las filas quedan numeradas desde 1
  expect_identical(attr(cruce, "row.names"), seq_len(nrow(cruce)))
})

test_that("ning\u00fan desglose cuenta dos veces las unidades, en las dos ediciones", {
  ce_local()
  niveles <- ce_niveles()
  casos <- list(
    list(year = 2024, scian = 2023, unidades = 434),
    list(year = 2004, scian = 2018, unidades = 434)
  )
  for (caso in casos) {
    datos <- suppressMessages(ce(caso$year, "ags", scian = caso$scian))
    # Sin `nivel`, cada unidad aparece 24 veces: 2 de area x 6 de actividad x 2 de estrato
    rama <- if (caso$scian == 2018) 73 else 0
    expect_identical(sum(datos$UE), 24 * caso$unidades - 2 * 2 * 2 * rama)
    for (areas in subconjuntos(niveles$area)) {
      for (actividades in subconjuntos(niveles$actividad)) {
        for (estrato in list(NULL, "estrato")) {
          pedido <- c(areas, actividades, estrato)
          if (length(pedido) == 0) {
            next
          }
          elegidas <- ce_elegir_nivel(datos, pedido)
          veces <- max(length(areas), 1) * max(length(actividades), 1)
          # En la edicion de 2019, la rama 7225 sin desglose sale una sola vez
          # aunque se pidan juntas rama, subrama y clase
          repite <- max(sum(c("rama", "subrama", "clase") %in% actividades) - 1, 0)
          esperado <- veces * caso$unidades - repite * max(length(areas), 1) * rama
          expect_identical(sum(elegidas$UE), esperado, info = paste(c(caso$scian, pedido), collapse = " "))
        }
      }
    }
  }
})

test_that("ce() avisa de las combinaciones que el INEGI publica sin estratos", {
  ce_local()
  avisos <- function(...) {
    mensajes <- testthat::capture_messages(datos <- ce(...))
    list(datos = datos, avisos = grep("no da los estratos", mensajes, value = TRUE))
  }
  # En la muestra de 2004, las combinaciones con una o dos unidades traen solo la suma
  clases <- avisos(2004, "ags", nivel = c("municipio", "clase", "estrato"))
  todas <- suppressMessages(ce(2004, "ags", nivel = c("municipio", "clase")))
  faltan <- !paste(todas$E04, todas$CLASE) %in% paste(clases$datos$E04, clases$datos$CLASE)
  expect_gt(sum(faltan), 1)
  expect_true(all(todas$UE[faltan] <= 2))
  expect_length(clases$avisos, 1)
  expect_match(
    clases$avisos,
    sprintf(
      paste0(
        "En la edici\u00f3n de 2024, el INEGI no da los estratos de %d de las %d combinaciones de \u00e1rea y actividad ",
        "que pediste: no aparecen en la tabla. Con `scian = 2018` aparecen todas."
      ),
      sum(faltan), nrow(todas)
    ),
    fixed = TRUE
  )
  # Si no falta ninguna, no hay aviso: el total de la entidad, el censo de 2024 y
  # la edicion de 2019
  expect_length(avisos(2004, "ags", nivel = "estrato")$avisos, 0)
  expect_length(avisos(2024, c("ags", "col"), nivel = c("municipio", "clase", "estrato"))$avisos, 0)
  expect_length(avisos(2004, "ags", nivel = c("municipio", "clase", "estrato"), scian = 2018)$avisos, 0)
  # Sin "estrato" no viene al caso
  expect_length(avisos(2004, "ags", nivel = c("municipio", "clase"))$avisos, 0)

  # La cuenta reune todas las entidades y lleva coma en los miles; la edicion de
  # 2019 se sugiere solo si tiene el censo
  archivos <- ce_archivos()
  aviso <- function(year) {
    propias <- archivos[archivos$year == year & archivos$scian == 2023, ][2:3, ]
    testthat::capture_messages(ce_avisar_estratos(c(sin_estratos = 2541, pedidas = 7443), propias, archivos))
  }
  expect_match(aviso(2019), "de 2,541 de las 7,443 combinaciones .* Con `scian = 2018` aparecen todas")
  expect_no_match(aviso(2024), "scian")
})

test_that("la rama 7225, sin desglose en 2004, cuenta en las subramas y en las clases", {
  ce_local()
  for (scian in c(2023, 2018)) {
    for (nivel in c("rama", "subrama", "clase")) {
      datos <- suppressMessages(ce(2004, "ags", nivel = nivel, scian = scian))
      expect_identical(sum(datos$UE), 434, info = paste(scian, nivel))
      expect_identical(sum(datos$CODIGO == "7225"), 1L, info = paste(scian, nivel))
    }
    datos <- suppressMessages(ce(2004, "ags", nivel = "subsector", scian = scian))
    expect_false("7225" %in% datos$CODIGO)
  }
  # En los censos en que si se desglosa, la rama no aparece entre las clases
  datos <- suppressMessages(ce(2019, "col", nivel = "clase", scian = 2018))
  expect_true(all(nchar(datos$CODIGO) == 6))
  expect_identical(sum(datos$UE), 305)
})

# Catalogos y diccionario ------------------------------------------------------------

test_that("ce() devuelve los cat\u00e1logos, que sirven para nombrar las claves", {
  servidor <- ce_local()
  mensajes <- testthat::capture_messages(catalogos <- ce(2024, tabla = "catalogos"))
  # Solo el mensaje de la descarga: los avisos de los datos no vienen al caso
  expect_length(mensajes, 1)
  expect_match(mensajes, "Descargando los cat\u00e1logos del censo de 2024", fixed = TRUE)
  expect_type(catalogos, "list")
  expect_identical(names(catalogos), c("actividades", "municipios", "estratos"))
  for (catalogo in catalogos) {
    expect_identical(class(catalogo), "data.frame")
    expect_true(all(vapply(catalogo, is.character, logical(1))))
    expect_true(all(nzchar(names(catalogo))))
  }
  expect_identical(names(catalogos$actividades), c("CODIGO", "DESC_CODIGO", "CLASIFICADOR_CODIGO"))
  expect_identical(names(catalogos$municipios), c("CVEGEO", "E03", "NOM_ENT", "NOM_ABR", "E04", "NOM_MUN"))
  expect_identical(catalogos$municipios$CVEGEO[1], "01001")
  expect_identical(catalogos$municipios$NOM_MUN[4], "Armer\u00eda")
  expect_identical(catalogos$estratos$ID_ESTRATO, c(NA, "1", "2", "3", "4", "99"))
  expect_identical(attr(catalogos, "fuente"), ce_archivos_url(2024, 2023, "00"))

  # Todas las claves de los datos estan en los catalogos
  datos <- suppressMessages(ce(2024, "col"))
  expect_identical(setdiff(datos$CODIGO, c(catalogos$actividades$CODIGO, "TOTAL DE SECTOR")), character())
  nombres <- merge(
    suppressMessages(ce(2024, "col", nivel = c("municipio", "sector"))),
    catalogos$municipios, by = c("E03", "E04")
  )
  expect_identical(nrow(nombres), 11L)

  # La edicion de 2019 termina cada fila con una coma de mas
  anteriores <- suppressMessages(ce(2004, tabla = "catalogos", scian = 2018))
  expect_identical(names(anteriores), names(catalogos))
  expect_identical(names(anteriores$municipios), c("ENTIDAD", "NOMBRE_ENTIDAD", "MUNICIPIO", "NOMBRE_MUNICIPIO"))
  expect_identical(anteriores$municipios$ENTIDAD[1:3], c(NA, "01", "01"))
  expect_identical(anteriores$municipios$MUNICIPIO[1:3], c(NA, NA, "001"))
})

test_that("ce() devuelve el diccionario, con una fila por columna de los datos", {
  ce_local()
  vigente <- suppressMessages(ce(2024, tabla = "diccionario"))
  expect_identical(names(vigente), c("COLUMNA", "DESCRIPCION", "TIPO_DATO", "LONGITUD", "CODIGO_VALIDO"))
  expect_setequal(vigente$COLUMNA, names(suppressMessages(ce(2024))))
  # Una descripcion con un salto de linea no parte la fila
  expect_match(vigente$DESCRIPCION[vigente$COLUMNA == "J300A"], "solo las del patr\u00f3n", fixed = TRUE)
  anterior <- suppressMessages(ce(2004, tabla = "diccionario", scian = 2018))
  expect_identical(anterior$COLUMNA, names(suppressMessages(ce(2004, scian = 2018))))
  expect_identical(attr(anterior, "fuente"), ce_archivos_url(2004, 2018, "00"))
})

test_that("los cat\u00e1logos y el diccionario no dependen de la entidad ni del nivel", {
  servidor <- ce_local()
  catalogos <- suppressMessages(ce(2024, tabla = "catalogos"))
  antes <- descargas_sig(servidor)$solicitudes
  # Se validan, pero no cambian el resultado ni lo que se descarga
  expect_identical(suppressMessages(ce(2024, "Jalisco", "catalogos", nivel = "municipio")), catalogos)
  expect_identical(suppressMessages(ce(2024, tabla = "catalogos", nivel = "municipio")), catalogos)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
  expect_error(ce(2024, "Jalizco", "catalogos"), "No se reconoce la entidad")
  # El mensaje de lo que ya se descargo
  expect_message(ce(2024, tabla = "catalogos"), "Usando la copia local de los cat\u00e1logos del censo de 2024.", fixed = TRUE)
  suppressMessages(ce(2024, tabla = "diccionario"))
  expect_message(ce(2024, tabla = "diccionario"), "Usando la copia local del diccionario del censo de 2024.", fixed = TRUE)
})

# Descargas --------------------------------------------------------------------------

test_that("si el servidor no atiende solicitudes parciales, ce() usa el zip completo", {
  servidor <- ce_local()
  parcial <- suppressMessages(ce(2004, "ags", scian = 2018))
  unlink(file.path(tempdir(), "importinegi", "ce"), recursive = TRUE)
  memoria_borrar()
  atender_rango(servidor, FALSE)
  mensajes <- capture_messages(completa <- ce(2004, "ags", scian = 2018, nivel = "todos"))
  expect_true(any(grepl("ce2004_ags_csv.zip", mensajes, fixed = TRUE)))
  expect_identical(completa, parcial)
  # El zip completo se conserva durante la sesion y sirve para lo demas
  expect_true(file.exists(file.path(tempdir(), "importinegi", "ce", "ce2004_ags_csv.zip")))
})

test_that("si falla una entidad, se conserva lo que ya se descarg\u00f3", {
  servidor <- ce_local()
  # Jalisco no esta en las muestras: el servidor responde como el INEGI cuando
  # un archivo no existe
  falla <- tryCatch(
    suppressMessages(ce(2024, c("ags", "Jalisco"), nivel = "sector")), error = conditionMessage
  )
  expect_match(falla, "conjunto_de_datos_ce_jal_2024_csv.zip", fixed = TRUE)
  expect_match(falla, "El archivo que ya se descarg\u00f3 se conserva durante esta sesi\u00f3n", fixed = TRUE)
  antes <- descargas_sig(servidor)$solicitudes
  expect_message(ce(2024, "ags", nivel = "sector"), "Usando la copia local")
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
  # Si falla la primera, no hay nada que conservar
  primera <- tryCatch(suppressMessages(ce(2024, "Jalisco", nivel = "sector")), error = conditionMessage)
  expect_no_match(primera, "se conserva", fixed = TRUE)
})

test_that("una copia da\u00f1ada no se queda en la carpeta de la sesi\u00f3n", {
  ce_local()
  suppressMessages(ce(2024, "ags"))
  copia <- ce_destino(ce_archivos_url(2024, 2023, "01"), "resultados")
  bytes <- readBin(copia, what = "raw", n = file.size(copia))
  # Mismo largo e indice, con el contenido alterado
  bytes[100:400] <- as.raw(0)
  writeBin(bytes, copia)
  expect_error(suppressWarnings(suppressMessages(ce(2024, "ags"))), "Intenta de nuevo", fixed = TRUE)
  expect_false(file.exists(copia))
  expect_identical(nrow(suppressMessages(ce(2024, "ags"))), 254L)
})

test_that("ce() avisa si el zip no tiene la estructura esperada o una cifra es texto", {
  fuente <- list(tipo = "local", nombre = "ce_raro.zip", ruta = muestra("muestra_dbf.zip"),
                 tamano = file.size(muestra("muestra_dbf.zip")))
  expect_error(ce_ubicar(fuente, "resultados"), "no se encontr\u00f3 \"resultados\"", fixed = TRUE)
  expect_error(ce_ubicar(fuente, "catalogos"), "\"actividades\", \"municipios\", \"estratos\"", fixed = TRUE)

  archivo <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("E03,UE,H001A", "01,10,20.5", "01,3,C"), archivo)
  expect_error(ce_leer(archivo, cifras = TRUE), "No se pudo leer la tabla", fixed = TRUE)
  # Las marcas del paquete si pasan a NA, tambien en las cifras
  writeLines(c("E03,UE,H001A", "01,10,NULL", "null,3,"), archivo)
  datos <- ce_leer(archivo, cifras = TRUE)
  expect_identical(datos$H001A, c(NA_real_, NA_real_))
  expect_identical(datos$E03, c("01", NA))
})

test_that("ce() no deja archivos fuera de la carpeta temporal ni cambia opciones", {
  ce_local()
  antes <- options()
  carpeta <- getwd()
  trabajo <- list.files(carpeta)
  suppressMessages(ce(2024, "ags", nivel = "sector"))
  expect_identical(options(), antes)
  expect_identical(list.files(carpeta), trabajo)
  # Con la copia local activada, el archivo se guarda en ella
  copia <- withr::local_tempdir()
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = copia)
  suppressMessages(ce(2024, "ags", nivel = "sector"))
  expect_identical(list.files(file.path(copia, "ce")), "conjunto_de_datos_ce_ags_2024_csv_resultados.zip")
})
