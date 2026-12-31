# ca(): Censo Agropecuario. Las muestras (data-raw/muestras_ca.R) tienen cifras inventadas con
# la forma de los archivos del INEGI: los datos abiertos de 2022 y de 2007 y los tabulados en
# Excel que ca() lee en lugar de ellos.

# Resultado de una llamada y sus mensajes, sin el salto de linea final.
con_mensajes <- function(llamada) {
  mensajes <- testthat::capture_messages(datos <- llamada)
  list(datos = datos, mensajes = sub("\n$", "", mensajes))
}
# Solo el resultado
callada <- function(...) suppressMessages(ca(...))

# Registro -------------------------------------------------------------------------

test_that("el registro tiene las tablas de las dos ediciones", {
  tablas <- ca_tablas()
  unicas <- unique(tablas[c("year", "tabla")])
  expect_identical(as.vector(table(unicas$year)), c(135L, 118L))
  # Cuatro cuadros de 2007 tienen dos archivos, primero el de entidades
  segundos <- duplicated(tablas[c("year", "tabla")])
  expect_identical(tablas$tabla[segundos], c("8", "9", "10", "80"))
  expect_true(all(grepl("municipio", tablas$niveles[segundos])))
  expect_true(all(startsWith(tablas$niveles[which(segundos) - 1], "nacional entidad ")))
  expect_false(any(grepl("municipio", tablas$niveles[which(segundos) - 1])))
  # Niveles, en su orden, con un solo desglose
  for (i in seq_len(nrow(tablas))) {
    niveles <- ca_niveles_de(tablas[i, ])
    expect_identical(paste(niveles, collapse = " "), tablas$niveles[i])
    expect_lte(length(setdiff(niveles, ca_area())), 1)
  }
  expect_true(all(tablas$total %in% c("", "no")))
  expect_true(all(nzchar(tablas$titulo) & nzchar(tablas$tema)))
  # Cada tabla sale de un CSV, de un tabulado o de los dos (tres de 2007)
  expect_true(all(nzchar(tablas$archivo) | nzchar(tablas$tabulado)))
  expect_identical(sum(nzchar(tablas$tabulado) & tablas$year == 2022), 13L)
  expect_identical(paste(tablas$tabla[nzchar(tablas$tabulado) & tablas$year == 2007], collapse = " "), "80 84 130")
  expect_identical(nzchar(tablas$archivo), nzchar(tablas$zip))
  de_excel <- nzchar(tablas$tabulado)
  for (columna in c("motivo", "columnas")) {
    expect_identical(nzchar(tablas[[columna]]), de_excel, info = columna)
  }
  expect_identical(!is.na(tablas$bytes), de_excel)
  expect_match(
    tablas$tabulado[de_excel], "^/contenidos/programas/(ca/2022|cagf/2007)/tabulados/[A-Za-z0-9_]+[.]xlsx?$"
  )
  # El zip de cada tabla esta en la lista de archivos
  zips <- unique(paste(tablas$year, tablas$zip)[nzchar(tablas$zip)])
  archivos <- ca_archivos()
  expect_setequal(setdiff(paste(archivos$year, basename(archivos$url)), zips), "2022 ca_2022_upaf_csv.zip")
  expect_identical(setdiff(zips, paste(archivos$year, basename(archivos$url))), character())
})

test_that("las claves de las tablas se reconocen como las escribe el INEGI", {
  tablas <- ca_tablas()
  solo_excel <- registro_tabla("ca_solo_excel")
  for (year in c(2007L, 2022L)) {
    claves <- unique(c(tablas$tabla[tablas$year == year], solo_excel$tabla[solo_excel$year == year]))
    expect_identical(ca_clave_tabla(claves, year), claves)
    expect_identical(ca_clave_tabla(toupper(claves), year), claves)
  }
  for (escrita in list("4", 4, "04", "ca2022_04", "CA 2022 04")) {
    expect_identical(ca_clave_tabla(escrita, 2022), "04")
  }
  expect_identical(ca_clave_tabla(c("Gan3", "gan 03", "GEN-00"), 2022), c("gan03", "gan03", "gen_00"))
  expect_identical(ca_clave_tabla(c("08A", "8 a", "008", "130"), 2007), c("8a", "8a", "8", "130"))
  # Ninguna tabla esta en las dos listas
  de_2022 <- tablas$tabla[tablas$year == 2022]
  expect_identical(intersect(de_2022, solo_excel$tabla[solo_excel$year == 2022]), character())
  expect_identical(nrow(solo_excel), 112L)
})

test_that("el paquete trae los municipios, el diccionario y las notas", {
  municipios <- ca_interno$municipios
  expect_identical(as.vector(table(municipios$year)), c(2455L, 2464L))
  expect_identical(anyDuplicated(municipios[c("year", "CVE_ENT", "CVE_MUN")]), 0L)
  expect_true(all(grepl("^[0-9]{2}$", municipios$CVE_ENT) & grepl("^[0-9]{3}$", municipios$CVE_MUN)))
  # En el orden de su clave: de eso depende que se distinga a los homonimos
  expect_false(is.unsorted(paste(municipios$year, municipios$CVE_ENT, municipios$CVE_MUN)))
  # Los nombres de 2007 no se repiten dentro de una entidad
  de_2007 <- ca_municipios(2007L)
  expect_identical(anyDuplicated(paste(de_2007$CVE_ENT, ca_comparable(de_2007$NOMBRE))), 0L)

  diccionario <- ca_interno$diccionario
  tablas <- ca_tablas()
  expect_identical(unique(diccionario$TABLA), tablas$tabla[tablas$year == 2022])
  expect_identical(anyDuplicated(diccionario[c("TABLA", "COLUMNA")]), 0L)
  expect_true(all(nzchar(diccionario$DESCRIPCION)))
  # La unidad es siempre la misma para una columna, y un porcentaje es de otra de su tabla
  unidades <- tapply(diccionario$UNIDAD, diccionario$COLUMNA, function(x) length(unique(x)))
  expect_true(all(unidades == 1))
  porcentaje <- grepl("^Porcentaje de ", diccionario$UNIDAD)
  base <- sub("^Porcentaje de ", "", diccionario$UNIDAD[porcentaje])
  expect_true(all(paste(diccionario$TABLA[porcentaje], base) %in% paste(diccionario$TABLA, diccionario$COLUMNA)))
  expect_setequal(
    unique(diccionario$UNIDAD[!porcentaje]),
    c("", "Hect\u00e1reas", "Toneladas", "Metros c\u00fabicos", "Litros", "Litros al d\u00eda", "Cabezas", "Pesos")
  )
  expect_identical(setdiff(ca_interno$notas$TABLA, diccionario$TABLA), character())
  # Son las notas del pie del tabulado, sin su titulo ni su fuente
  expect_true(all(grepl("^(Nota|NA:|[*]|[0-9]+ |El [0-9]+ de )", ca_interno$notas$NOTA)))
})

test_that("el diccionario describe las columnas que ca() lee de los tabulados", {
  tablas <- ca_tablas()
  tablas <- tablas[tablas$year == 2022 & nzchar(tablas$tabulado), ]
  diccionario <- ca(2022, tabla = "diccionario")
  for (i in seq_len(nrow(tablas))) {
    fila <- tablas[i, ]
    propias <- diccionario$COLUMNA[diccionario$TABLA == fila$tabla]
    expect_identical(
      setdiff(propias, c("CVE_ENT", "CVE_MUN")),
      c(strsplit(fila$identificacion, " ")[[1]], ca_columnas(fila)), info = fila$tabla
    )
  }
  # Los nombres tomados de otra tabla son de esa tabla, y los del paquete, de ninguna
  marcas <- strsplit(paste(tablas$columnas, collapse = " "), " ")[[1]]
  de_otra <- strsplit(marcas[grepl("@", marcas)], "@")
  expect_length(de_otra, 5)
  for (uno in de_otra) {
    expect_true(uno[1] %in% diccionario$COLUMNA[diccionario$TABLA == uno[2]], info = uno[1])
  }
  del_paquete <- sub("[*]$", "", marcas[endsWith(marcas, "*")])
  expect_length(del_paquete, 19)
  expect_identical(anyDuplicated(diccionario$COLUMNA[diccionario$COLUMNA %in% del_paquete]), 0L)
})

test_that("bases_importinegi() lista las dos ediciones", {
  bases <- bases_importinegi("ca")
  expect_identical(bases$year, c(2007L, 2022L))
  expect_identical(bases$base, c("resultados", "resultados"))
  expect_identical(
    bases$descripcion,
    c("Censo Agr\u00edcola, Ganadero y Forestal 2007 (135 tablas)", "Censo Agropecuario 2022 (118 tablas)")
  )
  expect_identical(bases$tablas, c(NA_character_, NA_character_))
  expect_identical(bases$cobertura, c("nacional", "nacional"))
  expect_identical(bases$formato, c("csv", "csv"))
  expect_identical(bases$tamano_mb, c(5.1, 12.6))
  expect_identical(bases_importinegi("CA()", 2022), bases[2, ], ignore_attr = TRUE)
})

# Validacion -----------------------------------------------------------------------

test_that("ca() valida el a\u00f1o", {
  expect_error(ca(), "Falta indicar el a\u00f1o en `year`")
  expect_error(ca(2020, tabla = "04"), "`year = 2020` no est\u00e1 disponible. A\u00f1os disponibles en ca\\(\\): 2007, 2022")
  expect_error(
    ca(1991, tabla = "1"),
    "`year = 1991` no est\u00e1 disponible. El INEGI no publica datos descargables del censo de 1991, solo publicaciones.",
    fixed = TRUE
  )
  expect_error(ca(c(2007, 2022), tabla = "1"), "un solo valor")
})

test_that("ca() pide la tabla y dice si se escribi\u00f3 en `estado`", {
  indice <- "El censo de 2022 tiene 118 tablas: ca(2022, tabla = \"indice\") da la clave y el contenido de cada una."
  sin_tabla <- function(...) tryCatch(ca(2022, ...), error = conditionMessage)
  expect_identical(sin_tabla(), paste("Falta indicar la tabla en `tabla`.", indice))
  expect_identical(sin_tabla(tabla = NULL), sin_tabla())
  expect_identical(sin_tabla(tabla = NA), sin_tabla())
  expect_identical(sin_tabla("Jalisco"), sin_tabla())
  expect_identical(
    sin_tabla("gan03"), paste(sin_tabla(), "Si \"gan03\" es la tabla, va en `tabla`: ca(2022, tabla = \"gan03\").")
  )
  expect_match(sin_tabla("\u00cdndice"), "Si \"\u00cdndice\" es la tabla, va en `tabla`", fixed = TRUE)
  expect_match(tryCatch(ca(2007, 133), error = conditionMessage), "ca(2007, tabla = \"133\")", fixed = TRUE)
})

test_that("ca() explica por qu\u00e9 no est\u00e1 una tabla", {
  indice <- "El censo de 2022 tiene 118 tablas: ca(2022, tabla = \"indice\") da la clave y el contenido de cada una."
  error <- function(...) tryCatch(ca(...), error = conditionMessage)
  expect_identical(
    error(2022, tabla = "133"),
    paste("`tabla = \"133\"` es del censo de 2007: las claves cambian de un censo a otro.", indice)
  )
  expect_match(error(2007, tabla = "gan03"), "es del censo de 2022: las claves cambian", fixed = TRUE)
  expect_identical(
    error(2022, tabla = "gen_00"),
    paste0(
      "El INEGI publica la tabla \"gen_00\" de 2022 solo en Excel, sin nombres de variable, y ca() no la descarga. ",
      "Est\u00e1 en los tabulados de https://www.inegi.org.mx/programas/ca/2022/."
    )
  )
  expect_identical(error(2022, tabla = "zzz"), paste("`tabla = \"zzz\"` no est\u00e1 en el censo de 2022.", indice))
  expect_identical(
    error(2022, tabla = c("04", "Municipio")),
    paste("`tabla = \"Municipio\"` no es una tabla. Si es el nivel, va en `nivel`: nivel = \"Municipio\".", indice)
  )
  expect_identical(
    error(2022, "04", "Jalisco"),
    paste("`tabla = \"Jalisco\"` no es una tabla. Si es la entidad, va en `estado`: estado = \"Jalisco\".", indice)
  )
  expect_identical(error(2022, tabla = c("04", "indice")), "`tabla = \"indice\"` se pide sola, sin otras tablas.")
  expect_match(error(2022, tabla = c("Diccionario", "04")), "`tabla = \"diccionario\"` se pide sola", fixed = TRUE)
})

test_that("ca() valida la entidad y reconoce un nivel o una tabla en su lugar", {
  error <- function(...) tryCatch(ca(...), error = conditionMessage)
  expect_identical(
    error(2022, "municipio", "04"),
    "`estado = \"municipio\"` no es una entidad. Si es el nivel, va en `nivel`: nivel = \"municipio\"."
  )
  expect_identical(
    error(2022, "gan03", "04"),
    "`estado = \"gan03\"` no es una entidad. Si es la tabla, va en `tabla`: ca(2022, tabla = \"gan03\")."
  )
  expect_match(error(2022, "Jalizco", "04"), "\u00bfQuisiste decir \"Jalisco\"?", fixed = TRUE)
  expect_match(error(2022, 33, "04"), "no es una clave de entidad v\u00e1lida", fixed = TRUE)
  propias <- ca_tablas()
  expect_null(ca_validar_estado("nacional", 2022L, propias))
  expect_identical(ca_validar_estado(c("Colima", 1), 2022L, propias), c("06", "01"))
})

test_that("ca() valida el nivel", {
  error <- function(...) tryCatch(ca(...), error = conditionMessage)
  opciones <- paste0(
    "Opciones: \"nacional\", \"entidad\", \"municipio\", \"cultivo\", \"unidad\", \"sexo\", \"especie\", \"producto\", ",
    "o \"todos\"."
  )
  expect_identical(
    error(2022, tabla = "04", nivel = "localidad"), paste("`nivel = \"localidad\"` no es una opci\u00f3n v\u00e1lida.", opciones)
  )
  expect_identical(
    error(2022, tabla = "04", nivel = 2), paste("`nivel` debe ser \"todos\" o uno o varios niveles.", opciones)
  )
  expect_identical(
    error(2022, tabla = "04", nivel = c("todos", "entidad")),
    paste("`nivel = \"todos\"` conserva todas las filas y se pide solo.", opciones)
  )
  expect_identical(
    error(2022, tabla = "02", nivel = "municipio"),
    "La tabla \"02\" no tiene el nivel \"municipio\". Los suyos son \"nacional\", \"entidad\"."
  )
  # Con varias tablas, dice en cual falta
  expect_match(error(2022, tabla = c("agr01", "04"), nivel = "cultivo"), "^La tabla \"04\" no tiene el nivel \"cultivo\"")
  expect_identical(
    error(2022, "Colima", "04", "nacional"),
    paste0(
      "`nivel = \"nacional\"` es el total del pa\u00eds y no se combina con una entidad en `estado`. ",
      "El total de la entidad se pide con nivel = \"entidad\"."
    )
  )
  # El nivel de los cuadros con dos archivos es el de los dos juntos
  expect_identical(
    error(2007, tabla = "8", nivel = "sexo"),
    paste(
      "La tabla \"8\" no tiene el nivel \"sexo\". Los suyos son \"nacional\", \"entidad\", \"municipio\",",
      "\"cultivo\"."
    )
  )
})

test_that("ca() no descarga nada si un argumento no es v\u00e1lido", {
  servidor <- ca_local()
  expect_error(ca(2020, tabla = "04"))
  expect_error(ca(2022))
  expect_error(ca(2022, tabla = "zzz"))
  expect_error(ca(2022, "Jalizco", "04"))
  expect_error(ca(2022, tabla = c("04", "02"), nivel = "municipio"))
  # Tampoco si falta el paquete que lee los tabulados
  local_mocked_bindings(requiere_paquete = function(paquete) detener("Falta ", paquete))
  expect_error(ca(2022, tabla = c("04", "mo01")), "Falta readxl")
  expect_identical(descargas_sig(servidor)$solicitudes, 0)
})

# Tablas que no se descargan ---------------------------------------------------------

test_that("`tabla = \"indice\"` lista las tablas, sin descargar nada", {
  servidor <- ca_local()
  expect_silent(indice <- ca(2022, tabla = "indice"))
  expect_identical(names(indice), c("TABLA", "CONTENIDO", "TEMA", "NIVELES"))
  expect_identical(nrow(indice), 118L)
  expect_true(all(vapply(indice, is.character, logical(1))))
  expect_identical(indice$NIVELES[indice$TABLA == "02"], "nacional, entidad")
  expect_identical(indice$NIVELES[indice$TABLA == "agr01"], "nacional, entidad, municipio, cultivo")
  # Uno por cuadro, aunque tenga dos archivos, con los niveles de los dos
  cuadros <- ca(2007, tabla = "\u00cdndice")
  expect_identical(nrow(cuadros), 135L)
  expect_identical(cuadros$NIVELES[cuadros$TABLA == "8"], "nacional, entidad, municipio, cultivo")
  expect_identical(cuadros$NIVELES[cuadros$TABLA == "8a"], "entidad, municipio, cultivo")
  # No depende de la entidad ni del nivel
  expect_identical(ca(2022, "Jalizco", "indice", "otro"), indice)
  expect_identical(descargas_sig(servidor)$solicitudes, 0)
})

test_that("`tabla = \"diccionario\"` describe las columnas de 2022", {
  expect_silent(diccionario <- ca(2022, tabla = "diccionario"))
  expect_identical(names(diccionario), c("TABLA", "COLUMNA", "DESCRIPCION", "UNIDAD"))
  expect_true(all(vapply(diccionario, is.character, logical(1))))
  expect_identical(attr(diccionario, "row.names"), seq_len(nrow(diccionario)))
  riego <- diccionario[diccionario$TABLA == "11" & diccionario$COLUMNA == "SUP_RIEGO", ]
  expect_identical(riego$UNIDAD, "Hect\u00e1reas")
  expect_error(
    ca(2007, tabla = "diccionario"),
    "El censo de 2007 no tiene diccionario: los nombres de sus columnas dicen qu\u00e9 contiene cada una.", fixed = TRUE
  )
})

# Edicion de 2022 ----------------------------------------------------------------------

test_that("ca() lee una tabla de 2022 y agrega las claves", {
  ca_local()
  leida <- con_mensajes(ca(2022, tabla = "04"))
  datos <- leida$datos
  expect_match(leida$mensajes[1], "^Descargando la tabla \"04\" del Censo Agropecuario 2022 \\([0-9]+ KB\\) \\.\\.\\.$")
  expect_identical(leida$mensajes[-1], c(
    "ca() agrega a la tabla \"04\" las columnas `CVE_ENT` y `CVE_MUN`, que el archivo del INEGI no trae.",
    paste0(
      "La tabla trae totales y detalle: sumar una columna completa cuenta varias veces las mismas unidades. ",
      "Elige las filas con `nivel`: \"nacional\", \"entidad\", \"municipio\"."
    )
  ))
  expect_identical(class(datos), "data.frame")
  expect_identical(attr(datos, "row.names"), seq_len(14))
  expect_identical(names(datos)[1:6], c("CVE_ENT", "CVE_MUN", "ENT_FED", "NOM_MUN", "DESCRIPCION", "UP_TOTAL"))
  # Las claves son texto y las cifras, numeros
  expect_true(all(vapply(datos[1:5], is.character, logical(1))) && all(vapply(datos[-(1:5)], is.double, logical(1))))
  expect_identical(datos$CVE_ENT, rep(c("00", "01", "06", "20"), c(1, 4, 4, 5)))
  expect_identical(datos$CVE_MUN[1:5], c("000", "000", "001", "002", "003"))
  expect_identical(datos$UP_TOTAL[1:3], c(1260, 520, 120))
  expect_identical(datos$SUP_TOTAL[1], 9138.15)
  # Un asterisco es un dato reservado
  expect_identical(datos$CVE_MUN[is.na(datos$UP_SINTERR)], "209")
  # Los nombres no conservan los espacios con que los sangra el INEGI
  expect_identical(callada(2022, tabla = "11")$ENTIDAD[2:3], c("Aguascalientes", "Aguascalientes"))
  expect_match(attr(datos, "fuente"), "/contenidos/programas/ca/2022/datosabiertos/ca_2022_upagro_csv[.]zip$")
  # Las notas del tabulado, que los datos abiertos no traen
  expect_identical(attr(datos, "nota"), ca_notas(2022L, "04"))
  expect_gt(length(attr(datos, "nota")), 0)
})

test_that("la clave del municipio sale de la columna, del nombre o de la lista", {
  ca_local()
  pegada <- callada(2022, tabla = "04")
  por_nombre <- callada(2022, tabla = "11")
  # Oaxaca tiene dos San Juan Mixtepec y dos San Pedro Mixtepec
  expect_identical(pegada$CVE_MUN[11:14], c("208", "209", "318", "319"))
  expect_identical(por_nombre$NOM_MUN[11:14], rep(c("San Juan Mixtepec", "San Pedro Mixtepec"), each = 2))
  comunes <- c("CVE_ENT", "CVE_MUN", "UP_TOTAL")
  expect_identical(por_nombre[comunes], pegada[comunes], ignore_attr = TRUE)
  # Con varias filas por municipio
  por_sexo <- callada(2022, tabla = "soc01")
  expect_identical(por_sexo$CVE_MUN, rep(pegada$CVE_MUN, each = 3))
  expect_identical(callada(2022, tabla = "agr01")$CVE_MUN, rep(pegada$CVE_MUN, each = 5))
  # Si la tabla trae una de las dos, solo se agrega la otra
  con_clave <- con_mensajes(ca(2022, tabla = "maq05", nivel = "todos"))
  expect_identical(
    con_clave$mensajes[2], "ca() agrega a la tabla \"maq05\" la columna `CVE_ENT`, que el archivo del INEGI no trae."
  )
  expect_identical(names(con_clave$datos)[1:6], c("CVE_ENT", "NOMBRE", "NOM_MUN", "ENTIDAD", "E03", "CVE_MUN"))
  expect_identical(con_clave$datos$CVE_ENT, con_clave$datos$E03)
  # Y si trae las dos, ninguna
  completa <- con_mensajes(ca(2022, tabla = "gan02", nivel = "entidad"))
  expect_false(any(grepl("agrega", completa$mensajes)))
})

test_that("un municipio que no se puede identificar queda sin clave", {
  municipios <- ca_municipios(2022L)
  datos <- data.frame(
    NOMBRE = "20 OAX", NOM_MUN = c(NA, "Oaxaca de Ju\u00e1rez", "San Juan Mixtepec", "Otro"), stringsAsFactors = FALSE
  )
  # Falta uno de los dos San Juan Mixtepec: no se sabe cual es el que esta
  expect_identical(ca_clave_municipio(datos, rep("20", 4), "", municipios), c("000", "067", NA, NA))
  # Los tabulados escriben el distrito
  datos$NOM_MUN <- c(NA, "Oaxaca de Ju\u00e1rez", "San Juan Mixtepec - Dist. 08", "San Juan Mixtepec - Dist. 26")
  expect_identical(ca_clave_municipio(datos, rep("20", 4), "", municipios), c("000", "067", "208", "209"))
})

test_that("ca() lee los tabulados en Excel de 2022", {
  testthat::skip_if_not_installed("readxl")
  ca_local()
  leida <- con_mensajes(ca(2022, tabla = "mo01"))
  expect_identical(leida$mensajes[2:3], c(
    paste(
      "La tabla \"mo01\" se lee del tabulado en Excel: el INEGI la corrigi\u00f3 ah\u00ed el 17 de julio de 2024 y no en los",
      "datos abiertos."
    ),
    paste(
      "El INEGI no da nombre de variable a algunas columnas de la tabla \"mo01\". ca() las llama `UP_PERMAN`,",
      "`UP_PERMAN_HOM` y `UP_PERMAN_MUJ`. El diccionario dice qu\u00e9 es cada una: ca(2022, tabla = \"diccionario\")."
    )
  ))
  datos <- leida$datos
  expect_identical(ncol(datos), 33L)
  expect_identical(
    names(datos)[c(1:6, 33)],
    c("CVE_ENT", "CVE_MUN", "ENT_FED", "MUNICIPIO", "NOMBRE", "UP_TOTAL", "MO_JORNAL_MUJ")
  )
  expect_identical(datos$CVE_MUN, callada(2022, tabla = "04")$CVE_MUN)
  expect_identical(datos$UP_TOTAL[1:2], c(1260, 520) * 28)
  expect_identical(datos$MO_JORNAL_MUJ[1:2], c(1260, 520))
  # Las notas no quedan entre los datos
  expect_identical(nrow(datos), 14L)
  expect_match(attr(datos, "fuente"), "/contenidos/programas/ca/2022/tabulados/ca2022_mo01[.]xlsx$")

  # Las columnas que el INEGI nombra en otra tabla llevan ese nombre
  plantas <- con_mensajes(ca(2022, tabla = "agr24", nivel = c("entidad", "cultivo")))
  expect_true(paste(
    "El INEGI no da nombre de variable a algunas columnas de la tabla \"agr24\". ca() las llama `PLAN_AGPR_CUL`,",
    "`FLOR_AGPR_CUL`, `PIEZ_AGPR_CUL`, `PLAN_VENTA_CUL`, `FLOR_VENTA_CUL`, `PIEZ_VENTA_CUL` y, como en la tabla",
    "\"agr07\", `TON_VENTA_CUL`. El diccionario dice qu\u00e9 es cada una: ca(2022, tabla = \"diccionario\")."
  ) %in% plantas$mensajes)
  expect_identical(plantas$datos$CULTIVO, rep(c("Chile", "Jitomate"), 3))
  expect_identical(plantas$datos$TON_AGPR_CUL[1], 520)
  aves <- con_mensajes(ca(2022, tabla = "gan40", nivel = "entidad"))
  expect_match(aves$mensajes, "trae, por error, una copia de la tabla \"gan35\".", fixed = TRUE, all = FALSE)
  expect_match(
    aves$mensajes, "y, como en la tabla \"gan41\", `UP_TOTAL`, `UP_GANADO`, `UP_AVES` y `PR_UP_AV_TINCL`.",
    fixed = TRUE, all = FALSE
  )
  # La entidad sale del nombre cuando no hay clave
  expect_identical(aves$datos$CVE_ENT, c("01", "06", "20"))
  # Si el INEGI le da nombre a todas, no hay aviso
  expect_false(any(grepl("no da nombre", con_mensajes(ca(2022, tabla = "for26"))$mensajes)))
})

test_that("un tabulado con otro encabezado es un error, y no se conserva", {
  testthat::skip_if_not_installed("readxl")
  ca_local()
  fila <- ca_tablas()
  fila <- fila[fila$tabla == "mo01" & fila$year == 2022, ]
  fila$columnas <- sub(" MO_JORNAL_MUJ$", "", fila$columnas)
  partes <- suppressMessages(ca_descargar(fila, "la tabla", NULL))
  expect_true(file.exists(partes$excel$local))
  expect_error(ca_leer(fila, partes), paste0(
    "No se pudo leer la tabla \"mo01\" de 2022: el encabezado del tabulado ca2022_mo01.xlsx no es el esperado. ",
    "Es posible que el INEGI haya cambiado el archivo; puedes reportarlo en"
  ), fixed = TRUE)
  expect_false(file.exists(partes$excel$local))
})

test_that("un valor que no es un n\u00famero se devuelve como NA, con una advertencia", {
  datos <- data.frame(A = c("1.5", "*", "C", " ", "NA", "2 340.5", NA), B = c("3", "x", "y", "4", "5", "6", "7"))
  expect_warning(
    numeros <- ca_numeros(datos, c("A", "B")),
    "La columna `B` tiene 2 valores que no son n\u00fameros (por ejemplo, \"x\"): se devuelven como NA.", fixed = TRUE
  )
  expect_identical(numeros$A, c(1.5, NA, NA, NA, NA, 2340.5, NA))
  expect_identical(numeros$B, c(3, NA, NA, 4, 5, 6, 7))
  datos$B[3] <- "8"
  expect_warning(
    ca_numeros(datos, "B"), "tiene 1 valor que no es un n\u00famero (por ejemplo, \"x\"): se devuelve como NA.", fixed = TRUE
  )
})

# Edicion de 2007 ----------------------------------------------------------------------

test_that("ca() convierte los cuadros de 2007 en tablas", {
  ca_local()
  leida <- con_mensajes(ca(2007, tabla = 1))
  expect_match(
    leida$mensajes[1], "^Descargando la tabla \"1\" del Censo Agr\u00edcola, Ganadero y Forestal 2007 \\([0-9]+ KB\\) [.]{3}$"
  )
  expect_identical(leida$mensajes[2], paste0(
    "El INEGI publica los cuadros de 2007 como reportes. ca() quita del cuadro \"1\" el t\u00edtulo y las notas ",
    "(las notas quedan en el atributo \"nota\") y agrega las claves `CVE_ENT` y `CVE_MUN`."
  ))
  datos <- leida$datos
  expect_identical(names(datos), c(
    "CVE_ENT", "CVE_MUN", "ENTIDAD_Y_MUNICIPIO", "UNIDADES_DE_PRODUCCION_A", "SUPERFICIE_TOTAL_(HECTAREAS)"
  ))
  # Morelos es un municipio de Michoacan y, despues, la entidad
  expect_identical(datos$CVE_ENT, rep(c("00", "01", "16", "17", "20"), c(1, 3, 3, 3, 3)))
  expect_identical(
    datos$CVE_MUN, c("000", "000", "001", "004", "000", "053", "054", "000", "001", "002", "000", "208", "209")
  )
  expect_identical(datos$ENTIDAD_Y_MUNICIPIO[7:8], c("Morelos", "Morelos"))
  expect_identical(datos$UNIDADES_DE_PRODUCCION_A[1:3], c(580, 100, 40))
  expect_length(attr(datos, "nota"), 2)
  expect_match(attr(datos, "nota")[1], "^Nota: a Incluye")
  # La clave se puede escribir como numero o como el archivo del INEGI
  expect_identical(callada(2007, tabla = "01"), datos)
})

test_that("en los cuadros de 2007 por cultivo, el t\u00edtulo pasa a una columna", {
  ca_local()
  municipal <- con_mensajes(ca(2007, tabla = "8", nivel = "todos"))
  expect_match(municipal$mensajes, "pone el cultivo en la columna `CULTIVO` y agrega las claves", fixed = TRUE, all = FALSE)
  datos <- municipal$datos
  # El INEGI los escribe de varias maneras: "algodon", "Avena_Forrajera"
  expect_identical(unique(datos$CULTIVO), c("Algodon", "Avena forrajera"))
  expect_identical(nrow(datos), 24L)
  expect_identical(datos$CVE_ENT[c(1, 13)], c("01", "01"))
  # El archivo de entidades trae el total del país
  estatal <- con_mensajes(ca(2007, tabla = "8", nivel = "nacional"))
  expect_identical(estatal$datos$CVE_ENT, c("00", "00"))
  expect_identical(estatal$datos$CULTIVO, c("Algodon", "Avena forrajera"))
  expect_identical(estatal$datos$UNIDADES_DE_PRODUCCION, c(580, 290))
  expect_identical(ca_cultivo(c("TOMATE_ROJO", "\u00d1ame", "\u00d1AME")), c("Tomate rojo", "\u00d1ame", "\u00d1ame"))
})

test_that("los cuadros de 2007 con datos mal toman las cifras del tabulado", {
  testthat::skip_if_not_installed("readxl")
  ca_local()
  # Al 84 por municipio le falta la primera columna
  leida <- con_mensajes(ca(2007, tabla = 84, nivel = "entidad"))
  expect_identical(leida$mensajes[2], paste(
    "El cuadro \"84\" se lee del tabulado en Excel: el archivo de datos abiertos no trae la primera columna, las",
    "unidades de producci\u00f3n."
  ))
  expect_identical(
    names(leida$datos)[3:5], c("ENTIDAD_Y_MUNICIPIO", "UNIDADES_DE_PRODUCCION_A_B", "ESPECIE_UTILIZADA_PINO")
  )
  expect_identical(leida$datos$UNIDADES_DE_PRODUCCION_A_B, c(100, 120, 200, 160))
  # Los nombres son los del CSV, no los del tabulado, que van en mayusculas
  expect_identical(leida$datos$ENTIDAD_Y_MUNICIPIO[2], "Michoacan de Ocampo")
  expect_match(attr(leida$datos, "fuente"), "cagf2007_csv[.]zip$|Tabulado_Mpio_VIII_CAGyF_84[.]xls$")
  expect_length(attr(leida$datos, "fuente"), 2)

  # El 80 por entidad tiene ademas dos nombres mal
  ganado <- con_mensajes(ca(2007, tabla = 80, nivel = "entidad"))
  expect_match(ganado$mensajes, "no trae la cantidad vendida de ganado mular.", fixed = TRUE, all = FALSE)
  expect_true("La tabla \"80\" no trae el total por producto: sale desglosada." %in% ganado$mensajes)
  expect_identical(ganado$datos$PRODUCTO, rep(c("Ganado bovino", "Aves de corral"), each = 4))
  expect_identical(ganado$datos$CVE_ENT, rep(c("01", "16", "17", "20"), 2))
  expect_identical(ganado$datos$PRINCIPAL_PRODUCTO_ENTIDAD_FEDERATIVA[c(3, 7)], c("Morelos", "Morelos"))
  expect_false(anyNA(ganado$datos[["CANTIDAD_VENDIDA_(TONELADAS)"]]))
  # Una cifra con un espacio en los miles
  pais <- callada(2007, tabla = 80, nivel = "nacional")
  expect_identical(pais$UNIDADES_DE_PRODUCCION_A, c(1740, 580))
  expect_identical(pais[["CANTIDAD_VENDIDA_(TONELADAS)"]][1], 96384.78)

  # Por municipio se lee del CSV, y falta una parte
  municipal <- con_mensajes(ca(2007, tabla = 80, nivel = "municipio"))
  expect_true(paste(
    "Al cuadro \"80\" por municipio le faltan filas: trae 132 de municipios y los tabulados por entidad suman 519.",
    "Est\u00e1n en https://www.inegi.org.mx/programas/cagf/2007/."
  ) %in% municipal$mensajes)
  expect_false(any(grepl("tabulado en Excel", municipal$mensajes)))
})

test_that("un cuadro de 2007 con otra forma es un error", {
  fila <- ca_tablas()
  fila <- fila[fila$tabla == "84" & fila$year == 2007, ]
  cuerpo <- data.frame(AREA = c("Estados Unidos Mexicanos", "Aguascalientes"), A = c("1", "2"))
  tabulado <- data.frame(V1 = c("X", "Y"), V2 = "1", V3 = "1", V4 = "1", V5 = "1", V6 = "1")
  expect_identical(names(ca_cambiar_cifras(cuerpo, tabulado, fila)), c("AREA", ca_columnas(fila)))
  expect_error(
    ca_cambiar_cifras(cuerpo, tabulado[1, ], fila), "el tabulado tiene 6 columnas y 1 filas, y se esperaban 6 y 2",
    fixed = TRUE
  )
  expect_error(ca_ubicar_2007("Atlantida", FALSE, TRUE), "no se reconoce el \u00e1rea \"Atlantida\"", fixed = TRUE)
  sin_encabezado <- withr::local_tempfile(lines = c("INEGI,,", "a,b,c"))
  expect_error(ca_leer_reporte(sin_encabezado), "no se encontr\u00f3 el encabezado del cuadro")
})

# Entidades y niveles ---------------------------------------------------------------------

test_that("`estado` conserva las filas de las entidades", {
  servidor <- ca_local()
  leida <- con_mensajes(ca(2022, c("Colima", "ags"), "11"))
  expect_match(leida$mensajes[1], paste(
    "^El INEGI publica la tabla \"11\" del Censo Agropecuario 2022 en un solo archivo nacional: se descarga ese",
    "archivo \\([0-9]+ KB\\) y se conservan las filas de Colima, Aguascalientes[.]$"
  ))
  # En el orden del archivo
  expect_identical(leida$datos$CVE_ENT, rep(c("01", "06"), each = 4))
  expect_identical(attr(leida$datos, "row.names"), 1:8)
  # El aviso de los totales no ofrece el del pais
  expect_match(leida$mensajes, "Elige las filas con `nivel`: \"entidad\", \"municipio\".", fixed = TRUE, all = FALSE)

  antes <- descargas_sig(servidor)$solicitudes
  otra <- con_mensajes(ca(2022, "Oaxaca", "11", "municipio"))
  expect_identical(otra$mensajes[1], "Usando la copia local de la tabla \"11\" del Censo Agropecuario 2022.")
  expect_identical(otra$datos$CVE_MUN, c("208", "209", "318", "319"))
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
  # "nacional" es lo mismo que no indicar entidad
  expect_identical(callada(2022, "nacional", "11"), callada(2022, tabla = "11"))
  # Una entidad que la tabla no trae
  ausente <- con_mensajes(ca(2007, c("Colima", "Coahuila"), "8a"))
  expect_true("La tabla \"8a\" no trae datos de Colima." %in% ausente$mensajes)
  expect_identical(unique(ausente$datos$CVE_ENT), "05")
  vacia <- con_mensajes(ca(2007, c("Colima", "Jalisco"), "8a"))
  expect_true("La tabla \"8a\" no trae datos de Colima y Jalisco." %in% vacia$mensajes)
  # Antes del sonido i se escribe "e"
  vacia <- con_mensajes(ca(2007, c("Colima", "Hidalgo"), "8a"))
  expect_true("La tabla \"8a\" no trae datos de Colima e Hidalgo." %in% vacia$mensajes)
  expect_identical(nrow(vacia$datos), 0L)
})

test_that("las tablas de todo el pa\u00eds se devuelven completas", {
  testthat::skip_if_not_installed("readxl")
  ca_local()
  leida <- con_mensajes(ca(2022, "Colima", "for26"))
  expect_match(leida$mensajes[1], "^Descargando la tabla \"for26\"")
  expect_identical(leida$mensajes[2], "La tabla \"for26\" solo trae datos de todo el pa\u00eds: se devuelve completa.")
  expect_identical(nrow(leida$datos), 3L)
  # No tiene totales y detalle que mezclar
  expect_false(any(grepl("sumar una columna", leida$mensajes)))
  # Con `nivel`, sin la fila que es solo un titulo
  especies <- callada(2022, tabla = "for26", nivel = "especie")
  expect_identical(especies$ENT_FED, c("Pino (Pinus spp)", "Otras especies forestales"))
  expect_identical(names(callada(2022, tabla = "00")), c("CONCEPTO", "A", "B", "C"))
  expect_identical(callada(2022, "Colima", "00", "nacional")$A, c(1500, 1260))
  expect_error(ca(2022, "Colima", c("00", "04"), "nacional"), "no se combina con una entidad")
})

test_that("`nivel` elige las filas, y lo que no se nombra sale en su total", {
  ca_local()
  sumas <- function(tabla, columna, nivel, ...) sum(callada(2022, tabla = tabla, nivel = nivel, ...)[[columna]])
  for (nivel in ca_area()) {
    expect_identical(sumas("04", "UP_TOTAL", nivel), 1260, info = nivel)
    expect_identical(sumas("gan02", "BOV_EX_TOT", nivel), 1260 * 9, info = nivel)
    expect_identical(sumas("gan02", "BOV_EX_TOT", c(nivel, "unidad")), 1260 * 9, info = nivel)
    expect_identical(sumas("soc01", "UP_PERS_FISIC", c(nivel, "sexo")), 1260, info = nivel)
    expect_identical(sumas("agr01", "UP_TOTAL", nivel), 1260, info = nivel)
    # Los titulos de los cultivos anuales y perennes no son un cultivo
    cultivos <- callada(2022, tabla = "agr01", nivel = c(nivel, "cultivo"))
    expect_setequal(cultivos$CULTIVO, c("Ma\u00edz grano blanco", "Agave"))
    expect_identical(sum(cultivos$TON_AGCA), 1260 * 8, info = nivel)
  }
  # Sin area, el total del pais o el de la entidad
  expect_identical(callada(2022, tabla = "soc01", nivel = "sexo")$ESTRATO, c("Hombres", "Mujeres"))
  expect_identical(callada(2022, "Colima", "soc01", "sexo")$UP_PERS_FISIC, c(280, 0) * 0.8 + c(0, 56))
  # Los niveles de area se juntan, y el orden y la escritura no importan
  dos <- callada(2022, tabla = "04", nivel = c("Municipio", "ENTIDAD"))
  expect_identical(dos$CVE_ENT, rep(c("01", "06", "20"), c(4, 4, 5)))
  expect_identical(attr(dos, "row.names"), seq_len(13))
  # "todos" es todas las filas, sin el aviso de los totales
  todas <- con_mensajes(ca(2022, tabla = "04", nivel = "todos"))
  expect_identical(todas$datos, callada(2022, tabla = "04"))
  expect_false(any(grepl("sumar una columna", todas$mensajes)))
})

test_that("una tabla sin total sale desglosada, y ca() lo dice", {
  ca_local()
  agaves <- con_mensajes(ca(2022, tabla = "agr06", nivel = "entidad"))
  expect_true("La tabla \"agr06\" no trae el total por cultivo: sale desglosada." %in% agaves$mensajes)
  expect_identical(agaves$datos$CULTIVO, rep("Agave", 3))
  # Si se nombra el desglose, no hace falta decirlo
  pedida <- con_mensajes(ca(2022, tabla = "agr06", nivel = c("entidad", "cultivo")))
  expect_identical(pedida$datos, agaves$datos)
  expect_false(any(grepl("no trae el total", pedida$mensajes)))
  expect_false(any(grepl("no trae el total", con_mensajes(ca(2022, tabla = "agr06"))$mensajes)))
})

test_that("los cuadros de 2007 con dos archivos eligen el que tiene lo que se pide", {
  propias <- ca_tablas()
  propias <- propias[propias$year == 2007 & propias$tabla == "8", ]
  elegido <- function(nivel, claves = NULL) {
    if (grepl("_estatal/", ca_elegir_archivo(propias, nivel, claves)$archivo)) "entidad" else "municipio"
  }
  expect_identical(elegido(NULL), "municipio")
  expect_identical(elegido("todos"), "municipio")
  for (nivel in list("nacional", "entidad", "cultivo", c("nacional", "entidad"), c("entidad", "cultivo"))) {
    expect_identical(elegido(nivel), "entidad", info = paste(nivel, collapse = " "))
  }
  expect_identical(elegido("cultivo", "06"), "entidad")
  for (nivel in list("municipio", c("municipio", "cultivo"), c("entidad", "municipio"))) {
    expect_identical(elegido(nivel), "municipio", info = paste(nivel, collapse = " "))
  }
  # El de municipios no trae al pais
  ca_local()
  junta <- con_mensajes(ca(2007, tabla = "8", nivel = c("nacional", "municipio")))
  expect_true(
    "El cuadro \"8\" por municipio no trae el total del pa\u00eds: p\u00eddelo aparte, con nivel = \"nacional\"." %in% junta$mensajes
  )
  expect_true(all(junta$datos$CVE_MUN != "000"))
})

# Avisos -----------------------------------------------------------------------------------

test_that("ca() avisa de lo que puede cambiar un resultado, solo si viene al caso", {
  ca_local()
  aviso <- function(texto, ...) any(grepl(texto, con_mensajes(ca(...))$mensajes, fixed = TRUE))
  aves <- paste0(
    "En los municipios de la tabla \"gan02\", no uses `EXIST_AVES_UO` (aves): el INEGI capt\u00f3 por entidad a los grandes ",
    "productores av\u00edcolas, y en sus tabulados marca ese dato como \u00abno aplica\u00bb."
  )
  expect_true(aviso(aves, 2022, tabla = "gan02"))
  expect_true(aviso(aves, 2022, "Colima", "gan02", "municipio"))
  expect_false(aviso("aves", 2022, tabla = "gan02", nivel = "entidad"))
  sexo <- "En las filas de hombres y de mujeres de la tabla \"soc01\", el 0 de `UP_TOTAL` significa que no aplica."
  expect_true(aviso(sexo, 2022, tabla = "soc01", nivel = c("entidad", "sexo")))
  expect_false(aviso("no aplica", 2022, tabla = "soc01", nivel = "entidad"))
  especie <- "En las filas sin especie de la tabla \"for17\", el 0 no es un total: el tabulado las deja vac\u00edas."
  expect_true(aviso(especie, 2022, tabla = "for17"))
  expect_false(aviso("no es un total", 2022, tabla = "for17", nivel = "entidad"))

  # Los cuadros de cultivos de 2007 por municipio
  principales <- function(cuadro) {
    paste0(
      "Por municipio, el cuadro \"", cuadro, "\" solo nombra los cultivos principales de cada entidad y junta los dem\u00e1s ",
      "en \"Otros cultivos\"."
    )
  }
  algodon <- paste(
    principales("8"), "Ah\u00ed cuenta casi todo el algod\u00f3n de Baja California y de Coahuila: el cuadro \"8a\" lo trae",
    "aparte. Por entidad, el cuadro \"8\" s\u00ed lo nombra."
  )
  expect_true(algodon %in% con_mensajes(ca(2007, tabla = "8", nivel = "municipio"))$mensajes)
  expect_true(principales("8") %in% con_mensajes(ca(2007, "Oaxaca", "8", "municipio"))$mensajes)
  expect_false(aviso("Otros cultivos", 2007, tabla = "8", nivel = "entidad"))
  # Del 9 y del 10 no hay muestra
  limon <- paste(
    principales("10"), "Ah\u00ed cuenta el lim\u00f3n agrio, que es casi todo el lim\u00f3n, y algunos pastos cultivados: el cuadro",
    "\"10a\" los trae aparte, para algunas entidades. Por entidad, el cuadro \"10\" s\u00ed los nombra."
  )
  mensaje <- function(...) sub("\n$", "", testthat::capture_messages(ca_avisar_2007(...)))
  expect_identical(mensaje("10", NULL), limon)
  expect_identical(mensaje("10", c("09", "06")), limon)
  expect_identical(mensaje("10", c("03", "09", "29")), principales("10"))
  expect_identical(mensaje("9", NULL), principales("9"))
  expect_identical(mensaje("8", c("06", "05")), algodon)
  expect_identical(mensaje("8", "06"), principales("8"))
  expect_silent(ca_avisar_2007("8a", NULL))
})

# Descarga ------------------------------------------------------------------------------------

test_that("ca() descarga solo la tabla pedida, y una vez por sesi\u00f3n", {
  servidor <- ca_local()
  callada(2022, tabla = "11")
  enviados <- descargas_sig(servidor)
  # El final del zip, con su indice, y el tramo de la tabla
  expect_lte(enviados$solicitudes, 3)
  expect_lt(enviados$bytes, 0.6 * file.size(muestra("ca/ca_2022_upagro_csv.zip")))
  carpeta <- file.path(tempdir(), "importinegi", "ca")
  expect_identical(list.files(carpeta), "ca2022_11.zip")
  # Otra tabla del mismo zip: solo su tramo
  callada(2022, tabla = "agr06")
  expect_lte(descargas_sig(servidor)$solicitudes - enviados$solicitudes, 2)
  expect_setequal(list.files(carpeta), c("ca2022_11.zip", "ca2022_agr06.zip"))
  # Con la copia local, los archivos quedan en la carpeta del usuario. El cuadro 84 se lee
  # del tabulado en Excel
  testthat::skip_if_not_installed("readxl")
  withr::local_options(importinegi.cache = TRUE)
  withr::local_envvar(R_USER_CACHE_DIR = withr::local_tempdir())
  callada(2007, tabla = 84)
  guardados <- list.files(file.path(inegi_cache_dir(), "ca"))
  expect_setequal(guardados, c("cag_2007_84.zip", "Tabulado_Mpio_VIII_CAGyF_84.xls"))
  antes <- descargas_sig(servidor)$solicitudes
  expect_message(ca(2007, tabla = 84), "Usando la copia local de la tabla \"84\" del Censo Agr\u00edcola", fixed = TRUE)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
})

test_that("ca() descarga varias tablas y conserva lo que ya baj\u00f3 si falla una", {
  ca_local()
  varias <- con_mensajes(ca(2022, tabla = c("04", "gan02", "4"), nivel = "entidad"))
  expect_type(varias$datos, "list")
  expect_identical(names(varias$datos), c("04", "gan02"))
  expect_identical(varias$datos[["04"]], callada(2022, tabla = "04", nivel = "entidad"), ignore_attr = "fuente")
  expect_length(attr(varias$datos, "fuente"), 1)
  expect_null(attr(varias$datos[["04"]], "fuente"))
  mezcla <- con_mensajes(ca(2022, tabla = c("04", "02")))
  expect_match(mezcla$mensajes, "Las tablas traen totales y detalle", fixed = TRUE, all = FALSE)

  # La "12" existe en el registro y no en la muestra
  error <- function(...) tryCatch(callada(...), error = conditionMessage)
  sola <- error(2022, tabla = "12")
  expect_match(
    sola, "El archivo ca_2022_upagro_csv.zip no tiene la estructura esperada: no se encontr\u00f3 ca2022_12.csv.", fixed = TRUE
  )
  expect_identical(error(2022, tabla = c("04", "12")), paste(sola, aviso_reintento(1)))
})

test_that("ca() funciona si el servidor no atiende las solicitudes parciales", {
  servidor <- ca_local()
  atender_rango(servidor, FALSE)
  leida <- con_mensajes(ca(2022, tabla = "04", nivel = "nacional"))
  expect_match(leida$mensajes[1], "no acept\u00f3 la descarga parcial de ca_2022_upagro_csv.zip", fixed = TRUE)
  expect_identical(leida$datos$UP_TOTAL, 1260)
  # El zip completo sirve para las demas tablas
  antes <- descargas_sig(servidor)$solicitudes
  expect_message(ca(2022, tabla = "11"), "Usando la copia local de ca_2022_upagro_csv.zip", fixed = TRUE)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
})

test_that("un archivo que el INEGI ya no publica es un error claro", {
  testthat::skip_if_not_installed("readxl")
  ca_local()
  # El sitio responde con una pagina y el codigo 200
  expect_error(ca(2022, tabla = "agr00"), "ca2022_agr00[.]xlsx")
  expect_error(ca(2007, tabla = "130"), "no se encontr\u00f3 cag_2007_130.csv", fixed = TRUE)
  expect_false(any(grepl("agr00|130", list.files(file.path(tempdir(), "importinegi", "ca")))))
})

test_that("una copia da\u00f1ada se descarta", {
  ca_local()
  callada(2022, tabla = "04")
  local <- file.path(tempdir(), "importinegi", "ca", "ca2022_04.zip")
  bytes <- readBin(local, "raw", file.size(local))
  # Un zip con el indice completo y los datos mal
  bytes[60:120] <- as.raw(0)
  writeBin(bytes, local)
  expect_error(suppressMessages(ca(2022, tabla = "04")), "La descarga lleg\u00f3 incompleta o da\u00f1ada .* Intenta de nuevo.")
  expect_identical(nrow(callada(2022, tabla = "04")), 14L)
})
