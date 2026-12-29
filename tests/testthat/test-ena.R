# ena(): Encuesta Nacional Agropecuaria. Las muestras (data-raw/muestras_ena.R) tienen cifras
# inventadas con la forma de los archivos del INEGI: los datos abiertos de las cinco ediciones y
# los tabulados en Excel de donde ena() toma la precision de las cifras.

# Resultado de una llamada y sus mensajes, sin el salto de linea final.
con_mensajes <- function(llamada) {
  mensajes <- testthat::capture_messages(datos <- llamada)
  list(datos = datos, mensajes = sub("\n$", "", mensajes))
}
# Solo el resultado
callada <- function(...) suppressMessages(ena(...))
# Solo el error, sin descargar nada
error <- function(...) tryCatch(ena(...), error = conditionMessage)

# Registro -------------------------------------------------------------------------

test_that("el registro tiene las tablas de las cinco ediciones", {
  tablas <- ena_tablas()
  expect_identical(c(table(tablas$year)), c("2012" = 10L, "2014" = 5L, "2017" = 153L, "2019" = 47L, "2025" = 50L))
  expect_identical(anyDuplicated(tablas[c("year", "tabla")]), 0L)
  expect_true(all(nzchar(tablas$titulo) & nzchar(tablas$tema)))
  # Las claves van como las escribe la funcion
  expect_identical(ena_clave_tabla(tablas$tabla), tablas$tabla)
  # Niveles, en su orden. Las que traen entidades dicen en que columna
  expect_setequal(tablas$niveles, c("nacional", "entidad", "nacional entidad", "nacional entidad municipio"))
  expect_identical(grepl("entidad", tablas$niveles), nzchar(tablas$entidad))
  expect_identical(sum(nzchar(tablas$entidad)), 66L)
  expect_identical(tablas$tabla[grepl("municipio", tablas$niveles)], "mun_agri13")
  # El CSV y, si hace falta, el Excel
  expect_match(tablas$archivo, "^(ena_bienal_201[24]/)?conjunto_de_datos/tr_[a-z0-9_]+[.]csv$")
  de_excel <- nzchar(tablas$tabulado)
  expect_identical(nzchar(tablas$celdas), de_excel)
  expect_identical(!is.na(tablas$bytes), de_excel)
  expect_identical(sum(de_excel), 206L)
  expect_match(
    tablas$tabulado[de_excel], "^/contenidos/programas/ena/20[0-9]{2}/tabulados/(precisiones/)?ena[a-z0-9_]+[.]xlsx$"
  )
  expect_match(
    tablas$celdas[de_excel],
    "^(valor|limites|entidades|municipios|(filas|columnas)( [A-Z,]+)?( [0-9]+-[0-9]*)?(; .*)?)$"
  )
  expect_identical(tablas$tabla[tablas$celdas == "entidades"], c("agr26b", "gan02b", "gan08b", "prob02b"))
  expect_setequal(tablas$precision, c("si", "no"))
  expect_identical(sum(tablas$precision == "si"), 218L)
  # Desde 2017, las filas de una tabla se reconocen con las columnas del CSV
  expect_identical(nzchar(tablas$filtro), tablas$year > 2014)
  columnas <- unique(sub(":.*$", "", unlist(strsplit(tablas$filtro, "; ", fixed = TRUE))))
  expect_setequal(columnas, c("TABULADO", "SUBTEMA", "VARIABLE", "CVE_ENT", "TEMATICA", "NEM_VAR", "NOM_CULT"))
})

test_that("cada correccion del registro es de una tabla que dice por que", {
  tablas <- ena_tablas()
  lista <- registro_tabla("ena_correcciones")
  expect_identical(nrow(lista), 303L)
  expect_identical(anyDuplicated(lista[c("year", "tabla", "fila", "columna")]), 0L)
  expect_match(lista$fila, "^[1-9][0-9]*$")
  expect_true(all(lista$publicado != lista$correcto))
  con_texto <- paste(tablas$year, tablas$tabla)[nzchar(tablas$correccion)]
  expect_length(con_texto, 16)
  expect_identical(setdiff(paste(lista$year, lista$tabla), con_texto), character())
  # Las demas solo cambian el 0 de lo que no hay dato
  expect_setequal(
    setdiff(con_texto, paste(lista$year, lista$tabla)),
    c("2012 agricola_nac_estimacion", "2012 pecuaria_ent_existencias", "2014 agricola_nacional")
  )
  # Los textos siguen a dos puntos y terminan sin punto: lo pone la funcion
  textos <- c(tablas$correccion, tablas$aviso)
  expect_false(any(grepl("[.]$", textos)))
  expect_match(tablas$correccion[nzchar(tablas$correccion)], "^en los datos abiertos, ")
  # Un aviso limitado a unas filas las dice con un filtro
  expect_match(tablas$aviso_en[nzchar(tablas$aviso_en)], "^CVE_ENT: [0-9 |]+$")
})

test_that("las claves que solo estan en Excel y las notas son de su edicion", {
  tablas <- ena_tablas()
  solo_excel <- registro_tabla("ena_solo_excel")
  expect_identical(c(table(solo_excel$year)), c("2014" = 4L, "2019" = 58L))
  expect_identical(intersect(paste(solo_excel$year, solo_excel$tabla), paste(tablas$year, tablas$tabla)), character())
  notas <- ena_interno$notas
  expect_identical(nrow(notas), 301L)
  expect_identical(setdiff(paste(notas$year, notas$TABLA), paste(tablas$year, tablas$tabla)), character())
  expect_true(all(nzchar(notas$NOTA)))
  expect_false(any(grepl("^(Fuente|FUENTE|http)", notas$NOTA)))
})

test_that("bases_importinegi() lista las cinco ediciones", {
  bases <- bases_importinegi("ena")
  expect_identical(bases$year, c(2012L, 2014L, 2017L, 2019L, 2025L))
  expect_identical(unique(bases$base), "resultados")
  expect_identical(bases$descripcion[c(1, 5)], c(
    "Encuesta Nacional Agropecuaria 2012 (10 tablas)", "Encuesta Nacional Agropecuaria 2025 (50 tablas)"
  ))
  expect_identical(unique(bases$tablas), NA_character_)
  expect_identical(unique(bases$cobertura), "nacional")
  expect_identical(unique(bases$formato), "csv")
  # La de 2025 pesa 40 KB
  expect_identical(bases$tamano_mb, c(0.2, 2.1, 1.6, 0.2, 0.04))
  expect_identical(bases_importinegi("ENA()", 2025), bases[5, ], ignore_attr = TRUE)
})

# Validacion -----------------------------------------------------------------------

test_that("ena() valida el a\u00f1o y remite al censo", {
  expect_match(error(), "Falta indicar el a\u00f1o en `year`", fixed = TRUE)
  expect_match(
    error(2018, tabla = "indice"),
    "`year = 2018` no est\u00e1 disponible. A\u00f1os disponibles en ena(): 2012, 2014, 2017, 2019, 2025", fixed = TRUE
  )
  expect_match(
    error(2022, tabla = "indice"),
    "`year = 2022` no est\u00e1 disponible. En 2022 se levant\u00f3 el Censo Agropecuario: ca(2022). A\u00f1os disponibles",
    fixed = TRUE
  )
  expect_match(error(c(2017, 2019), tabla = "indice"), "un solo valor", fixed = TRUE)
  # Y el censo remite a la encuesta
  expect_error(
    ca(2017, tabla = "indice"),
    "`year = 2017` no est\u00e1 disponible. En 2017 se levant\u00f3 la Encuesta Nacional Agropecuaria: ena(2017). A\u00f1os",
    fixed = TRUE
  )
})

test_that("ena() pide la tabla y dice si se escribi\u00f3 en `estado`", {
  indice <- "La ENA de 2019 tiene 47 tablas: ena(2019, tabla = \"indice\") da la clave y el contenido de cada una."
  expect_identical(error(2019), paste("Falta indicar la tabla en `tabla`.", indice))
  for (vacia in list(NULL, NA, character())) {
    expect_identical(error(2019, tabla = vacia), error(2019))
  }
  expect_identical(error(2019, "Jalisco"), error(2019))
  expect_identical(
    error(2019, "ent_agri02"),
    paste(error(2019), "Si \"ent_agri02\" es la tabla, va en `tabla`: ena(2019, tabla = \"ent_agri02\").")
  )
  expect_match(error(2019, "\u00edndice"), "Si \"\u00edndice\" es la tabla, va en `tabla`", fixed = TRUE)
})

test_that("ena() reconoce la clave escrita de varias formas", {
  for (escrita in c("ent_agri03", "ENT_AGRI03", "ena17_ent_agri03", "ena17_ent_ipagri03", " ent agri03 ")) {
    expect_identical(ena_clave_tabla(escrita), "ent_agri03", info = escrita)
  }
  expect_identical(
    ena_clave_tabla(c("tr_agricola_entidad", "Agr\u00edcola_entidad", "ena2025_ipagr01", "ena17_cr\u00eda01")),
    c("agricola_entidad", "agricola_entidad", "agr01", "cria01")
  )
})

test_that("ena() explica por qu\u00e9 no est\u00e1 una tabla", {
  indice <- "La ENA de 2019 tiene 47 tablas: ena(2019, tabla = \"indice\") da la clave y el contenido de cada una."
  expect_identical(
    error(2019, tabla = "agr01"),
    paste("`tabla = \"agr01\"` es de la edici\u00f3n de 2025: las claves cambian de una edici\u00f3n a otra.", indice)
  )
  # Le falta el prefijo
  expect_identical(
    error(2019, tabla = "agri01"),
    paste(
      "`tabla = \"agri01\"` es de la edici\u00f3n de 2017: las claves cambian de una edici\u00f3n a otra.",
      "\u00bfQuisiste decir \"nac_agri01\"?", indice
    )
  )
  expect_match(
    error(2017, tabla = "cria12"), "\"cria12\"` no est\u00e1 en la edici\u00f3n de 2017. \u00bfQuisiste decir \"ent_cria12\"?",
    fixed = TRUE
  )
  expect_identical(
    error(2019, tabla = "ent_cria02"),
    paste0(
      "El INEGI publica la tabla \"ent_cria02\" de 2019 solo en Excel, y ena() no la descarga. Est\u00e1 en los ",
      "tabulados de https://www.inegi.org.mx/programas/ena/2019/."
    )
  )
  expect_match(error(2014, tabla = "cria10"), "de 2014 solo en Excel", fixed = TRUE)
  expect_identical(error(2019, tabla = "xyz"), paste("`tabla = \"xyz\"` no est\u00e1 en la edici\u00f3n de 2019.", indice))
  expect_match(error(2019, tabla = ""), "`tabla = \"\"` no est\u00e1 en la edici\u00f3n de 2019. La ENA", fixed = TRUE)
  expect_identical(
    error(2019, tabla = c("nac_agri01", "Jalisco")),
    paste("`tabla = \"Jalisco\"` no es una tabla. Si es la entidad, va en `estado`: estado = \"Jalisco\".", indice)
  )
  expect_identical(error(2019, tabla = c("nac_agri01", "indice")), "`tabla = \"indice\"` se pide sola, sin otras tablas.")
  expect_identical(
    error(2025, tabla = "diccionario"),
    "La ENA de 2025 no necesita diccionario: cada fila trae la descripci\u00f3n de su cifra."
  )
})

test_that("ena() valida la entidad y reconoce una tabla en su lugar", {
  expect_match(error(2019, "Jalizco", "ent_agri02"), "\u00bfQuisiste decir \"Jalisco\"?", fixed = TRUE)
  expect_match(error(2019, 33, "ent_agri02"), "no es una clave de entidad v\u00e1lida", fixed = TRUE)
  expect_identical(
    error(2019, "nac_agri01", "ent_agri02"),
    "`estado = \"nac_agri01\"` no es una entidad. Si es la tabla, va en `tabla`: ena(2019, tabla = \"nac_agri01\")."
  )
  propias <- ena_tablas()
  expect_null(ena_validar_estado("nacional", 2025L, propias))
  expect_identical(ena_validar_estado(c("Colima", 1), 2025L, propias), c("06", "01"))
})

test_that("ena() no descarga nada si un argumento no es v\u00e1lido", {
  servidor <- ena_local()
  expect_error(ena(2018, tabla = "agr01"))
  expect_error(ena(2025))
  expect_error(ena(2025, tabla = "zzz"))
  expect_error(ena(2025, "Jalizco", "agr01"))
  expect_error(ena(2017, tabla = "diccionario"))
  # Tampoco si falta el paquete que lee los tabulados
  local_mocked_bindings(requiere_paquete = function(paquete) detener("Falta ", paquete))
  expect_error(ena(2025, tabla = c("gan19", "agr01")), "Falta readxl")
  expect_identical(descargas_sig(servidor)$solicitudes, 0)
  # Las tablas sin Excel se leen sin él
  expect_identical(nrow(callada(2025, tabla = "gan19")), 2L)
})

# Tablas que describen a las demas ---------------------------------------------------

test_that("`tabla = \"indice\"` lista las tablas, sin descargar nada", {
  servidor <- ena_local()
  expect_silent(indice <- ena(2025, tabla = "indice"))
  expect_identical(names(indice), c("TABLA", "CONTENIDO", "TEMA", "NIVELES", "PRECISION"))
  expect_identical(nrow(indice), 50L)
  expect_identical(unlist(indice[indice$TABLA == "agr01", ], use.names = FALSE), c(
    "agr01", "Superficie y producci\u00f3n de cultivos anuales", "Agricultura a cielo abierto", "nacional, entidad", "TRUE"
  ))
  expect_identical(indice$PRECISION[indice$TABLA == "gan19"], FALSE)
  # No depende de la entidad, y la palabra se escribe con acento o sin él
  expect_identical(ena(2025, "Jalizco", "\u00cdndice"), indice)
  expect_identical(descargas_sig(servidor)$solicitudes, 0)
})

test_that("`tabla = \"diccionario\"` describe las columnas de 2012 y 2014", {
  ena_local()
  leido <- con_mensajes(ena(2014, tabla = "diccionario"))
  expect_identical(leido$mensajes, "Descargando la Encuesta Nacional Agropecuaria 2014 (2.1 MB) ...")
  diccionario <- leido$datos
  expect_identical(names(diccionario), c("TABLA", "COLUMNA", "DESCRIPCION", "TIPO_DATO", "LONGITUD", "CODIGO_VALIDO"))
  expect_identical(diccionario$TABLA, rep(c("agricola_entidad", "pecuaria_entidad"), c(2, 4)))
  # Los nombres son los de las tablas
  expect_identical(diccionario$COLUMNA[3], "TIPO_DATO")
  # En 2014, dos columnas llevaban la descripción de otra
  expect_identical(diccionario$DESCRIPCION[5:6], c(
    "Existencias sin clasificar seg\u00fan calidad del ganado", "Existencias sin clasificar seg\u00fan funci\u00f3n zoot\u00e9cnica"
  ))
  expect_match(attr(diccionario, "fuente"), "/ena/2014/datosabiertos/ena_bienal_2014_csv[.]zip$")
  expect_identical(
    unique(callada(2012, tabla = "diccionario")$TABLA), c("agricola_ent_estimacion", "pecuaria_ent_estimacion")
  )
})

# Ediciones de 2012 y 2014 -------------------------------------------------------------

test_that("ena() lee una tabla de 2012, le pone la clave y la corrige", {
  ena_local()
  leida <- con_mensajes(ena(2012, tabla = "agricola_ent_estimacion"))
  expect_identical(leida$mensajes, c(
    "Descargando la Encuesta Nacional Agropecuaria 2012 (194 KB) ...",
    "ena() agrega a la tabla \"agricola_ent_estimacion\" la clave `CVE_ENT`.",
    paste(
      "ena() corrige la tabla \"agricola_ent_estimacion\" con los tabulados en Excel del INEGI: en los datos abiertos,",
      "el Estado de M\u00e9xico lleva el nombre \"Ciudad de M\u00e9xico\", y un 0 marca lo que la informaci\u00f3n no",
      "alcanza para estimar, que pasa a NA."
    ),
    paste(
      "Precisi\u00f3n baja en 8 de 19 cifras de la tabla \"agricola_ent_estimacion\" (coeficiente de variaci\u00f3n de",
      "30 % o m\u00e1s): el INEGI pide usarlas con cautela."
    )
  ))
  datos <- leida$datos
  expect_identical(class(datos), "data.frame")
  expect_identical(names(datos), c(
    "CVE_ENT", "ENTIDAD", "CULTIVO", "ESTIMACION", ena_indicadores(), "ESTATUS"
  ))
  expect_true(all(vapply(datos[4:7], is.double, logical(1))))
  expect_true(all(vapply(datos[c(1:3, 8)], is.character, logical(1))))
  expect_identical(datos$CVE_ENT[1:7], c("06", "14", "25", "21", "20", "30", "09"))
  expect_identical(unlist(datos[1, 4:7], use.names = FALSE), c(1000, 902, 1098, 5))
  # La fila 20 es la del Estado de México, y en la 16 y la 21 no hay dato
  expect_identical(datos$ENTIDAD[c(13, 20)], c("Veracruz de Ignacio de la Llave", "M\u00e9xico"))
  expect_identical(datos$CVE_ENT[20], "15")
  expect_identical(which(is.na(datos$ESTIMACION)), c(16L, 21L))
  expect_true(all(is.na(datos[c(16, 21), ena_indicadores()])))
  expect_match(attr(datos, "fuente"), "/contenidos/programas/ena/2012/datosabiertos/ena_bienal_2012_csv[.]zip$")
  expect_match(attr(datos, "nota"), "estad\u00edsticamente es insuficiente")
})

test_that("en las tablas anchas, cada cifra son cuatro filas", {
  ena_local()
  datos <- callada(2012, tabla = "pecuaria_ent_estimacion")
  expect_identical(names(datos), c(
    "CVE_ENT", "TIPO_DATO", "ENTIDAD", "IV22", "IV22_2_4", "IV26", "IV26_1_4", "ESTATUS"
  ))
  expect_identical(datos$TIPO_DATO[1:4], c(
    "Estimaci\u00f3n", "L\u00edmite de confianza inferior", "L\u00edmite de confianza superior", "Coeficiente de variaci\u00f3n"
  ))
  expect_identical(datos$IV22[1:4], c(17000, 15334, 18666, 5))
  expect_identical(unique(datos$CVE_ENT)[c(1, 2, 10, 16, 17)], c("00", "01", "09", "15", "16"))
  # Los sementales porcinos repetían a los bovinos, y el 0 de la capital es un dato que falta
  expect_identical(datos$IV26_1_4[1:4], c(170, 153.34, 186.66, 5))
  expect_identical(unique(datos$ENTIDAD[!is.na(datos$IV26_1_4)]), c("Nacional", "Distrito Federal"))
  expect_identical(which(!is.na(datos$IV26)), 1:4)

  # Los indicadores de una cifra sin ellos
  porcentajes <- con_mensajes(ena(2012, "Colima", "agropecuaria_nac_porcentaje"))
  expect_identical(porcentajes$mensajes, c(
    "Usando la copia local de la Encuesta Nacional Agropecuaria 2012.",
    "La tabla \"agropecuaria_nac_porcentaje\" solo trae datos de todo el pa\u00eds: se devuelve completa.",
    paste(
      "ena() corrige la tabla \"agropecuaria_nac_porcentaje\" con los tabulados en Excel del INEGI: en los datos",
      "abiertos, los l\u00edmites y el coeficiente de variaci\u00f3n de `V39_TRIL_NO_ESPECIFICADO` son 0 porque no hay",
      "dato, y pasan a NA."
    ),
    "Los l\u00edmites de confianza de `VI41_1` a `VI41_4` est\u00e1n divididos entre 100, tambi\u00e9n en los tabulados del INEGI."
  ))
  expect_identical(porcentajes$datos$V39_TRIL_NO_ESPECIFICADO, c(1.25, NA, NA, NA))
})

test_that("ena() toma del tabulado la estimaci\u00f3n que le falta a 2014", {
  testthat::skip_if_not_installed("readxl")
  ena_local()
  cana <- paste(
    "La producci\u00f3n de ca\u00f1a de az\u00facar de Jalisco, Morelos, Quintana Roo, San Luis Potos\u00ed y",
    "Tamaulipas es igual a su l\u00edmite superior de confianza, tambi\u00e9n en los tabulados del INEGI."
  )
  leida <- con_mensajes(ena(2014, tabla = "agricola_entidad"))
  datos <- leida$datos
  expect_match(
    leida$mensajes[3], "en los datos abiertos, `ESTIMACION` viene vac\u00eda, el Estado de M\u00e9xico lleva el nombre",
    fixed = TRUE
  )
  expect_true(cana %in% leida$mensajes)
  expect_identical(names(datos)[1:4], c("CVE_ENT", "ENTIDAD", "CULTIVO", "ESTIMACION"))
  expect_equal(datos$ESTIMACION, c(1:5 * 1000 + 0.126, 1:3 * 7000 + 0.126, NA, 35000.126), tolerance = 1e-12)
  expect_identical(datos$LIMITE_DE_CONFIANZA_INFERIOR[1], 902.1)
  expect_identical(datos$CVE_ENT[c(1, 5, 10)], c("06", "15", "15"))
  # Lo que no hay en el tabulado tampoco lleva limites
  expect_true(all(is.na(datos[9, ena_indicadores()])))
  expect_match(attr(datos, "fuente"), "ena_bienal_2014_csv[.]zip$|/2014/tabulados/precisiones/ena14_ipagri02[.]xlsx$")
  # El aviso de la caña sale solo con esas entidades, y el de lo corregido, si se corrigió algo
  colima <- con_mensajes(ena(2014, "Colima", "agricola_entidad"))
  expect_false(cana %in% colima$mensajes)
  expect_identical(nrow(colima$datos), 2L)
  expect_true(cana %in% con_mensajes(ena(2014, c("Colima", "Morelos"), "agricola_entidad"))$mensajes)

  personas <- callada(2014, tabla = "agropecuaria_nacional")
  expect_identical(personas$SE113_4, c(10.9, 9.5, 12.3, 6.58))
  expect_identical(personas$SD121_2_1_R5[3], 54.7)
  expect_identical(personas$SD118_7_1_2, c(100, NA, NA, NA))
  expect_identical(personas$SD115_01_1, c(60, 52.94, 67.06, 6))
})

# Edicion de 2017 ----------------------------------------------------------------------

test_that("ena() agrega la precisi\u00f3n que el INEGI publica en Excel", {
  testthat::skip_if_not_installed("readxl")
  ena_local()
  leida <- con_mensajes(ena(2017, tabla = "ena17_cr\u00eda01"))
  expect_identical(leida$mensajes, c(
    "Descargando la Encuesta Nacional Agropecuaria 2017 (1.6 MB) ...",
    paste(
      "ena() agrega a la tabla \"cria01\" los l\u00edmites de confianza y el coeficiente de variaci\u00f3n de cada",
      "cifra, que el INEGI solo publica en Excel."
    ),
    paste(
      "Precisi\u00f3n baja en 1 de 4 cifras de la tabla \"cria01\" (coeficiente de variaci\u00f3n de 30 % o m\u00e1s):",
      "el INEGI pide usarla con cautela."
    )
  ))
  datos <- leida$datos
  expect_identical(names(datos), c(
    paste0("AGRUPACION", 1:5), "DESCRIPCION", "VALOR", ena_indicadores(), "TABULADO", "ESTATUS"
  ))
  expect_identical(datos$VALOR, c(9000, 2500.5, 3000.25, 3499.25))
  expect_equal(datos$LIMITE_DE_CONFIANZA_SUPERIOR[1], 9264.6)
  expect_identical(datos$COEFICIENTE_DE_VARIACION, c(1.5, 22, 35, 5))
  expect_identical(datos$AGRUPACION2[1:2], c(NA, "Menores de un a\u00f1o"))
  expect_match(attr(datos, "fuente")[2], "/contenidos/programas/ena/2017/tabulados/precisiones/ena17_ipcria01[.]xlsx$")
})

test_that("los indicadores que no son de la cifra quedan en NA", {
  testthat::skip_if_not_installed("readxl")
  ena_local()
  leida <- con_mensajes(ena(2017, tabla = "ent_agri03"))
  expect_identical(leida$mensajes[3:5], c(
    paste(
      "En 1 fila de la tabla \"ent_agri03\", los indicadores de precisi\u00f3n que publica el INEGI no corresponden a",
      "la cifra: quedan en NA."
    ),
    paste(
      "En 1 fila de la tabla \"ent_agri03\", el coeficiente de variaci\u00f3n que publica el INEGI es una copia de la",
      "cifra: queda en NA."
    ),
    paste(
      "Precisi\u00f3n baja en 3 de 8 cifras de la tabla \"ent_agri03\" (coeficiente de variaci\u00f3n de 30 % o",
      "m\u00e1s): el INEGI pide usarlas con cautela."
    )
  ))
  datos <- leida$datos
  expect_identical(datos$CVE_ENT, rep(c("20", "30"), c(6, 4)))
  # El café llevaba los del maguey
  expect_identical(datos$VALOR[1], 15000)
  expect_true(all(is.na(datos[1, ena_indicadores()])))
  # Del frijol se conservan los límites
  expect_equal(datos$LIMITE_DE_CONFIANZA_INFERIOR[8], 45.5 * (1 - 1.96 * 0.18))
  expect_identical(datos$COEFICIENTE_DE_VARIACION[7:8], c(25, NA))
  # El aviso cuenta solo lo que se devuelve
  veracruz <- con_mensajes(ena(2017, "Veracruz", "ent_agri03"))
  expect_false(any(grepl("no corresponden", veracruz$mensajes)))
  expect_match(veracruz$mensajes, "Precisi\u00f3n baja en 2 de 3 cifras", fixed = TRUE, all = FALSE)
  # Y dos o más van en plural
  marcas <- data.frame(corregida = c(FALSE, FALSE), ajenos = TRUE, copia = FALSE)
  expect_message(
    ena_avisar_datos(ena_tablas()[20, ], list(datos = datos[1:2, ], marcas = marcas), NULL), "^En 2 filas de la tabla"
  )
})

test_that("ena_concuerda() distingue los indicadores de una cifra de los de otra", {
  juntar <- function(estimacion, inferior, superior, coeficiente) {
    stats::setNames(data.frame(estimacion, inferior, superior, coeficiente), c("ESTIMACION", ena_indicadores()))
  }
  suyos <- function(valor, ...) unlist(ena_concuerda(valor, juntar(...)), use.names = FALSE)
  expect_identical(suyos(1000, 1000, 902, 1098, 5), c(TRUE, TRUE))
  # Con los limites redondeados a un decimal, y el inferior cortado en 0
  expect_identical(suyos(12.345, 12.3451, 11.1, 13.6, 5), c(TRUE, TRUE))
  expect_identical(suyos(10, 10, 0, 29.6, 100), c(TRUE, TRUE))
  # Una copia de la cifra en el lugar del coeficiente
  expect_identical(suyos(1000, 1000, 902, 1098, 1000), c(TRUE, FALSE))
  # Los indicadores de otra cifra, el intervalo mal centrado o la estimacion de otro renglon
  expect_identical(suyos(1000, 1000, 4000, 6000, 10), c(FALSE, FALSE))
  expect_identical(suyos(1000, 1000, 902, 1500, 5), c(FALSE, FALSE))
  expect_identical(suyos(1000, 5000, 4510, 5490, 5), c(FALSE, FALSE))
  expect_identical(suyos(NA_real_, 1000, 902, 1098, 5), c(FALSE, FALSE))
})

test_that("un rengl\u00f3n sin clave o sin dato se conserva", {
  testthat::skip_if_not_installed("readxl")
  ena_local()
  datos <- callada(2017, tabla = "ent_cria02")
  expect_identical(datos$CVE_ENT, c("00", "00", "06", "06", "14", "14", NA, NA))
  expect_identical(datos$AGRUPACION2[7], "Resto de entidades")
  # El tabulado no trae los indicadores de una cifra
  expect_identical(datos$VALOR[6], 0)
  expect_true(all(is.na(datos[6, ena_indicadores()])))
  # Por entidad, sin el resto
  expect_identical(callada(2017, c("Jalisco", "Colima"), "ent_cria02")$CVE_ENT, c("06", "06", "14", "14"))
  expect_identical(
    ena_entidad(c("ESTADOS UNIDOS MEXICANOS", NA, "Veracruz de Ignacio de la", "Coahuila")), c("00", "00", "30", "05")
  )
})

test_that("ena() dice por qu\u00e9 no agrega la precisi\u00f3n de los residentes", {
  ena_local()
  leida <- con_mensajes(ena(2017, tabla = "soci01"))
  expect_identical(leida$mensajes[2:3], c(
    "ena() agrega a la tabla \"soci01\" la clave `CVE_ENT`.",
    "ena() no agrega la precisi\u00f3n de la tabla \"soci01\": el INEGI la publica para otros porcentajes."
  ))
  expect_false(any(ena_indicadores() %in% names(leida$datos)))
  # Las forestales van en otro CSV
  expect_identical(callada(2017, "Michoac\u00e1n", "for01")$VALOR, c(250, 200))
})

test_that("ena() toma del tabulado la clave de cada municipio", {
  testthat::skip_if_not_installed("readxl")
  ena_local()
  leida <- con_mensajes(ena(2017, tabla = "mun_agri13"))
  expect_identical(leida$mensajes[2], "ena() agrega a la tabla \"mun_agri13\" las claves `CVE_ENT` y `CVE_MUN`.")
  datos <- leida$datos
  # Hay un municipio que se llama como su entidad, y otros con el nombre cortado en el tabulado
  expect_identical(datos$CVE_ENT, rep(c("00", "01", "05"), c(4, 12, 12)))
  expect_identical(datos$CVE_MUN, rep(c("000", "000", "001", "006", "000", "007", "033"), each = 4))
  coahuila <- callada(2017, "Coahuila", "mun_agri13")
  expect_identical(unique(coahuila$AGRUPACION3), c(NA, "Cuatro Ci\u00e9negas", "San Juan de Sabinas"))
  # Si no son los mismos municipios, no hay forma de saber su clave
  hoja <- ena_hoja(muestra("ena/ena17_mun_agri13.xlsx"))
  crudo <- datos[-(1:2)]
  expect_error(ena_municipio(crudo, hoja[-nrow(hoja) + 0:1, ]), "los municipios del tabulado no son los del archivo")
  hoja[hoja[, 2] %in% "007 Cuatro Ci\u00e9negas", 2] <- "008 Escobedo"
  expect_error(ena_municipio(crudo, hoja), "los municipios del tabulado no son los del archivo")
})

# Edicion de 2019 ----------------------------------------------------------------------

test_that("ena() corrige las cifras de otro rengl\u00f3n y las celdas vac\u00edas de 2019", {
  testthat::skip_if_not_installed("readxl")
  ena_local()
  leida <- con_mensajes(ena(2019, tabla = "nac_soci01"))
  expect_identical(leida$mensajes[3], paste(
    "ena() corrige la tabla \"nac_soci01\" con los tabulados en Excel del INEGI: en los datos abiertos, el grupo de 18",
    "a 25 a\u00f1os trae las cifras del de 26 a 45, y hay celdas vac\u00edas donde el dato es 0."
  ))
  datos <- leida$datos
  # El INEGI escribe dos nombres de columna con un espacio al final
  expect_identical(names(datos), c(
    "AREA_GEOGRAFICA", "TEMA", "SUBTEMA", "VARIABLE", "DENOMINACION", "VALOR", ena_indicadores(), "UNIDAD_MEDIDA"
  ))
  expect_equal(datos$VALOR[7:9], c(87.6545542119911, 12.3454457880088, 0), tolerance = 1e-14)
  expect_false(anyNA(datos$VALOR))
  expect_identical(datos$COEFICIENTE_DE_VARIACION[1:3], c(2, 31, 0))
})

test_that("ena() reconoce a las entidades como las escribe cada tabla de 2019", {
  testthat::skip_if_not_installed("readxl")
  ena_local()
  datos <- callada(2019, tabla = "ent_cria01")
  expect_identical(datos$CVE_ENT, rep(c("00", "05", "15", "15", "30"), each = 4))
  expect_identical(datos$VALOR[1:2], c(5000.1234, 10000.1234))
  # La precision es la de cada celda, no la del total, que el CSV no trae
  expect_identical(datos$COEFICIENTE_DE_VARIACION[c(1, 5, 9)], c(2, 25, 30))
  expect_equal(datos$LIMITE_DE_CONFIANZA_SUPERIOR[1], 5000.12345 * (1 + 1.96 * 0.02))
  expect_identical(nrow(callada(2019, "M\u00e9xico", "ent_cria01")), 8L)
  # Sin precision ni entidades
  aves <- con_mensajes(ena(2019, tabla = "nac_cria12"))
  expect_identical(aves$mensajes, "Usando la copia local de la Encuesta Nacional Agropecuaria 2019.")
  expect_identical(aves$datos$VALOR, c(100, 2500))
})

# Edicion de 2025 ----------------------------------------------------------------------

test_that("ena() lee una tabla de 2025 y encuentra la precisi\u00f3n por la cifra", {
  testthat::skip_if_not_installed("readxl")
  ena_local()
  leida <- con_mensajes(ena(2025, "Sinaloa", "agr01"))
  expect_identical(leida$mensajes, c(
    paste(
      "El INEGI publica la Encuesta Nacional Agropecuaria 2025 solo en archivos nacionales: se descargan esos archivos",
      "(330 KB en total) y se conservan las filas de Sinaloa."
    ),
    paste(
      "ena() agrega a la tabla \"agr01\" los l\u00edmites de confianza y el coeficiente de variaci\u00f3n de cada",
      "cifra, que el INEGI solo publica en Excel."
    ),
    paste(
      "Precisi\u00f3n baja en 2 de 6 cifras de la tabla \"agr01\" (coeficiente de variaci\u00f3n de 30 % o m\u00e1s):",
      "el INEGI pide usarlas con cautela."
    ),
    paste(
      "La tabla \"agr01\" solo cuenta la agricultura a cielo abierto. Las de 2019 incluyen adem\u00e1s la protegida",
      "(invernaderos y otros)."
    )
  ))
  datos <- leida$datos
  expect_identical(names(datos), c(
    "CVEGEO", "CVE_ENT", "NOM_ENT", "NEM_VAR", "VARIABLE", "UNID_MED", "NOM_CULT", "VALOR", ena_indicadores(), "TEMATICA"
  ))
  expect_identical(unique(datos$CVE_ENT), "25")
  expect_identical(attr(datos, "row.names"), 1:6)
  expect_identical(datos$COEFICIENTE_DE_VARIACION, c(18.1, 19.9, 18.2, 20.1, 30, 46.6))
  expect_equal(datos$VALOR[1], 75000.222222)
  expect_match(attr(datos, "nota"), "agricultura a cielo abierto|Nota|cultivo", ignore.case = TRUE)
})

test_that("cada tabla de 2025 lleva los totales de su tabulado", {
  testthat::skip_if_not_installed("readxl")
  ena_local()
  tablas <- callada(2025, tabla = c("gan02", "gan05"))
  # El CSV trae el total de bovinos una vez
  expect_identical(tablas$gan02$NEM_VAR, c("BOV_TOT", "TOTAL_VACAS", "EX_VAC_SCB"))
  expect_identical(tablas$gan05$NEM_VAR, c("BOV_TOT", "BV_PAST_LIBR", "BV_PAST_CONTR"))
  expect_identical(tablas$gan05$VALOR[1], tablas$gan02$VALOR[1])
  expect_identical(tablas$gan05$COEFICIENTE_DE_VARIACION, c(5, 8, 24))
  # "No aplica" es un dato que no hay
  expect_identical(tablas$gan02$NOM_CULT, rep(NA_character_, 3))
})

test_that("ena() le pone su entidad a las aves de 2025", {
  ena_local()
  leida <- con_mensajes(ena(2025, tabla = "gan19b"))
  expect_identical(leida$mensajes[2], paste(
    "ena() corrige la tabla \"gan19b\" con los tabulados en Excel del INEGI: en los datos abiertos, la cifra de cada",
    "entidad lleva la clave y el nombre del pa\u00eds, y la entidad solo est\u00e1 en el nombre de la variable."
  ))
  datos <- leida$datos
  expect_identical(nrow(datos), 28L)
  expect_identical(datos$CVE_ENT[-1], sub("EXIST_AVES_", "", datos$NEM_VAR[-1]))
  expect_identical(datos$CVEGEO, datos$CVE_ENT)
  jalisco <- con_mensajes(ena(2025, c("Jalisco", "Tlaxcala"), "gan19b"))
  expect_identical(jalisco$datos$NOM_ENT, "Jalisco")
  expect_true("La tabla \"gan19b\" no trae datos de Tlaxcala." %in% jalisco$mensajes)
  # Si no queda ninguna fila corregida, no lo dice
  expect_false(any(grepl("corrige", con_mensajes(ena(2025, "Tlaxcala", "gan19b"))$mensajes)))
})

test_that("ena() lee del tabulado las tablas de 2025 que solo est\u00e1n en Excel", {
  testthat::skip_if_not_installed("readxl")
  ena_local()
  leida <- con_mensajes(ena(2025, tabla = "gan02b"))
  expect_identical(leida$mensajes[2], paste(
    "El INEGI publica la tabla \"gan02b\" solo en Excel. ena() la lee del tabulado y le da las columnas de las",
    "dem\u00e1s; el nombre de la variable, `BOV_TOT`, es el que usa el INEGI para el total del pa\u00eds."
  ))
  datos <- leida$datos
  expect_identical(names(datos), names(callada(2025, tabla = "gan02")))
  expect_identical(datos$CVE_ENT, c("00", "25", "26"))
  expect_identical(datos$NOM_ENT, c("Estados Unidos Mexicanos", "Sinaloa", "Sonora"))
  expect_identical(unique(datos$NEM_VAR), "BOV_TOT")
  expect_identical(unique(datos$UNID_MED), "Cabezas")
  expect_identical(datos$COEFICIENTE_DE_VARIACION, c(5, 12, 33))
  sonora <- con_mensajes(ena(2025, "Sonora", "gan02b"))
  aviso <- paste(
    "Precisi\u00f3n baja en 1 de 1 cifra de la tabla \"gan02b\" (coeficiente de variaci\u00f3n de 30 % o m\u00e1s):",
    "el INEGI pide usarla con cautela."
  )
  expect_match(sonora$mensajes, aviso, fixed = TRUE, all = FALSE)
})

test_that("una cifra corregida lleva la precisi\u00f3n de la correcta", {
  testthat::skip_if_not_installed("readxl")
  ena_local()
  datos <- callada(2025, tabla = "soc01")
  expect_identical(datos$NEM_VAR[2], "PROD_MENOR")
  expect_equal(datos$VALOR[2], 0.01212140009421, tolerance = 1e-13)
  expect_identical(datos$COEFICIENTE_DE_VARIACION, c(0, 55, 6, 3))
})

# Archivos que cambian -----------------------------------------------------------------

test_that("si el INEGI corrige un archivo, ena() ya no lo toca ni lo dice", {
  fila <- ena_tablas()
  fila <- fila[fila$year == 2025 & fila$tabla == "soc01", ]
  datos <- data.frame(VALOR = c("100", "0.000000000000", "40"), stringsAsFactors = FALSE)
  corregido <- ena_corregir(datos, fila)
  expect_identical(corregido$datos$VALOR[2], "0.01212140009421")
  expect_identical(corregido$corregidas, c(FALSE, TRUE, FALSE))
  datos$VALOR[2] <- "0.012121400094"
  intacto <- ena_corregir(datos, fila)
  expect_identical(intacto$datos, datos)
  expect_false(any(intacto$corregidas))
  # Tampoco si el archivo trae menos filas o le falta la columna
  expect_identical(ena_corregir(datos[1, , drop = FALSE], fila)$datos, datos[1, , drop = FALSE])
  otra <- data.frame(CIFRA = c("1", "0.000000000000"))
  expect_identical(ena_corregir(otra, fila)$datos, otra)
})

test_that("un archivo con otra forma es un error, y no se conserva", {
  testthat::skip_if_not_installed("readxl")
  servidor <- ena_local()
  carpeta <- file.path(tempdir(), "importinegi", "ena")
  # El tabulado de otra tabla en el lugar del suyo
  callada(2025, tabla = "gan19")
  file.copy(muestra("ena/ena2025_gan05.xlsx"), file.path(carpeta, "ena2025_gan02.xlsx"))
  expect_error(callada(2025, tabla = "gan02"), paste0(
    "No se pudo leer la tabla \"gan02\" de 2025: sus cifras no son las del tabulado. Es posible que el INEGI haya ",
    "cambiado el archivo; puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
  ), fixed = TRUE)
  expect_identical(list.files(carpeta), character())
  expect_identical(nrow(callada(2025, tabla = "gan02")), 3L)
  # Con el orden de las celdas, las dos partes deben tener las mismas cifras
  callada(2017, tabla = "for01")
  file.copy(muestra("ena/ena17_ent_ipcria02.xlsx"), file.path(carpeta, "ena17_ipcria01.xlsx"))
  expect_error(
    callada(2017, tabla = "cria01"), "\"cria01\" de 2017: el tabulado tiene 8 cifras, y el archivo, 4. Es", fixed = TRUE
  )

  # Lo que puede faltar en el CSV o en el tabulado
  datos <- data.frame(NEM_VAR = c("A", "B"), VALOR = c("1", "x"), stringsAsFactors = FALSE)
  expect_error(ena_filtrar(datos, "TEMATICA: Gastos"), "el archivo no tiene la columna TEMATICA")
  expect_error(ena_filtrar(datos, "NEM_VAR: C | D"), "el archivo no trae sus filas")
  expect_error(ena_numeros(datos), "la columna VALOR trae un valor que no es un n\u00famero: \"x\"", fixed = TRUE)
  expect_error(ena_estimaciones(matrix(c("Entidad", "Colima", "Total", "5"), 2)), "no tiene el encabezado esperado")
})

test_that("las filas de una tabla se reconocen sin depender de acentos, may\u00fasculas ni espacios", {
  datos <- data.frame(
    SUBTEMA = c("Producci\u00f3n  de\nLECHE", "Produccion de leche", "Producci\u00f3n de huevo", NA),
    VARIABLE = c("JORN<18", "JORN_18", "A", "A"), stringsAsFactors = FALSE
  )
  expect_identical(ena_cumplen(datos, "SUBTEMA: Producci\u00f3n de leche"), c(TRUE, TRUE, FALSE, FALSE))
  # Los signos distinguen variables
  expect_identical(ena_cumplen(datos, "SUBTEMA: Producci\u00f3n de leche; VARIABLE: JORN<18"), c(TRUE, FALSE, FALSE, FALSE))
  expect_identical(ena_cumplen(datos, "SUBTEMA: Producci\u00f3n de huevo | Producci\u00f3n de leche"), c(TRUE, TRUE, TRUE, FALSE))
  expect_identical(ena_cumplen(datos, ""), rep(TRUE, 4))
})

test_that("las celdas de un tabulado se recorren como dice el registro", {
  hoja <- list(columnas = c(2, 7, 12), renglones = c(11, 12, 14))
  celdas <- function(regla) {
    juntas <- ena_celdas(regla, hoja)
    paste(juntas[, 1], juntas[, 2])
  }
  expect_identical(celdas("filas"), c("11 2", "11 7", "11 12", "12 2", "12 7", "12 12", "14 2", "14 7", "14 12"))
  expect_identical(celdas("filas G,L 12-"), c("12 7", "12 12", "14 7", "14 12"))
  expect_identical(celdas("columnas B 11-12; columnas AA 14-14"), c("11 2", "12 2", "14 27"))
  expect_identical(ena_columna_excel(c("A", "Z", "AA", "AZ")), c(1, 26, 27, 52))
})

# Descarga ------------------------------------------------------------------------------------

test_that("ena() descarga una vez el archivo de la edici\u00f3n y el Excel de cada tabla", {
  testthat::skip_if_not_installed("readxl")
  servidor <- ena_local()
  carpeta <- file.path(tempdir(), "importinegi", "ena")
  callada(2025, tabla = "gan19")
  expect_identical(descargas_sig(servidor)$solicitudes, 1)
  expect_identical(list.files(carpeta), "conjunto_de_datos_ena_2025_csv.zip")
  # Otra tabla: solo su Excel
  otra <- con_mensajes(ena(2025, tabla = "gan02"))
  expect_identical(otra$mensajes[1], "Descargando la Encuesta Nacional Agropecuaria 2025 (221 KB) ...")
  expect_identical(descargas_sig(servidor)$solicitudes, 2)
  otra <- con_mensajes(ena(2025, "Colima", c("gan02", "gan19")))
  expect_identical(otra$mensajes[1], "Usando la copia local de la Encuesta Nacional Agropecuaria 2025.")
  expect_identical(descargas_sig(servidor)$solicitudes, 2)
  # Con la copia local, los archivos quedan en la carpeta del usuario
  withr::local_options(importinegi.cache = TRUE)
  withr::local_envvar(R_USER_CACHE_DIR = withr::local_tempdir())
  callada(2017, tabla = "cria01")
  expect_setequal(
    list.files(file.path(inegi_cache_dir(), "ena")), c("ena_bienal_2017_csv.zip", "ena17_ipcria01.xlsx")
  )
  antes <- descargas_sig(servidor)$solicitudes
  de_nuevo <- con_mensajes(ena(2017, tabla = "cria01"))
  expect_identical(de_nuevo$mensajes[1], "Usando la copia local de la Encuesta Nacional Agropecuaria 2017.")
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
  # Una copia cortada se descarga de nuevo
  zip <- file.path(inegi_cache_dir(), "ena", "ena_bienal_2017_csv.zip")
  writeBin(readBin(zip, "raw", 500), zip)
  expect_identical(callada(2017, tabla = "for01")$VALOR[1], 400)
  expect_identical(descargas_sig(servidor)$solicitudes, antes + 1)
})

test_that("ena() devuelve varias tablas en una lista", {
  testthat::skip_if_not_installed("readxl")
  ena_local()
  varias <- con_mensajes(ena(2025, "Sonora", c("agr01", "gan02", "AGR01", "gan19b")))
  expect_type(varias$datos, "list")
  expect_identical(names(varias$datos), c("agr01", "gan02", "gan19b"))
  expect_identical(varias$mensajes[2], paste(
    "ena() agrega a las tablas \"agr01\" y \"gan02\" los l\u00edmites de confianza y el coeficiente de variaci\u00f3n",
    "de cada cifra, que el INEGI solo publica en Excel."
  ))
  expect_true("La tabla \"gan02\" solo trae datos de todo el pa\u00eds: se devuelve completa." %in% varias$mensajes)
  expect_length(attr(varias$datos, "fuente"), 3)
  expect_null(attr(varias$datos$agr01, "fuente"))
  expect_identical(varias$datos$gan02, callada(2025, tabla = "gan02"), ignore_attr = "fuente")
  # "nacional" es lo mismo que no indicar entidad
  expect_identical(callada(2025, "nacional", "agr01"), callada(2025, tabla = "agr01"))
})

test_that("con muchas tablas, el mensaje de lo que se agrega no las nombra a todas", {
  filas <- ena_tablas()[16:25, ]
  filas$celdas <- "filas"
  mensaje <- function(cuantas, claves = NULL) {
    leidas <- rep(list(list(agregadas = claves)), cuantas)
    sub("\n$", "", testthat::capture_messages(ena_avisar_agregados(filas[seq_len(cuantas), ], leidas)))
  }
  cinco <- "^ena\\(\\) agrega a las tablas (\"[a-z0-9_]+\", ){4}\"[a-z0-9_]+\""
  expect_match(mensaje(6), paste0(cinco, " y \"[a-z0-9_]+\" los l\u00edmites"))
  expect_match(mensaje(10), paste0(cinco, " y 5 m\u00e1s los l\u00edmites"))
  expect_match(mensaje(1, "CVE_ENT"), "\" la clave `CVE_ENT` y los l\u00edmites de confianza", fixed = TRUE)
  filas$celdas <- ""
  expect_identical(mensaje(3), character())
})

test_that("si el INEGI no publica un archivo, el error lo dice y no queda nada a medias", {
  testthat::skip_if_not_installed("readxl")
  ena_local()
  # El tabulado de "agr09" no tiene muestra
  expect_error(callada(2025, tabla = "agr09"), "ena2025_agr09[.]xlsx")
  expect_identical(list.files(file.path(tempdir(), "importinegi", "ena")), "conjunto_de_datos_ena_2025_csv.zip")
  # La "cria03" existe en el registro y no en la muestra
  expect_error(callada(2017, tabla = "soci02"), "\"soci02\" de 2017: el archivo no trae sus filas", fixed = TRUE)
})
