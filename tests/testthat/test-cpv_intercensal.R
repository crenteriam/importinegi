# Las direcciones salen del registro real del paquete. Los archivos son las
# muestras de fixtures/intercensal (datos inventados con la forma de los
# archivos del INEGI; ver data-raw/muestras_intercensal.R), que el servidor
# local entrega para Aguascalientes (01), Colima (06), el archivo nacional de la
# muestra de 2025 y el XLSX de los resultados de 2025.

# Registro -----------------------------------------------------------------------

test_that("el registro tiene la muestra y los resultados de la Encuesta Intercensal", {
  muestra15 <- poblacion_archivos("intercensal", 2015L, "muestra")
  expect_identical(muestra15$clave, sprintf("%02d", 1:32))
  expect_identical(unique(muestra15$formato), "csv")
  # En 2015 el titulo es solo el nombre de la entidad; el del Estado de Mexico
  # trae espacios de no separacion
  expect_match(muestra15$url[muestra15$clave == "15"], "/intercensal/2015/microdatos/eic2015_15_csv\\.zip$")
  expect_equal(sum(muestra15$bytes) / 1024^2, 814, tolerance = 0.001)

  muestra25 <- poblacion_archivos("intercensal", 2025L, "muestra")
  expect_identical(muestra25$clave, sprintf("%02d", 0:32))
  expect_match(muestra25$url[1], "/eic/2025/microdatos/eic2025_micro_00_csv\\.zip$")
  expect_equal(muestra25$bytes[1] / 1024^2, 727)

  resultados <- poblacion_archivos("intercensal", 2025L, "resultados")
  expect_identical(resultados$clave, "00")
  expect_identical(resultados$formato, "xlsx")
  expect_match(resultados$url, "/eic/2025/microdatos/eic2025_micro_105\\.xlsx$")
  # La documentacion (clasificaciones en CSV, descriptores) no se toma por datos
  expect_false(any(grepl("889463931966|_fd", c(muestra15$url, muestra25$url, resultados$url))))
})

# Muestra de 2015 -----------------------------------------------------------------

test_that("cpv_intercensal() descarga Aguascalientes por omision en 2015 y lo avisa", {
  servidor <- censo_local()
  mensajes <- testthat::capture_messages(personas <- cpv_intercensal(2015))
  expect_match(
    mensajes[1],
    "No indicaste `estado`: se descarga la muestra de Aguascalientes. Para todo el pa\u00eds usa estado = \"nacional\" \\(32 archivos, 814 MB en total\\)."
  )
  expect_identical(descargas_censo(servidor), 1L)
  expect_match(attr(personas, "fuente"), "/intercensal/2015/microdatos/eic2015_01_csv\\.zip$")
  expect_named(personas, c("ID_VIV", "ID_PERSONA", "ENT", "NOM_ENT", "MUN", "NOM_MUN", "LOC50K", "NOM_LOC",
                           "COBERTURA", "ESTRATO", "UPM", "FACTOR", "NUMPER", "SEXO", "EDAD", "INGTRMEN", "TAMLOC"))
  # Claves, identificadores y variables del diseño muestral como texto; las
  # respuestas, incluso con ceros a la izquierda, como numero
  expect_identical(personas$ENT, rep("01", 3))
  expect_identical(personas$MUN, rep("001", 3))
  # Las localidades de menos de 50 mil habitantes tienen la clave "0000"
  expect_identical(personas$LOC50K, c("0001", "0001", "0000"))
  expect_identical(personas$ID_VIV, c("10010000001", "10010000001", "10010000002"))
  expect_identical(personas$ID_PERSONA[3], "1001000000203")
  expect_identical(personas$UPM, c("000120", "000120", "000121"))
  expect_identical(personas$ESTRATO, rep("01-001-03", 3))
  expect_identical(personas$EDAD, c(34L, 8L, 0L))
  expect_identical(personas$INGTRMEN, c(8500L, 0L, NA))
  expect_identical(personas$NUMPER, 1:3)
  expect_identical(personas$COBERTURA, rep(2L, 3))
  expect_identical(personas$FACTOR, c(15L, 15L, 22L))
  expect_identical(suppressMessages(cpv_intercensal(2015, tabla = "personas")), personas)

  viviendas <- suppressMessages(cpv_intercensal(2015, tabla = "Viviendas"))
  expect_identical(viviendas$ID_VIV, c("10010000001", "10010000002"))
  expect_identical(viviendas$NUMPERS, c(2L, 1L))
  expect_identical(viviendas$INGTRHOG, c(12000L, 24000L))
  expect_true(all(personas$ID_VIV %in% viviendas$ID_VIV))
})

test_that("cpv_intercensal() lee la muestra de 2015 de otra entidad, con acentos", {
  censo_local()
  mensajes <- testthat::capture_messages(colima <- cpv_intercensal(2015, estado = "Colima"))
  # Con `estado` no hay aviso de Aguascalientes; sin `tabla`, si el de la tabla
  expect_false(any(grepl("No indicaste `estado`", mensajes)))
  expect_true(any(grepl("No indicaste `tabla`: se descarga \"personas\"\\. Otras tablas de la base \"muestra\" de 2015: \"viviendas\"\\.", mensajes)))
  expect_identical(colima$NOM_MUN, rep("Villa de \u00c1lvarez", 2))
  expect_identical(colima$EDAD, c(41L, 39L))
  expect_identical(suppressMessages(cpv_intercensal(2015, estado = 6)), colima)
})

test_that("cpv_intercensal() combina las entidades de la muestra de 2015 con estado = 'nacional'", {
  censo_local()
  withr::local_options(importinegi.registro_archivos = registro_reducido("intercensal", 2015L, "muestra", c("01", "06")))
  mensajes <- testthat::capture_messages(nacional <- cpv_intercensal(2015, estado = "nacional"))
  expect_true(any(grepl("Se descargar\u00e1n 2 archivos del INEGI", mensajes)))
  expect_false(any(grepl("memoria", mensajes)))
  expect_identical(nacional$ENT, c("01", "01", "01", "06", "06"))
  expect_identical(nacional$EDAD, c(34L, 8L, 0L, 41L, 39L))
  expect_length(attr(nacional, "fuente"), 2L)
  varias <- suppressMessages(cpv_intercensal(2015, estado = c("Colima", "Aguascalientes")))
  expect_identical(varias$ENT, c("06", "06", "01", "01", "01"))
})

test_that("cpv_intercensal() avisa de la memoria en las muestras de mas de 300 MB", {
  censo_local()
  registro <- registro_reducido("intercensal", 2015L, "muestra", c("01", "06"))
  grandes <- registro$proyecto == "eic" & registro$edicion %in% 2015L & registro$formato == "csv"
  registro$bytes[grandes] <- 200 * 1024^2
  withr::local_options(importinegi.registro_archivos = registro)
  mensajes <- testthat::capture_messages(cpv_intercensal(2015, estado = "nacional"))
  expect_true(any(grepl(
    "Leer esta muestra \\(400 MB comprimidos\\) puede requerir m\u00e1s memoria de la que tienen muchas computadoras. Si solo necesitas algunas entidades, ind\u00edcalas en `estado`.",
    mensajes
  )))
  # Una sola entidad no llega al umbral
  mensajes <- testthat::capture_messages(cpv_intercensal(2015, estado = "Colima"))
  expect_false(any(grepl("memoria", mensajes)))
})

# Muestra de 2025 -----------------------------------------------------------------

test_that("cpv_intercensal() descarga las tres tablas de la muestra de 2025", {
  servidor <- censo_local()
  mensajes <- testthat::capture_messages(personas <- cpv_intercensal(2025))
  expect_match(
    mensajes[1],
    "se descarga la muestra de Aguascalientes. Para todo el pa\u00eds usa estado = \"nacional\" \\(archivo nacional de 727 MB\\)."
  )
  expect_identical(descargas_censo(servidor), 1L)
  expect_match(attr(personas, "fuente"), "/eic/2025/microdatos/eic2025_micro_01_csv\\.zip$")
  # La muestra trae ademas un diccionario de personas, que se ignora
  expect_false("NOMBRE_CAMPO" %in% names(personas))
  expect_identical(personas$FACTOR, c(12L, 12L, 17L))
  expect_identical(personas$EDAD, c(34L, 8L, 0L))
  # En 2025 las claves se llaman CVE_ENT y CVE_MUN, y CVEGEO une las dos: en la
  # muestra tiene cinco digitos y no se completa a nueve, como en los resultados
  expect_identical(personas$CVE_ENT, rep("01", 3))
  expect_identical(personas$CVE_MUN, rep("001", 3))
  expect_identical(personas$CVEGEO, rep("01001", 3))
  expect_identical(personas$LOC50K, c("0001", "0001", "0000"))
  expect_identical(personas$ID_PERSONA[3], "01001000000200003")
  expect_identical(personas$ESTRATO, rep("01-001-0000-030", 3))
  expect_identical(personas$INGTRMEN, c(8500L, 0L, NA))

  viviendas <- suppressMessages(cpv_intercensal(2025, tabla = "viviendas"))
  expect_identical(viviendas$ID_VIV, c("010010000001", "010010000002"))
  expect_identical(viviendas$NUMPERS, c(2L, 1L))
  expect_true(all(personas$ID_VIV %in% viviendas$ID_VIV))
  migrantes <- suppressMessages(cpv_intercensal(2025, estado = "Colima", tabla = "migrantes"))
  expect_identical(migrantes$CVE_ENT, "06")
  expect_identical(migrantes$ID_MII, "06010000000101")
  expect_identical(migrantes$MEDAD, 27L)
  expect_identical(migrantes$MPAIDES_C, 221L)
  expect_identical(migrantes$UPM, "00120")
})

test_that("cpv_intercensal() devuelve las tres tablas de la muestra de 2025 con una sola descarga", {
  servidor <- censo_local()
  mensajes <- testthat::capture_messages(
    tablas <- cpv_intercensal(2025, estado = "Colima", tabla = c("personas", "viviendas", "migrantes"))
  )
  expect_identical(descargas_censo(servidor), 1L)
  expect_identical(sum(grepl("^Descargando ", mensajes)), 1L)
  expect_identical(sum(grepl("se lee de los archivos ya descargados", mensajes)), 2L)
  expect_named(tablas, c("personas", "viviendas", "migrantes"))
  expect_true(all(vapply(tablas, is.data.frame, logical(1))))
  expect_identical(tablas$migrantes, suppressMessages(cpv_intercensal(2025, estado = "Colima", tabla = "migrantes")))
  expect_identical(tablas$viviendas, suppressMessages(cpv_intercensal(2025, estado = "Colima", tabla = "viviendas")))
  expect_identical(tablas$personas, suppressMessages(cpv_intercensal(2025, estado = "Colima")))
  expect_match(attr(tablas, "fuente"), "eic2025")
  expect_false(any(file.exists(ruta_reintento(attr(tablas, "fuente")))))
  # Una tabla repetida cuenta una vez: con una sola, un data.frame
  expect_s3_class(suppressMessages(cpv_intercensal(2025, estado = "Colima", tabla = c("migrantes", "Migrantes"))), "data.frame")
  # Con la copia local activada tampoco se repite la descarga ni su mensaje
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = withr::local_tempdir())
  mensajes <- testthat::capture_messages(
    dos <- cpv_intercensal(2025, estado = "Colima", tabla = c("viviendas", "migrantes"))
  )
  # Cinco descargas en las llamadas anteriores y una en esta
  expect_identical(descargas_censo(servidor), 6L)
  expect_identical(sum(grepl("^Descargando |Usando la copia local", mensajes)), 1L)
  expect_identical(dos$migrantes, tablas$migrantes)
})

test_that("cpv_intercensal() descarga el archivo nacional de la muestra de 2025 con estado = 'nacional'", {
  servidor <- censo_local()
  mensajes <- testthat::capture_messages(nacional <- cpv_intercensal(2025, estado = "nacional", tabla = "viviendas"))
  expect_identical(descargas_censo(servidor), 1L)
  expect_match(attr(nacional, "fuente"), "/eic2025_micro_00_csv\\.zip$")
  expect_identical(nacional$CVE_ENT, c("01", "01", "06"))
  # Un solo archivo de 727 MB: no hay aviso de varios archivos, si de memoria
  expect_false(any(grepl("Se descargar", mensajes)))
  expect_true(any(grepl("Leer esta muestra \\(727 MB comprimidos\\)", mensajes)))
})

# Resultados por localidad de 50 000 y mas habitantes (2025) -----------------------

test_that("cpv_intercensal() lee los resultados de 2025 y devuelve las localidades por omision", {
  testthat::skip_if_not_installed("readxl")
  servidor <- censo_local()
  mensajes <- testthat::capture_messages(localidades <- cpv_intercensal(2025, "resultados"))
  expect_false(any(grepl("No indicaste `estado`", mensajes, fixed = TRUE)))
  # La base tiene 60 filas: 15 de localidades y 45 de totales. Es el ultimo mensaje
  expect_identical(sub("\n$", "", mensajes[length(mensajes)]), paste0(
    "No indicaste `nivel`: se devuelven solo las localidades. Se quitaron 45 filas que el INEGI publica en la base ",
    "\"resultados\" de 2025: los totales del pa\u00eds, por entidad, por municipio y de las localidades de menos de ",
    "50,000 habitantes. Para conservarlas usa nivel = \"todos\"."
  ))
  expect_identical(descargas_censo(servidor), 1L)
  expect_match(attr(localidades, "fuente"), "/eic/2025/microdatos/eic2025_micro_105\\.xlsx$")
  expect_named(localidades, c("CVEGEO", "CVE_ENT", "NOM_ENT", "CVE_MUN", "NOM_MUN", "CVE_LOC", "NOM_LOC",
                              "ESTIMADOR", "POBTOT", "PROM_HNV", "PCN_POB_AFRO"))
  # Tres localidades, cinco estimaciones de cada una. Las claves son texto con
  # ceros a la izquierda
  expect_identical(nrow(localidades), 15L)
  expect_identical(unique(localidades$CVEGEO), c("010010001", "060020001", "060100001"))
  expect_identical(unique(localidades$CVE_ENT), c("01", "06"))
  expect_identical(unique(localidades$CVE_LOC), "0001")
  expect_identical(localidades$ESTIMADOR[1:5],
                   c("Valor", "Error est\u00e1ndar", "L\u00edmite inferior de confianza", "L\u00edmite superior de confianza",
                     "Coeficiente de variaci\u00f3n"))
  puntual <- localidades[localidades$ESTIMADOR == "Valor", ]
  expect_type(localidades$POBTOT, "double")
  expect_equal(puntual$POBTOT, c(900000, 250000, 150000))
  expect_equal(puntual$PROM_HNV, c(1.89, 1.94, 1.96))
  expect_identical(puntual$NOM_LOC[3], "Ciudad de Villa de \u00c1lvarez")
  # El dato que no aplica ("NA") es NA; la columna es numerica
  expect_type(localidades$PCN_POB_AFRO, "double")
  expect_identical(is.na(puntual$PCN_POB_AFRO), c(FALSE, FALSE, TRUE))
  expect_equal(puntual$PCN_POB_AFRO[1:2], c(2.4, 2.4))
  # Los nombres llegan como los publica el INEGI: un asterisco en el municipio
  # indica que se censo
  expect_identical(puntual$NOM_MUN, c("Aguascalientes", "Colima", "Villa de \u00c1lvarez*"))
})

test_that("cpv_intercensal() filtra los niveles de los resultados", {
  testthat::skip_if_not_installed("readxl")
  censo_local()
  municipios <- suppressMessages(cpv_intercensal(2025, "resultados", nivel = "municipio"))
  expect_identical(unique(paste(municipios$CVE_ENT, municipios$CVE_MUN)), c("01 001", "01 005", "06 002", "06 010"))
  expect_equal(municipios$POBTOT[municipios$ESTIMADOR == "Valor"], c(1000000, 500000, 300000, 200000))
  # En el municipio de muestra insuficiente (**), los indicadores conservan la
  # marca "MI" y por eso se devuelven como texto; la poblacion si se publica
  expect_identical(unique(municipios$NOM_MUN), c("Aguascalientes", "Jes\u00fas Mar\u00eda**", "Colima", "Villa de \u00c1lvarez*"))
  insuficiente <- municipios$CVE_MUN == "005"
  expect_type(municipios$POBTOT, "double")
  expect_type(municipios$PROM_HNV, "character")
  expect_type(municipios$PCN_POB_AFRO, "character")
  expect_identical(unique(municipios$PROM_HNV[insuficiente]), "MI")
  expect_identical(unique(municipios$PCN_POB_AFRO[insuficiente]), "MI")
  expect_false(anyNA(municipios$PROM_HNV[!insuficiente]))
  expect_false(anyNA(suppressWarnings(as.numeric(municipios$PROM_HNV[!insuficiente]))))
  # El tipo se decide con las filas que se devuelven: sin el municipio de
  # muestra insuficiente, los mismos indicadores son numeros
  colima <- suppressMessages(cpv_intercensal(2025, "resultados", estado = "Colima", nivel = "municipio"))
  expect_identical(unique(colima$CVE_ENT), "06")
  expect_type(colima$PROM_HNV, "double")
  expect_type(colima$PCN_POB_AFRO, "double")
  entidades <- suppressMessages(cpv_intercensal(2025, "resultados", nivel = "entidad"))
  expect_type(entidades$PROM_HNV, "double")

  todos <- suppressMessages(cpv_intercensal(2025, "resultados", nivel = "todos"))
  expect_identical(nrow(todos), 60L)
  expect_identical(todos$CVEGEO[1], "000000000")
  # El agregado de las localidades menores de cada entidad (997/9997) solo
  # aparece con nivel = "todos"
  agregados <- todos[todos$CVE_MUN == "997", ]
  expect_identical(unique(agregados$CVE_LOC), "9997")
  expect_identical(unique(agregados$CVEGEO), c("019979997", "069979997"))
  puntual <- todos[todos$ESTIMADOR == "Valor", ]
  # Las localidades mas el agregado suman la entidad
  entidades <- puntual[puntual$CVE_MUN == "000" & puntual$CVE_ENT != "00", ]
  detalle <- puntual[puntual$CVE_LOC != "0000", ]
  expect_equal(as.vector(tapply(detalle$POBTOT, detalle$CVE_ENT, sum)), entidades$POBTOT)

  nacional <- suppressMessages(cpv_intercensal(2025, "resultados", nivel = "nacional"))
  expect_identical(nrow(nacional), 5L)
  expect_equal(nacional$POBTOT[nacional$ESTIMADOR == "Valor"], 2000000)
  dos <- suppressMessages(cpv_intercensal(2025, "resultados", nivel = c("entidad", "localidad")))
  expect_identical(nrow(dos), 25L)
})

test_that("cpv_intercensal() conserva las filas de las entidades pedidas en los resultados", {
  testthat::skip_if_not_installed("readxl")
  servidor <- censo_local()
  mensajes <- testthat::capture_messages(colima <- cpv_intercensal(2025, "resultados", estado = "Colima", nivel = "todos"))
  expect_true(any(grepl(
    "El INEGI publica los principales resultados por localidad de 50 000 y m\u00e1s habitantes de 2025 en un solo archivo nacional: se descarga ese archivo \\(28 MB\\) y se conservan las filas de Colima.",
    mensajes
  )))
  expect_identical(descargas_censo(servidor), 1L)
  expect_identical(unique(colima$CVE_ENT), "06")
  expect_identical(nrow(colima), 30L)
  expect_identical(attr(colima, "fuente"), poblacion_archivos("intercensal", 2025L, "resultados")$url)

  # Lo que se pide con `nivel` no lleva aviso
  expect_false(any(grepl("No indicaste `nivel`", mensajes, fixed = TRUE)))

  mensajes <- testthat::capture_messages(varias <- cpv_intercensal(2025, "resultados", estado = c("ags", "col")))
  expect_true(any(grepl("se conservan las filas de Aguascalientes, Colima", mensajes)))
  # Se cuentan solo las filas de esas entidades: el total del pais no es de ninguna
  expect_match(mensajes, "Se quitaron 40 filas .*: los totales por entidad, por municipio y de las localidades", all = FALSE)
  expect_identical(unique(varias$CVE_ENT), c("01", "06"))
  expect_identical(nrow(varias), 15L)
  expect_error(
    cpv_intercensal(2025, "resultados", estado = "Colima", nivel = "nacional"),
    "`nivel = \"nacional\"` solo est\u00e1 en el archivo nacional"
  )
})

test_that("cpv_intercensal() pide readxl antes de descargar los resultados", {
  servidor <- censo_local()
  local_mocked_bindings(requiere_paquete = function(paquete) detener("falta el paquete ", paquete))
  expect_error(cpv_intercensal(2025, "resultados"), "falta el paquete readxl")
  expect_identical(descargas_censo(servidor), 0L)
  # La muestra no lo necesita
  expect_no_error(suppressMessages(cpv_intercensal(2025)))
})

test_that("la lectura de XLSX encuentra la tabla o avisa que no la hay", {
  testthat::skip_if_not_installed("readxl")
  datos <- leer_tabla(muestra("intercensal/resultados2025_00.xlsx"))
  expect_identical(nrow(datos), 60L)
  expect_identical(names(datos)[1:3], c("CVEGEO", "CVE_ENT", "NOM_ENT"))
  expect_type(datos$POBTOT, "character")
  # Las marcas del INEGI llegan como texto; se limpian despues
  expect_true(all(c("MI", "NA") %in% datos$PCN_POB_AFRO))
  expect_error(leer_tabla(muestra("intercensal/sin_claves.xlsx")),
               "ninguna hoja tiene una columna con la clave de la entidad")
})

test_that("la lectura de XLSX encuentra la tabla aunque tenga titulo, notas y claves numericas", {
  testthat::skip_if_not_installed("readxl")
  # Si el INEGI cambiara la forma del archivo: se descartan el titulo, la fila
  # vacia, la nota al pie y la hoja de notas
  datos <- leer_tabla(muestra("intercensal/con_titulo.xlsx"))
  expect_named(datos, c("CVEGEO", "CVE_ENT", "NOM_ENT", "CVE_MUN", "CVE_LOC", "ESTIMADOR", "POBTOT"))
  expect_identical(nrow(datos), 2L)
  # Las claves escritas como numeros vuelven como texto con ceros a la izquierda
  claves <- poblacion_normalizar_claves(datos, "resultados")
  expect_identical(claves$CVEGEO, c("010010001", "060020001"))
  expect_identical(claves$CVE_ENT, c("01", "06"))
  expect_identical(claves$CVE_MUN, c("001", "002"))
  expect_identical(claves$CVE_LOC, c("0001", "0001"))
})

test_that("las marcas de dato faltante dependen de la base y no se buscan en los nombres", {
  expect_identical(poblacion_faltantes("iter"), c("*", "N/D", "N/A"))
  expect_identical(poblacion_faltantes("resultados"), "NA")
  expect_null(poblacion_faltantes("muestra"))
  datos <- data.frame(CVE_ENT = "01", NOM_LOC = "NA", ESTIMADOR = "MI", TGF = c("MI"), PROM_HNV = "NA",
                      POBTOT = "*", stringsAsFactors = FALSE)
  limpio <- limpiar_faltantes(datos, poblacion_faltantes("resultados"),
                              excepto = poblacion_identificacion(datos, "resultados"))
  expect_identical(limpio$NOM_LOC, "NA")
  expect_identical(limpio$ESTIMADOR, "MI")
  # "MI" (muestra insuficiente) se conserva; "NA" (no aplica) pasa a NA
  expect_identical(c(limpio$TGF, limpio$PROM_HNV), c("MI", NA_character_))
  # "*" no es una marca de esta base
  expect_identical(limpio$POBTOT, "*")
  expect_null(poblacion_identificacion(datos, "iter"))
})

test_that("cpv_intercensal() avisa si el INEGI no tiene el archivo XLSX", {
  servidor <- censo_local()
  expect_error(
    suppressMessages(inegi_descargar("/contenidos/programas/eic/2025/microdatos/eic2025_micro_999.xlsx")),
    "El INEGI no tiene publicado el archivo"
  )
})

# Argumentos y mensajes cruzados ---------------------------------------------------

test_that("cpv_intercensal() valida sus argumentos y remite a cpv_censo() y cpv_conteo()", {
  expect_error(cpv_intercensal(), "Falta indicar el a\u00f1o en `year`")
  expect_error(cpv_intercensal(2020), "corresponde al Censo de Poblaci\u00f3n y Vivienda, no a la Encuesta Intercensal: usa cpv_censo\\(2020\\)")
  expect_error(cpv_intercensal(2005), "corresponde al Conteo de Poblaci\u00f3n y Vivienda, no a la Encuesta Intercensal: usa cpv_conteo\\(2005\\)")
  expect_error(cpv_censo(2015), "corresponde a la Encuesta Intercensal, no al Censo de Poblaci\u00f3n y Vivienda: usa cpv_intercensal\\(2015\\)")
  expect_error(cpv_conteo(2025), "corresponde a la Encuesta Intercensal, no al Conteo de Poblaci\u00f3n y Vivienda: usa cpv_intercensal\\(2025\\)")
  expect_error(cpv_intercensal(2010), "A\u00f1os disponibles en cpv_intercensal\\(\\): 2015, 2025")
  expect_error(cpv_intercensal(2015, "resultados"), "La base \"resultados\" no existe para 2015: el INEGI la publica para 2025")
  expect_error(cpv_intercensal(2015, "iter"), "`base = \"iter\"` no es una opci\u00f3n v\u00e1lida. Bases de 2015: \"muestra\"")
  expect_error(cpv_intercensal(2015, tabla = "migrantes"), "migrantes")
  expect_error(cpv_intercensal(2025, "resultados", tabla = "personas"), "`tabla` solo se usa con la base \"muestra\"")
  expect_error(cpv_intercensal(2015, nivel = "municipio"), "`nivel` solo se usa con la base \"resultados\"")
  expect_error(cpv_intercensal(2025, "resultados", nivel = "manzana"), "no es una opci\u00f3n v\u00e1lida para la base \"resultados\"")
})
