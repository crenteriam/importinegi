# Pruebas en vivo de ena(): descargan del INEGI las 265 tablas de la Encuesta Nacional
# Agropecuaria, con los cinco archivos de datos abiertos (4 MB) y 206 tabulados en Excel (14 MB).
# Solo corren con IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# Comprueban, con la funcion del paquete, lo que se leyo de esos archivos el 28 de diciembre de
# 2026 con otro programa: las tablas, las filas y las cifras de cada edicion, las claves de las
# entidades y los totales publicados. Tambien comprueban lo que afirman la ayuda y la viñeta.

en_silencio <- function(...) suppressMessages(ena(...))

# Forma de cualquier tabla: columnas, tipos, claves y niveles. Devuelve sus filas y las cifras que
# no son NA.
revisar_tabla_ena <- function(datos, fila) {
  etiqueta <- paste(fila$year, fila$tabla)
  de_texto <- vapply(datos, is.character, logical(1))
  expect_true(all(de_texto | vapply(datos, is.double, logical(1))), info = etiqueta)
  expect_identical(names(datos)[!names(datos) %in% ena_textos()], names(datos)[!de_texto], info = etiqueta)
  expect_identical(anyDuplicated(names(datos)), 0L, info = etiqueta)
  niveles <- ena_niveles_de(fila)
  if ("entidad" %in% niveles) {
    expect_true(all(grepl("^(0[0-9]|[12][0-9]|3[0-2])$", datos$CVE_ENT) | is.na(datos$CVE_ENT)), info = etiqueta)
    expect_gt(length(unique(datos$CVE_ENT)), 2)
    expect_identical("00" %in% datos$CVE_ENT, "nacional" %in% niveles, info = etiqueta)
  }
  expect_identical("CVE_MUN" %in% names(datos), "municipio" %in% niveles, info = etiqueta)
  con_precision <- "COEFICIENTE_DE_VARIACION" %in% names(datos) || "TIPO_DATO" %in% names(datos)
  if (fila$tabla != "pecuaria_nac_aves") {
    expect_identical(con_precision, fila$precision == "si", info = etiqueta)
  }
  c(nrow(datos), sum(vapply(datos[!de_texto], function(x) sum(!is.na(x)), integer(1))))
}

test_that("EN VIVO: las 265 tablas tienen sus claves, sus filas y las cifras esperadas", {
  en_vivo()
  testthat::skip_if_not_installed("readxl")
  # Tablas, filas, cifras, tablas corregidas y tablas con cifras de precision baja
  esperado <- list(
    "2012" = c(10, 370, 4205, 5, 1), "2014" = c(5, 495, 8004, 4, 2), "2017" = c(153, 265043, 310598, 1, 61),
    "2019" = c(47, 1632, 6084, 4, 17), "2025" = c(50, 2100, 7647, 2, 25)
  )
  registro <- ena_tablas()
  for (year in names(esperado)) {
    propias <- registro[registro$year == as.integer(year), ]
    mensajes <- capture_messages(tablas <- ena(year, tabla = propias$tabla))
    expect_identical(names(tablas), propias$tabla)
    medidas <- vapply(seq_along(tablas), function(i) revisar_tabla_ena(tablas[[i]], propias[i, ]), numeric(2))
    cuenta <- c(
      length(tablas), rowSums(medidas), sum(grepl("^ena\\(\\) corrige", mensajes)), sum(grepl("^Precisi\u00f3n baja", mensajes))
    )
    cat("[en vivo] Encuesta Nacional Agropecuaria ", year, ": ", paste(cuenta, collapse = ", "), "\n", sep = "")
    expect_identical(cuenta, esperado[[year]], info = year)
    textos <- unlist(lapply(tablas, function(datos) c(names(datos), textos_distintos(datos), attr(datos, "nota"))))
    revisar_texto(paste("Encuesta Nacional Agropecuaria", year), data.frame(texto = unique(textos)))
  }
})

test_that("EN VIVO: los totales son los que public\u00f3 el INEGI", {
  en_vivo()
  testthat::skip_if_not_installed("readxl")
  # Superficie sembrada y produccion de maiz blanco, y bovinos
  # https://www.inegi.org.mx/programas/ena/2025/
  una <- function(datos, ...) {
    filas <- Reduce(`&`, Map(function(columna, valor) datos[[columna]] %in% valor, names(list(...)), list(...)))
    datos$VALOR[filas]
  }
  cultivos <- en_silencio(2012, tabla = "agricola_nac_estimacion")
  expect_equal(cultivos$III13B_N_MAIZ_GRANO[1], 8397402.71)
  expect_equal(cultivos$III13E_N_MAIZ_GRANO[1], 26443853.09)
  expect_equal(en_silencio(2014, tabla = "agricola_nacional")$AA111_17_MAIZ_BLANCO[1], 21087445.4)
  maiz17 <- una(en_silencio(2017, tabla = "agri02"), AGRUPACION3 = "Ma\u00edz blanco", DESCRIPCION = "Producci\u00f3n-Toneladas")
  expect_equal(maiz17, 23142193.13, tolerance = 1e-8)
  maiz19 <- una(en_silencio(2019, tabla = "nac_agri01"), DENOMINACION = "Ma\u00edz blanco", VARIABLE = "Producci\u00f3n Anuales")
  expect_equal(maiz19, 25811328.12, tolerance = 1e-8)
  anuales <- en_silencio(2025, tabla = "agr01")
  maiz25 <- una(anuales, CVE_ENT = "00", NOM_CULT = "Ma\u00edz grano blanco", NEM_VAR = "TON_AGCA")
  expect_equal(maiz25, 20446409.71, tolerance = 1e-8)
  expect_equal(en_silencio(2017, tabla = "cria01")$VALOR[1], 31948273.99, tolerance = 1e-8)
  # La suma de las entidades es la del pais, en la tabla que ena() lee de Excel
  bovinos <- en_silencio(2025, tabla = "gan02b")
  expect_equal(bovinos$VALOR[1], 24027332.23, tolerance = 1e-8)
  expect_equal(sum(bovinos$VALOR[-1]), bovinos$VALOR[1], tolerance = 1e-8)
  expect_identical(bovinos$VALOR[1], en_silencio(2025, tabla = "gan02")$VALOR[1])
})

test_that("EN VIVO: lo que se corrige y lo que no", {
  en_vivo()
  testthat::skip_if_not_installed("readxl")
  # Maiz blanco del Estado de Mexico en 2014, que los datos abiertos llaman "Ciudad de México"
  cultivos <- en_silencio(2014, "Estado de M\u00e9xico", "agricola_entidad")
  expect_identical(unique(cultivos$ENTIDAD), "M\u00e9xico")
  sembrada <- cultivos[cultivos$CULTIVO == "Superficie sembrada de Ma\u00edz blanco", ]
  expect_true(sembrada$ESTIMACION > sembrada$LIMITE_DE_CONFIANZA_INFERIOR)
  expect_true(sembrada$ESTIMACION < sembrada$LIMITE_DE_CONFIANZA_SUPERIOR)
  # La piña de Veracruz
  veracruz <- en_silencio(2017, "Veracruz", "ent_agri03")
  pina <- veracruz[veracruz$AGRUPACION3 == "Pi\u00f1a" & veracruz$DESCRIPCION == "Producci\u00f3n-Toneladas", ]
  expect_equal(pina$VALOR, 1424020.01, tolerance = 1e-8)
  # Los cultivos de Oaxaca llevan los indicadores de otro
  expect_message(
    ena(2017, "Oaxaca", "ent_agri03"),
    "En 27 filas de la tabla \"ent_agri03\", los indicadores de precisi\u00f3n que publica el INEGI no corresponden a la cifra",
    fixed = TRUE
  )
  # El chile de Chihuahua en 2019
  chile <- en_silencio(2019, "Chihuahua", "ent_agri02")
  chile <- chile[chile$DENOMINACION == "Chile", ]
  expect_equal(sort(chile$VALOR), c(25.956, 25.956, 1297.8, 37592.5688, 37932.7839, 528700.513248))
})

test_that("EN VIVO: lo que dicen la ayuda y la vi\u00f1eta sobre los datos", {
  en_vivo()
  testthat::skip_if_not_installed("readxl")
  anuales <- en_silencio(2025, tabla = "agr01")
  perennes <- en_silencio(2025, tabla = "agr09")
  por_entidad <- rbind(anuales, perennes)
  por_entidad <- por_entidad[por_entidad$CVE_ENT != "00", ]
  expect_identical(nrow(por_entidad), 273L)
  expect_identical(sum(por_entidad$COEFICIENTE_DE_VARIACION >= 30), 110L)
  # Cada cultivo trae solo las entidades donde la muestra es representativa
  cultivos <- unique(c(anuales$NOM_CULT, perennes$NOM_CULT))
  expect_length(cultivos, 40)
  expect_length(setdiff(cultivos, por_entidad$NOM_CULT), 12)
  produccion <- anuales[anuales$NEM_VAR == "TON_AGCA", ]
  expect_identical(sum(produccion$NOM_CULT == "Ma\u00edz grano blanco"), 32L)
  frijol <- produccion[produccion$NOM_CULT == "Frijol", ]
  expect_identical(nrow(frijol), 4L)
  expect_equal(sum(frijol$VALOR[-1]) / frijol$VALOR[1], 0.57, tolerance = 0.005)
  # El jitomate de 2017 en agricultura protegida
  jitomate <- en_silencio(2017, tabla = "agri01")
  jitomate <- jitomate[jitomate$AGRUPACION3 == "Jitomate (tomate rojo)", ]
  protegida <- jitomate$VALOR[jitomate$DESCRIPCION == "Tipo de agricultura-Protegida-Producci\u00f3n-Toneladas"]
  expect_equal(protegida / jitomate$VALOR[jitomate$DESCRIPCION == "Producci\u00f3n total-Toneladas"], 0.61, tolerance = 0.005)
  # "Resto de entidades" no tiene clave en tres tablas de 2017
  for (tabla in c("ent_agri04", "ent_cria02", "ent_cria08")) {
    datos <- en_silencio(2017, tabla = tabla)
    expect_identical(unique(datos$AGRUPACION2[is.na(datos$CVE_ENT)]), "Resto de entidades", info = tabla)
  }
  # El cuadro municipal
  municipal <- en_silencio(2017, tabla = "mun_agri13")
  expect_length(unique(paste(municipal$CVE_ENT, municipal$CVE_MUN)[municipal$CVE_MUN != "000"]), 1219)
  # Lo que se puede leer sin readxl
  expect_identical(sum(!nzchar(ena_tablas()$tabulado)), 59L)
})

test_that("EN VIVO: los ejemplos de la ayuda y de la vi\u00f1eta", {
  en_vivo()
  testthat::skip_if_not_installed("readxl")
  sinaloa <- en_silencio(2025, estado = "Sinaloa", tabla = "agr01")
  expect_identical(nrow(sinaloa), 18L)
  expect_gt(length(attr(sinaloa, "nota")), 0)
  expect_identical(nrow(subset(sinaloa, COEFICIENTE_DE_VARIACION < 30)), 6L)
  tablas <- en_silencio(2017, tabla = c("cria01", "ent_cria02"))
  expect_identical(vapply(tablas, nrow, integer(1)), c(cria01 = 9L, ent_cria02 = 240L))
  # El diccionario de 2014 describe las columnas de sus tablas
  diccionario <- en_silencio(2014, tabla = "diccionario")
  for (tabla in unique(diccionario$TABLA)) {
    columnas <- names(en_silencio(2014, tabla = tabla))
    expect_setequal(diccionario$COLUMNA[diccionario$TABLA == tabla], setdiff(columnas, "CVE_ENT"))
  }
  ganado <- subset(en_silencio(2014, tabla = "pecuaria_entidad"), TIPO_DATO == "Estimaci\u00f3n")
  expect_identical(nrow(ganado), 33L)
})
