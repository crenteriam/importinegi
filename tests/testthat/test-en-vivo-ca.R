# Pruebas en vivo de ca(): descargan del INEGI las 253 tablas del Censo Agropecuario (118 de
# 2022 y 135 de 2007), una por una, con 16 tabulados en Excel. Son unos 20 MB. Solo corren con
# IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# Comprueban, con la funcion del paquete, lo que se leyo de esos archivos el 28 de diciembre de
# 2026 con otro programa: las filas, las columnas y las cifras de cada edicion, las claves de los
# municipios y los totales publicados. Tambien comprueban lo que afirman la ayuda y la viñeta.

en_silencio <- function(...) suppressMessages(ca(...))

# Forma de cualquier tabla: columnas, tipos, claves y niveles. Devuelve sus filas, sus columnas y
# las cifras que no son NA.
revisar_tabla_ca <- function(datos, niveles, etiqueta) {
  de_texto <- vapply(datos, is.character, logical(1))
  expect_true(all(de_texto | vapply(datos, is.double, logical(1))), info = etiqueta)
  expect_identical(anyDuplicated(names(datos)), 0L, info = etiqueta)
  expect_identical("CVE_ENT" %in% names(datos), "entidad" %in% niveles, info = etiqueta)
  # Algunas tablas sin municipios traen la columna, siempre con "000"
  expect_identical(any(datos$CVE_MUN != "000"), "municipio" %in% niveles, info = etiqueta)
  claves <- intersect(c("CVE_ENT", "CVE_MUN"), names(datos))
  formas <- c(CVE_ENT = "^(0[0-9]|[12][0-9]|3[0-2])$", CVE_MUN = "^[0-9]{3}$")
  for (clave in claves) {
    expect_true(all(grepl(formas[[clave]], datos[[clave]])), info = paste(etiqueta, clave))
  }
  desglose <- intersect(unname(ca_desgloses()), names(datos))
  llave <- if (length(claves) > 0) datos[c(claves, desglose)] else datos[de_texto]
  expect_identical(anyDuplicated(llave), 0L, info = etiqueta)
  c(nrow(datos), ncol(datos), sum(vapply(datos[!de_texto], function(x) sum(!is.na(x)), integer(1))))
}

test_that("EN VIVO: las 253 tablas tienen sus claves, sus niveles y las cifras esperadas", {
  en_vivo()
  # Tablas, filas, columnas y cifras de cada edicion; tablas a las que se agregan claves y que se
  # leen del tabulado
  esperado <- list("2022" = c(118, 329975, 1854, 3812646, 51, 13), "2007" = c(135, 364911, 1268, 1786647, 135, 2))
  for (year in c(2022, 2007)) {
    indice <- ca(year, tabla = "indice")
    cuenta <- c(nrow(indice), 0, 0, 0, 0, 0)
    textos <- character()
    for (i in seq_len(nrow(indice))) {
      etiqueta <- paste(year, indice$TABLA[i])
      mensajes <- capture_messages(
        datos <- tryCatch(ca(year, tabla = indice$TABLA[i]), error = function(e) e)
      )
      if (inherits(datos, "error")) {
        fail(paste0(etiqueta, ": ", conditionMessage(datos)))
        next
      }
      medidas <- revisar_tabla_ca(datos, strsplit(indice$NIVELES[i], ", ")[[1]], etiqueta)
      textos <- union(textos, c(names(datos), textos_distintos(datos), attr(datos, "nota")))
      cuenta <- cuenta + c(0, medidas, any(grepl("agrega", mensajes)), any(grepl("se lee del tabulado", mensajes)))
    }
    cat("[en vivo] Censo Agropecuario ", year, ": ", paste(cuenta, collapse = ", "), "\n", sep = "")
    revisar_texto(paste("Censo Agropecuario", year), data.frame(texto = textos))
    expect_identical(cuenta, esperado[[as.character(year)]], info = year)
  }
})

test_that("EN VIVO: los niveles suman los totales que publico el INEGI", {
  en_vivo()
  # Unidades de produccion agropecuaria activas y superficie agricola, de riego y de temporal
  # https://www.inegi.org.mx/programas/ca/2022/
  for (nivel in ca_area()) {
    datos <- en_silencio(2022, tabla = "11", nivel = nivel)
    expect_identical(nrow(datos), c(nacional = 1L, entidad = 32L, municipio = 2464L)[[nivel]])
    expect_equal(sum(datos$SUP_AGRIC, na.rm = TRUE), 25703081.3591, tolerance = 1e-9, info = nivel)
    expect_equal(sum(datos$SUP_RIEGO, na.rm = TRUE), 6683986.2835, tolerance = 1e-9, info = nivel)
    expect_equal(sum(datos$SUP_TEMP, na.rm = TRUE), 19019095.0756, tolerance = 1e-9, info = nivel)
  }
  universo <- en_silencio(2022, tabla = "00")
  expect_identical(universo$A[c(1, 5, 7)], c(5977824, 4632897, 4629134))
  pais <- en_silencio(2007, tabla = "1", nivel = "nacional")
  expect_identical(pais$UNIDADES_DE_PRODUCCION_A, 5548845)
  entidades <- en_silencio(2007, tabla = "1", nivel = "entidad")
  expect_identical(sum(entidades$UNIDADES_DE_PRODUCCION_A), 5548845)
  expect_equal(sum(entidades[["SUPERFICIE_TOTAL_(HECTAREAS)"]]), 112349109.8, tolerance = 1e-8)
})

test_that("EN VIVO: la clave del municipio es la misma cuando sale del nombre", {
  en_vivo()
  # La tabla "04" trae la clave pegada al nombre; las demas, solo el nombre
  area <- function(datos) paste(datos$CVE_ENT, datos$CVE_MUN)
  con_clave <- en_silencio(2022, tabla = "04", nivel = "municipio")
  for (tabla in c("05", "07", "11", "maq01", "cred01")) {
    por_nombre <- en_silencio(2022, tabla = tabla, nivel = "municipio")
    expect_identical(area(por_nombre), area(con_clave), info = tabla)
    expect_identical(por_nombre$UP_TOTAL, con_clave$UP_TOTAL, info = tabla)
  }
  # Los homonimos de Oaxaca
  oaxaca <- con_clave[con_clave$CVE_ENT == "20" & grepl("(Juan|Pedro) Mixtepec$", con_clave$NOM_MUN), ]
  expect_identical(oaxaca$CVE_MUN, c("208", "209", "318", "319"))
})

test_that("EN VIVO: lo que dicen la ayuda y la vi\u00f1eta sobre los datos", {
  en_vivo()
  # Los cultivos de la tabla "agr01" suman 90 % de la superficie
  total <- en_silencio(2022, tabla = "agr01", nivel = "nacional")
  cultivos <- en_silencio(2022, tabla = "agr01", nivel = "cultivo")
  expect_identical(nrow(cultivos), 43L)
  expect_equal(sum(cultivos$SUPSEM_AGCA) / total$SUPSEM_AGCA, 0.9, tolerance = 0.01)
  # Superficie de riego por entidad
  entidades <- en_silencio(2022, tabla = "11", nivel = "entidad")
  riego <- 100 * entidades$SUP_RIEGO / entidades$SUP_AGRIC
  expect_identical(entidades$ENTIDAD[which.min(riego)], "Tabasco")
  expect_identical(entidades$ENTIDAD[which.max(riego)], "Baja California Sur")
  expect_identical(round(range(riego)), c(2, 100))
  expect_identical(round(100 * sum(entidades$SUP_RIEGO) / sum(entidades$SUP_AGRIC)), 26)

  # Cuadros de cultivos de 2007 por municipio: cinco por entidad, y los complementos ya estan
  # contados en "Otros cultivos"
  superficie <- function(datos) datos[[grep("SUPERFICI?E_PLANTADA", names(datos))]]
  por_entidad <- en_silencio(2007, tabla = "10", nivel = c("entidad", "cultivo"))
  por_municipio <- en_silencio(2007, tabla = "10", nivel = c("municipio", "cultivo"))
  aparte <- en_silencio(2007, tabla = "10a", nivel = c("municipio", "cultivo"))
  nombrados <- tapply(por_municipio$CULTIVO, por_municipio$CVE_ENT, function(x) length(setdiff(x, "Otros cultivos")))
  expect_true(all(nombrados == 5))
  expect_equal(sum(superficie(por_municipio)), sum(superficie(por_entidad)), tolerance = 1e-6)
  colima <- function(datos) sum(superficie(datos)[datos$CVE_ENT == "06" & datos$CULTIVO == "Limon"])
  expect_equal(colima(por_municipio) + colima(aparte), colima(por_entidad), tolerance = 1e-6)
  expect_lt(colima(por_municipio), 0.01 * colima(por_entidad))
  # El 8 por municipio suma 1 % mas que el 8 por entidad
  sembrada <- function(nivel) {
    datos <- en_silencio(2007, tabla = "8", nivel = c(nivel, "cultivo"))
    sum(datos[["CICLO_PRIMAVERA_VERANO_2007_SUPERFICIE_SEMBRADA_(HECTAREAS)"]], na.rm = TRUE)
  }
  expect_equal(sembrada("municipio") / sembrada("entidad"), 1.01, tolerance = 0.001)
  # Las filas que le faltan al cuadro 80
  expect_identical(nrow(en_silencio(2007, tabla = "80", nivel = "municipio")), 132L)
})

test_that("EN VIVO: los ejemplos de la ayuda y de la vi\u00f1eta", {
  en_vivo()
  jalisco <- en_silencio(2022, estado = "Jalisco", tabla = "11", nivel = "municipio")
  expect_identical(nrow(jalisco), 125L)
  expect_gt(length(attr(jalisco, "nota")), 0)
  tablas <- en_silencio(2022, tabla = c("agr01", "gan03"), nivel = "entidad")
  expect_identical(vapply(tablas, nrow, integer(1)), c(agr01 = 32L, gan03 = 32L))
  cultivos <- en_silencio(2007, estado = "Sinaloa", tabla = "8", nivel = c("municipio", "cultivo"))
  expect_identical(unique(cultivos$CVE_ENT), "25")
  # Los municipios del censo son los de su version del Marco Geoestadistico
  skip_if_not_installed("sf")
  municipios <- suppressMessages(sig_mg(2023, "municipios", "Jalisco", version = "censo agropecuario 2022"))
  unidos <- merge(municipios, jalisco, by = c("CVE_ENT", "CVE_MUN"))
  expect_identical(nrow(unidos), 125L)
  expect_s3_class(unidos, "sf")
})

test_that("EN VIVO: ca() descarga solo la tabla que se pide", {
  en_vivo()
  en_silencio(2022, tabla = "gan03", nivel = "nacional")
  descargado <- file.size(ca_ruta_local("ca2022_gan03.zip"))
  archivos <- ca_archivos()
  completo <- archivos$bytes[grepl("upagro", archivos$url)]
  cat("[en vivo] Tabla gan03:", tamano_texto(descargado), "de", tamano_texto(completo), "\n")
  expect_lt(descargado, 0.05 * completo)
})
