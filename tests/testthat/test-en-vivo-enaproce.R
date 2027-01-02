# Pruebas en vivo de enaproce(): descargan del INEGI los resultados de la ENAPROCE de 2015 y de 2018.
# Son los ocho libros de Excel de todo el pais, completos (3.3 MB), y los de las 32 entidades (35 MB).
# Solo corren con IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# Comprueban, con la funcion del paquete, lo que se leyo de esos archivos el 30 de diciembre de 2026 con
# otros programas: las tablas, las cifras y la precision de cada base, los sectores de cada entidad y los
# totales publicados. Tambien comprueban lo que afirman la ayuda y la viñeta.

en_silencio <- function(...) suppressMessages(enaproce(...))

# Forma de cualquier tabla: columnas, tipos, claves y años. Devuelve sus filas, las cifras que no son NA,
# las que llevan su precision y las que la tienen baja.
revisar_tabla_enaproce <- function(datos, etiqueta, cortes) {
  expect_identical(
    names(datos), c(cortes, "VARIABLE", "DESCRIPCION", "ANIO", "VALOR", precision_columnas()), info = etiqueta
  )
  de_texto <- vapply(datos, is.character, logical(1))
  expect_identical(names(datos)[!de_texto], c("VALOR", precision_columnas()), info = etiqueta)
  expect_true(all(vapply(datos[!de_texto], is.double, logical(1))), info = etiqueta)
  expect_false(anyNA(datos[de_texto]), info = etiqueta)
  expect_identical(anyDuplicated(datos[c(cortes, "VARIABLE")]), 0L, info = etiqueta)
  tabla <- gsub(".", "_", sub("^.* ", "", etiqueta), fixed = TRUE)
  expect_match(datos$VARIABLE, paste0("^[A-Z]{1,2}_", tabla, "$"), info = etiqueta)
  expect_match(datos$ANIO, "^201[3-8](-201[3-8])?$", info = etiqueta)
  # La cifra esta entre sus limites, que en 2015 vienen redondeados a tres decimales
  con <- !is.na(datos$COEFICIENTE_DE_VARIACION)
  expect_true(all(datos$LIMITE_DE_CONFIANZA_INFERIOR[con] <= datos$VALOR[con] + 6e-4), info = etiqueta)
  expect_true(all(datos$LIMITE_DE_CONFIANZA_SUPERIOR[con] >= datos$VALOR[con] - 6e-4), info = etiqueta)
  c(nrow(datos), sum(!is.na(datos$VALOR)), sum(con), sum(datos$COEFICIENTE_DE_VARIACION[con] >= 30))
}

test_that("EN VIVO: las tablas de todo el pa\u00eds tienen sus claves y las cifras esperadas", {
  en_vivo()
  testthat::skip_if_not_installed("readxl")
  # Tablas, filas, cifras, cifras con su precision y con precision baja
  esperado <- list(
    "2015 micro" = c(64, 1585, 1555, 1493, 183), "2015 tamano" = c(81, 1544, 1301, 1298, 54),
    "2015 sector" = c(81, 1544, 1542, 1541, 120), "2015 grandes" = c(81, 386, 373, 367, 27),
    "2018 micro" = c(72, 441, 437, 435, 74), "2018 tamano" = c(96, 1608, 1336, 1335, 121),
    "2018 sector" = c(96, 2144, 2138, 2134, 347), "2018 grandes" = c(96, 556, 540, 532, 62)
  )
  cortes <- c(micro = "TAMANO", tamano = "TAMANO", sector = "SECTOR", grandes = "TAMANO")
  for (cual in names(esperado)) {
    pedida <- strsplit(cual, " ", fixed = TRUE)[[1]]
    claves <- enaproce(pedida[1], pedida[2], tabla = "indice")$TABLA
    tablas <- en_silencio(pedida[1], pedida[2], tabla = claves)
    expect_identical(names(tablas), claves)
    corte <- if (cual == "2015 micro") "REGION" else cortes[[pedida[2]]]
    medidas <- vapply(claves, function(clave) {
      revisar_tabla_enaproce(tablas[[clave]], paste(cual, clave), corte)
    }, numeric(4))
    cuenta <- c(length(tablas), unname(rowSums(medidas)))
    cat("[en vivo] ENAPROCE ", cual, ": ", paste(cuenta, collapse = ", "), "\n", sep = "")
    expect_identical(cuenta, esperado[[cual]], info = cual)
    textos <- unlist(lapply(tablas, function(datos) c(textos_distintos(datos), attr(datos, "nota"))))
    revisar_texto(paste("ENAPROCE", cual), data.frame(texto = unique(textos)))
  }
})

test_that("EN VIVO: los libros de las 32 entidades son los suyos", {
  en_vivo()
  testthat::skip_if_not_installed("readxl")
  # Cuantos sectores estrategicos tiene cada entidad. De una edicion a otra solo cambian los de Nayarit,
  # donde la de 2018 agrega los productos farmaceuticos
  sectores <- c(
    8, 7, 6, 7, 6, 4, 5, 10, 7, 7, 9, 3, 7, 9, 8, 6, 6, 4, 9, 6, 5, 8, 6, 9, 6, 7, 4, 10, 8, 5, 5, 4
  )
  cortes <- c("ID_ENTIDAD", "NOMBRE_ENTIDAD", "ID_SECTOR", "NOMBRE_SECTOR")
  # La suma no es un total: una empresa puede estar en varios sectores
  sumas <- c("2015" = 147544.0663, "2018" = 189209.5887)
  for (year in names(sumas)) {
    datos <- en_silencio(year, "entidad", tabla = "1")
    revisar_tabla_enaproce(datos, paste(year, "entidad 1"), cortes)
    expect_identical(unique(datos$ID_ENTIDAD), sprintf("%02d", 1:32))
    cuantos <- unname(c(table(datos$ID_ENTIDAD)))
    expect_identical(cuantos, as.integer(sectores + (year == "2018" & seq_along(sectores) == 18)))
    expect_equal(sum(datos$VALOR), sumas[[year]], tolerance = 1e-9)
    # Un libro completo: tablas, filas, cifras, cifras con su precision y con precision baja
    claves <- enaproce(year, "entidad", tabla = "indice")$TABLA
    tablas <- en_silencio(year, "entidad", "Chihuahua", claves)
    medidas <- vapply(claves, function(clave) {
      revisar_tabla_enaproce(tablas[[clave]], paste(year, "entidad", clave), cortes)
    }, numeric(4))
    esperado <- if (year == "2015") c(3860, 3367, 2868, 289) else c(5560, 5002, 4489, 1497)
    expect_identical(unname(rowSums(medidas)), esperado, info = year)
  }
})

test_that("EN VIVO: de las entidades se descarga solo la parte que hace falta", {
  en_vivo()
  testthat::skip_if_not_installed("readxl")
  withr::local_options(importinegi.cache_dir = withr::local_tempdir())
  mensajes <- capture_messages(datos <- enaproce(2018, "entidad", "Aguascalientes", "1"))
  expect_match(mensajes[1], "^Descargando Aguascalientes de la ENAPROCE de 2018 \\([0-9]{3} KB\\)")
  expect_identical(list.files(inegi_cache_dir(), recursive = TRUE), "enaproce/enaproce_2018_01.xlsx")
  # Alimentos, bebidas, tabaco y confiteria
  expect_equal(datos$VALOR[datos$ID_SECTOR == "01"], 606)
  expect_equal(datos$COEFICIENTE_DE_VARIACION[datos$ID_SECTOR == "01"], 7.40, tolerance = 1e-3)
})

test_that("EN VIVO: los totales son los que public\u00f3 el INEGI", {
  en_vivo()
  testthat::skip_if_not_installed("readxl")
  # https://www.inegi.org.mx/contenidos/saladeprensa/boletines/2019/especiales/enaproce2018.pdf y la
  # presentacion de 2015, https://www.inegi.org.mx/contenidos/programas/enaproce/2015/doc/ENAPROCE_15.pdf
  una <- function(datos, variable, tamano) datos$VALOR[datos$VARIABLE == variable & datos$TAMANO == tamano]
  de_2015 <- en_silencio(2015, "tamano", tabla = c("1", "16", "63"))
  empresas <- de_2015[["1"]]
  expect_equal(empresas$VALOR[-1], c(16753.57, 79367.44, 3952421.85), tolerance = 1e-7)
  # Capacitaron a su personal en 2014: 11.5, 55.8 y 73.7 %
  capacitaron <- de_2015[["16"]]
  capacitaron <- capacitaron[capacitaron$ANIO == "2014", ]
  expect_equal(round(100 * capacitaron$VALOR[2:4] / empresas$VALOR[2:4], 1), c(73.7, 55.8, 11.5))
  # En cadenas productivas, 2.2 % de las pequeñas y 5.6 % de las medianas
  cadenas <- de_2015[["63"]]
  expect_equal(cadenas$VALOR[cadenas$VARIABLE == cadenas$VARIABLE[1]][2:3], c(932.59, 1777.65), tolerance = 1e-5)

  de_2018 <- en_silencio(2018, "tamano", tabla = c("1", "17", "53", "54.2", "61"))
  empresas <- de_2018[["1"]]
  expect_equal(empresas$VALOR, c(4169677, 111958, 4057719), tolerance = 1e-7)
  # En 2017, capacitaron 15.3 % de todas y 55.1 % de las PyMES, y tuvieron financiamiento 7.6 % de las
  # microempresas y 23.2 % de las PyMES
  capacitaron <- de_2018[["17"]][de_2018[["17"]]$ANIO == "2017", ]
  expect_equal(round(100 * capacitaron$VALOR[1:2] / empresas$VALOR[1:2], 1), c(15.3, 55.1))
  financiamiento <- c(una(de_2018[["53"]], "O_53", "Micro"), una(de_2018[["53"]], "O_53", "PyMES"))
  expect_equal(financiamiento, c(309007.52, 25970.52), tolerance = 1e-7)
  expect_equal(round(100 * financiamiento / empresas$VALOR[3:2], 1), c(7.6, 23.2))
  # Tasa de interes anual y creditos rechazados
  expect_equal(una(de_2018[["54.2"]], "D_54_2", "Micro"), 11.71, tolerance = 1e-3)
  expect_equal(una(de_2018[["54.2"]], "D_54_2", "PyMES"), 13.69, tolerance = 1e-3)
  expect_equal(round(una(de_2018[["61"]], "C_61", "Total")), 287780)
})

test_that("EN VIVO: los errores de la precisi\u00f3n de 2015 son los que dice la ayuda", {
  en_vivo()
  testthat::skip_if_not_installed("readxl")
  mensajes <- capture_messages(datos <- enaproce(2015, "entidad", "Chihuahua", "12"))
  expect_match(
    mensajes, "trae en `C_12`, `D_12` y `E_12` las remuneraciones de la tabla \"14\"", fixed = TRUE, all = FALSE
  )
  una <- function(variable) datos[datos$VARIABLE == variable, ]
  # Las cifras correctas suman: el total es el de mujeres mas el de hombres
  expect_equal(una("C_12")$VALOR, una("E_12")$VALOR + una("G_12")$VALOR, tolerance = 1e-9)
  expect_equal(una("D_12")$VALOR, una("F_12")$VALOR + una("H_12")$VALOR, tolerance = 1e-9)
  expect_true(all(is.na(una("C_12")$COEFICIENTE_DE_VARIACION)))
  expect_false(anyNA(una("G_12")$COEFICIENTE_DE_VARIACION))

  mensajes <- capture_messages(tablas <- enaproce(2015, "micro", tabla = c("15", "16")))
  expect_match(
    mensajes, "En la tabla \"15\", los l\u00edmites de confianza de `G_15` y `J_15` vienen en otra unidad", fixed = TRUE,
    all = FALSE
  )
  expect_match(mensajes, "En 60 filas de la tabla \"16\", los indicadores de precisi\u00f3n", fixed = TRUE, all = FALSE)
  # Son las unicas: ninguna otra tabla de 2015 ni de 2018 los tiene
  for (year in c(2015, 2018)) {
    for (base in c("micro", "tamano", "sector", "grandes")) {
      claves <- enaproce(year, base, tabla = "indice")$TABLA
      if (year == 2015 && base == "micro") {
        claves <- setdiff(claves, c("15", "16"))
      }
      mensajes <- capture_messages(enaproce(year, base, tabla = claves))
      expect_false(any(grepl("otra unidad|no corresponden|enaproce\\(\\) pone", mensajes)), info = paste(year, base))
    }
  }
})

test_that("EN VIVO: lo que dicen la ayuda y la vi\u00f1eta sobre los datos", {
  en_vivo()
  testthat::skip_if_not_installed("readxl")
  # En las tablas 15, 19 y 75 de 2018, la misma clave es otra variable en las empresas grandes, y solo en esas
  descripciones <- function(base) {
    tablas <- en_silencio(2018, base, tabla = enaproce(2018, base, tabla = "indice")$TABLA)
    datos <- do.call(rbind, unname(tablas))
    dicen <- data.frame(VARIABLE = datos$VARIABLE, DICE = normalizar_texto(paste(datos$DESCRIPCION, datos$ANIO)))
    dicen <- unique(dicen)
    row.names(dicen) <- NULL
    dicen
  }
  juntas <- merge(descripciones("tamano"), descripciones("grandes"), by = "VARIABLE")
  expect_identical(nrow(juntas), 536L)
  distintas <- juntas$VARIABLE[juntas$DICE.x != juntas$DICE.y]
  # `C_15` es la misma: solo agrega "Total"
  expect_setequal(distintas, c(
    "C_15", "D_15", paste0(c("D", "E", "F", "G", "H", "I", "J"), "_19"),
    paste0(c("F", "G", "H", "I", "J", "K", "L"), "_75")
  ))
  # Las bases "tamano" y "sector" tienen las mismas variables
  expect_identical(descripciones("tamano"), descripciones("sector"))
  # `C_15` es la disciplina del personal en 2015 y las remuneraciones de 2016 en 2018
  expect_match(en_silencio(2015, "tamano", tabla = "15")$DESCRIPCION[1], "que contratan_Disciplina")
  expect_match(en_silencio(2018, "tamano", tabla = "15")$DESCRIPCION[1], "^Remuneraciones anuales")

  # Los ejemplos
  credito <- en_silencio(2018, base = "sector", tabla = "53")
  expect_identical(c(nrow(credito), nrow(subset(credito, COEFICIENTE_DE_VARIACION < 30))), c(96L, 66L))
  expect_length(attr(credito, "nota"), 4)
  programas <- en_silencio(2015, base = "micro", tabla = "38")
  expect_identical(unique(programas$REGION), c("Total", "Norte", "Centro-Occidente", "Centro", "Sur-Sureste"))
  expect_length(unique(programas$VARIABLE), 4)
})
