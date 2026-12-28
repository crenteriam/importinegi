# Pruebas en vivo de endutih(): descargan del INEGI los 11 zip de la ENDUTIH de
# 2015 a 2025 (113 MB) y leen sus 44 tablas. Solo corren con
# IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# Comprueban, con la funcion del paquete, lo que se leyo de esos archivos el 26 de
# diciembre de 2026 desde un navegador, sin el paquete: las filas y las columnas,
# las llaves, la suma de los factores de expansion y la correspondencia entre
# viviendas, hogares y personas. Tambien comprueban las cifras publicadas que
# cita la vineta y lo que afirma la ayuda sobre los datos.

# Filas, columnas, factor de expansion de cada tabla y su suma. Las columnas de los
# usuarios son, desde 2020, las de los dos archivos unidos.
dimensiones_endutih <- function() {
  utils::read.table(header = TRUE, stringsAsFactors = FALSE, text = "
    year tabla       filas columnas factor         suma
    2015 viviendas   78406       23 FACTOR     31438375
    2015 hogares     80125       70 FACTOR     32154392
    2015 residentes 292055       21 FACTOR    119068453
    2015 usuarios    80125      138 FAC_PER   106986366
    2016 viviendas  116557       20 FACTOR     32173689
    2016 hogares    118957       62 FACTOR     32792806
    2016 residentes 427665       20 FACTOR    120431311
    2016 usuarios   118957      175 FAC_PER   108405171
    2017 viviendas  132305       18 FACTOR     32904340
    2017 hogares    135341       75 FAC_HOG    33656335
    2017 residentes 481572       24 FAC_HOG   121712051
    2017 usuarios   135341      213 FAC_PER   110322121
    2018 viviendas  130928       20 FAC_VIV    33568452
    2018 hogares    133745       76 FAC_HOG    34230138
    2018 residentes 473606       24 FAC_HOG   123143428
    2018 usuarios   133745      227 FAC_PER   111626480
    2019 viviendas   21163       18 FAC_VIV    34526760
    2019 hogares     21620       81 FAC_HOG    35286487
    2019 residentes  76586       24 FAC_HOG   125085346
    2019 usuarios    21620      241 FAC_PER   114156315
    2020 viviendas   57013       19 FAC_VIV    34922958
    2020 hogares     58154       84 FAC_HOG    35684052
    2020 residentes 205281       25 FAC_HOGAR 126816327
    2020 usuarios    58154      305 FAC_PER   116070281
    2021 viviendas   58281       19 FAC_VIV    35938269
    2021 hogares     59285       84 FAC_HOG    36616301
    2021 residentes 205909       25 FAC_HOGAR 127823972
    2021 usuarios    59285      305 FAC_PER   117104776
    2022 viviendas   57655       19 FAC_VIV    36981277
    2022 hogares     58540       87 FAC_HOG    37591873
    2022 residentes 200327       25 FAC_HOGAR 128709284
    2022 usuarios    58540      290 FAC_PER   118339427
    2023 viviendas   58053       19 FAC_VIV    38051260
    2023 hogares     58922      102 FAC_HOG    38627319
    2023 residentes 197011       25 FAC_HOGAR 129407263
    2023 usuarios    58922      305 FAC_PER   119497758
    2024 viviendas   57225       21 FAC_VIV    38476119
    2024 hogares     58080      104 FAC_HOG    39090409
    2024 residentes 194033       27 FAC_HOGAR 130189683
    2024 usuarios    58080      307 FAC_PER   120604797
    2025 viviendas   56886       21 FAC_VIV    38934431
    2025 hogares     57810      104 FAC_HOG    39677498
    2025 residentes 189397       27 FAC_HOGAR 130795458
    2025 usuarios    57810      329 FAC_PER   121906757
  ")
}

test_that("el inventario de la prueba en vivo es el de las 44 tablas de la ENDUTIH", {
  esperadas <- dimensiones_endutih()
  tablas <- encuesta_tablas("endutih")
  tablas <- tablas[tablas$year <= 2025, ]
  expect_identical(esperadas$year, tablas$year)
  expect_identical(esperadas$tabla, tablas$tabla)
  # Una fila de usuarios por hogar
  por_tabla <- function(tabla) esperadas$filas[esperadas$tabla == tabla]
  expect_identical(por_tabla("usuarios"), por_tabla("hogares"))
  # 5,799,863 filas en los 50 archivos: las de los usuarios se cuentan dos veces desde 2020
  dobles <- esperadas$tabla == "usuarios" & esperadas$year >= 2020
  expect_identical(sum(esperadas$filas) + sum(esperadas$filas[dobles]), 5799863L)
})

# Comprueba una tabla y escribe un resumen.
revisar_tabla_endutih <- function(etiqueta, datos, esperada, mensajes) {
  describir_tabla(etiqueta, datos)
  expect_identical(class(datos), "data.frame", info = etiqueta)
  expect_identical(dim(datos), c(esperada$filas, esperada$columnas), info = etiqueta)
  expect_identical(names(datos), toupper(names(datos)), info = etiqueta)
  expect_identical(anyDuplicated(names(datos)), 0L, info = etiqueta)
  expect_identical(.row_names_info(datos), -nrow(datos), info = etiqueta)
  revisar_columnas(etiqueta, datos, mensajes)
  expect_false(any(grepl("NULLFLAGS", names(datos))), info = etiqueta)
  revisar_texto(etiqueta, datos)
  # La llave identifica cada fila
  llave <- attr(datos, "llave")
  expect_false(anyNA(datos[llave]), info = paste(etiqueta, "llave en blanco"))
  expect_identical(anyDuplicated(enoe_clave(datos, llave)), 0L, info = paste(etiqueta, "llave repetida"))
  # El factor es un numero entero mayor que cero, y es el unico
  factores <- intersect(names(datos), c("FACTOR", "FAC_VIV", "FAC_HOG", "FAC_HOGAR", "FAC_PER"))
  expect_identical(factores, esperada$factor, info = etiqueta)
  valores <- datos[[esperada$factor]]
  expect_type(valores, "integer")
  expect_true(all(valores > 0), info = paste(etiqueta, "factores"))
  expect_equal(sum(as.numeric(valores)), esperada$suma, info = etiqueta)
  # La edad es texto hasta 2019 y numero desde 2020; antes de 2019, solo el factor es numero
  if ("EDAD" %in% names(datos)) {
    expect_identical(is.numeric(datos$EDAD), esperada$year >= 2020, info = paste(etiqueta, "EDAD"))
  }
  numericas <- names(datos)[vapply(datos, is.numeric, logical(1))]
  if (esperada$year < 2019) {
    expect_identical(numericas, esperada$factor, info = etiqueta)
  }
  # Las variables del diseño muestral
  diseno <- c("UPM_DIS", "EST_DIS") %in% names(datos)
  expect_identical(all(diseno), !(esperada$year == 2017 && esperada$tabla == "usuarios"), info = paste(etiqueta, "diseno"))
  invisible(NULL)
}

# Cada persona tiene su hogar y cada hogar, su vivienda.
revisar_niveles_endutih <- function(etiqueta, tablas, year) {
  llaves <- attr(tablas, "llave")
  clave <- function(nombre, nivel) enoe_clave(tablas[[nombre]], llaves[[nivel]])
  sin <- function(titulo, faltan, esperados = 0L) {
    expect_identical(sum(faltan), esperados, info = paste(etiqueta, titulo))
  }
  viviendas <- clave("viviendas", "viviendas")
  hogares <- clave("hogares", "hogares")
  sin("hogares sin vivienda", !clave("hogares", "viviendas") %in% viviendas)
  sin("viviendas sin hogar", !viviendas %in% clave("hogares", "viviendas"))
  sin("residentes sin vivienda", !clave("residentes", "viviendas") %in% viviendas)
  # En 2016, 170 residentes de 49 hogares no estan en los hogares ni en los usuarios
  ajenos <- !clave("residentes", "hogares") %in% hogares
  sin("residentes sin hogar", ajenos, if (year == 2016) 170L else 0L)
  if (year == 2016) {
    expect_length(unique(clave("residentes", "hogares")[ajenos]), 49)
    expect_equal(sum(tablas$residentes$FACTOR[ajenos]), 44588)
  }
  # Un usuario por hogar, que es uno de sus residentes, de 6 años o mas
  expect_setequal(clave("usuarios", "hogares"), hogares)
  personas <- match(clave("usuarios", "usuarios"), clave("residentes", "residentes"))
  sin("usuarios que no son residentes", is.na(personas))
  edad <- as.integer(tablas$residentes$EDAD[personas])
  expect_true(all(edad >= 6), info = paste(etiqueta, "usuarios menores de 6 a\u00f1os"))
  if ("SEXO" %in% names(tablas$usuarios)) {
    expect_identical(tablas$usuarios$SEXO, tablas$residentes$SEXO[personas], info = paste(etiqueta, "SEXO"))
  }
  expect_identical("SEXO" %in% names(tablas$usuarios), year > 2015, info = etiqueta)
}

# Los DBF, sin interpretarlos: registros declarados, leidos y borrados, campos con
# decimales que no declaran y columna interna de Visual FoxPro.
revisar_archivos_endutih <- function(etiqueta, year) {
  ediciones <- encuesta_ediciones("endutih")
  zip <- ruta_cache(ediciones$url[ediciones$year == year])
  carpeta <- inegi_descomprimir(zip)
  on.exit(unlink(carpeta, recursive = TRUE))
  archivos <- buscar_archivos(carpeta, extension = "dbf")
  expect_length(archivos, if (year >= 2020) 5 else 4)
  internas <- 0
  for (archivo in archivos) {
    registros <- revisar_dbf(archivo)
    donde <- paste(etiqueta, basename(archivo))
    expect_identical(registros$leidos, registros$declarados, info = donde)
    expect_identical(registros$borrados, 0L, info = donde)
    expect_identical(registros$con_decimales, character(), info = donde)
    internas <- internas + length(dbf_internas(archivo))
  }
  expect_equal(internas, if (year < 2020) 0 else if (year < 2025) 5 else 2, info = etiqueta)
}

test_that("EN VIVO: endutih() lee las 44 tablas de la ENDUTIH", {
  en_vivo()
  bases <- bases_importinegi("endutih")
  expect_true(all(2015:2025 %in% bases$year))
  for (year in 2015:2025) {
    etiqueta <- paste("ENDUTIH", year)
    invisible(gc(reset = TRUE))
    inicio <- Sys.time()
    avisos <- testthat::capture_warnings(mensajes <- testthat::capture_messages(tablas <- endutih(year)))
    segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
    memoria <- gc()
    pico <- sum(memoria[, max(which(colnames(memoria) == "(Mb)"))])
    cat("[en vivo] ", etiqueta, ": ", round(segundos, 1), " segundos; las tablas ocupan ",
        round(as.numeric(utils::object.size(tablas)) / 1024^2), " MB (la mayor, ",
        round(max(vapply(tablas, utils::object.size, numeric(1))) / 1024^2), " MB); pico de memoria de R: ", round(pico),
        " MB\n", sep = "")
    expect_identical(avisos, character(), info = etiqueta)
    # El aviso de que une los dos archivos de usuarios (regla A-11)
    union <- grep("los une en una sola tabla", mensajes, value = TRUE)
    expect_length(union, if (year >= 2020) 1 else 0)
    cat("[en vivo] ", etiqueta, " aviso: ", if (length(union) > 0) union else "(ninguno)\n", sep = "")
    esperadas <- dimensiones_endutih()
    esperadas <- esperadas[esperadas$year == year, ]
    expect_named(tablas, esperadas$tabla)
    for (nombre in names(tablas)) {
      revisar_tabla_endutih(
        paste(etiqueta, nombre), tablas[[nombre]], esperadas[esperadas$tabla == nombre, ], mensajes
      )
    }
    revisar_niveles_endutih(etiqueta, tablas, year)
    # Descomprimidos, los archivos de 2017 ocupan 1 GB: los DBF se revisan en las demas
    if (year != 2017) {
      revisar_archivos_endutih(etiqueta, year)
    }
    rm(tablas)
    invisible(gc())
  }
})

test_that("EN VIVO: `estado` conserva las filas de una entidad donde el INEGI la publica", {
  en_vivo()
  for (year in 2015:2025) {
    if (year == 2019) {
      next
    }
    todas <- suppressMessages(endutih(year))
    tablas <- suppressMessages(endutih(year, estado = c("Colima", "Jalisco")))
    variable <- if (year >= 2024) "CVE_ENT" else "ENT"
    con_entidad <- names(todas)[vapply(todas, function(datos) variable %in% names(datos), logical(1))]
    # Solo los residentes de 2015 y 2016 toman la entidad de su vivienda
    sin_entidad <- setdiff(names(todas), con_entidad)
    expect_identical(sin_entidad, if (year <= 2016) "residentes" else character(), info = year)
    for (nombre in con_entidad) {
      claves <- todas[[nombre]][[variable]]
      expect_setequal(claves, sprintf("%02d", 1:32))
      expect_identical(nrow(tablas[[nombre]]), sum(claves %in% c("06", "14")), info = paste(year, nombre))
    }
    llave <- attr(todas$viviendas, "llave")
    for (nombre in names(tablas)) {
      expect_true(
        all(enoe_clave(tablas[[nombre]], llave) %in% enoe_clave(tablas$viviendas, llave)), info = paste(year, nombre)
      )
    }
    cat("[en vivo] ENDUTIH ", year, " Colima y Jalisco: ",
        paste(names(tablas), vapply(tablas, nrow, integer(1)), sep = "=", collapse = " "), "\n", sep = "")
    rm(todas, tablas)
    invisible(gc())
  }
  # En 2019 no la publica: la base completa, con un aviso
  mensajes <- testthat::capture_messages(viviendas <- endutih(2019, "Jalisco", "viviendas"))
  expect_true(any(grepl("El INEGI no publica la entidad federativa en la ENDUTIH de 2019", mensajes)))
  expect_identical(nrow(viviendas), 21163L)
  expect_false(any(c("ENT", "CVE_ENT") %in% names(viviendas)))
})

test_that("EN VIVO: la ENDUTIH da las cifras que publica el INEGI", {
  en_vivo()
  porcentaje <- function(si, factor) 100 * weighted.mean(si, factor)
  tablas25 <- suppressMessages(endutih(2025, tabla = c("hogares", "usuarios")))
  usuarios25 <- tablas25$usuarios
  hogares25 <- tablas25$hogares
  internet25 <- usuarios25$P7_1 == "1"
  # Personas usuarias de internet: total, por sexo y por ambito; hogares con internet
  por <- function(filas) porcentaje(internet25[filas], usuarios25$FAC_PER[filas])
  cifras <- c(
    total = por(TRUE), hombres = por(usuarios25$SEXO == "1"), mujeres = por(usuarios25$SEXO == "2"),
    urbano = por(usuarios25$DOMINIO == "U"), rural = por(usuarios25$DOMINIO == "R"),
    hogares = porcentaje(hogares25$P4_4 == "1", hogares25$FAC_HOG)
  )
  cat("[en vivo] ENDUTIH 2025, usuarios de internet: ", paste(names(cifras), round(cifras, 3), sep = " = ", collapse = "; "),
      "\n", sep = "")
  # El INEGI las publica con un decimal: 86.1, 86.6, 85.6, 88.9, 75.2 y 78.3
  expect_equal(cifras, c(total = 86.0526, hombres = 86.5544, mujeres = 85.6018, urbano = 88.9062, rural = 75.2391,
                         hogares = 78.2765), tolerance = 1e-5)
  expect_equal(sum(usuarios25$FAC_PER[internet25]), 104903990)
  # Personas usuarias de celular: la pregunta esta en el segundo archivo
  celular <- usuarios25$P8_1 %in% "1" & usuarios25$P8_3 %in% "1"
  expect_equal(sum(usuarios25$FAC_PER[celular]), 103188120)
  # Por entidad, con `estado`
  publicadas <- c("Nuevo Le\u00f3n" = 93.9, "Baja California" = 93.2, "Quintana Roo" = 92.1, Oaxaca = 78.6, Chiapas = 71.2)
  for (entidad in names(publicadas)) {
    propias <- suppressMessages(endutih(2025, estado = entidad, tabla = "usuarios"))
    expect_equal(round(porcentaje(propias$P7_1 == "1", propias$FAC_PER), 1), publicadas[[entidad]], info = entidad)
  }
  # Ejemplo de la vineta: usuarios de internet cuyo hogar no tiene conexion
  llave25 <- attr(hogares25, "llave")
  personas25 <- merge(usuarios25, hogares25[, c(llave25, "P4_4")], by = llave25)
  expect_identical(nrow(personas25), nrow(usuarios25))
  en_linea25 <- personas25[personas25$P7_1 == "1", ]
  expect_equal(sum(en_linea25$FAC_PER[en_linea25$P4_4 == "2"]), 13005752)

  # Millones de personas usuarias de internet en otras ediciones: 61.4 en 2015 y 93.1 en 2022
  for (caso in list(c(2015, 61358202), c(2022, 93052870))) {
    usuarios <- suppressMessages(endutih(caso[1], tabla = "usuarios"))
    expect_equal(sum(usuarios$FAC_PER[usuarios$P7_1 == "1"]), caso[2], info = caso[1])
  }
  # Por ciento de personas usuarias de internet en 2024
  usuarios24 <- suppressMessages(endutih(2024, tabla = "usuarios"))
  expect_equal(round(porcentaje(usuarios24$P7_1 == "1", usuarios24$FAC_PER), 1), 83.1)
})

test_that("EN VIVO: el sexo y la edad de los usuarios de 2015 se toman de los residentes", {
  en_vivo()
  tablas15 <- suppressMessages(endutih(2015, tabla = c("residentes", "usuarios")))
  llaves15 <- attr(tablas15, "llave")
  residentes15 <- tablas15$residentes[, c(llaves15$residentes, "SEXO", "EDAD")]
  personas15 <- merge(tablas15$usuarios, residentes15, by.x = llaves15$usuarios, by.y = llaves15$residentes)
  expect_identical(nrow(personas15), nrow(tablas15$usuarios))
  expect_setequal(personas15$SEXO, c("1", "2"))
  expect_true(all(as.integer(personas15$EDAD) >= 6))
})
