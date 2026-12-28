# Pruebas en vivo de enut(): descargan del INEGI los cinco zip de la Encuesta
# Nacional sobre Uso del Tiempo (41 MB) y leen sus 33 tablas. Solo corren con
# IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# Comprueban, con la funcion del paquete, lo que se leyo de esos archivos el 24
# de diciembre de 2026 desde un navegador, sin el paquete: las filas y las
# columnas, las llaves, la suma de los factores de expansion, la correspondencia
# entre viviendas, hogares y personas y las filas de Colima y de Jalisco.
# Tambien comprueban las cifras publicadas de 2024 que cita la vineta y lo que
# afirma la ayuda sobre los datos.

# Filas y columnas de cada tabla, y filas de Colima (06) y de Jalisco (14), o NA
# donde el INEGI no publica la entidad.
dimensiones_enut <- function() {
  utils::read.table(header = TRUE, stringsAsFactors = FALSE, text = "
    year base     tabla        filas columnas colima jalisco
    2002 general  hogar         4783      149    100     188
    2002 general  sdem         20342       86    391     732
    2002 general  modulo       20342       93    391     732
    2002 general  noresidentes   370       22      3      17
    2009 general  vivienda     15052       36    357     632
    2009 general  hogar        15479       44    369     656
    2009 general  sdem         57918       49   1336    2585
    2009 general  modulo       44084      398   1034    1914
    2009 general  cuidados     12911       41    361     555
    2009 general  noresidentes   700       18     25      17
    2014 general  vivienda     15059       30     NA      NA
    2014 general  hogar        15501       60     NA      NA
    2014 general  sdem         56274       18     NA      NA
    2014 general  modulo       42118      548     NA      NA
    2014 general  noresidentes  1915       37     NA      NA
    2014 indigena vivienda      3146       29     NA      NA
    2014 indigena hogar         3245       59     NA      NA
    2014 indigena sdem         14039       17     NA      NA
    2014 indigena modulo        7832      547     NA      NA
    2014 indigena noresidentes   354       37     NA      NA
    2019 general  vivienda     26631       32    823     772
    2019 general  hogar        27214       52    840     803
    2019 general  sdem         93485       18   2734    2666
    2019 general  modulo       71404      554   2153    2021
    2019 indigena vivienda      4424       29     NA      NA
    2019 indigena hogar         4479       51     NA      NA
    2019 indigena sdem         18038       17     NA      NA
    2019 indigena modulo        9752      550     NA      NA
    2024 general  vivienda     28714       38    831     785
    2024 general  hogar        29181       60    854     819
    2024 general  sdem         94565       33   2472    2652
    2024 general  modulo       74053      694   1991    2139
    2024 general  var_crea     74053       60   1991    2139
  ")
}

# Suma de cada factor de expansion, y sus celdas en cero y en blanco. En las
# tablas de residentes de 2014 y 2019, FAC_PER solo es mayor que cero en las
# personas que estan en el modulo.
factores_enut <- function() {
  utils::read.table(header = TRUE, stringsAsFactors = FALSE, text = "
    year base     tabla        factor       suma ceros blancos
    2002 general  hogar        FACTOR   24531638     0       0
    2002 general  sdem         FACTOR  102182264     0       0
    2002 general  modulo       FACTOR  102182264     0       0
    2002 general  noresidentes FACTOR    1578064     0       0
    2009 general  vivienda     FAC_VIV  27880430     0       0
    2009 general  hogar        FAC_VIV  28669293     0       0
    2009 general  sdem         FAC_VIV 107837971     0       0
    2009 general  sdem         FAC_PER 109047562     0       0
    2009 general  modulo       FAC_PER  83664409     0       0
    2009 general  cuidados     FAC_PER  24419894     0       0
    2009 general  noresidentes FAC_PER   1226524     0       0
    2014 general  vivienda     FAC_VIV  31608687     0       0
    2014 general  hogar        FAC_VIV  32565520     0       0
    2014 general  sdem         FAC_VIV 118203477     0       0
    2014 general  sdem         FAC_PER  92112071 14156       0
    2014 general  modulo       FAC_PER  92112071     0       0
    2014 indigena vivienda     FAC_VIV   2557263     0       0
    2014 indigena hogar        FAC_VIV   2645976     0       0
    2014 indigena sdem         FAC_VIV  10391916     0       0
    2014 indigena sdem         FAC_PER   5116607  6207       0
    2014 indigena modulo       FAC_PER   5116607     0       0
    2019 general  vivienda     FAC_VIV  35573361     0       0
    2019 general  hogar        FAC_HOG  36374575     0       0
    2019 general  sdem         FAC_HOG 125425887     0       0
    2019 general  sdem         FAC_PER 100425659  1348   20733
    2019 general  modulo       FAC_PER 100425659     0       0
    2019 indigena vivienda     FAC_VIV   3274362     0       0
    2019 indigena hogar        FAC_HOG   3306838     0       0
    2019 indigena sdem         FAC_HOG  13254183     0       0
    2019 indigena sdem         FAC_PER   6760953  8286       0
    2019 indigena modulo       FAC_PER   6760953     0       0
    2024 general  vivienda     FAC_VIV  40385465     0       0
    2024 general  hogar        FAC_HOG  41089993     0       0
    2024 general  sdem         FAC_HOG 130274761     0       0
    2024 general  modulo       FAC_PER 107829510     0       0
    2024 general  var_crea     FAC_PER 107829510     0       0
  ")
}

# Residentes de 12 años o mas que no estan en el modulo: los que no respondieron
# y, en las bases de poblacion indigena, tambien los que no hablan una lengua
# indigena.
sin_cuestionario_enut <- function() {
  c("2002 general" = 0L, "2009 general" = 421L, "2014 general" = 1654L, "2014 indigena" = 2216L, "2019 general" = 3205L,
    "2019 indigena" = 3885L, "2024 general" = 2935L)
}

# Las filas de `tabla` que corresponden a una edicion y una base.
de_la_base_enut <- function(tabla, year, base) {
  tabla[tabla$year == year & tabla$base == base, , drop = FALSE]
}

test_that("el inventario de la prueba en vivo es el de las 33 tablas de la ENUT", {
  esperadas <- dimensiones_enut()
  tablas <- encuesta_tablas("enut")
  expect_identical(esperadas$year, tablas$year)
  expect_identical(esperadas$base, tablas$base)
  expect_identical(esperadas$tabla, tablas$tabla)
  expect_identical(is.na(esperadas$colima), is.na(tablas$entidad))
  expect_identical(is.na(esperadas$jalisco), is.na(tablas$entidad))
  expect_identical(sum(esperadas$filas), 907457L)
  expect_identical(sum(esperadas$columnas), 4506L)
  # Un factor por tabla, dos en los residentes de 2009 a 2019 y ninguno en los no
  # residentes de 2014
  factores <- factores_enut()
  por_tabla <- table(factor(with(factores, paste(year, base, tabla)), with(esperadas, paste(year, base, tabla))))
  dobles <- esperadas$tabla == "sdem" & esperadas$year %in% c(2009, 2014, 2019)
  ninguno <- esperadas$tabla == "noresidentes" & esperadas$year == 2014
  expect_identical(as.integer(por_tabla), ifelse(dobles, 2L, ifelse(ninguno, 0L, 1L)))
  expect_named(sin_cuestionario_enut(), unique(paste(esperadas$year, esperadas$base)))
})

# Comprueba una tabla y escribe un resumen.
revisar_tabla_enut <- function(etiqueta, datos, esperada, factores) {
  describir_tabla(etiqueta, datos)
  expect_s3_class(datos, "data.frame")
  expect_identical(dim(datos), c(esperada$filas, esperada$columnas), info = etiqueta)
  expect_identical(names(datos), toupper(names(datos)), info = etiqueta)
  expect_identical(anyDuplicated(names(datos)), 0L, info = etiqueta)
  expect_identical(.row_names_info(datos), -nrow(datos), info = etiqueta)
  revisar_columnas(etiqueta, datos)
  # La llave identifica cada fila
  llave <- attr(datos, "llave")
  tablas <- encuesta_tablas("enut")
  declarada <- with(tablas, llave[year == esperada$year & base == esperada$base & tabla == esperada$tabla])
  expect_identical(llave, encuesta_partes(declarada), info = etiqueta)
  expect_false(anyNA(datos[llave]), info = paste(etiqueta, "llave en blanco"))
  expect_identical(anyDuplicated(enoe_clave(datos, llave)), 0L, info = paste(etiqueta, "llave repetida"))
  # Los factores son numeros; desde 2009, todo lo demas es texto
  expect_identical(intersect(names(datos), c("FACTOR", "FAC_VIV", "FAC_HOG", "FAC_PER")),
                   intersect(names(datos), factores$factor), info = etiqueta)
  for (i in seq_len(nrow(factores))) {
    valores <- datos[[factores$factor[i]]]
    donde <- paste(etiqueta, factores$factor[i])
    expect_type(valores, "integer")
    expect_equal(sum(as.numeric(valores), na.rm = TRUE), factores$suma[i], info = donde)
    expect_identical(sum(valores %in% 0L), factores$ceros[i], info = paste(donde, "en cero"))
    expect_identical(sum(is.na(valores)), factores$blancos[i], info = paste(donde, "en blanco"))
  }
  if (esperada$year > 2002) {
    otras <- datos[setdiff(names(datos), factores$factor)]
    expect_true(all(vapply(otras, is.character, logical(1))), info = paste(etiqueta, "columnas que no son texto"))
  }
  invisible(NULL)
}

# Cada persona tiene su hogar y cada hogar, su vivienda.
revisar_niveles_enut <- function(etiqueta, tablas, year, base) {
  llaves <- attr(tablas, "llave")
  # Columnas de `nombre` que identifican a la vivienda, al hogar o a la persona
  clave <- function(nombre, nivel) {
    columnas <- llaves[[nivel]]
    if (nivel == "sdem" && year == 2024 && nombre != "sdem") {
      columnas <- "LLAVEMOD"
    }
    enoe_clave(tablas[[nombre]], columnas)
  }
  sin <- function(titulo, faltan) {
    expect_identical(sum(faltan), 0L, info = paste(etiqueta, titulo))
  }
  hogares <- clave("hogar", "hogar")
  personas <- clave("sdem", "sdem")
  if ("vivienda" %in% names(tablas)) {
    viviendas <- clave("vivienda", "vivienda")
    sin("hogares sin vivienda", !clave("hogar", "vivienda") %in% viviendas)
    sin("viviendas sin hogar", !viviendas %in% clave("hogar", "vivienda"))
  }
  sin("residentes sin hogar", !clave("sdem", "hogar") %in% hogares)
  sin("hogares sin residentes", !hogares %in% clave("sdem", "hogar"))
  entrevistadas <- clave("modulo", "sdem")
  sin("personas del modulo sin residente", !entrevistadas %in% personas)
  # El modulo tiene a las personas de 12 años o mas que respondieron; en 2002, a
  # todos los residentes
  edad <- suppressWarnings(as.integer(tablas$sdem$EDAD))
  en_modulo <- personas %in% entrevistadas
  sin_cuestionario <- sum(edad >= 12 & !en_modulo, na.rm = TRUE)
  expect_identical(sin_cuestionario, sin_cuestionario_enut()[[paste(year, base)]], info = etiqueta)
  menores <- any(edad < 12 & en_modulo, na.rm = TRUE)
  expect_identical(menores, year == 2002, info = paste(etiqueta, "menores de 12 a\u00f1os en el modulo"))
  # El factor de la persona es el mismo en las dos tablas; en 2014 y 2019, los
  # residentes que no estan en el modulo no lo tienen
  if ("FAC_PER" %in% names(tablas$sdem)) {
    de_sdem <- tablas$sdem$FAC_PER[match(entrevistadas, personas)]
    expect_identical(de_sdem, tablas$modulo$FAC_PER, info = paste(etiqueta, "FAC_PER"))
    fuera <- tablas$sdem$FAC_PER[!en_modulo]
    expect_identical(any(fuera > 0, na.rm = TRUE), year == 2009, info = paste(etiqueta, "FAC_PER fuera del modulo"))
  }
  if ("cuidados" %in% names(tablas)) {
    sin("personas que cuidan sin cuestionario", !clave("cuidados", "modulo") %in% entrevistadas)
    cuidada <- enoe_clave(tablas$cuidados, c(llaves$hogar, "N_REF"))
    sin("personas cuidadas sin residente", !cuidada %in% personas)
  }
  if ("noresidentes" %in% names(tablas)) {
    sin("no residentes sin hogar", !clave("noresidentes", "hogar") %in% hogares)
  }
  if ("var_crea" %in% names(tablas)) {
    expect_setequal(tablas$var_crea$LLAVEMOD, tablas$modulo$LLAVEMOD)
  }
  cat("[en vivo] ", etiqueta, ": residentes de 12 a\u00f1os o mas sin cuestionario: ", sin_cuestionario, "\n", sep = "")
}

# Los DBF, sin interpretarlos: registros declarados, leidos y borrados y campos
# con decimales que no declaran.
revisar_archivos_enut <- function(etiqueta, year, base) {
  zip <- ruta_cache(enut_elegir(year)$url)
  carpeta <- inegi_descomprimir(zip)
  on.exit(unlink(carpeta, recursive = TRUE))
  archivos <- buscar_archivos(carpeta, extension = "dbf")
  if (year == 2014) {
    archivos <- archivos[grepl("indigena", archivos, ignore.case = TRUE) == (base == "indigena")]
  }
  expect_length(archivos, c("2002" = 4, "2009" = 7, "2014" = 7)[[as.character(year)]])
  for (archivo in archivos) {
    registros <- revisar_dbf(archivo)
    donde <- paste(etiqueta, basename(archivo))
    expect_identical(registros$leidos, registros$declarados, info = donde)
    expect_identical(registros$borrados, 0L, info = donde)
    expect_identical(registros$con_decimales, character(), info = donde)
  }
  no_ascii <- texto_ordenar(as.character(unlist(lapply(archivos, function(archivo) dbf_nombres_no_ascii(archivo)$nombre))))
  expect_identical(no_ascii, if (year == 2002) c("TAMA\u00d1O_LOC", "TAMA\u00d1O") else character(), info = etiqueta)
}

test_that("EN VIVO: enut() lee las 33 tablas de la ENUT", {
  en_vivo()
  bases <- bases_importinegi("enut")
  expect_identical(nrow(bases), 7L)
  for (i in seq_len(nrow(bases))) {
    year <- bases$year[i]
    base <- bases$base[i]
    etiqueta <- paste("ENUT", year, base)
    invisible(gc(reset = TRUE))
    inicio <- Sys.time()
    avisos <- testthat::capture_warnings(
      mensajes <- testthat::capture_messages(tablas <- enut(year, base = base))
    )
    segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
    memoria <- gc()
    pico <- sum(memoria[, max(which(colnames(memoria) == "(Mb)"))])
    cat("[en vivo] ", etiqueta, ": ", round(segundos, 1), " segundos; las tablas ocupan ",
        round(as.numeric(utils::object.size(tablas)) / 1024^2), " MB (la mayor, ",
        round(max(vapply(tablas, utils::object.size, numeric(1))) / 1024^2), " MB); pico de memoria de R: ", round(pico),
        " MB\n", sep = "")
    expect_identical(avisos, character(), info = etiqueta)
    esperadas <- de_la_base_enut(dimensiones_enut(), year, base)
    factores <- de_la_base_enut(factores_enut(), year, base)
    expect_named(tablas, esperadas$tabla)
    for (nombre in names(tablas)) {
      revisar_tabla_enut(
        paste(etiqueta, nombre), tablas[[nombre]], esperadas[esperadas$tabla == nombre, ],
        factores[factores$tabla == nombre, ]
      )
    }
    revisar_niveles_enut(etiqueta, tablas, year, base)
    if (year <= 2014) {
      revisar_archivos_enut(etiqueta, year, base)
    }
    # La nota del INEGI: solo en las bases generales de 2014 y de 2019
    nota <- attr(tablas, "nota")
    expect_identical(is.null(nota), !(year %in% c(2014, 2019) && base == "general"), info = etiqueta)
    if (!is.null(nota)) {
      expect_match(nota, "28 de agosto de 2025", fixed = TRUE)
      expect_match(nota, "FAC_PER", fixed = TRUE)
      expect_true(all(validUTF8(nota)))
      cat("[en vivo] ", etiqueta, " nota: ", gsub("\\s+", " ", paste(nota, collapse = " ")), "\n", sep = "")
    }
    expect_identical(any(grepl("no se debe apilar ni unir", mensajes)), base == "indigena", info = etiqueta)
    # El aviso de que une los archivos del modulo (regla A-11)
    expect_identical(any(grepl("los une en una sola tabla", mensajes)), year %in% c(2009, 2014), info = etiqueta)
    if (year == 2002) {
      # Las dos columnas con \u00f1, y los tiempos como numeros
      expect_identical(as.integer(table(tablas$hogar[["TAMA\u00d1O_LOC"]])), c(3319L, 1464L))
      expect_true(is.numeric(tablas$hogar[["TAMA\u00d1O"]]))
      expect_true(all(vapply(tablas$modulo[setdiff(names(tablas$modulo), c("FOLIO", "NR"))], is.numeric, logical(1))))
    }
    if (year == 2014) {
      expect_true(all(is.na(tablas$hogar$NUM_PER)), info = etiqueta)
    }
    if (year %in% c(2014, 2019)) {
      # P4_1: habla alguna lengua indigena. En la base indigena, el modulo solo
      # tiene a quienes la hablan, aunque esten todos los residentes de su hogar
      hablantes <- sum(tablas$modulo$P4_1 %in% "1")
      esperados <- c("2014 general" = 2443L, "2014 indigena" = 7832L, "2019 general" = 5150L, "2019 indigena" = 9752L)
      expect_identical(hablantes, esperados[[paste(year, base)]], info = etiqueta)
      expect_identical(hablantes == nrow(tablas$modulo), base == "indigena", info = etiqueta)
    }
    rm(tablas)
    invisible(gc())
  }
})

test_that("EN VIVO: `estado` conserva las filas de una entidad donde el INEGI la publica", {
  en_vivo()
  esperadas <- dimensiones_enut()
  for (year in c(2002, 2009, 2019, 2024)) {
    propias <- de_la_base_enut(esperadas, year, "general")
    for (entidad in c("colima", "jalisco")) {
      tablas <- suppressMessages(enut(year, estado = entidad))
      filas <- stats::setNames(propias[[entidad]], propias$tabla)
      expect_identical(vapply(tablas, nrow, integer(1)), filas, info = paste("ENUT", year, entidad))
      cat("[en vivo] ENUT ", year, " ", entidad, ": ", paste(names(filas), filas, sep = "=", collapse = " "), "\n", sep = "")
    }
  }
  # Donde no la publica, la base completa, con un aviso
  mensajes <- testthat::capture_messages(vivienda <- enut(2014, tabla = "vivienda", estado = "Jalisco"))
  expect_true(any(grepl("El INEGI no publica la entidad federativa en la base general de la ENUT de 2014", mensajes)))
  expect_identical(nrow(vivienda), 15059L)
  mensajes <- testthat::capture_messages(vivienda <- enut(2019, "indigena", "Jalisco", "vivienda"))
  expect_true(any(grepl("El INEGI no publica la entidad federativa en la base de poblaci\u00f3n ind\u00edgena", mensajes)))
  expect_identical(nrow(vivienda), 4424L)
})

test_that("EN VIVO: la ENUT 2024 da las cifras que cita la vineta", {
  en_vivo()
  tablas24 <- suppressMessages(enut(2024, tabla = c("modulo", "var_crea")))
  modulo24 <- tablas24$modulo

  # Horas a la semana dedicadas a dormir. El codigo 99 en las horas y en los
  # minutos es "no especificado": 20 personas, con las cuatro columnas en 99
  dormir24 <- sapply(modulo24[, c("P6_1_1_1", "P6_1_1_2", "P6_1_1_3", "P6_1_1_4")], as.numeric)
  sin_tiempo <- which(dormir24[, 2] == 99)
  expect_length(sin_tiempo, 20)
  expect_true(all(dormir24[sin_tiempo, ] == 99))
  expect_false(any(dormir24[, 4] == 99 & dormir24[, 2] != 99, na.rm = TRUE))
  dormir24[sin_tiempo, ] <- NA
  horas24 <- dormir24[, 1] + dormir24[, 2] / 60 + dormir24[, 3] + dormir24[, 4] / 60
  dormir <- weighted.mean(horas24, modulo24$FAC_PER, na.rm = TRUE)

  # Horas a la semana de trabajo total de las personas que trabajaron
  tiempos24 <- tablas24$var_crea
  tiempos24$TRABAJO <- as.numeric(tiempos24$ACTIV_PROD_SIN_CP)
  trabajaron24 <- tiempos24[which(tiempos24$TRABAJO > 0), ]
  promedio <- function(datos) weighted.mean(datos$TRABAJO, datos$FAC_PER)
  trabajo <- c(
    total = promedio(trabajaron24), hombres = promedio(trabajaron24[trabajaron24$SEXO == "1", ]),
    mujeres = promedio(trabajaron24[trabajaron24$SEXO == "2", ])
  )
  cat("[en vivo] ENUT 2024, horas a la semana: dormir = ", round(dormir, 4), "; trabajo total: ",
      paste(names(trabajo), round(trabajo, 4), sep = " = ", collapse = "; "), "\n", sep = "")
  # Las cifras que publico el INEGI tienen un decimal
  expect_equal(round(dormir, 1), 52.5)
  expect_equal(round(trabajo, 1), c(total = 59.6, hombres = 58, mujeres = 61.1))

  # Condicion de autoadscripcion indigena y sexo
  expect_identical(as.integer(table(tiempos24$COND_IND)), c(18752L, 54235L, 1066L))
  expect_identical(as.integer(table(tiempos24$SEXO)), c(34143L, 39910L))
})
