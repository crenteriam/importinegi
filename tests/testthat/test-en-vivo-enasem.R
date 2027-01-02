# Pruebas en vivo de enasem(): descargan del INEGI los tres zip de la ENASEM, de 2018 a 2024
# (27 MB), y leen sus 27 tablas. Solo corren con IMPORTINEGI_EN_VIVO=true (ver
# .github/workflows/pruebas-en-vivo.yaml).
#
# Comprueban, con la funcion del paquete, lo que se leyo de esos archivos el 29 de diciembre
# de 2026 desde un navegador: las filas y las columnas, las llaves, la suma de los factores
# de expansion, la correspondencia entre las tablas y las personas que estan en dos
# ediciones. Tambien comprueban las cifras publicadas que cita la vineta y lo que afirman la
# ayuda y la vineta sobre los datos.
#
# Solo escriben conteos, sumas y nombres de columnas, tambien cuando fallan: el registro de
# estas ejecuciones es publico, y el proyecto no permite dar los datos de una persona o de
# un hogar a un modelo de lenguaje (https://mhasweb.org/home/AI-llm-use-policy.html). Por
# eso no comparan llaves con expect_setequal(), que escribe las que faltan, sino cuantas
# faltan.

# Filas y columnas de cada tabla y suma del factor de la persona y del hogar. Las columnas de
# las personas fallecidas de 2018 y 2021 son las de sus dos archivos unidos.
dimensiones_enasem <- function() {
  utils::read.table(header = TRUE, stringsAsFactors = FALSE, text = "
    year tabla                    filas columnas  persona    hogar
    2018 personas                 17114      960 29578751 25207147
    2018 hogares                  11401      545       NA 16618531
    2018 residentes               19831       34       NA 31968545
    2018 residentes_nueva_muestra  6200       29       NA  6816408
    2018 hijos                    32525       32       NA 47929469
    2018 hijos_nueva_muestra       4619       31       NA  5465576
    2018 hijos_fallecidos           321       21       NA   403517
    2018 fallecidas                1135      246  1418228  1388990
    2018 variables_creadas        17114      144       NA       NA
    2018 maestro                  28303      105       NA       NA
    2021 personas                 15739      986 27287061 24992166
    2021 hogares                  10716      524       NA 16929929
    2021 residentes               26314       35       NA 41620260
    2021 hijos                    36085       32       NA 57428616
    2021 fallecidas                1799      242  2480701  2468004
    2021 variables_creadas        15739      121       NA       NA
    2021 maestro                  28483      127       NA       NA
    2024 personas                 21090     1038 34226390 29141139
    2024 hogares                  14076      507       NA 19723507
    2024 residentes               20540       31       NA 38843380
    2024 residentes_nueva_muestra  8829       27       NA  3107557
    2024 hijos                    32188       27       NA 61071429
    2024 hijos_nueva_muestra       8714       27       NA  3132694
    2024 hijos_fallecidos          7988       22       NA  2862757
    2024 fallecidas                1272      225  1785726        0
    2024 variables_creadas        21090      132       NA       NA
    2024 maestro                  37560      176       NA       NA
  ")
}

# Filas sin numero de registro: son de hogares que no tienen a nadie en esa lista.
sin_registro_enasem <- function(year, tabla) {
  cuantas <- list(
    "2021" = c(residentes = 2730L, hijos = 1635L),
    "2024" = c(
      residentes = 3034L, residentes_nueva_muestra = 1202L, hijos = 1428L, hijos_nueva_muestra = 1440L, hijos_fallecidos = 7434L
    )
  )[[as.character(year)]]
  if (tabla %in% names(cuantas)) cuantas[[tabla]] else 0L
}

# De cada edicion: hogares de las personas que no estan en la tabla de hogares; personas
# menores de 50 años, de 50 o mas y sin edad; entrevistas directas y de un informante, de
# seguimiento y nuevas, y poblacion publicada (de 50 años o mas; en 2021, de 53 o mas), con
# los hombres y las mujeres.
personas_enasem <- function() {
  utils::read.table(header = TRUE, text = "
    year sin_hogar menores mayores sin_edad directa directa_nueva otra otra_nueva desde publicada  hombres  mujeres
    2018        20     895   16199       20   11183          4603 1122        206    50  28192695 12278313 15914382
    2021        23     472   15257       10   14336           148 1247          8    53  25991976 11863018 14128958
    2024         4    1034   20034       22   12772          6796 1169        353    50  31953135 15074623 16878512
  ")
}

test_that("el inventario de la prueba en vivo es el de las 27 tablas de la ENASEM", {
  esperadas <- dimensiones_enasem()
  tablas <- encuesta_tablas("enasem")
  tablas <- tablas[tablas$year <= 2024, ]
  expect_identical(esperadas$year, tablas$year)
  expect_identical(esperadas$tabla, tablas$tabla)
  # 449,719 filas en los 29 archivos: las de las personas fallecidas, una vez por archivo
  expect_identical(sum(esperadas$filas * lengths(lapply(tablas$archivos, encuesta_partes))), 449719L)
  personas <- personas_enasem()
  expect_identical(personas$menores + personas$mayores + personas$sin_edad, esperadas$filas[esperadas$tabla == "personas"])
  expect_identical(personas$directa + personas$directa_nueva + personas$otra + personas$otra_nueva, esperadas$filas[esperadas$tabla == "personas"])
  expect_equal(personas$hombres + personas$mujeres, personas$publicada)
})

# Comprueba una tabla y escribe un resumen, sin sus datos.
revisar_tabla_enasem <- function(etiqueta, datos, esperada, mensajes) {
  describir_tabla(etiqueta, datos)
  expect_identical(class(datos), "data.frame", info = etiqueta)
  expect_identical(dim(datos), c(esperada$filas, esperada$columnas), info = etiqueta)
  expect_identical(names(datos), toupper(names(datos)), info = etiqueta)
  expect_identical(anyDuplicated(names(datos)), 0L, info = etiqueta)
  expect_identical(.row_names_info(datos), -nrow(datos), info = etiqueta)
  revisar_columnas(etiqueta, datos, mensajes)
  # En 2021, el INEGI publica sin su letra una respuesta abierta
  revisar_texto(etiqueta, datos, sin_arreglo = as.integer(esperada$year == 2021 && esperada$tabla == "personas"), mostrar = FALSE)
  # Los factores son numeros, y lo demas, texto
  numericas <- names(datos)[vapply(datos, is.numeric, logical(1))]
  expect_identical(numericas, grep("^FACTOR", names(datos), value = TRUE), info = etiqueta)
  aa <- esperada$year - 2000
  for (cual in c("persona", "hogar")) {
    if (!is.na(esperada[[cual]])) {
      factor <- datos[[paste0(if (cual == "persona") "FACTORI_" else "FACTORH_", aa)]]
      expect_identical(c(sum(is.na(factor)), sum(factor < 0 | factor != round(factor), na.rm = TRUE)), c(0L, 0L), info = paste(etiqueta, cual))
      expect_equal(sum(factor), esperada[[cual]], info = paste(etiqueta, cual))
    }
  }
  # La llave, con sus ceros y sin blancos. En las listas, el numero de registro falta en los
  # hogares que no tienen a nadie; las demas filas no se repiten, salvo dos del archivo
  # maestro de 2024
  llave <- attr(datos, "llave")
  registro <- grep("^N?(TRH|B)[0-9]+_", llave, value = TRUE)
  anchos <- c(CUNICAH = 5, NP = 3, stats::setNames(2, paste0("SUBHOG_", aa)))
  for (columna in intersect(names(anchos), names(datos))) {
    valores <- datos[[columna]]
    if (columna %in% llave) {
      expect_identical(sum(is.na(valores)), 0L, info = paste(etiqueta, columna))
    }
    expect_identical(sum(nchar(valores[!is.na(valores)]) != anchos[[columna]]), 0L, info = paste(etiqueta, columna, "sin sus ceros"))
  }
  con_registro <- if (length(registro) == 1) !is.na(datos[[registro]]) else rep(TRUE, nrow(datos))
  expect_identical(sum(!con_registro), sin_registro_enasem(esperada$year, esperada$tabla), info = paste(etiqueta, "sin registro"))
  repetidas <- if (esperada$year == 2024 && esperada$tabla == "maestro") 2L else 0L
  expect_identical(sum(duplicated(enoe_clave(datos[con_registro, ], llave))), repetidas, info = paste(etiqueta, "llave repetida"))
  # Las variables que nombran la ayuda y la vineta
  creadas <- esperada$tabla == "variables_creadas"
  expect_identical(paste0("TAM_LOC_", aa) %in% names(datos), !creadas, info = etiqueta)
  expect_identical(paste0("URBANO_", aa) %in% names(datos), creadas, info = etiqueta)
  diseno <- paste0(c("EST_DIS", "UPM_DIS"), if (aa > 18) paste0("_", aa))
  expect_identical(all(diseno %in% names(datos)), esperada$tabla != (if (aa == 18) "maestro" else "hogares"), info = etiqueta)
  invisible(NULL)
}

# Cuantos valores hay de cada codigo, en una linea: "1=20, 2=5, NA=3".
contar_codigos <- function(valores) {
  cuenta <- table(valores, useNA = "ifany")
  paste(names(cuenta), cuenta, sep = "=", collapse = ", ")
}

# Las tablas se corresponden, y los codigos son los que explican la ayuda y la vineta.
revisar_niveles_enasem <- function(etiqueta, tablas, year) {
  aa <- year - 2000
  esperado <- personas_enasem()[personas_enasem()$year == year, ]
  personas <- tablas$personas
  persona <- c("CUNICAH", "NP")
  hogar <- c("CUNICAH", paste0("SUBHOG_", aa))
  de_la_persona <- enoe_clave(personas, persona)
  # Las variables creadas son de las mismas personas. Todas, vivas o fallecidas, estan en el
  # archivo maestro, y ninguna fallecida se entrevisto
  creadas <- enoe_clave(tablas$variables_creadas, persona)
  expect_identical(c(sum(!creadas %in% de_la_persona), sum(!de_la_persona %in% creadas)), c(0L, 0L), info = etiqueta)
  fallecidas <- enoe_clave(tablas$fallecidas, persona)
  expect_identical(sum(!c(de_la_persona, fallecidas) %in% enoe_clave(tablas$maestro, persona)), 0L, info = etiqueta)
  expect_identical(sum(fallecidas %in% de_la_persona), 0L, info = etiqueta)
  # Hogares de las personas que no tienen su fila
  del_hogar <- unique(enoe_clave(personas, hogar))
  expect_identical(sum(!del_hogar %in% enoe_clave(tablas$hogares, hogar)), esperado$sin_hogar, info = paste(etiqueta, "sin hogar"))
  # La edad: 888 (no responde) y 999 (no sabe). En las variables creadas de 2024, esas
  # personas la tienen en blanco
  edad <- as.integer(personas[[paste0("AGE_", aa)]])
  conocida <- !edad %in% c(888L, 999L)
  expect_identical(sum(is.na(edad)), 0L, info = etiqueta)
  expect_identical(c(sum(edad < 50), sum(edad >= 50 & conocida), sum(!conocida)), with(esperado, c(menores, mayores, sin_edad)), info = etiqueta)
  creada <- as.integer(tablas$variables_creadas[[paste0("EDAD_", aa)]])
  codigos <- sum(creada %in% c(888L, 999L))
  cat("[en vivo] ", etiqueta, " variables creadas, sin edad: ", sum(is.na(creada)), " en blanco y ", codigos, " con 888 o 999\n", sep = "")
  expect_identical(sum(is.na(creada)) + codigos, esperado$sin_edad, info = etiqueta)
  if (year == 2024) {
    expect_identical(codigos, 0L, info = etiqueta)
  }
  # Quien responde: 1 y 2, la persona; 3 y 4, otra en su lugar
  entrevista <- factor(personas[[paste0("TIPENT_", aa)]], levels = 1:4)
  expect_identical(as.integer(table(entrevista, useNA = "always")), with(esperado, c(directa, directa_nueva, otra, otra_nueva, 0L)), info = etiqueta)
  # La poblacion que publica el INEGI, con las dos tablas que tienen la edad y el sexo
  poblacion <- function(tabla, edad, sexo) {
    elegidas <- !is.na(edad) & edad >= esperado$desde & !edad %in% c(888L, 999L)
    factor <- tabla[[paste0("FACTORI_", aa)]][elegidas]
    c(sum(factor), vapply(1:2, function(codigo) sum(factor[tabla[[sexo]][elegidas] == codigo]), numeric(1)))
  }
  publicada <- with(esperado, c(publicada, hombres, mujeres))
  expect_equal(poblacion(personas, edad, paste0("SEX_", aa)), publicada, info = etiqueta)
  expect_equal(poblacion(tablas$variables_creadas, creada, "GENERO"), publicada, info = etiqueta)
  cat("[en vivo] ", etiqueta, ", ", esperado$desde, " a\u00f1os o m\u00e1s: ", format(publicada[1], big.mark = ","), " personas\n", sep = "")
  # Las listas de los hogares de seguimiento incluyen a quien ya no esta
  for (caso in list(c("residentes", "TRH5_", "TRH3_"), c("hijos", "B7_", "B3_"))) {
    lista <- tablas[[caso[1]]]
    situacion <- lista[[paste0(caso[2], aa)]]
    expect_identical(sum(!situacion %in% c(1:5, NA)), 0L, info = paste(etiqueta, caso[1]))
    en_la_lista <- !is.na(lista[[paste0(caso[3], aa)]])
    cat("[en vivo] ", etiqueta, " ", caso[1], ", ", caso[2], aa, " de quienes tienen registro: ", contar_codigos(situacion[en_la_lista]), "\n", sep = "")
    expect_gt(sum(situacion[en_la_lista] == "3", na.rm = TRUE), 0, label = paste(etiqueta, caso[1], "fallecidos"))
  }
  # Lo que dice el archivo maestro de cada persona en la ronda, y los factores de 2012
  maestro <- tablas$maestro
  dos_veces <- enoe_clave(maestro, persona)
  dos_veces <- dos_veces[duplicated(dos_veces)]
  if (length(dos_veces) > 0) {
    cat("[en vivo] ", etiqueta, " maestro, personas que aparecen dos veces: ", length(dos_veces), "; entrevistadas: ",
        sum(dos_veces %in% de_la_persona), "; fallecidas: ", sum(dos_veces %in% fallecidas), "\n", sep = "")
  }
  expect_true(all(c("FACTORI_12", paste0(c("ELEGIBLE_", "TIPNE_", "FALLECIDO_", "AGE_", "FACTORI_", "FACTORH_"), aa)) %in% names(maestro)), info = etiqueta)
  expect_true(paste0("SA2_", aa) %in% names(tablas$fallecidas), info = etiqueta)
  expect_false(paste0("AGE_", aa) %in% names(tablas$fallecidas), info = etiqueta)
}

test_that("EN VIVO: enasem() lee las 27 tablas de la ENASEM", {
  en_vivo()
  years <- c(2018, 2021, 2024)
  expect_true(all(years %in% bases_importinegi("enasem")$year))
  rondas <- list()
  for (year in years) {
    etiqueta <- paste("ENASEM", year)
    invisible(gc(reset = TRUE))
    inicio <- Sys.time()
    avisos <- testthat::capture_warnings(mensajes <- testthat::capture_messages(tablas <- enasem(year)))
    segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
    memoria <- gc()
    pico <- sum(memoria[, max(which(colnames(memoria) == "(Mb)"))])
    ocupan <- vapply(tablas, utils::object.size, numeric(1)) / 1024^2
    cat("[en vivo] ", etiqueta, ": ", round(segundos, 1), " segundos; las tablas ocupan ", round(sum(ocupan), 1),
        " MB, y la de personas, ", round(ocupan[["personas"]], 1), "; pico de memoria de R: ", round(pico), " MB\n", sep = "")
    expect_identical(avisos, character(), info = etiqueta)
    # El aviso de que une los dos archivos de las personas fallecidas (regla A-11) y el de
    # los hijos fallecidos (regla A-9)
    union <- grep("los une en una sola tabla", mensajes, value = TRUE)
    expect_length(union, if (year <= 2021) 1 else 0)
    hijos <- grep("solo 554 de las 7,988 filas son de una hija o un hijo", mensajes, value = TRUE)
    expect_length(hijos, if (year == 2024) 1 else 0)
    cat("[en vivo] ", etiqueta, " avisos: ", if (length(c(union, hijos)) > 0) c(union, hijos) else "ninguno\n", sep = "")
    expect_match(attr(tablas, "descriptor"), paste0("/enasem/", year, "/microdatos/enasem_", year, "_fd[.]xlsx$"), info = etiqueta)
    esperadas <- dimensiones_enasem()
    esperadas <- esperadas[esperadas$year == year, ]
    expect_named(tablas, esperadas$tabla)
    for (nombre in names(tablas)) {
      revisar_tabla_enasem(paste(etiqueta, nombre), tablas[[nombre]], esperadas[esperadas$tabla == nombre, ], mensajes)
    }
    revisar_niveles_enasem(etiqueta, tablas, year)
    persona <- c("CUNICAH", "NP")
    rondas[[as.character(year)]] <- list(personas = enoe_clave(tablas$personas, persona), maestro = enoe_clave(tablas$maestro, persona))
    rm(tablas)
  }

  # Las mismas personas en dos ediciones y en las tres, y el archivo maestro, que no pierde a
  # nadie
  en_dos <- function(una, otra) sum(rondas[[una]]$personas %in% rondas[[otra]]$personas)
  juntas <- c(en_dos("2018", "2021"), en_dos("2021", "2024"), en_dos("2018", "2024"))
  en_las_tres <- sum(rondas[["2018"]]$personas %in% intersect(rondas[["2021"]]$personas, rondas[["2024"]]$personas))
  cat("[en vivo] ENASEM, personas en dos ediciones: ", paste(juntas, collapse = ", "), "; en las tres: ", en_las_tres, "\n", sep = "")
  expect_identical(juntas, c(14499L, 13424L, 12902L))
  expect_identical(en_las_tres, 12485L)
  expect_identical(sum(!rondas[["2018"]]$maestro %in% rondas[["2021"]]$maestro), 0L)
  expect_identical(sum(!rondas[["2021"]]$maestro %in% rondas[["2024"]]$maestro), 0L)
})

test_that("EN VIVO: los ejemplos de la ENASEM dan las cifras de la vineta", {
  en_vivo()
  # Personas de 50 años o mas con diabetes, por sexo
  creadas24 <- suppressMessages(enasem(year = 2024, tabla = "variables_creadas"))
  mayores24 <- subset(creadas24, as.numeric(EDAD_24) >= 50)
  expect_equal(sum(mayores24$FACTORI_24), 31953135)
  sexo24 <- xtabs(FACTORI_24 ~ GENERO + DIABETES_24, data = mayores24)
  por_sexo <- 100 * prop.table(sexo24, margin = 1)[, "1"]
  cat("[en vivo] ENASEM 2024, con diabetes, hombres y mujeres: ", paste(round(por_sexo, 2), collapse = ", "), "\n", sep = "")
  expect_equal(round(por_sexo, 1), c("1" = 21.8, "2" = 28.8))
  # El de la ayuda
  expect_equal(round(100 * weighted.mean(mayores24$DIABETES_24 == "1", mayores24$FACTORI_24, na.rm = TRUE), 1), 25.5)
  expect_equal(round(100 * weighted.mean(mayores24$HIPERTENSION_24 == "1", mayores24$FACTORI_24, na.rm = TRUE), 1), 41.5)

  # Las mismas personas en 2018 y en 2024
  creadas18 <- suppressMessages(enasem(year = 2018, tabla = "variables_creadas"))
  seguidas <- merge(creadas18, creadas24, by = c("CUNICAH", "NP"))
  expect_identical(nrow(seguidas), 12902L)
  expect_true(all(c("GENERO.x", "GENERO.y") %in% names(seguidas)))
  cambio <- table(seguidas$DIABETES_18, seguidas$DIABETES_24)
  cat("[en vivo] ENASEM, diabetes en 2018 y en 2024 (0-0, 1-0, 0-1, 1-1): ", paste(cambio, collapse = ", "), "\n", sep = "")
  expect_identical(dimnames(cambio), list(c("0", "1"), c("0", "1")), ignore_attr = TRUE)
  expect_identical(attr(creadas24, "llave"), c("CUNICAH", "NP"))

  # Personas de 50 años o mas en localidades de 100,000 habitantes o mas, 2018
  mayores18 <- subset(creadas18, as.numeric(EDAD_18) >= 50)
  expect_equal(sum(mayores18$FACTORI_18[mayores18$URBANO_18 %in% "1"]), 12938271)

  # Personas de 50 años o mas que murieron desde la ronda anterior
  tablas24 <- suppressMessages(enasem(year = 2024, tabla = c("fallecidas", "maestro")))
  fallecidas24 <- merge(
    tablas24$fallecidas, tablas24$maestro[, c("CUNICAH", "NP", "AGE_24")],
    by = c("CUNICAH", "NP")
  )
  expect_identical(nrow(fallecidas24), nrow(tablas24$fallecidas))
  fallecidas24 <- subset(fallecidas24, as.numeric(AGE_24) >= 50 & !AGE_24 %in% c("888", "999"))
  expect_equal(sum(fallecidas24$FACTORI_24), 1765814)

  # Hijas e hijos que murieron
  hijos24 <- suppressMessages(enasem(year = 2024, tabla = "hijos_fallecidos"))
  de_un_hijo <- !is.na(hijos24$NB25_24)
  expect_identical(sum(de_un_hijo), 554L)
  # Son los hogares que contestan que si tuvieron alguno
  expect_identical(sum(de_un_hijo != (hijos24$NB24_24 %in% "1")), 0L)
})
