# Pruebas en vivo de enigh_ns(): descargan del INEGI las cinco ediciones de la
# Nueva serie de la ENIGH y leen sus tablas. En los pull requests se leen 71 de
# las 75 tablas (250 MB de descarga): todas menos las de gastos del hogar de
# 2016 a 2022, que solo se leen con la opcion medir_memoria del flujo
# pruebas-en-vivo.yaml (180 MB mas). Solo corren con IMPORTINEGI_EN_VIVO=true.

# Filas y columnas de cada tabla, comprobadas el 27 de noviembre de 2026 en los
# 75 DBF completos del INEGI: 32,702,099 registros, ninguno borrado, y 4,421
# columnas.
dimensiones_ns <- function() {
  texto <- c(
    "2016 concentrado 70311 127", "2016 viviendas 69169 64", "2016 hogares 70311 137",
    "2016 poblacion 257805 178", "2016 trabajos 132095 55", "2016 ingresos 334337 17",
    "2016 gastohogar 4190741 27", "2016 gastopersona 377013 20", "2016 gastotarjetas 9976 6",
    "2016 erogaciones 44334 16", "2016 agro 13806 56", "2016 noagro 17969 105",
    "2018 concentrado 74647 126", "2018 viviendas 73405 64", "2018 hogares 74647 137",
    "2018 poblacion 269206 178", "2018 trabajos 139933 56", "2018 ingresos 348487 17",
    "2018 gastohogar 4405250 27", "2018 gastopersona 398247 20", "2018 gastotarjetas 10166 6",
    "2018 erogaciones 48503 16", "2018 agro 14925 56", "2018 noagro 18984 105",
    "2020 concentrado 89006 126", "2020 viviendas 87754 64", "2020 hogares 89006 137",
    "2020 poblacion 315743 184", "2020 trabajos 164876 56", "2020 ingresos 394912 17",
    "2020 ingresos_jcf 859 18", "2020 gastohogar 4948444 27", "2020 gastopersona 302694 20",
    "2020 gastotarjetas 11760 6", "2020 erogaciones 67681 16", "2020 agro 18656 66", "2020 noagro 24666 115",
    "2020 agroproductos 71669 25", "2020 agroconsumo 59985 11", "2020 agrogasto 65970 7",
    "2020 noagroimportes 161874 17",
    "2022 concentrado 90102 126", "2022 viviendas 88823 64", "2022 hogares 90102 141",
    "2022 poblacion 309684 188", "2022 trabajos 165006 60", "2022 ingresos 397182 21",
    "2022 ingresos_jcf 468 18", "2022 gastohogar 5075174 31", "2022 gastopersona 402557 24",
    "2022 gastotarjetas 13232 6", "2022 erogaciones 64779 16", "2022 agro 17470 66", "2022 noagro 23847 115",
    "2022 agroproductos 69212 25", "2022 agroconsumo 57456 11", "2022 agrogasto 60180 7",
    "2022 noagroimportes 155839 17",
    "2024 concentrado 91414 126", "2024 viviendas 90324 82", "2024 hogares 91414 148",
    "2024 poblacion 308598 185", "2024 trabajos 164325 60", "2024 ingresos 391563 21",
    "2024 ingresos_jcf 327 18", "2024 gastohogar 5311497 31", "2024 gastopersona 377073 23",
    "2024 gastotarjetas 19464 6", "2024 erogaciones 69162 16", "2024 agro 17442 66", "2024 noagro 23109 115",
    "2024 agroproductos 69052 25", "2024 agroconsumo 43992 11", "2024 agrogasto 61132 7",
    "2024 noagroimportes 151276 17"
  )
  partes <- strsplit(texto, " ", fixed = TRUE)
  data.frame(
    year = as.integer(vapply(partes, `[`, character(1), 1)),
    tabla = vapply(partes, `[`, character(1), 2),
    filas = as.integer(vapply(partes, `[`, character(1), 3)),
    columnas = as.integer(vapply(partes, `[`, character(1), 4)),
    stringsAsFactors = FALSE
  )
}

# Hogares, viviendas y personas que representa la muestra: suma del factor de
# expansion del concentrado, de la tabla de viviendas y, desde 2022, de la tabla
# de poblacion. Calculadas el 27 de noviembre de 2026 con los archivos completos.
expandidos_ns <- function() {
  data.frame(
    year = c(2016L, 2018L, 2020L, 2022L, 2024L),
    hogares = c(32974661, 34400515, 35749659, 37560123, 38830230),
    viviendas = c(32392116, 33814132, 35234822, 36968871, 38356042),
    personas = c(NA, NA, NA, 128999038, 130325969)
  )
}

# Identificador del hogar de cada fila.
hogar_ns <- function(tabla) {
  paste(tabla$FOLIOVIV, tabla$FOLIOHOG, sep = "-")
}

# Comprobaciones de las llaves de una tabla: el folio de la vivienda es texto
# de 10 caracteres y sus dos primeros digitos son la clave de la entidad.
revisar_llaves_ns <- function(tabla, nombre, etiqueta) {
  llave <- c("FOLIOVIV", if (nombre != "viviendas") "FOLIOHOG")
  expect_true(all(llave %in% names(tabla)), info = etiqueta)
  if (!all(llave %in% names(tabla))) {
    return(invisible(NULL))
  }
  expect_true(all(vapply(tabla[llave], is.character, logical(1))), info = etiqueta)
  expect_false(anyNA(tabla[llave]), info = etiqueta)
  expect_identical(unique(nchar(tabla$FOLIOVIV)), 10L, info = etiqueta)
  entidad <- substr(tabla$FOLIOVIV, 1, 2)
  expect_true(all(entidad %in% sprintf("%02d", 1:32)), info = etiqueta)
  if ("ENTIDAD" %in% names(tabla)) {
    expect_identical(tabla$ENTIDAD, entidad, info = etiqueta)
  }
  if ("UBICA_GEO" %in% names(tabla)) {
    expect_identical(substr(tabla$UBICA_GEO, 1, 2), entidad, info = etiqueta)
  }
  invisible(NULL)
}

test_that("el inventario de la prueba en vivo es el de las 75 tablas del INEGI", {
  esperadas <- dimensiones_ns()
  expect_identical(nrow(esperadas), 75L)
  expect_identical(sum(esperadas$filas), 32702099L)
  expect_identical(sum(esperadas$columnas), 4421L)
  expect_identical(sum(esperadas$filas[esperadas$tabla == "gastohogar"]), 23931106L)
  # Las mismas tablas, en el mismo orden, que ofrece la funcion
  archivos <- enigh_archivos("enigh_ns")
  expect_identical(esperadas$year, archivos$year)
  expect_identical(esperadas$tabla, archivos$tabla)
  # Hogares del concentrado y de la tabla de hogares
  filas <- function(tabla) esperadas$filas[esperadas$tabla == tabla]
  expect_identical(filas("concentrado"), filas("hogares"))
  expect_identical(filas("concentrado"), c(70311L, 74647L, 89006L, 90102L, 91414L))
})

test_that("EN VIVO: enigh_ns() lee las tablas de las cinco ediciones", {
  en_vivo()
  esperadas <- dimensiones_ns()
  expandidos <- expandidos_ns()
  ediciones <- bases_importinegi("enigh_ns")
  expect_identical(ediciones$year, c(2016L, 2018L, 2020L, 2022L, 2024L))
  leidas <- 0

  for (i in seq_len(nrow(ediciones))) {
    year <- ediciones$year[i]
    nombres <- strsplit(ediciones$tablas[i], ", ", fixed = TRUE)[[1]]
    expect_identical(nombres, esperadas$tabla[esperadas$year == year], info = year)
    # La tabla de gastos del hogar se lee aparte (ver las pruebas siguientes)
    pedidas <- setdiff(nombres, "gastohogar")
    inicio <- Sys.time()
    tablas <- suppressMessages(enigh_ns(year, tabla = pedidas))
    segundos <- round(as.numeric(difftime(Sys.time(), inicio, units = "secs")))
    expect_named(tablas, pedidas)
    archivos <- enigh_archivos("enigh_ns", year)

    for (nombre in pedidas) {
      tabla <- tablas[[nombre]]
      etiqueta <- paste("ENIGH Nueva serie", year, nombre)
      describir_tabla(etiqueta, tabla)
      leidas <- leidas + 1
      esperada <- esperadas[esperadas$year == year & esperadas$tabla == nombre, ]
      expect_s3_class(tabla, "data.frame")
      expect_identical(dim(tabla), c(esperada$filas, esperada$columnas), info = etiqueta)
      expect_identical(names(tabla), toupper(names(tabla)), info = etiqueta)
      expect_identical(anyDuplicated(names(tabla)), 0L, info = etiqueta)
      revisar_llaves_ns(tabla, nombre, etiqueta)

      # El DBF tal como lo publica el INEGI, para comparar con lo leido
      fila <- archivos[archivos$tabla == nombre, ]
      zip <- suppressMessages(inegi_descargar(fila$url))
      contenido <- enigh_contenido(zip)
      # Cada zip trae una sola tabla, que se llama como el archivo
      expect_identical(contenido$nombre, fila$nombre, info = etiqueta)
      extraido <- gobierno_extraer(zip, contenido[grep(fila$patron, contenido$nombre), , drop = FALSE])
      revision <- revisar_dbf(extraido$archivos[1])
      unlink(extraido$carpeta, recursive = TRUE)
      expect_identical(revision$leidos, revision$declarados, info = etiqueta)
      expect_identical(revision$ancho_registro[["campos"]], revision$ancho_registro[["declarado"]], info = etiqueta)
      expect_identical(as.numeric(revision$borrados), 0, info = etiqueta)
      expect_identical(as.numeric(nrow(tabla)), revision$declarados, info = etiqueta)
      # Ningun campo que foreign lee como entero tiene decimales
      expect_identical(revision$con_decimales, character(), info = etiqueta)
      expect_true(all(names(revision$tipos) %in% c("C", "N")), info = etiqueta)
    }

    # Una fila por hogar en el concentrado y en hogares, con los mismos hogares;
    # todo hogar tiene su vivienda y toda vivienda, al menos un hogar
    concentrado <- tablas$concentrado
    viviendas <- tablas$viviendas
    expect_identical(anyDuplicated(hogar_ns(concentrado)), 0L, info = year)
    expect_true(setequal(hogar_ns(tablas$hogares), hogar_ns(concentrado)), info = year)
    expect_identical(anyDuplicated(viviendas$FOLIOVIV), 0L, info = year)
    expect_true(setequal(viviendas$FOLIOVIV, concentrado$FOLIOVIV), info = year)
    # Las personas y los negocios pertenecen a hogares del concentrado
    for (nombre in c("poblacion", "trabajos", "ingresos", "agro", "noagro")) {
      expect_true(all(hogar_ns(tablas[[nombre]]) %in% hogar_ns(concentrado)), info = paste(year, nombre))
    }

    # Las 32 entidades estan en la muestra, con 1,672 a 4,761 hogares cada una
    por_entidad <- table(substr(concentrado$FOLIOVIV, 1, 2))
    expect_identical(names(por_entidad), sprintf("%02d", 1:32), info = year)
    expect_gte(min(por_entidad), 1672L)
    expect_lte(max(por_entidad), 4761L)

    # Factor de expansion y diseño muestral: en viviendas y en el concentrado;
    # desde 2022, tambien en las tablas de hogares y de personas
    con_factor <- c("viviendas", "concentrado", if (year >= 2022) c("hogares", "poblacion", "trabajos", "ingresos", "gastopersona"))
    for (nombre in pedidas) {
      tiene <- "FACTOR" %in% names(tablas[[nombre]])
      expect_identical(tiene, nombre %in% con_factor, info = paste(year, nombre, "FACTOR"))
      if (tiene) {
        valores <- tablas[[nombre]]$FACTOR
        expect_true(is.integer(valores) && !anyNA(valores) && all(valores > 0), info = paste(year, nombre, "FACTOR"))
        expect_true(all(c("EST_DIS", "UPM") %in% names(tablas[[nombre]])), info = paste(year, nombre))
      }
    }
    suma <- function(tabla) sum(as.numeric(tabla$FACTOR))
    expect_identical(suma(concentrado), expandidos$hogares[i], info = year)
    expect_identical(suma(viviendas), expandidos$viviendas[i], info = year)
    if (year >= 2022) {
      expect_identical(suma(tablas$hogares), suma(concentrado), info = year)
      expect_identical(suma(tablas$poblacion), expandidos$personas[i], info = year)
    }

    # Lo que cambia entre ediciones
    expect_identical(unique(nchar(concentrado$UBICA_GEO)), if (year == 2016) 9L else 5L, info = year)
    expect_identical("AGEB" %in% names(concentrado), year == 2016, info = year)
    if (year <= 2022) {
      # Cuatro nombres llegan recortados a 10 caracteres
      expect_true(all(c("COMBUSTIBL", "MEDIDOR_LU") %in% names(viviendas)), info = year)
      expect_true(all(c("ANIO_PICKU", "ANIO_CARRE") %in% names(tablas$hogares)), info = year)
    } else {
      expect_true(all(c("COMBUS", "MEDID_LUZ") %in% names(viviendas)), info = year)
      expect_true(all(c("ANIO_PICK", "ANIO_CARRE") %in% names(tablas$hogares)), info = year)
      expect_false(any(c("COMBUSTIBL", "MEDIDOR_LU") %in% names(viviendas)), info = year)
    }
    # La clave de gasto tiene 4 caracteres hasta 2022 y 6 en 2024
    for (nombre in c("gastopersona", "erogaciones", if (year >= 2020) "noagroimportes")) {
      expect_type(tablas[[nombre]]$CLAVE, "character")
      expect_identical(max(nchar(tablas[[nombre]]$CLAVE), na.rm = TRUE), if (year == 2024) 6L else 4L,
                       info = paste(year, nombre, "CLAVE"))
    }
    # El unico cambio de tipo de la serie
    expect_identical(is.character(tablas$poblacion$MIN_8), year <= 2020, info = year)
    # Las personas tienen su numero de renglon y los trabajos, su numero
    expect_type(tablas$poblacion$NUMREN, "character")
    for (nombre in c("trabajos", "agro", "noagro")) {
      expect_true("ID_TRABAJO" %in% names(tablas[[nombre]]), info = paste(year, nombre))
    }

    # Los zip de viviendas y del concentrado de 2016 y 2018 traen una nota de texto
    if (year <= 2018) {
      for (nombre in c("viviendas", "concentrado")) {
        zip <- suppressMessages(inegi_descargar(archivos$url[archivos$tabla == nombre]))
        dentro <- utils::unzip(zip, list = TRUE)$Name
        expect_identical(sum(grepl("[.]dbf$", dentro, ignore.case = TRUE)), 1L, info = paste(year, nombre))
        expect_identical(sum(grepl("[.]txt$", dentro, ignore.case = TRUE)), 1L, info = paste(year, nombre))
      }
    }

    # `estado` conserva las filas de la entidad. En 2022 se compara con la
    # columna ENTIDAD y en 2016, que no la tiene, con UBICA_GEO
    if (year == 2022) {
      dos <- suppressMessages(enigh_ns(year, tabla = c("hogares", "trabajos"), estado = c("Jalisco", "Colima")))
      for (nombre in names(dos)) {
        completa <- tablas[[nombre]]
        de_las_dos <- completa[completa$ENTIDAD %in% c("06", "14"), ]
        expect_gt(nrow(dos[[nombre]]), 1000)
        expect_identical(sort(unique(dos[[nombre]]$ENTIDAD)), c("06", "14"), info = paste(year, nombre))
        expect_equal(dos[[nombre]], de_las_dos, ignore_attr = TRUE, info = paste(year, nombre, "estado"))
        expect_identical(attr(dos[[nombre]], "fuente"), attr(completa, "fuente"), info = paste(year, nombre))
      }
    }
    if (year == 2016) {
      jalisco <- suppressMessages(enigh_ns(year, tabla = "viviendas", estado = "Jalisco"))
      de_jalisco <- viviendas[substr(viviendas$UBICA_GEO, 1, 2) == "14", ]
      expect_gt(nrow(jalisco), 1000)
      expect_equal(jalisco, de_jalisco, ignore_attr = TRUE, info = "2016 viviendas estado")
    }

    cat("[en vivo] ENIGH Nueva serie ", year, ": ", length(pedidas), " tablas en ", segundos, " s; ",
        nrow(concentrado), " hogares en la muestra; hogares expandidos: ",
        format(suma(concentrado), big.mark = ","), "; viviendas expandidas: ", format(suma(viviendas), big.mark = ","),
        "; descriptor: ", attr(tablas, "descriptor"), "\n", sep = "")
    rm(tablas, concentrado, viviendas)
    gc(verbose = FALSE)
  }

  expect_identical(leidas, 70)
})

# La tabla de gastos del hogar es la mas grande de la serie. La de 2024 se lee
# en todas las ejecuciones (58 MB de descarga y 5.3 millones de filas), con su
# tiempo y su memoria: la ayuda y la viñeta dicen que ocupa cerca de 1.2 GB.
test_that("EN VIVO: la tabla de gastos del hogar de 2024 se lee completa, con el aviso de tabla grande", {
  en_vivo()
  esperadas <- dimensiones_ns()
  esperada <- esperadas[esperadas$year == 2024 & esperadas$tabla == "gastohogar", ]
  invisible(gc(reset = TRUE))
  inicio <- Sys.time()
  mensajes <- testthat::capture_messages(gastos <- enigh_ns(2024, tabla = "gastohogar"))
  segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
  memoria <- gc()
  pico <- sum(memoria[, max(which(colnames(memoria) == "(Mb)"))])
  gb <- as.numeric(utils::object.size(gastos)) / 1024^3
  cat("[en vivo] ENIGH Nueva serie 2024 gastohogar: ", nrow(gastos), " filas x ", ncol(gastos), " columnas; ",
      round(segundos), " s con la descarga; la tabla ocupa ", format(round(gb, 2), nsmall = 2),
      " GB; pico de memoria de R: ", format(round(pico / 1024, 2), nsmall = 2), " GB\n", sep = "")
  describir_tabla("ENIGH Nueva serie 2024 gastohogar", gastos)

  aviso <- mensajes[grepl("es grande", mensajes)]
  expect_length(aviso, 1L)
  expect_match(aviso, "La tabla \"gastohogar\" es grande: su descarga pesa 58 MB", fixed = TRUE)
  expect_identical(dim(gastos), c(esperada$filas, esperada$columnas))
  # Lo que dice la documentacion sobre la memoria
  expect_gt(gb, 1.0)
  expect_lt(gb, 1.4)
  # Sin los nombres de fila de foreign::read.dbf(): 61 MB por millon de filas
  expect_lt(.row_names_info(gastos), 0)
  expect_identical(names(gastos), toupper(names(gastos)))
  revisar_llaves_ns(gastos, "gastohogar", "ENIGH Nueva serie 2024 gastohogar")
  expect_identical(sort(unique(gastos$ENTIDAD)), sprintf("%02d", 1:32))
  expect_identical(max(nchar(gastos$CLAVE), na.rm = TRUE), 6L)
  expect_true(is.integer(gastos$FACTOR) && !anyNA(gastos$FACTOR) && all(gastos$FACTOR > 0))
  expect_true(all(c("EST_DIS", "UPM") %in% names(gastos)))
  # Las filas de una entidad, elegidas como lo hace `estado`
  jalisco <- enigh_filtrar_entidades(gastos, "14")
  expect_identical(nrow(jalisco), sum(gastos$ENTIDAD == "14"))
  expect_gt(nrow(jalisco), 100000)
  expect_identical(unique(jalisco$ENTIDAD), "14")
})

# Las tablas de gastos del hogar de las otras cuatro ediciones (180 MB de
# descarga y 18.6 millones de filas). Solo corren en la ejecucion manual del
# flujo pruebas-en-vivo.yaml con la opcion medir_memoria.
test_that("EN VIVO (medicion): las tablas de gastos del hogar de 2016 a 2022", {
  skip_if_not(identical(Sys.getenv("IMPORTINEGI_MEDIR_MEMORIA"), "true"),
              "La medicion solo corre con IMPORTINEGI_MEDIR_MEMORIA=true")
  en_vivo()
  esperadas <- dimensiones_ns()
  for (year in c(2016L, 2018L, 2020L, 2022L)) {
    esperada <- esperadas[esperadas$year == year & esperadas$tabla == "gastohogar", ]
    etiqueta <- paste("ENIGH Nueva serie", year, "gastohogar")
    invisible(gc(reset = TRUE))
    inicio <- Sys.time()
    gastos <- suppressMessages(enigh_ns(year, tabla = "gastohogar"))
    segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
    memoria <- gc()
    pico <- sum(memoria[, max(which(colnames(memoria) == "(Mb)"))])
    cat("[en vivo] ", etiqueta, ": ", nrow(gastos), " filas x ", ncol(gastos), " columnas; ", round(segundos),
        " s con la descarga; la tabla ocupa ",
        format(round(as.numeric(utils::object.size(gastos)) / 1024^3, 2), nsmall = 2),
        " GB; pico de memoria de R: ", format(round(pico / 1024, 2), nsmall = 2), " GB\n", sep = "")
    expect_identical(dim(gastos), c(esperada$filas, esperada$columnas), info = etiqueta)
    expect_identical(names(gastos), toupper(names(gastos)), info = etiqueta)
    revisar_llaves_ns(gastos, "gastohogar", etiqueta)
    expect_identical(max(nchar(gastos$CLAVE), na.rm = TRUE), 4L, info = etiqueta)
    # El factor esta en la tabla desde 2022
    expect_identical("FACTOR" %in% names(gastos), year >= 2022, info = etiqueta)
    rm(gastos)
    gc(verbose = FALSE)
  }
})
