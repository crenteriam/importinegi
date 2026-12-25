# Pruebas en vivo de ce(): descargan archivos reales del INEGI. Solo corren con
# IMPORTINEGI_EN_VIVO=true (ver .github/workflows/pruebas-en-vivo.yaml).
#
# Leen los nueve archivos nacionales de los Censos Economicos (cinco censos en la
# edicion de 2024 y cuatro en la de 2019) y los de Colima de tres censos, y
# comprueban, con la funcion del paquete, lo que se leyo de esos archivos el 24 y
# el 25 de diciembre de 2026 desde un navegador, sin el paquete. Como ce()
# descarga solo la tabla de cada zip, son unos 20 MB. Tambien comprueban lo que
# afirman la ayuda y la viñeta sobre los datos.
#
# Con IMPORTINEGI_CE_COMPLETO=true (opcion ce_completo de la tarea) leen ademas
# las 288 tablas por entidad y miden la memoria de las 32 entidades de 2024.

# Archivos nacionales: filas, unidades economicas y claves de cada nivel de
# actividad (del sector a la clase), como las devuelve `nivel`.
inventario_ce <- function() {
  fila <- function(year, scian, filas, unidades, ...) {
    data.frame(year = year, scian = scian, filas = filas, unidades = unidades, claves = I(list(c(...))))
  }
  rbind(
    fila(2004, 2023, 6641, 3005157, 19, 87, 272, 538, 840),
    fila(2009, 2023, 6838, 3724019, 19, 88, 277, 545, 870),
    fila(2014, 2023, 6922, 4230745, 19, 88, 276, 544, 878),
    fila(2019, 2023, 7236, 4800157, 19, 88, 278, 550, 895),
    fila(2024, 2023, 7370, 5468180, 19, 88, 278, 550, 900),
    # En 2004 y 2009, una mas de las que trae el archivo en las subramas y en las
    # clases: la rama 7225, que el INEGI no desglosa
    fila(2004, 2018, 6677, 3005157, 19, 87, 273, 542 + 1, 842 + 1),
    fila(2009, 2018, 6871, 3724019, 19, 88, 278, 549 + 1, 872 + 1),
    fila(2014, 2018, 6978, 4230745, 19, 88, 277, 549, 881),
    fila(2019, 2018, 7293, 4800157, 19, 88, 279, 555, 898)
  )
}

en_silencio <- function(...) suppressMessages(ce(...))

# Forma de cualquier tabla de datos: columnas, tipos, claves y llave.
revisar_tabla_ce <- function(datos, scian, etiqueta) {
  expect_identical(ncol(datos), if (scian == 2023) 107L else 186L, info = etiqueta)
  de_texto <- vapply(datos, is.character, logical(1))
  expect_identical(names(datos)[de_texto], intersect(names(datos), ce_identificacion()), info = etiqueta)
  expect_false(anyNA(datos$UE), info = etiqueta)
  expect_true(all(datos$ID_ESTRATO %in% c(NA, "1", "2", "3", "4", "99")), info = etiqueta)
  identificacion <- intersect(names(datos), ce_identificacion())
  expect_identical(anyDuplicated(datos[identificacion]), 0L, info = etiqueta)
  # Ninguna clave conserva los espacios ni los tabuladores del archivo
  claves <- unlist(lapply(datos[setdiff(identificacion, "CODIGO")], unique), use.names = FALSE)
  expect_true(all(is.na(claves) | grepl("^[0-9]+(-[0-9]+)?$", claves)), info = etiqueta)
  # La omision es por fila completa: estan todas las variables o ninguna
  variables <- setdiff(names(datos), c(ce_identificacion(), "UE"))[1:97]
  vacias <- rowSums(is.na(datos[variables]))
  expect_true(all(vacias %in% c(0, 97)), info = etiqueta)
}

# Los niveles de actividad y los municipios suman las unidades de la entidad (o
# del pais).
revisar_sumas_ce <- function(datos, etiqueta) {
  total <- ce_elegir_nivel(datos, "total")$UE
  expect_length(total, 1)
  municipal <- any(!is.na(datos[[2]]))
  for (nivel in setdiff(ce_niveles()$actividad, "total")) {
    expect_identical(sum(ce_elegir_nivel(datos, nivel)$UE), total, info = paste(etiqueta, nivel))
    if (municipal) {
      expect_identical(
        sum(ce_elegir_nivel(datos, c("municipio", nivel))$UE), total, info = paste(etiqueta, "municipio", nivel)
      )
    }
  }
  total
}

test_that("EN VIVO: los nueve archivos nacionales tienen la forma y los totales esperados", {
  en_vivo()
  inventario <- inventario_ce()
  for (i in seq_len(nrow(inventario))) {
    caso <- inventario[i, ]
    etiqueta <- paste("censo de", caso$year, "SCIAN", caso$scian)
    datos <- tryCatch(en_silencio(caso$year, scian = caso$scian), error = function(e) e)
    if (inherits(datos, "error")) {
      fail(paste0(etiqueta, ": ", conditionMessage(datos)))
      next
    }
    revisar_tabla_ce(datos, caso$scian, etiqueta)
    expect_identical(nrow(datos), as.integer(caso$filas), info = etiqueta)
    expect_true(all(is.na(datos[[1]])) && all(is.na(datos[[2]])), info = etiqueta)
    expect_identical(revisar_sumas_ce(datos, etiqueta), caso$unidades, info = etiqueta)
    claves <- vapply(setdiff(ce_niveles()$actividad, "total"), function(nivel) {
      nrow(ce_elegir_nivel(datos, nivel))
    }, integer(1), USE.NAMES = FALSE)
    expect_identical(claves, as.integer(caso$claves[[1]]), info = etiqueta)
  }
})

test_that("EN VIVO: el censo de 2024 da las cifras que publico el INEGI", {
  en_vivo()
  # Resultados definitivos de los Censos Economicos 2024, sector privado y
  # empresas paraestatales: unidades, personal ocupado (total, hombres y mujeres)
  # y valor agregado, en millones de pesos. La viñeta cita las dos primeras.
  # https://www.inegi.org.mx/contenidos/saladeprensa/boletines/2025/ce/CE2024_def.pdf
  total <- en_silencio(2024, nivel = "total")
  expect_identical(nrow(total), 1L)
  expect_identical(total$UE, 5468180)
  expect_identical(c(total$H001A, total$H001B, total$H001C), c(27965433, 15895552, 12069881))
  expect_equal(total$A131A, 15667990, tolerance = 1e-6)
})

test_that("EN VIVO: los desgloses de Colima en el censo de 2024", {
  en_vivo()
  datos <- en_silencio(2024, "Colima")
  revisar_tabla_ce(datos, 2023, "Colima 2024")
  expect_identical(nrow(datos), 15998L)
  expect_identical(unique(datos$E03), "06")
  expect_identical(sort(unique(datos$E04)), sprintf("%03d", 1:10))
  expect_identical(revisar_sumas_ce(datos, "Colima 2024"), 36776)
  expect_identical(datos$H001A[1], 178977)
  filas <- function(...) nrow(en_silencio(2024, "Colima", nivel = c(...)))
  expect_identical(filas("sector"), 19L)
  expect_identical(filas("sector", "estrato"), 43L)
  expect_identical(filas("municipio"), 10L)
  expect_identical(filas("municipio", "sector"), 171L)
  expect_identical(filas("municipio", "clase"), 2528L)
  # Cada unidad esta en 24 desgloses, como dice la viñeta
  expect_equal(sum(datos$UE) / 36776, 24, tolerance = 1e-3)
})

test_that("EN VIVO: la edicion de 2019 tiene mas datos y los indicadores", {
  en_vivo()
  esperado <- list("2004" = c(12532, 6788, 3512), "2019" = c(15643, 7664, 4024))
  for (year in c(2004, 2019)) {
    etiqueta <- paste("Colima", year, "SCIAN 2018")
    datos <- en_silencio(year, "Colima", scian = 2018)
    revisar_tabla_ce(datos, 2018, etiqueta)
    revisar_sumas_ce(datos, etiqueta)
    omitidas <- is.na(datos$A111A)
    indicadores <- datos[names(datos)[103:186]]
    expect_identical(names(indicadores)[c(1, 84)], c("A112A", "A764A"))
    # Las filas con una sola unidad son las unicas sin indicadores
    sin_indicadores <- rowSums(is.na(indicadores))
    expect_true(all(sin_indicadores %in% c(0, 84)), info = etiqueta)
    expect_identical(unname(sin_indicadores == 84), datos$UE == 1, info = etiqueta)
    expect_identical(
      c(nrow(datos), sum(omitidas), sum(omitidas & sin_indicadores == 0)), as.integer(esperado[[as.character(year)]]),
      info = etiqueta
    )
    # Cada combinacion trae sus estratos o el 99; en la edicion de 2024 falta cerca
    # de un tercio, y ce() lo avisa
    todas <- c("entidad", "municipio", setdiff(ce_niveles()$actividad, "total"), "estrato")
    expect_identical(ce_sin_estratos(datos, todas)[["sin_estratos"]], 0L, info = etiqueta)
    mensajes <- capture_messages(ce(year, "Colima", nivel = todas))
    expect_match(mensajes, "Con `scian = 2018` aparecen todas", fixed = TRUE, all = FALSE)
    conteo <- ce_sin_estratos(en_silencio(year, "Colima"), todas)
    cat("[en vivo] Colima", year, "SCIAN 2023:", conteo[["sin_estratos"]], "de", conteo[["pedidas"]], "sin estratos\n")
    expect_gt(conteo[["sin_estratos"]] / conteo[["pedidas"]], 0.2)
    expect_lt(conteo[["sin_estratos"]] / conteo[["pedidas"]], 0.5)
    # La edicion de 2024 omite mas datos del mismo censo
    con_datos <- function(scian) {
      sum(!is.na(en_silencio(year, "Colima", nivel = c("municipio", "clase"), scian = scian)$H001A))
    }
    expect_gt(con_datos(2018), 1.1 * con_datos(2023), label = etiqueta)
  }
  # El ejemplo de la viñeta: clases de actividad por municipio que tienen datos
  ejemplo <- vapply(c(2018, 2023), function(scian) {
    sum(!is.na(en_silencio(2014, "Aguascalientes", nivel = c("municipio", "clase"), scian = scian)$H001A))
  }, integer(1))
  expect_identical(ejemplo, c(818L, 585L))
})

test_that("EN VIVO: los catalogos nombran todas las claves y el diccionario, todas las columnas", {
  en_vivo()
  casos <- data.frame(year = c(2024, 2004, 2004, 2019), scian = c(2023, 2023, 2018, 2018))
  for (i in seq_len(nrow(casos))) {
    caso <- casos[i, ]
    etiqueta <- paste("censo de", caso$year, "SCIAN", caso$scian)
    catalogos <- en_silencio(caso$year, tabla = "catalogos", scian = caso$scian)
    expect_identical(names(catalogos), c("actividades", "municipios", "estratos"))
    cat("[en vivo]", etiqueta, "| filas de los catalogos:", vapply(catalogos, nrow, integer(1)), "\n")
    expect_identical(catalogos$estratos$ID_ESTRATO, c(NA, "1", "2", "3", "4", "99"), info = etiqueta)
    # Una fila por clave: al unir los nombres no se repiten las filas de los datos
    de_municipio <- if (caso$scian == 2023) c("E03", "E04") else c("ENTIDAD", "MUNICIPIO")
    expect_identical(anyDuplicated(catalogos$actividades$CODIGO), 0L, info = etiqueta)
    expect_identical(anyDuplicated(catalogos$municipios[de_municipio]), 0L, info = etiqueta)
    for (catalogo in catalogos) {
      revisar_texto(etiqueta, catalogo)
    }
    datos <- en_silencio(caso$year, scian = caso$scian)
    expect_identical(
      setdiff(datos$CODIGO, c(catalogos$actividades$CODIGO, "TOTAL DE SECTOR")), character(), info = etiqueta
    )
    diccionario <- en_silencio(caso$year, tabla = "diccionario", scian = caso$scian)
    expect_setequal(diccionario$COLUMNA, names(datos))
    expect_false(anyNA(diccionario$DESCRIPCION), info = etiqueta)
  }
  # El ejemplo de la ayuda y de la viñeta
  catalogos <- en_silencio(2024, tabla = "catalogos")
  sectores <- merge(en_silencio(2024, "Colima", nivel = "sector"), catalogos$actividades, by = "CODIGO")
  expect_identical(nrow(sectores), 19L)
  municipios <- merge(en_silencio(2024, "Colima", nivel = "municipio"), catalogos$municipios, by = c("E03", "E04"))
  expect_identical(nrow(municipios), 10L)
})

test_that("EN VIVO: ce() descarga solo la tabla, sin la bitacora", {
  en_vivo()
  en_silencio(2004, "Colima", scian = 2018)
  archivos <- ce_archivos()
  fila <- archivos[archivos$year == 2004 & archivos$scian == 2018 & archivos$clave == "06", ]
  descargado <- file.size(ce_destino(fila$url, "resultados"))
  cat("[en vivo] Colima 2004, SCIAN 2018: se descargaron", tamano_texto(descargado), "de", tamano_texto(fila$bytes), "\n")
  expect_lt(descargado, 0.5 * fila$bytes)
})

# Las tablas de las 32 entidades en los nueve casos (unos 750 MB), una por una,
# y la memoria de las 32 de 2024 juntas.
test_that("EN VIVO (completo): las 288 tablas por entidad suman los totales del pais", {
  skip_if_not(identical(Sys.getenv("IMPORTINEGI_CE_COMPLETO"), "true"),
              "Las tablas de todas las entidades solo se leen con IMPORTINEGI_CE_COMPLETO=true")
  en_vivo()
  inventario <- inventario_ce()
  for (i in seq_len(nrow(inventario))) {
    caso <- inventario[i, ]
    unidades <- filas <- omitidas <- 0
    conteo <- c(sin_estratos = 0L, pedidas = 0L)
    for (clave in 1:32) {
      etiqueta <- sprintf("censo de %d, SCIAN %d, entidad %02d", caso$year, caso$scian, clave)
      datos <- tryCatch(en_silencio(caso$year, clave, scian = caso$scian), error = function(e) e)
      if (inherits(datos, "error")) {
        fail(paste0(etiqueta, ": ", conditionMessage(datos)))
        next
      }
      revisar_tabla_ce(datos, caso$scian, etiqueta)
      expect_identical(unique(datos[[1]]), sprintf("%02d", clave), info = etiqueta)
      unidades <- unidades + revisar_sumas_ce(datos, etiqueta)
      filas <- filas + nrow(datos)
      omitidas <- omitidas + sum(is.na(datos$H001A))
      conteo <- conteo + ce_sin_estratos(datos, unlist(ce_niveles()))
    }
    expect_identical(unidades, caso$unidades, info = paste("censo de", caso$year, "SCIAN", caso$scian))
    cat(sprintf(
      "[en vivo] censo de %d, SCIAN %d: %.0f filas, %.1f %% omitidas, %.1f %% de las combinaciones sin estratos\n",
      caso$year, caso$scian, filas, 100 * omitidas / filas, 100 * conteo[["sin_estratos"]] / conteo[["pedidas"]]
    ))
    # Lo que dicen el aviso, la ayuda y la viñeta: solo pasa en la edicion de 2024,
    # en los censos anteriores
    if (caso$scian == 2018 || caso$year == 2024) {
      expect_identical(conteo[["sin_estratos"]], 0L, info = paste("censo de", caso$year, "SCIAN", caso$scian))
    }
  }
  medir <- function(etiqueta, ...) {
    invisible(gc(reset = TRUE))
    inicio <- Sys.time()
    datos <- en_silencio(2024, 1:32, ...)
    segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
    memoria <- gc()
    cat(sprintf(
      "[en vivo] ce(2024, 1:32), %s: %d filas, %.0f s, %.0f MB la tabla, %.0f MB como maximo\n", etiqueta, nrow(datos),
      segundos, as.numeric(utils::object.size(datos)) / 1024^2,
      sum(memoria[, max(which(colnames(memoria) == "(Mb)"))])
    ))
  }
  medir("sin nivel")
  medir("municipio y clase", nivel = c("municipio", "clase"))
  medir("sector", nivel = "sector")
})
