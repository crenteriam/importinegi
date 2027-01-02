test_that("bases_importinegi() lista las bases del paquete sin conexion", {
  # Sin servidor de pruebas: la funcion no debe pedir nada a internet
  withr::local_options(importinegi.base = "http://127.0.0.1:9", importinegi.registro_archivos = NULL)
  bases <- bases_importinegi()
  expect_s3_class(bases, "data.frame")
  expect_named(bases, c("proyecto", "year", "modulo", "base", "descripcion", "tablas", "cobertura", "formato", "tamano_mb"))
  expect_type(bases$year, "integer")
  expect_type(bases$tamano_mb, "double")
  expect_identical(attr(bases, "registro"), registro_generado())
  expect_identical(rownames(bases), as.character(seq_len(nrow(bases))))
  expect_false(anyNA(bases[setdiff(names(bases), c("modulo", "tablas"))]))
  expect_identical(anyDuplicated(bases[, c("proyecto", "year", "modulo", "base")]), 0L)
  # Solo los censos de gobierno tienen modulo, y no listan sus tablas
  gobierno <- bases$proyecto %in% c("cndhe", "cndhf", "cnge", "cngf", "cngmd", "cngspspe", "cnije", "cntaippdpe", "cntaippdpf")
  # Son los que empiezan con "cn", como dice la ayuda
  expect_identical(gobierno, startsWith(bases$proyecto, "cn"))
  expect_true(all(is.na(bases$modulo[!gobierno])) && !anyNA(bases$modulo[gobierno]))
  expect_true(all(is.na(bases$tablas[gobierno])))
  # Las bases de una sola tabla tampoco tienen tablas que elegir: NA, no "" (H-75).
  # Son 14 de los proyectos de poblacion, las seis de sig_cem(), las cuatro ediciones de
  # sig_dcah() y las del DENUE, 25 en cada una de sus dos funciones. Las tablas de ca(), de
  # ena() y de las diez bases de enaproce() son muchas y se consultan con `tabla = "indice"`
  denue <- bases$proyecto %in% c("denue_mapas", "denue_tablas")
  expect_identical(sum(denue), 50L)
  expect_true(all(is.na(bases$tablas[denue])))
  expect_identical(sum(is.na(bases$tablas[!gobierno & !denue])), 41L)
  expect_true(all(is.na(bases$tablas[bases$proyecto %in% c("ca", "ena", "enaproce")])))
  expect_false(any(!is.na(bases$tablas) & !nzchar(bases$tablas)))
  expect_true(all(bases$tamano_mb > 0))
  expect_true(all(bases$cobertura %in% c("nacional y por entidad", "por entidad", "nacional", "por carta")))
  # Por carta, solo la carta geologica
  expect_identical(bases$base[bases$cobertura == "por carta"], "carta geol\u00f3gica")
  expect_true(all(bases$formato %in% c("dbf", "csv", "xlsx", "shp", "gpkg", "tif", "bil")))
})

test_that("bases_importinegi() describe las bases del Censo de Poblacion y Vivienda", {
  censo_bases <- bases_importinegi("cpv_censo")
  expect_identical(unique(censo_bases$proyecto), "cpv_censo")
  resumen <- split(censo_bases$base, censo_bases$year)
  expect_identical(resumen[["1990"]], c("iter", "muestra"))
  expect_identical(resumen[["2000"]], c("iter", "muestra"))
  expect_identical(resumen[["2010"]], c("iter", "ageb", "muestra", "localidades", "entorno"))
  expect_identical(resumen[["2020"]], c("iter", "ageb", "muestra", "localidades", "entorno"))

  fila <- function(year, base) censo_bases[censo_bases$year == year & censo_bases$base == base, ]
  expect_identical(fila(2010, "iter")$cobertura, "nacional y por entidad")
  expect_identical(fila(2010, "iter")$formato, "dbf")
  expect_identical(fila(2010, "iter")$descripcion, "Principales resultados por localidad (ITER)")
  expect_identical(fila(2010, "iter")$tablas, NA_character_)
  expect_identical(fila(2010, "ageb")$cobertura, "por entidad")
  expect_identical(fila(2010, "muestra")$tablas, "personas, viviendas, migrantes")
  expect_identical(fila(1990, "muestra")$tablas, NA_character_)
  # La muestra de 1990 es un extracto; desde 2000, el cuestionario ampliado
  expect_identical(fila(1990, "muestra")$descripcion, "Muestra (extracto del 10 % de las viviendas)")
  expect_identical(fila(2010, "muestra")$descripcion, "Muestra (cuestionario ampliado)")
  expect_identical(fila(2010, "entorno")$tablas, NA_character_)
  expect_identical(fila(2020, "entorno")$tablas, "manzanas, vialidades")
  expect_identical(fila(2020, "iter")$formato, "csv")
  # El archivo nacional de la muestra de 2020 esta en Deflate64, que R no abre:
  # el paquete arma el pais con los 32 archivos por entidad
  expect_identical(fila(2020, "muestra")$cobertura, "por entidad")
  # Tamano: el archivo nacional si existe; si no, la suma de las entidades
  expect_equal(fila(2010, "iter")$tamano_mb, 37.6)
  expect_equal(fila(2010, "muestra")$tamano_mb, 345.3, tolerance = 0.01)
})

test_that("bases_importinegi() describe las bases del Conteo de Poblacion y Vivienda", {
  conteo_bases <- bases_importinegi("cpv_conteo")
  expect_identical(unique(conteo_bases$proyecto), "cpv_conteo")
  resumen <- split(conteo_bases$base, conteo_bases$year)
  expect_identical(resumen[["1995"]], c("iter", "muestra"))
  expect_identical(resumen[["2005"]], c("iter", "muestra", "viviendas"))

  fila <- function(year, base) conteo_bases[conteo_bases$year == year & conteo_bases$base == base, ]
  expect_identical(fila(1995, "muestra")$descripcion, "Muestra (encuesta del Conteo, cuestionario ampliado)")
  expect_identical(fila(2005, "muestra")$descripcion, "Muestra (extracto del 10 % de las viviendas)")
  expect_identical(fila(2005, "viviendas")$descripcion, "Viviendas habitadas y deshabitadas por localidad")
  expect_identical(fila(1995, "muestra")$tablas, "personas, migrantes")
  expect_identical(fila(2005, "muestra")$tablas, "personas, viviendas, hogares")
  expect_identical(fila(2005, "muestra")$cobertura, "por entidad")
  expect_identical(fila(2005, "viviendas")$cobertura, "nacional y por entidad")
  expect_identical(unique(conteo_bases$formato), "dbf")
  expect_equal(fila(1995, "iter")$tamano_mb, 11.8)
  expect_equal(fila(2005, "muestra")$tamano_mb, 120.7, tolerance = 0.01)
})

test_that("bases_importinegi() describe las bases de la Encuesta Intercensal", {
  eic <- bases_importinegi("cpv_intercensal")
  expect_identical(unique(eic$proyecto), "cpv_intercensal")
  expect_identical(paste(eic$year, eic$base), c("2015 muestra", "2025 muestra", "2025 resultados"))
  fila <- function(year, base) eic[eic$year == year & eic$base == base, ]
  expect_identical(fila(2015, "muestra")$descripcion, "Muestra (microdatos de la encuesta)")
  expect_identical(fila(2015, "muestra")$tablas, "personas, viviendas")
  expect_identical(fila(2025, "muestra")$tablas, "personas, viviendas, migrantes")
  expect_identical(fila(2015, "muestra")$cobertura, "por entidad")
  expect_identical(fila(2025, "muestra")$cobertura, "nacional y por entidad")
  expect_identical(fila(2025, "resultados")$cobertura, "nacional")
  expect_identical(fila(2025, "resultados")$descripcion,
                   "Principales resultados por localidad de 50 000 y m\u00e1s habitantes")
  expect_identical(fila(2025, "resultados")$tablas, NA_character_)
  expect_identical(fila(2025, "resultados")$formato, "xlsx")
  expect_identical(fila(2015, "muestra")$formato, "csv")
  expect_identical(fila(2015, "muestra")$tamano_mb, 813.9)
  expect_equal(fila(2025, "muestra")$tamano_mb, 727)
  expect_equal(fila(2025, "resultados")$tamano_mb, 28.3)
})

test_that("bases_importinegi() describe los trimestres de la ENOE", {
  ocupacion <- bases_importinegi("enoe")
  expect_identical(unique(ocupacion$proyecto), "enoe")
  expect_identical(nrow(ocupacion), 86L)
  expect_identical(range(ocupacion$year), c(2005L, 2026L))
  # `base` es el trimestre como se escribe en enoe(); 2020-T2 no existe
  expect_identical(ocupacion$base[ocupacion$year == 2019], c("trim1", "trim2", "trim3", "trim4"))
  expect_identical(ocupacion$base[ocupacion$year == 2020], c("trim1", "trim3", "trim4"))
  expect_identical(ocupacion$base[ocupacion$year == 2026], c("trim1", "trim2", "trim3"))
  expect_true(all(is.na(ocupacion$modulo)))
  expect_identical(unique(ocupacion$tablas), "coe1, coe2, hog, sdem, viv")
  expect_identical(unique(ocupacion$cobertura), "nacional")
  expect_identical(unique(ocupacion$formato), "dbf")
  fila <- function(year, base) ocupacion[ocupacion$year == year & ocupacion$base == base, ]
  expect_identical(fila(2005, "trim1")$descripcion, "ENOE, cuestionario ampliado")
  expect_identical(fila(2019, "trim4")$descripcion, "ENOE, cuestionario b\u00e1sico")
  expect_identical(fila(2020, "trim3")$descripcion, "ENOE Nueva Edici\u00f3n (ENOE_N), cuestionario b\u00e1sico")
  expect_identical(fila(2022, "trim1")$descripcion, "ENOE Nueva Edici\u00f3n (ENOE_N), cuestionario ampliado")
  expect_identical(fila(2023, "trim1")$descripcion, "ENOE, cuestionario ampliado")
  cuantos <- function(descripcion) sum(ocupacion$descripcion == descripcion)
  expect_identical(cuantos("ENOE, cuestionario ampliado"), 24L)
  expect_identical(cuantos("ENOE, cuestionario b\u00e1sico"), 52L)
  expect_identical(cuantos("ENOE Nueva Edici\u00f3n (ENOE_N), cuestionario ampliado"), 2L)
  expect_identical(cuantos("ENOE Nueva Edici\u00f3n (ENOE_N), cuestionario b\u00e1sico"), 8L)
  expect_equal(fila(2005, "trim1")$tamano_mb, 27.2)
  expect_equal(fila(2020, "trim3")$tamano_mb, 18.3)
  expect_equal(fila(2024, "trim1")$tamano_mb, 34)
  expect_equal(fila(2026, "trim3")$tamano_mb, 32.7)
  expect_true(all(ocupacion$tamano_mb > 18 & ocupacion$tamano_mb < 40))
  # Coincide con lo que enoe() puede descargar
  for (i in seq_len(nrow(ocupacion))) {
    elegido <- enoe_elegir(ocupacion$year[i], ocupacion$base[i])
    expect_true(elegido$registrado, info = paste(ocupacion$year[i], ocupacion$base[i]))
  }
  expect_identical(bases_importinegi("enoe", 2024)$base, c("trim1", "trim2", "trim3", "trim4"))
})

test_that("bases_importinegi() coincide con lo que cpv_censo(), cpv_conteo() y cpv_intercensal() pueden descargar", {
  for (programa in c("cpv_censo", "cpv_conteo", "cpv_intercensal")) {
    tabla <- bases_importinegi(programa)
    # El proyecto se llama como la funcion; dentro del motor, sin el prefijo
    proyecto <- programa
    programa <- sub("^cpv_", "", proyecto)
    curadas <- poblacion_bases()
    curadas <- curadas[curadas$programa == programa, ]
    expect_identical(paste(tabla$year, tabla$base), paste(curadas$year, curadas$base), info = programa)
    for (i in seq_len(nrow(tabla))) {
      etiqueta <- paste(programa, tabla$year[i], tabla$base[i])
      expect_identical(poblacion_validar_base(programa, tabla$year[i], tabla$base[i]), tabla$base[i], info = etiqueta)
      archivos <- poblacion_archivos(programa, tabla$year[i], tabla$base[i])
      cobertura <- if (all(archivos$clave == "00")) "nacional" else if ("00" %in% archivos$clave) "nacional y por entidad" else "por entidad"
      expect_identical(tabla$cobertura[i], cobertura, info = etiqueta)
    }
  }
})

test_that("bases_importinegi() coincide con lo que cpv_censo() puede descargar", {
  censo_bases <- bases_importinegi("cpv_censo")
  curadas <- poblacion_bases()
  curadas <- curadas[curadas$programa == "censo", ]
  expect_identical(paste(censo_bases$year, censo_bases$base), paste(curadas$year, curadas$base))
  for (i in seq_len(nrow(censo_bases))) {
    etiqueta <- paste(censo_bases$year[i], censo_bases$base[i])
    expect_identical(poblacion_validar_base("censo", censo_bases$year[i], censo_bases$base[i]),
                     censo_bases$base[i], info = etiqueta)
    archivos <- poblacion_archivos("censo", censo_bases$year[i], censo_bases$base[i])
    expect_identical("00" %in% archivos$clave, censo_bases$cobertura[i] == "nacional y por entidad", info = etiqueta)
  }
})

test_that("bases_importinegi() filtra por proyecto y por a\u00f1o", {
  expect_identical(bases_importinegi("CPV_CENSO "), bases_importinegi("cpv_censo"))
  # Por programa del INEGI y, dentro de cada uno, en orden alfabetico (H-78)
  proyectos <- c(
    "cpv_censo", "cpv_conteo", "cpv_intercensal", "enadid", "enasem", "enif", "enigh_nc", "enigh_ns", "enigh_tradicional", "enoe",
    "enut", "etoe", "ca", "ce", "denue_mapas", "denue_tablas", "ena", "enaproce", "endutih", "sig_cem", "sig_dcah",
    "sig_geol", "sig_mg", "sig_rnc", "sig_suelos", "sig_topo", "sig_usyv", "cndhe", "cndhf", "cnge", "cngf", "cngmd", "cngspspe",
    "cnije", "cntaippdpe", "cntaippdpf"
  )
  expect_identical(unique(bases_importinegi()$proyecto), proyectos)
  expect_identical(bases_importinegi(proyectos), bases_importinegi())
  de_2020 <- bases_importinegi(year = 2020)
  expect_identical(unique(de_2020$year), 2020L)
  # Cinco bases del censo, los 18 temas de cada censo de derechos humanos, los 14 del de
  # gobierno federal, los 107 del de gobierno, seguridad publica y sistema penitenciario
  # estatales, los 82 del de imparticion de justicia estatal, los 28 y 29 de los de
  # transparencia, la Nueva serie de la ENIGH, tres
  # trimestres de la ENOE, los tres meses de la ETOE, dos ediciones del DENUE en cada una de
  # sus dos funciones, la ENDUTIH, una edicion del Marco Geoestadistico y una de la Red
  # Nacional de Caminos
  expect_identical(
    unique(de_2020$proyecto),
    c("cpv_censo", "enigh_ns", "enoe", "etoe", "denue_mapas", "denue_tablas", "endutih", "sig_mg", "sig_rnc", "cndhe",
      "cndhf", "cngf", "cngspspe", "cnije", "cntaippdpe", "cntaippdpf")
  )
  expect_identical(nrow(de_2020), 315L)
  expect_identical(bases_importinegi("cpv_censo", "2020"),
                   structure(de_2020[de_2020$proyecto == "cpv_censo", ], registro = registro_generado()))
  varios <- bases_importinegi(year = c(1990, 2000))
  expect_identical(unique(varios$year), c(1990L, 2000L))
  # Cuatro bases de los censos, la ENIGH de 2000 y el Marco Geoestadistico de 2000
  expect_identical(nrow(varios), 6L)

  conteos <- bases_importinegi(year = c(1995, 2005))
  # Cinco bases de los conteos, la ENIGH de 2005, los cuatro primeros trimestres
  # de la ENOE y dos ediciones del Marco Geoestadistico
  expect_identical(
    conteos$proyecto,
    rep(c("cpv_conteo", "enigh_tradicional", "enoe", "sig_mg"), c(5L, 1L, 4L, 2L))
  )

  # En 2015 y 2025 hay Encuesta Intercensal, censos de gobiernos municipales y de justicia estatal,
  # ENIF, ENOE, DENUE, ENDUTIH y Red Nacional de Caminos; en 2015, tambien la ENAPROCE y el censo
  # de gobierno, seguridad publica y sistema penitenciario estatales, y en 2025, los dos censos de
  # derechos humanos, censos de gobiernos estatales y federal, Encuesta Nacional Agropecuaria,
  # Continuo de Elevaciones Mexicano, Delimitacion de Colonias, Marco Geoestadistico y Topografia
  de_2015_y_2025 <- bases_importinegi(year = c(2015, 2025))
  expect_identical(
    unique(de_2015_y_2025$proyecto),
    c(
      "cpv_intercensal", "enif", "enoe", "denue_mapas", "denue_tablas", "ena", "enaproce", "endutih", "sig_cem", "sig_dcah",
      "sig_mg", "sig_rnc", "sig_topo", "cndhe", "cndhf", "cnge", "cngf", "cngmd", "cngspspe", "cnije"
    )
  )
  intercensales <- bases_importinegi("cpv_intercensal", year = c(2015, 2025))
  expect_identical(intercensales, structure(de_2015_y_2025[de_2015_y_2025$proyecto == "cpv_intercensal", ],
                                            registro = registro_generado()))
  expect_identical(nrow(intercensales), 3L)

  # Un año sin bases
  expect_message(vacia <- bases_importinegi(year = 1981), "no tiene bases de datos para esa consulta")
  expect_identical(nrow(vacia), 0L)
  expect_named(vacia, names(bases_importinegi()))
})

test_that("bases_importinegi() valida sus argumentos", {
  expect_error(bases_importinegi("enadis"), "`proyecto = \"enadis\"` no es una opci\u00f3n v\u00e1lida. Proyectos disponibles: \"cpv_censo\", \"cpv_conteo\", \"cpv_intercensal\"")
  expect_error(bases_importinegi(2020), "`proyecto` debe ser el nombre de un proyecto")
  expect_error(bases_importinegi(NA_character_), "`proyecto` debe ser el nombre de un proyecto")
  expect_error(bases_importinegi(year = "dos mil"), "`year` debe ser uno o varios a\u00f1os")
  expect_error(bases_importinegi(year = c(2010, NA)), "`year` debe ser uno o varios a\u00f1os")
  # El año con decimales ya no se trunca (H-74)
  expect_error(bases_importinegi(year = 2020.5), "`year = 2020.5` no es un a\u00f1o")
  expect_error(bases_importinegi(year = "2020.9"), "`year = \"2020.9\"` no es un a\u00f1o")
  expect_error(bases_importinegi(year = c(2020, 20)), "`year = 20` no es un a\u00f1o")
  # El error repite el valor como se escribio
  expect_error(bases_importinegi("ENADIS"), "`proyecto = \"ENADIS\"` no es una opci\u00f3n v\u00e1lida. Proyectos disponibles:", fixed = TRUE)
  # Un año en el lugar del proyecto da una pista (H-76)
  expect_error(
    bases_importinegi(2020),
    "`proyecto` debe ser el nombre de un proyecto. Proyectos disponibles: .* Si 2020 es un a\u00f1o, va en `year`: bases_importinegi\\(year = 2020\\)"
  )
  expect_error(bases_importinegi(c(2019, 2020)), "Si 2019, 2020 son a\u00f1os, va en `year`: bases_importinegi\\(year = c\\(2019, 2020\\)\\)")
  sin_pista <- tryCatch(bases_importinegi(TRUE), error = conditionMessage)
  expect_false(grepl("a\u00f1o", sin_pista))
})

test_that("bases_importinegi() acepta una parte del nombre del proyecto", {
  expect_identical(unique(bases_importinegi("enigh")$proyecto), c("enigh_nc", "enigh_ns", "enigh_tradicional"))
  expect_identical(unique(bases_importinegi("cpv")$proyecto), c("cpv_censo", "cpv_conteo", "cpv_intercensal"))
  expect_identical(
    unique(bases_importinegi("SIG")$proyecto),
    c("sig_cem", "sig_dcah", "sig_geol", "sig_mg", "sig_rnc", "sig_suelos", "sig_topo", "sig_usyv")
  )
  expect_identical(unique(bases_importinegi("denue")$proyecto), c("denue_mapas", "denue_tablas"))
  expect_identical(bases_importinegi("censo"), bases_importinegi("cpv_censo"))
  expect_identical(bases_importinegi("rnc"), bases_importinegi("sig_rnc"))
  expect_identical(bases_importinegi("tradicional"), bases_importinegi("enigh_tradicional"))
  # El nombre con parentesis o con espacios
  expect_identical(bases_importinegi("cpv_censo()"), bases_importinegi("cpv_censo"))
  expect_identical(bases_importinegi("enigh ns"), bases_importinegi("enigh_ns"))
  # Varios, en el orden de la tabla
  expect_identical(unique(bases_importinegi(c("etoe", "enigh"), 2020)$proyecto), c("enigh_ns", "etoe"))
  # Un fragmento que no es una parte del nombre no se acepta
  expect_error(bases_importinegi("e"), "`proyecto = \"e\"` no es una opci\u00f3n v\u00e1lida", fixed = TRUE)
  expect_error(bases_importinegi("gobierno"), "no es una opci\u00f3n v\u00e1lida")
  expect_error(bases_importinegi(c("enoe", "zzz")), "`proyecto = \"zzz\"` no es una opci\u00f3n v\u00e1lida", fixed = TRUE)
})

test_that("los proyectos van por programa del INEGI y, dentro de cada uno, en orden alfabetico", {
  orden <- bases_proyectos()
  bases <- bases_importinegi()
  expect_identical(unique(bases$proyecto), orden)
  # Demografica y Social; Economica; Geografica; Gobierno
  # Cada programa empieza en su primer proyecto
  inicio <- match(c("cpv_censo", "ca", "sig_cem", "cndhe"), orden)
  expect_identical(inicio, sort(inicio))
  for (programa in split(orden, findInterval(seq_along(orden), inicio))) {
    expect_identical(programa, sort(programa, method = "radix"))
  }
  # Son los proyectos de las funciones de descarga
  funciones <- c(
    "denue_mapas", "denue_tablas",
    vapply(poblacion_programas(), function(programa) programa$funcion, character(1)),
    gobierno_programas()$programa, names(enigh_programas()), "enadid", "enasem", "enif", "enoe", "enut", "etoe", "ca", "ce", "ena",
    "enaproce", "endutih", "sig_cem", "sig_dcah", "sig_geol", "sig_mg", "sig_rnc", "sig_suelos", "sig_topo", "sig_usyv"
  )
  expect_setequal(orden, funciones)
  expect_true(all(orden %in% getNamespaceExports("importinegi")))
  # Dentro de cada proyecto, por año
  for (proyecto in orden) {
    expect_false(is.unsorted(bases$year[bases$proyecto == proyecto]), info = proyecto)
  }
})

test_that("una consulta sin resultados dice los a\u00f1os que tiene el proyecto", {
  expect_message(
    vacia <- bases_importinegi("cpv_censo", 1995),
    "importinegi no tiene bases de datos para esa consulta. A\u00f1os disponibles en cpv_censo(): 1990, 2000, 2010, 2020.",
    fixed = TRUE
  )
  expect_identical(nrow(vacia), 0L)
  expect_named(vacia, names(bases_importinegi()))
  expect_message(
    bases_importinegi(c("etoe", "enigh_ns"), 2019),
    "A\u00f1os disponibles en enigh_ns(): 2016, 2018, 2020, 2022, 2024; etoe(): 2020.", fixed = TRUE
  )
  # Sin proyecto, remite a la tabla completa
  expect_message(bases_importinegi(year = 1981), "Usa bases_importinegi() para ver todas.", fixed = TRUE)
})

test_that("bases_importinegi() solo muestra lo que esta en el registro", {
  registro <- registro_paquete()$archivos[!(registro_paquete()$archivos$proyecto == "ccpv" & registro_paquete()$archivos$edicion %in% 2020L), ]
  attr(registro, "generado") <- "2026-11-11"
  withr::local_options(importinegi.registro_archivos = registro)
  bases <- bases_importinegi()
  expect_false(2020L %in% bases$year[bases$proyecto == "cpv_censo"])
  expect_identical(sum(bases$proyecto %in% c("cpv_censo", "cpv_conteo", "cpv_intercensal")), 17L)
  expect_identical(attr(bases, "registro"), "2026-11-11")
  # Sin los archivos de un proyecto, no se listan sus temas
  sin_gobierno <- registro_paquete()$archivos[registro_paquete()$archivos$proyecto != "cngmd", ]
  withr::local_options(importinegi.registro_archivos = sin_gobierno)
  expect_false("cngmd" %in% bases_importinegi()$proyecto)
  expect_error(cngmd(2025, "agua", "x"), "`year = 2025` no est\u00e1 disponible")
  sin_ocupacion <- registro_paquete()$archivos[registro_paquete()$archivos$proyecto != "enoe", ]
  withr::local_options(importinegi.registro_archivos = sin_ocupacion)
  expect_false("enoe" %in% bases_importinegi()$proyecto)
  expect_message(vacia <- bases_importinegi("enoe"), "no tiene bases de datos para esa consulta")
  expect_identical(nrow(vacia), 0L)
})

test_that("los errores de cpv_censo() remiten a bases_importinegi()", {
  expect_error(cpv_censo(2000, "ageb"), "Consulta todas con bases_importinegi\\(\"cpv_censo\"\\)")
  expect_error(cpv_censo(2010, "enoe"), "Consulta todas con bases_importinegi\\(\"cpv_censo\"\\)")
})
