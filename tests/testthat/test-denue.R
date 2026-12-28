# denue_tablas() y denue_mapas(): Directorio Estadistico Nacional de Unidades
# Economicas (DENUE). Las muestras (data-raw/muestras_denue.R) tienen
# establecimientos inventados con la forma de los archivos del INEGI en cada
# edicion.

en_silencio <- function(expresion) suppressMessages(expresion)

# Ejecuta una llamada, comprueba que uno de sus mensajes contenga `texto` y
# devuelve su resultado.
con_aviso <- function(expresion, texto) {
  mensajes <- capture_messages(resultado <- expresion)
  expect_match(mensajes, texto, fixed = TRUE, all = FALSE)
  resultado
}

# Las columnas de una capa, sin la geometria, como el data.frame de la tabla.
sin_geometria <- function(capa) {
  datos <- sf::st_drop_geometry(capa)
  attr(datos, "fuente") <- NULL
  datos
}
sin_fuente <- function(datos) {
  attr(datos, "fuente") <- NULL
  datos
}

# Archivos que deja en la carpeta temporal una llamada.
temporales <- function() list.files(tempdir(), pattern = "^importinegi_")

# Registro -------------------------------------------------------------------------

test_that("el registro tiene las 25 ediciones del DENUE en sus dos cortes y sus dos formatos", {
  archivos <- denue_archivos()
  catalogo <- denue_catalogo(archivos)
  expect_identical(nrow(catalogo), 25L)
  expect_identical(unique(catalogo$year), c(2010:2013, 2015:2026))
  # Dos ediciones en nueve años, en los que `mes` es obligatorio. La de julio de 2013
  # esta en el listado del INEGI, pero no se ofrece
  expect_identical(as.integer(names(which(table(catalogo$year) == 2))), c(2016:2022, 2024L, 2026L))
  expect_identical(catalogo$omision, ifelse(catalogo$year %in% c(2016:2022, 2024, 2026), "", "si"))
  expect_true("2013/07" %in% archivos$edicion)
  expect_identical(catalogo$mes[catalogo$year == 2013], 10L)
  # El clasificador solo avanza
  expect_false(is.unsorted(catalogo$scian))
  expect_identical(unique(catalogo$scian), c(2007L, 2013L, 2018L, 2023L))

  for (edicion in catalogo$clave) {
    for (formato in c("csv", "shp")) {
      propios <- archivos[archivos$edicion == edicion & archivos$formato == formato, ]
      etiqueta <- paste(edicion, formato)
      # Las 32 entidades; Mexico, en dos partes desde marzo de 2018
      entidad <- propios[propios$corte == "entidad", ]
      expect_identical(unique(entidad$clave), sprintf("%02d", 1:32), info = etiqueta)
      partes <- if (edicion >= "2018/03") c(1L, 2L) else NA_integer_
      expect_identical(entidad$parte[entidad$clave == "15"], partes, info = etiqueta)
      expect_true(all(is.na(entidad$parte[entidad$clave != "15"])), info = etiqueta)
      # Los archivos por actividad existen desde 2015
      actividad <- propios[propios$corte == "actividad", ]
      cuantos <- if (edicion < "2015") 0L else if (edicion < "2019/11") 23L else 25L
      expect_identical(nrow(actividad), cuantos, info = etiqueta)
      expect_true(all(propios$bytes > 0), info = etiqueta)
    }
  }
  expect_false(anyDuplicated(archivos$url) > 0)
})

test_that("los archivos por actividad cubren todos los sectores, sin traslaparse", {
  archivos <- denue_archivos()
  sectores <- c(11L, 21:23, 31:33, 43L, 46L, 48:49, 51:56, 61:62, 71:72, 81L, 93L)
  expect_identical(denue_sectores(archivos), sectores)
  for (edicion in setdiff(unique(archivos$edicion[archivos$corte == "actividad"]), "")) {
    propios <- archivos[archivos$edicion == edicion & archivos$corte == "actividad" & archivos$formato == "csv", ]
    rangos <- unique(propios[order(propios$desde), c("desde", "hasta")])
    expect_true(all(rangos$desde <= rangos$hasta), info = edicion)
    expect_true(all(rangos$desde[-1] > rangos$hasta[-nrow(rangos)]), info = edicion)
    expect_identical(denue_sectores(propios), sectores, info = edicion)
  }
})

test_that("cada archivo tiene su direccion con fecha y solo la edicion mas reciente, tambien la otra", {
  archivos <- denue_archivos()
  direccion <- function(edicion, clave, corte = "entidad", formato = "csv") {
    fila <- archivos[
      archivos$edicion == edicion & archivos$clave == clave & archivos$corte == corte & archivos$formato == formato, ]
    c(sub("^.*/masiva/denue/", "", fila$url), sub("^.*/masiva/denue/", "", fila$url_vigente))
  }
  expect_identical(direccion("2010", "01"), c("2010/denue_01_2010_csv.zip", NA))
  expect_identical(direccion("2013/10", "06", formato = "shp"), c("2013_OCTUBRE/denue_06_2013_shp.zip", NA))
  expect_identical(direccion("2016/01", "46112-46311", "actividad"), c("2016_01/denue_00_46112-46311_0116_csv.zip", NA))
  # En 2015, casi todos los archivos por actividad se llaman como los de una
  # entidad; los que se confundirian, no
  expect_identical(direccion("2015", "54", "actividad"), c("2015/denue_54_25022015_csv.zip", NA))
  expect_identical(direccion("2015", "11", "actividad"), c("2015/denue_00_11_25022015_csv.zip", NA))
  expect_identical(direccion("2015", "11"), c("2015/denue_11_25022015_csv.zip", NA))
  expect_identical(direccion("2015", "18"), c("2015/denue_18_04062015_csv.zip", NA))
  # El listado del INEGI enlaza este archivo con el de la edicion mas reciente
  expect_identical(direccion("2024/05", "14"), c("2024_05/denue_14_0524_csv.zip", NA))
  expect_identical(direccion("2026/11", "14"), c("2026_11/denue_14_1126_csv.zip", "denue_14_csv.zip"))
  expect_identical(
    direccion("2026/11", "31-33", "actividad", "shp"),
    c("2026_11/denue_00_31-33_1126_shp.zip", "denue_00_31-33_shp.zip")
  )
  vigentes <- archivos[!is.na(archivos$url_vigente), ]
  expect_identical(unique(vigentes$edicion), "2026/11")
  expect_identical(nrow(vigentes), 2L * (33L + 25L))
})

test_that("bases_importinegi() lista las ediciones de las dos funciones", {
  bases <- bases_importinegi("denue")
  expect_identical(nrow(bases), 50L)
  expect_identical(unique(bases$proyecto), c("denue_mapas", "denue_tablas"))
  tabla <- bases_importinegi("denue_tablas")
  mapa <- bases_importinegi("denue_mapas")
  expect_identical(tabla[c("year", "base", "descripcion")], mapa[c("year", "base", "descripcion")], ignore_attr = TRUE)
  expect_identical(unique(tabla$formato), "csv")
  expect_identical(unique(mapa$formato), "shp")
  expect_true(all(is.na(bases$tablas)))
  expect_identical(unique(bases$cobertura), "por entidad")
  expect_identical(tabla$base[tabla$year == 2026], c("mayo", "noviembre"))
  expect_identical(tabla$descripcion[25], "Edici\u00f3n de noviembre de 2026, con el SCIAN 2023")
  # El tamaño es el de las 32 entidades
  expect_identical(tabla$tamano_mb[25], 584.2)
  expect_true(all(mapa$tamano_mb > tabla$tamano_mb))
  # Los valores de `base` son los que acepta `mes`
  catalogo <- denue_catalogo(denue_archivos())
  for (i in seq_len(nrow(tabla))) {
    mes <- denue_validar_mes(tabla$base[i], tabla$year[i], catalogo, 11:99)
    expect_identical(mes, catalogo$mes[i])
  }
})

test_that("una edicion nueva en el registro se ofrece con los nombres de sus archivos", {
  # El registro despues de la siguiente publicacion: la de noviembre de 2026 pasa a
  # su direccion con fecha y la nueva queda en la direccion sin fecha
  ediciones <- registro_paquete()$denue_ediciones
  local_registro(
    archivos = archivos_denue_siguiente("2027/05"),
    denue_ediciones = agregar_filas(ediciones, ediciones$clave == "2025/05", clave = "2027/05", year = 2027L)
  )
  archivos <- denue_archivos()
  catalogo <- denue_catalogo(archivos)
  expect_identical(nrow(catalogo), 26L)
  nueva <- denue_elegir_edicion(2027L, NULL, NULL, catalogo)
  expect_identical(nueva$clave, "2027/05")
  propios <- denue_candidatos(archivos, "2027/05", "csv")
  expect_identical(nrow(propios), 33L + 25L)
  jalisco <- denue_elegir_archivos(propios, "14", NULL, nueva)
  expect_match(jalisco$url, "/2027_05/denue_14_0527_csv.zip", fixed = TRUE)
  expect_match(jalisco$url_vigente, "/masiva/denue/denue_14_csv.zip", fixed = TRUE)
  expect_match(denue_elegir_archivos(propios, "00", "461110", nueva)$url, "/2027_05/denue_00_46111_0527_csv.zip", fixed = TRUE)
  # La anterior sigue ahi, solo en su direccion con fecha
  anterior <- denue_elegir_archivos(denue_candidatos(archivos, "2026/11", "csv"), "14", NULL, catalogo[25, ])
  expect_match(anterior$url, "/2026_11/denue_14_1126_csv.zip", fixed = TRUE)
  expect_true(is.na(anterior$url_vigente))
  expect_error(denue_tablas(2028), "2026, 2027. Registro consultado: ", fixed = TRUE)
  expect_error(denue_tablas(2027, scian = 2018), "El DENUE de 2027 usa el SCIAN 2023, no el 2018", fixed = TRUE)
})

test_that("una edicion del listado que no esta anotada no se ofrece", {
  registro <- registro_paquete()$archivos
  nueva <- registro[registro$proyecto == "denue" & registro$titulo == "|2026/11", ]
  nueva$titulo <- "|2028/05"
  nueva$ruta <- sub("/denue/", "/denue/2028_05/", nueva$ruta, fixed = TRUE)
  local_registro(archivos = rbind(registro, nueva))
  expect_true("2028/05" %in% denue_archivos()$edicion)
  expect_error(denue_tablas(2028), "`year = 2028` no est\u00e1 disponible", fixed = TRUE)
})

test_that("los nombres con que el INEGI publica los archivos se pueden corregir en el registro", {
  registro <- registro_paquete()
  archivos <- archivos_denue_siguiente("2027/05")
  nuevos <- which(archivos$proyecto == "denue" & grepl("^/masiva/denue/denue_[0-9]", archivos$ruta))
  archivos$ruta[nuevos] <- sub("/denue_", "/directorio_", archivos$ruta[nuevos], fixed = TRUE)
  patrones <- registro$patrones
  suyos <- patrones$clave == "denue_archivo"
  patrones$patron[suyos] <- sub("denue_(?:00_)?", "(?:denue|directorio)_(?:00_)?", patrones$patron[suyos], fixed = TRUE)
  local_registro(
    archivos = archivos, patrones = patrones,
    denue_ediciones = agregar_filas(
      registro$denue_ediciones, registro$denue_ediciones$clave == "2025/05", clave = "2027/05", year = 2027L
    )
  )
  expect_match(primera_descarga(denue_tablas(2027))$url, "/denue/2027_05/directorio_01_0527_csv[.]zip$")
  expect_match(primera_descarga(denue_tablas(2025))$url, "/denue/2025_05/denue_01_0525_csv[.]zip$")
})

test_that("un registro sin el DENUE no impide consultar lo demas", {
  # Asi compara data-raw/armar.R el registro anterior con el que lo agrega
  registro <- registro_paquete()
  local_registro(
    archivos = registro$archivos[registro$archivos$proyecto != "denue", ],
    denue_ediciones = registro$denue_ediciones[0, ],
    patrones = registro$patrones[!startsWith(registro$patrones$clave, "denue_"), ]
  )
  expect_identical(nrow(denue_archivos()), 0L)
  expect_null(denue_bases())
  expect_false(any(startsWith(bases_importinegi()$proyecto, "denue")))
  expect_error(denue_tablas(2026, 11), "El registro de bases de datos no tiene las ediciones del DENUE.", fixed = TRUE)
})

test_that("registro_construir() arma el directorio con 33 consultas", {
  servidor <- servidor_prueba()
  withr::local_options(
    importinegi.base = sub("/$", "", servidor$url("/")), importinegi.pausa = 0, importinegi.espera = 0
  )
  registro <- registro_construir(
    data.frame(proyecto = "denue", edicion = NA, pagina = "/temas/directorio", tipos = "6"), silencioso = TRUE
  )
  expect_length(attr(registro, "fallas"), 0)
  # Tres ediciones por entidad, dos por actividad y el diccionario
  expect_identical(nrow(registro), 32L * 3L * 2L + 2L * 2L + 1L)
  expect_identical(unique(registro$id_api), 0L)
  withr::local_options(importinegi.registro_archivos = registro)
  archivos <- denue_archivos()
  expect_identical(nrow(archivos), 32L * 3L * 2L + 2L * 2L)
  expect_identical(unique(archivos$edicion), c("2015", "2026/05", "2026/11"))
  expect_identical(unique(archivos$clave[archivos$corte == "actividad"]), "54")
  expect_identical(
    basename(archivos$url[archivos$clave == "54"]),
    c("denue_54_25022015_csv.zip", "denue_54_25022015_shp.zip", "denue_00_54_1126_csv.zip", "denue_00_54_1126_shp.zip")
  )
})

# Validacion -----------------------------------------------------------------------

test_that("las dos funciones validan el a\u00f1o", {
  for (funcion in list(denue_tablas, denue_mapas)) {
    expect_error(funcion(), "Falta indicar el a\u00f1o en `year`")
    expect_error(funcion(2009), "`year = 2009` no est\u00e1 disponible. A\u00f1os disponibles", fixed = TRUE)
    expect_error(funcion(2009), paste0("Registro consultado: ", registro_generado(), "."), fixed = TRUE)
    expect_error(funcion(2014), "El INEGI no public\u00f3 el DENUE en 2014", fixed = TRUE)
    expect_error(funcion(2026.5), "no es un a\u00f1o", fixed = TRUE)
  }
  expect_error(denue_tablas(2009), "en denue_tablas(): 2010", fixed = TRUE)
  expect_error(denue_mapas(2009), "en denue_mapas(): 2010", fixed = TRUE)
})

test_that("`mes` es obligatorio en los a\u00f1os con dos ediciones", {
  expect_error(
    denue_tablas(2026),
    "En 2026 el DENUE tiene dos ediciones: mayo y noviembre, las dos con el SCIAN 2023. Indica `mes = \"mayo\"` o `mes = \"noviembre\"`.",
    fixed = TRUE
  )
  expect_error(
    denue_tablas(2024),
    "En 2024 el DENUE tiene dos ediciones: mayo (SCIAN 2018) y noviembre (SCIAN 2023). Indica `mes = \"mayo\"` o `mes = \"noviembre\"`.",
    fixed = TRUE
  )
  expect_error(denue_tablas(2023, "mayo"), "El DENUE de 2023 tiene una sola edici\u00f3n, la de noviembre.", fixed = TRUE)
  expect_error(denue_tablas(2026, 6), "El DENUE de 2026 no tiene edici\u00f3n de junio. Indica", fixed = TRUE)
  expect_error(denue_tablas(2026, 13), "`mes = 13` no es un mes", fixed = TRUE)
  expect_error(denue_tablas(2026, c(5, 11)), "`mes` debe ser un solo valor", fixed = TRUE)
  expect_error(denue_tablas(2013, "julio"), "La edici\u00f3n de julio de 2013 no est\u00e1 incluida", fixed = TRUE)
  # Un valor de otro argumento
  expect_error(denue_tablas(2026, "Jalisco"), "\"Jalisco\" es una entidad: escr\u00edbela con `estado = \"Jalisco\"`", fixed = TRUE)
  expect_error(denue_tablas(2026, "461110"), "Escr\u00edbela con `actividad = \"461110\"`", fixed = TRUE)
  expect_error(denue_tablas(2026, 2018), "Escr\u00edbelo con `scian = 2018`", fixed = TRUE)
})

test_that("denue_validar_mes() acepta el nombre, la abreviatura y el numero", {
  catalogo <- denue_catalogo(denue_archivos())
  for (mes in list("noviembre", "Noviembre", "NOV", 11, "11", 11L)) {
    expect_identical(denue_validar_mes(mes, 2026L, catalogo, 11:99), 11L)
  }
  expect_null(denue_validar_mes(NULL, 2026L, catalogo, 11:99))
})

test_that("`scian` comprueba el clasificador de la edicion y elige la de 2018 y 2024", {
  expect_error(
    denue_tablas(2024, "noviembre", actividad = "469110", scian = 2018),
    paste0(
      "La edici\u00f3n de noviembre de 2024 usa el SCIAN 2023, no el 2018. Con el SCIAN 2018 est\u00e1n las ediciones de ",
      "noviembre de 2018 a mayo de 2024."
    ),
    fixed = TRUE
  )
  expect_error(denue_tablas(2015, scian = 2018), "El DENUE de 2015 usa el SCIAN 2013, no el 2018", fixed = TRUE)
  expect_error(
    denue_tablas(2018, scian = 2023), "El DENUE de 2018 usa el SCIAN 2013 (marzo) y 2018 (noviembre), no el 2023", fixed = TRUE
  )
  expect_error(denue_tablas(2022, scian = 2018), "las dos con el SCIAN 2018", fixed = TRUE)
  expect_error(denue_tablas(2026, 11, scian = 2020), "Opciones: 2007, 2013, 2018 y 2023", fixed = TRUE)
  expect_error(denue_tablas(2026, 11, scian = c(2018, 2023)), "(un solo valor)", fixed = TRUE)
  expect_error(denue_tablas(2026, 11, scian = "461110"), "461110 es una clave de actividad", fixed = TRUE)
  expect_error(denue_tablas(2026, 11, scian = "31-33"), "`actividad = \"31-33\"`", fixed = TRUE)

  catalogo <- denue_catalogo(denue_archivos())
  for (valor in list(2018, "2018", "SCIAN 2018", " scian 2018 ")) {
    expect_identical(denue_validar_scian(valor, catalogo, 11:99), 2018L)
  }
})

test_that("denue_elegir_edicion() devuelve la unica edicion que cumple lo pedido, o se detiene", {
  catalogo <- denue_catalogo(denue_archivos())
  casos <- expand.grid(year = unique(catalogo$year), mes = c(NA, unique(catalogo$mes)), scian = c(NA, unique(catalogo$scian)))
  devueltas <- 0
  for (i in seq_len(nrow(casos))) {
    caso <- casos[i, ]
    propias <- catalogo[catalogo$year == caso$year, ]
    if (!is.na(caso$mes) && !caso$mes %in% propias$mes) {
      next
    }
    cumplen <- propias[
      (is.na(caso$mes) | propias$mes == caso$mes) & (is.na(caso$scian) | propias$scian == caso$scian), ]
    elegida <- tryCatch(
      denue_elegir_edicion(
        caso$year, if (!is.na(caso$mes)) caso$mes, if (!is.na(caso$scian)) caso$scian, catalogo
      ),
      error = function(e) NULL
    )
    expect_identical(elegida$clave, if (nrow(cumplen) == 1) cumplen$clave, info = paste(caso, collapse = " "))
    devueltas <- devueltas + !is.null(elegida)
  }
  # 25 con el mes, sin y con su clasificador; las siete de un año con una sola, y
  # las cuatro de 2018 y 2024 que distingue el clasificador
  expect_identical(devueltas, 25 * 2 + 7 * 2 + 4)
})

test_that("`estado` se valida como en las demas funciones", {
  expect_error(denue_tablas(2023, estado = "todas"), "Para todo el pa\u00eds usa `estado = \"nacional\"`", fixed = TRUE)
  expect_error(denue_tablas(2023, estado = c("nacional", "Colima")), "ya incluye a todas las entidades", fixed = TRUE)
  expect_error(denue_tablas(2023, estado = 46), "Las claves van de 1 a 32", fixed = TRUE)
  expect_error(denue_tablas(2023, estado = "461110"), "Escr\u00edbela con `actividad = \"461110\"`", fixed = TRUE)
  expect_error(denue_tablas(2023, estado = "noviembre"), "es un mes: escr\u00edbelo con `mes = \"noviembre\"`", fixed = TRUE)
  expect_identical(denue_claves(NULL, 11:99), "01")
  expect_identical(denue_claves(c("Jalisco", 6), 11:99), c("14", "06"))
})

test_that("`actividad` acepta claves de 2 a 6 digitos y sectores con guion", {
  archivos <- denue_archivos()
  catalogo <- denue_catalogo(archivos)
  validar <- function(actividad) denue_validar_actividad(actividad, catalogo, denue_sectores(archivos))
  expect_null(validar(NULL))
  expect_identical(validar(461110), "461110")
  expect_identical(validar(c("61", "622", "61")), c("61", "622"))
  expect_identical(validar(c("31-33", " 46 ")), c("31", "32", "33", "46"))
  expect_identical(validar("48-49"), c("48", "49"))
  # as.character(100000) es "1e+05"
  expect_error(validar(100000), "`actividad = \"100000\"`: el DENUE no tiene ese sector", fixed = TRUE)
  expect_error(validar("abarrotes"), "no es una clave del SCIAN. Escribe claves", fixed = TRUE)
  expect_error(validar(c("abc", "4")), "`actividad = \"abc\", \"4\"` no son claves", fixed = TRUE)
  expect_error(validar(46.5), "no es una clave", fixed = TRUE)
  expect_error(validar("4611101"), "no es una clave", fixed = TRUE)
  expect_error(validar("99"), "el DENUE no tiene ese sector", fixed = TRUE)
  expect_error(validar(2023), "`actividad = 2023`: 2023 es un clasificador. Escr\u00edbelo con `scian = 2023`", fixed = TRUE)
  expect_error(validar(c("46", "SCIAN 2018")), "Escr\u00edbelo con `scian = 2018`", fixed = TRUE)
  for (vacio in list(character(), NA, TRUE, list("46"))) {
    expect_error(validar(vacio), "`actividad` debe ser una o varias claves", fixed = TRUE)
  }
  expect_error(
    denue_tablas(2026, 11, "Jalisco", "4692"), "`actividad = \"4692\"`: el DENUE de noviembre de 2026 no tiene esa actividad",
    fixed = TRUE
  )
})

# Elegir los archivos ------------------------------------------------------------------

test_that("con `actividad` se descarga el corte que pesa menos", {
  archivos <- denue_archivos()
  catalogo <- denue_catalogo(archivos)
  elegir <- function(edicion, claves, actividad, formato = "csv") {
    fila <- catalogo[catalogo$clave == edicion, ]
    elegidos <- denue_elegir_archivos(denue_candidatos(archivos, edicion, formato), claves, actividad, fila)
    paste(elegidos$corte, elegidos$clave)
  }
  for (formato in c("csv", "shp")) {
    expect_identical(elegir("2026/11", "14", "461110", formato), "entidad 14")
    expect_identical(elegir("2026/11", "14", "61", formato), "actividad 61")
    expect_identical(elegir("2026/11", "00", "461110", formato), "actividad 46111")
    expect_identical(elegir("2026/11", "15", NULL, formato), c("entidad 15", "entidad 15"))
  }
  expect_length(elegir("2026/11", "00", NULL), 33)
  # Un subsector que esta en dos archivos, y varias claves
  expect_identical(elegir("2026/11", "00", "463"), c("actividad 46112-46311", "actividad 46321-46531"))
  expect_identical(elegir("2026/11", "00", c("55", "3111")), c("actividad 31-33", "actividad 55"))
  expect_identical(elegir("2026/11", "00", "72"), c("actividad 72", "actividad 72"))
  # De 2010 a 2013 no hay archivos por actividad
  expect_length(elegir("2012", "00", "7221"), 32)
})

test_that("cada clave de actividad elige los archivos que la incluyen", {
  archivos <- denue_archivos()
  catalogo <- denue_catalogo(archivos)
  edicion <- catalogo[catalogo$clave == "2026/11", ]
  candidatos <- denue_candidatos(archivos, "2026/11", "csv")
  # Para que siempre gane el corte por actividad
  candidatos$bytes[candidatos$corte == "entidad"] <- 1e12
  rangos <- candidatos[candidatos$corte == "actividad", ]
  sectores <- denue_sectores(archivos)
  for (clave in c(sprintf("%02d", sectores), as.vector(outer(sectores, 0:9, paste0)), "46111", "46112", "461121")) {
    clases <- seq(as.integer(substr(paste0(clave, "0000"), 1, 6)), as.integer(substr(paste0(clave, "9999"), 1, 6)))
    incluyen <- vapply(seq_len(nrow(rangos)), function(i) any(clases >= rangos$desde[i] & clases <= rangos$hasta[i]), NA)
    elegidos <- tryCatch(denue_elegir_archivos(candidatos, "00", clave, edicion)$url, error = function(e) character())
    expect_identical(elegidos, rangos$url[incluyen], info = clave)
  }
})

test_that("los avisos dicen la edicion, el clasificador, el tama\u00f1o y de donde salen los datos", {
  archivos <- denue_archivos()
  catalogo <- denue_catalogo(archivos)
  avisos <- function(edicion, claves, actividad = NULL, sin_estado = FALSE) {
    fila <- catalogo[catalogo$clave == edicion, ]
    candidatos <- denue_candidatos(archivos, edicion, "csv")
    seleccion <- denue_elegir_archivos(candidatos, claves, actividad, fila)
    textos <- testthat::capture_messages(denue_avisar(seleccion, candidatos, claves, actividad, fila, sin_estado))
    sub("\n$", "", textos)
  }
  expect_identical(avisos("2026/11", "01"), "DENUE de noviembre de 2026, con el SCIAN 2023: 1 archivo, 6.9 MB.")
  expect_identical(avisos("2026/11", "00"), "DENUE de noviembre de 2026, con el SCIAN 2023: 33 archivos, 584 MB en total.")
  expect_identical(avisos("2026/11", "01", "461110", sin_estado = TRUE)[1], paste0(
    "No indicaste `estado`: se descargan los datos de Aguascalientes. Para todo el pa\u00eds usa estado = \"nacional\" ",
    "(1 archivo, 62 MB)."
  ))
  expect_identical(avisos("2026/11", "14", "61")[2], paste0(
    "Es el archivo de esa actividad para todo el pa\u00eds, que pesa menos que el de la entidad (40 MB): se conservan los ",
    "establecimientos de Jalisco."
  ))
  expect_match(avisos("2026/11", sprintf("%02d", 1:10), c("51", "52"))[2], paste0(
    "Son los archivos de esas actividades .* pesan menos que los archivos por entidad .* de las entidades que pediste"
  ))
  expect_length(avisos("2026/11", "00", "461110"), 1)
  expect_match(avisos("2011", c("06", "32"))[2], "El archivo de Zacatecas de 2011 que publica el INEGI es el de 2010", fixed = TRUE)
  expect_length(avisos("2011", "06"), 1)
})

# Tabla ----------------------------------------------------------------------------

test_that("denue_tablas() devuelve la edicion mas reciente con los tipos y las marcas del paquete", {
  denue_local()
  datos <- con_aviso(denue_tablas(2026, 11), "se descargan los datos de Aguascalientes")
  expect_identical(class(datos), "data.frame")
  expect_identical(dim(datos), c(8L, 43L))
  expect_identical(rownames(datos), as.character(1:8))
  expect_match(attr(datos, "fuente"), "/contenidos/masiva/denue/denue_01_csv.zip$")
  # Numeros: ID, LATITUD y LONGITUD; lo demas, texto
  numeros <- vapply(datos, is.numeric, NA)
  expect_identical(names(datos)[numeros], c("ID", "LATITUD", "LONGITUD"))
  expect_type(datos$ID, "integer")
  expect_true(all(vapply(datos[!numeros], is.character, NA)))
  expect_identical(datos$NOM_ESTAB[1:2], c("ABARROTES \u201cLA MUESTRA\u201d 1", "JARD\u00cdN DE NI\u00d1OS EJEMPLO 2"))
  expect_identical(datos$NOM_ESTAB[5], "TALLER EL \"SIMULACRO\" 5")
  expect_equal(datos$LATITUD[1], 21.88112345)
  expect_identical(datos$CVEGEO[1], "010010001033A002")
  # "N/A" y "NULL" son NA; "NINGUNO" y "SN" se conservan
  expect_identical(datos$RAZ_SOCIAL[5], NA_character_)
  expect_identical(datos$NOMB_ASENT[1:3], c("CENTRO", "LAS MUESTRAS", NA))
  expect_true(all(c("NINGUNO", "SN") %in% c(datos$NOM_VIAL, datos$NUMERO_EXT)))
  # La localidad viene rellena con espacios
  expect_identical(unique(datos$LOCALIDAD), c("AGUASCALIENTES", "EJIDO DE MUESTRA"))
})

test_that("los nombres de las columnas son los vigentes en todas las ediciones", {
  denue_local()
  vigentes <- names(en_silencio(denue_tablas(2026, 11, 1)))
  de_2015 <- sub("CVE_MZA", "MANZANA", sub("CVE_AGEB", "AGEB", setdiff(vigentes, c("CLEE", "CVEGEO"))))
  propias <- c("D_LLAVE", "TELEFONO2", "EXT_TEL1", "EXT_TEL2", "FAX", "CORREOELE2", "EST_PEROCU", "ESTATUS")
  columnas <- function(...) names(en_silencio(denue_tablas(...)))
  expect_setequal(columnas(2010, estado = 1), setdiff(de_2015, c(
    "ID", "TIPO_VIAL", paste0(c("TIPO", "NOM"), "_V_E_", rep(1:3, each = 2)), "LETRA_EXT", "EDIFICIO_E", "LETRA_INT",
    "TIPO_ASENT", "TIPOCENCOM", "CVE_ENT", "CVE_MUN", "CVE_LOC", "FECHA_ALTA"
  )))
  expect_identical(setdiff(columnas(2011, estado = 6), columnas(2010, estado = 1)), c(
    "TIPO_VIAL", "CVE_ENT", "CVE_MUN", "CVE_LOC", "FECHA_ALTA", "ESTATUS"
  ))
  expect_setequal(setdiff(columnas(2012, estado = 6), de_2015), c(propias, "NIC", "NOP", "TIPO_UE"))
  expect_setequal(setdiff(columnas(2013, estado = 6), de_2015), propias)
  # En 2015 unas entidades traen el titulo largo y otras el nombre corto
  expect_identical(columnas(2015, estado = 1), de_2015)
  expect_identical(columnas(2015, estado = 11), de_2015)
  expect_identical(columnas(2015, estado = c(1, 11)), de_2015)
  expect_identical(columnas(2019, 11, 1), de_2015)
  expect_identical(columnas(2024, "mayo", 14), append(de_2015, "CLEE", after = 1))
})

test_that("en 2012 se corrigen los dos titulos cambiados y se juntan los dos ordenes", {
  denue_local()
  datos <- en_silencio(denue_tablas(2012, estado = c("Colima", "Jalisco")))
  expect_identical(datos$CVE_ENT, rep(c("06", "14"), each = 4))
  expect_true(all(grepl("^55555501", datos$TELEFONO)))
  expect_true(all(grepl("^55555502", datos$TELEFONO2)))
  expect_identical(unique(datos$EXT_TEL1), "123")
  expect_true(all(is.na(datos$EXT_TEL2)))
  expect_true(all(datos$LATITUD > 19 & datos$LATITUD < 21))
  expect_true(all(datos$LONGITUD < -103))
  expect_identical(datos$EST_PEROCU[1:4], c("1", "2", "3", "4"))
  expect_identical(datos$PER_OCU[1], "0 a 5 personas")
  expect_identical(datos$TIPOUNIECO[1:3], c("1", "1", "2"))
  expect_identical(unique(datos$TIPO_UE), "U")
  # El nombre de la actividad trae cuatro niveles del clasificador y, en Jalisco, uno
  expect_match(datos$NOMBRE_ACT[4], "^SECTOR DE MUESTRA +-Subsector +-Rama +-Escuelas de educaci\u00f3n primaria del sector privado$")
  expect_identical(unique(datos$NOMBRE_ACT[5:8]), "SECTOR DE MUESTRA")
})

test_that("en Jalisco y Guerrero de 2012 la latitud va antes que la longitud, como en las demas entidades", {
  denue_local()
  # Los dos archivos traen primero el titulo de la longitud. En el de Jalisco,
  # ademas, los dos titulos estan cambiados
  jalisco <- en_silencio(denue_tablas(2012, estado = "Jalisco"))
  guerrero <- en_silencio(denue_tablas(2012, estado = "Guerrero"))
  expect_identical(names(jalisco), names(en_silencio(denue_tablas(2012, estado = "Colima"))))
  expect_identical(names(guerrero), names(jalisco))
  expect_equal(c(jalisco$LATITUD[1], jalisco$LONGITUD[1]), c(20.67112345, -103.35154321))
  expect_equal(c(guerrero$LATITUD[1], guerrero$LONGITUD[1]), c(17.55112345, -99.50154321))
  # Guerrero no trae la descripcion del estrato, solo su clave: se devuelve como la
  # publica el INEGI
  expect_identical(guerrero$EST_PEROCU, c("1", "2", "3", "4"))
  expect_true(all(is.na(guerrero$PER_OCU)))
  expect_true(all(is.na(guerrero$NOMBRE_ACT)))
  # Un orden que no se puede comprobar con los valores se respeta
  vacia <- data.frame(LATITUD = numeric(), LONGITUD = numeric())
  expect_identical(denue_ordenar_columnas(vacia), vacia)
  expect_identical(names(denue_ordenar_columnas(vacia[2:1])), c("LATITUD", "LONGITUD"))
  expect_identical(denue_ordenar_columnas(data.frame(ID = 1)), data.frame(ID = 1))
})

test_that("las claves recuperan los ceros a la izquierda", {
  denue_local()
  datos <- en_silencio(denue_tablas(2019, "noviembre", "Aguascalientes"))
  expect_identical(unique(datos$CVE_ENT), "01")
  expect_identical(datos$CVE_MUN[1:2], c("001", "007"))
  expect_identical(datos$CVE_LOC[1:2], c("0001", "0159"))
  expect_identical(datos$AGEB[1:2], c("033A", "0121"))
  expect_identical(datos$MANZANA[1:3], c("002", "017", "031"))
  limpios <- denue_limpiar(data.frame(
    CVE_ENT = c("9", NA), CVE_MUN = 7, CVE_LOC = c("1", "12"), COD_POSTAL = c("1000", "20276"), CVE_AGEB = c("33A", "1234")
  ))
  expect_identical(limpios$CVE_ENT, c("09", NA))
  expect_identical(limpios$CVE_MUN, c("007", "007"))
  expect_identical(limpios$CVE_LOC, c("0001", "0012"))
  expect_identical(limpios$COD_POSTAL, c("01000", "20276"))
  expect_identical(limpios$CVE_AGEB, c("033A", "1234"))
})

test_that("al codigo postal solo se le repone el cero de la Ciudad de Mexico", {
  # Es la unica entidad cuyos codigos empiezan con cero. En las demas, uno de cuatro
  # cifras es un error de captura o un "no especificado"
  codigos <- c("2080", "9999", "11000", NA)
  postal <- function(...) denue_limpiar(data.frame(..., COD_POSTAL = codigos, stringsAsFactors = FALSE))$COD_POSTAL
  expect_identical(postal(CVE_ENT = "9"), c("02080", "9999", "11000", NA))
  expect_identical(postal(CVE_ENT = "09"), c("02080", "9999", "11000", NA))
  expect_identical(postal(CVE_ENT = "20"), codigos)
  # En 2010 no hay claves, solo el nombre de la entidad
  expect_identical(postal(ENTIDAD = "DISTRITO FEDERAL"), c("02080", "9999", "11000", NA))
  expect_identical(postal(ENTIDAD = "OAXACA"), codigos)
})

test_that("un encabezado pegado a la primera fila se separa", {
  denue_local()
  datos <- en_silencio(denue_tablas(2016, "enero", "nacional", actividad = "51"))
  expect_identical(dim(datos), c(3L, 41L))
  expect_identical(datos$ID, c(1006L, 6006L, 14006L))
  expect_identical(utils::tail(names(datos), 1), "FECHA_ALTA")
  expect_identical(datos$NOMBRE_ACT[1], "Operadores de servicios de telecomunicaciones al\u00e1mbricas")
})

test_that("los dos cortes devuelven los mismos establecimientos", {
  denue_local()
  # Jalisco y Colima: el corte por actividad. Cada una por su cuenta, sin
  # `actividad`, el corte por entidad
  datos <- en_silencio(denue_tablas(2026, 11, c("Jalisco", "Colima"), actividad = "61"))
  expect_match(attr(datos, "fuente"), "denue_00_61_csv.zip")
  completas <- en_silencio(denue_tablas(2026, 11, c("Jalisco", "Colima")))
  expect_length(attr(completas, "fuente"), 2)
  esperadas <- completas[startsWith(completas$CODIGO_ACT, "61"), ]
  rownames(esperadas) <- NULL
  expect_identical(sin_fuente(datos), sin_fuente(esperadas))
  # Todo el pais, sin filtrar por entidad: incluye las dos partes de Mexico
  pais <- en_silencio(denue_tablas(2026, 11, "nacional", actividad = "6111"))
  expect_setequal(pais$CVE_ENT, c("01", "02", "06", "14", "15"))
  mexico <- en_silencio(denue_tablas(2026, 11, "M\u00e9xico"))
  expect_identical(nrow(mexico), 9L)
  expect_identical(basename(attr(mexico, "fuente")), c("denue_15_1_csv.zip", "denue_15_2_csv.zip"))
  expect_identical(pais$ID[pais$CVE_ENT == "15"], mexico$ID[startsWith(mexico$CODIGO_ACT, "6111")])
})

test_that("una actividad sin establecimientos da una tabla vacia y un mensaje", {
  denue_local()
  datos <- con_aviso(
    denue_tablas(2010, estado = "Aguascalientes", actividad = c("21", "46")),
    "Ning\u00fan establecimiento de Aguascalientes tiene la actividad 21. La edici\u00f3n de julio de 2010 usa el SCIAN 2007."
  )
  expect_identical(datos$CODIGO_ACT, "461110")
  vacia <- con_aviso(
    denue_tablas(2010, estado = "Aguascalientes", actividad = c("21", "22")), "tiene las actividades 21 y 22"
  )
  expect_identical(dim(vacia), c(0L, 24L))
  expect_type(vacia$LATITUD, "double")
})

test_that("Zacatecas de 2011 es el archivo de 2010: las columnas que faltan son NA", {
  denue_local()
  expect_warning(datos <- en_silencio(denue_tablas(2011, estado = c("Colima", "Zacatecas"))), NA)
  expect_identical(datos$ENTIDAD, rep(c("COLIMA", "ZACATECAS"), c(4, 3)))
  expect_identical(datos$CVE_ENT, c(rep("06", 4), NA, NA, NA))
  expect_identical(names(datos), names(en_silencio(denue_tablas(2011, estado = "Colima"))))
})

# La direccion de la edicion mas reciente --------------------------------------------------

test_that("denue_tablas() nunca devuelve otra edicion que la pedida", {
  previos <- temporales()
  servidor <- denue_local()
  antes <- en_silencio(denue_tablas(2026, 11, 1))
  expect_match(attr(antes, "fuente"), "/denue/denue_01_csv.zip$")
  # Cuando el INEGI publica otra, la funcion encuentra la anterior en su
  # direccion con fecha
  denue_publicar(servidor, "si")
  despues <- en_silencio(denue_tablas(2026, 11, 1))
  expect_match(attr(despues, "fuente"), "/denue/2026_11/denue_01_1126_csv.zip$")
  expect_identical(sin_fuente(despues), sin_fuente(antes))
  # Si la direccion ya trae otra y la anterior no esta en la suya, se detiene
  denue_publicar(servidor, "a_medias")
  expect_error(
    en_silencio(denue_tablas(2026, 11, 1)),
    "El INEGI public\u00f3 la edici\u00f3n de mayo de 2027 del DENUE en la direcci\u00f3n donde estaba la de noviembre de 2026",
    fixed = TRUE
  )
  # Tampoco devuelve un archivo que no dice de que edicion es
  local_mocked_bindings(denue_edicion_del_zip = function(...) NA_character_)
  expect_error(
    en_silencio(denue_tablas(2026, 11, 1)), "denue_01_csv.zip tenga la edici\u00f3n de noviembre de 2026. La de noviembre",
    fixed = TRUE
  )
  expect_identical(setdiff(temporales(), previos), character())
})

test_that("la edicion se comprueba aunque el servidor no acepte descargas parciales", {
  servidor <- denue_local()
  atender_rango(servidor, FALSE)
  # Con un tramo mas chico que el archivo, curl corta la descarga y no se sabe si
  # existe: se intenta descargar completo
  local_mocked_bindings(zip_tamano_cola = function() 60)
  expect_match(attr(en_silencio(denue_tablas(2026, 11, 1)), "fuente"), "/denue/denue_01_csv.zip$")
  denue_publicar(servidor, "si")
  expect_match(attr(en_silencio(denue_tablas(2026, 11, 1)), "fuente"), "/2026_11/denue_01_1126_csv.zip$")
})

test_that("la copia local guarda la edicion mas reciente con su fecha", {
  servidor <- denue_local()
  carpeta <- withr::local_tempdir()
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = carpeta)
  primera <- en_silencio(denue_tablas(2026, 11, 1))
  expect_identical(
    list.files(carpeta, recursive = TRUE), "contenidos/masiva/denue/2026_11/denue_01_1126_csv.zip"
  )
  # Aunque el INEGI cambie el contenido de la direccion, la copia es la misma
  denue_publicar(servidor, "a_medias")
  solicitudes <- descargas_sig(servidor)$solicitudes
  segunda <- con_aviso(denue_tablas(2026, 11, 1), "Usando la copia local de denue_01_1126_csv.zip")
  expect_identical(descargas_sig(servidor)$solicitudes, solicitudes)
  expect_identical(sin_fuente(segunda), sin_fuente(primera))
})

test_that("denue_edicion_del_zip() lee el titulo o la fecha de modificacion", {
  edicion <- function(archivo) denue_edicion_del_zip(muestra(archivo), "2026/11")
  expect_identical(edicion("denue/denue_01_csv.zip"), "2026/11")
  expect_identical(edicion("denue/siguiente_01_csv.zip"), "2027/05")
  # El titulo de otra edicion, con la fecha correcta
  expect_identical(edicion("denue/metadatos_modificado.zip"), "2026/11")
  # Otra fecha no cuenta
  expect_identical(edicion("denue/metadatos_publicado.zip"), NA_character_)
  # Un zip sin metadatos
  expect_identical(edicion("muestra_dbf.zip"), NA_character_)
})

test_that("si un archivo falla, los que ya se descargaron se conservan para repetir la llamada", {
  servidor <- denue_local()
  # No hay muestra de Nayarit
  expect_error(
    en_silencio(denue_tablas(2026, 11, c("Colima", "Nayarit"))),
    "no tiene publicado el archivo .*denue_18_csv.zip.*El archivo que ya se descarg\u00f3 se conserva"
  )
  conservados <- file.path(tempdir(), "importinegi", "descargas")
  expect_identical(basename(list.files(conservados, recursive = TRUE)), "denue_06_1126_csv.zip")
  datos <- con_aviso(denue_tablas(2026, 11, c("Colima", "Aguascalientes")), "Usando la copia local")
  expect_identical(basename(attr(datos, "fuente")), c("denue_01_csv.zip", "denue_06_csv.zip"))
  # Al terminar bien, se borran
  expect_identical(list.files(conservados, recursive = TRUE), character())
})

# Capa -----------------------------------------------------------------------------

test_that("denue_mapas() devuelve una capa de puntos con las columnas de denue_tablas()", {
  skip_if_not_installed("sf")
  denue_local()
  capa <- con_aviso(
    denue_mapas(2026, 11, c("Aguascalientes", "Colima")),
    "sus coordenadas son geogr\u00e1ficas (longitud y latitud, en grados), con datum WGS 84. Equivale a EPSG:4326."
  )
  esperar_un_mapa(capa)
  expect_identical(attr(capa, "sf_column"), "GEOMETRY")
  expect_identical(utils::tail(names(capa), 1), "GEOMETRY")
  expect_true(all(sf::st_geometry_type(capa) == "POINT"))
  expect_identical(sf::st_crs(capa)$epsg, 4326L)
  expect_identical(basename(attr(capa, "fuente")), c("denue_01_shp.zip", "denue_06_shp.zip"))
  tabla <- en_silencio(denue_tablas(2026, 11, c("Aguascalientes", "Colima")))
  expect_equal(sin_geometria(capa), sin_fuente(tabla))
  expect_equal(unname(sf::st_coordinates(capa)[, 1:2]), unname(as.matrix(tabla[c("LONGITUD", "LATITUD")])))
})

test_that("la tabla y la capa son iguales en las ediciones con otros nombres de columna", {
  skip_if_not_installed("sf")
  denue_local()
  casos <- list(
    list(2010, NULL, "Aguascalientes"), list(2011, NULL, c("Colima", "Zacatecas")), list(2012, NULL, "Colima"),
    list(2012, NULL, "Guerrero"), list(2013, "octubre", "Colima"), list(2015, NULL, "Aguascalientes"),
    list(2019, 11, "Aguascalientes")
  )
  for (caso in casos) {
    capa <- sin_geometria(en_silencio(do.call(denue_mapas, caso)))
    tabla <- sin_fuente(en_silencio(do.call(denue_tablas, caso)))
    # Los SHP de 2010 y de 2011 traen un consecutivo que la tabla no tiene
    consecutivo <- if (caso[[1]] %in% 2010:2011) "OID"
    expect_identical(names(capa), c(names(tabla), consecutivo), info = caso[[1]])
    # Textos que el SHP corta (la actividad de 2012 y el centro comercial de 2015) o
    # que escribe de otra manera (la fecha de Guerrero)
    otras <- c(
      if (caso[[1]] == 2012) "NOMBRE_ACT", if (caso[[1]] == 2015) "TIPOCENCOM", if (caso[[3]][1] == "Guerrero") "FECHA_ALTA"
    )
    expect_equal(capa[setdiff(names(tabla), otras)], tabla[setdiff(names(tabla), otras)], info = caso[[1]])
  }
})

test_that("el consecutivo que solo traen algunos SHP se devuelve como lo publica el INEGI", {
  skip_if_not_installed("sf")
  denue_local()
  expect_identical(en_silencio(denue_mapas(2010, estado = "Aguascalientes"))$OID, c(1, 2, 3, 4))
  # En noviembre de 2019 lo traen siete: en los demas queda vacio, sin advertencia
  expect_warning(dos <- en_silencio(denue_mapas(2019, 11, c("Aguascalientes", "Guanajuato"))), NA)
  expect_identical(dos$OID, c(rep(NA, 8), 1, 2, 3, 4))
  esperar_un_mapa(dos)
})

test_that("las capas de 2010 y 2011 conservan su proyeccion", {
  skip_if_not_installed("sf")
  denue_local()
  capa <- con_aviso(
    denue_mapas(2011, estado = c("Colima", "Zacatecas")),
    "C\u00f3nica Conforme de Lambert (en metros), con datum ITRF92. Equivale a EPSG:6362."
  )
  expect_identical(nrow(capa), 7L)
  # Los dos archivos escriben la misma proyeccion de otra manera
  geograficas <- sf::st_coordinates(sf::st_transform(sf::st_transform(sf::st_geometry(capa), 6362), 4326))
  expect_equal(unname(geograficas[, 2]), capa$LATITUD, tolerance = 1e-5)
  expect_equal(unname(geograficas[, 1]), capa$LONGITUD, tolerance = 1e-5)
})

test_that("los textos que corta el SHP se completan o se leen sin da\u00f1ar", {
  skip_if_not_installed("sf")
  denue_local()
  capa <- en_silencio(denue_mapas(2015, estado = "Aguascalientes"))
  expect_true(all(capa$PER_OCU %in% denue_estratos()))
  # Cortado a la mitad de una letra con acento, en UTF-8
  expect_identical(capa$TIPOCENCOM[1:2], c(NA, "MERCADO P"))
  expect_true(all(vapply(sin_geometria(capa), function(x) !is.character(x) || all(validUTF8(x)), NA)))
})

test_that("se lee una capa cuyo nombre o cuyos campos tienen acentos", {
  skip_if_not_installed("sf")
  denue_local()
  previos <- temporales()
  # En 2010, el nombre de seis capas esta en una pagina de codigos de DOS
  mexico <- en_silencio(denue_mapas(2010, estado = "M\u00e9xico"))
  expect_identical(nrow(mexico), 3L)
  expect_identical(names(mexico), names(en_silencio(denue_mapas(2010, estado = "Aguascalientes"))))
  # En 2012, los campos de dos son los titulos del CSV cortados a diez bytes, y las
  # claves, numeros
  coahuila <- en_silencio(denue_mapas(2012, estado = "Coahuila"))
  colima <- en_silencio(denue_mapas(2012, estado = "Colima"))
  expect_identical(names(coahuila), names(colima))
  expect_identical(vapply(sin_geometria(coahuila), class, ""), vapply(sin_geometria(colima), class, ""))
  expect_identical(unique(coahuila$CVE_ENT), "05")
  expect_identical(coahuila$CVE_MUN[1:2], c("001", "007"))
  expect_identical(coahuila$CODIGO_ACT, colima$CODIGO_ACT)
  expect_identical(coahuila$TELEFONO2[1], "5555550201")
  expect_identical(coahuila$NOM_ESTAB[1:2], c("ABARROTES \u201cLA MUESTRA\u201d 1", "JARD\u00cdN DE NI\u00d1OS EJEMPLO 2"))
  expect_equal(unname(sf::st_coordinates(coahuila)[, 2]), coahuila$LATITUD)
  esperar_un_mapa(en_silencio(denue_mapas(2012, estado = c("Coahuila", "Colima", "Guerrero"))))
  expect_identical(setdiff(temporales(), previos), character())
  # Los campos de las demas ediciones no se cambian
  expect_identical(denue_nombres_campos(c("id", "tipoCenCom"), "2015"), c("ID", "TIPOCENCOM"))
})

test_that("un SHP que no se puede usar se arma con la tabla, con un aviso", {
  skip_if_not_installed("sf")
  denue_local()
  # Esta en la lista: su SHP ni siquiera se descarga
  capa <- con_aviso(
    denue_mapas(2019, 11, "Aguascalientes"),
    paste0(
      "El SHP de Aguascalientes de noviembre de 2019 tiene la geometr\u00eda da\u00f1ada: los puntos se arman con la latitud y ",
      "la longitud de la tabla."
    )
  )
  expect_identical(basename(attr(capa, "fuente")), "denue_01_1119_csv.zip")
  expect_equal(unname(sf::st_coordinates(capa)[, 2]), capa$LATITUD)
  # Junto con otra entidad, que si usa su SHP
  dos <- con_aviso(denue_mapas(2012, estado = c("Chiapas", "Colima")), "El SHP de Chiapas de junio de 2012 est\u00e1 incompleto")
  esperar_un_mapa(dos)
  expect_identical(basename(attr(dos, "fuente")), c("denue_06_2012_shp.zip", "denue_07_2012_csv.zip"))
  expect_identical(nrow(dos), 8L)
  # No esta en la lista: se reconoce al leerlo, porque todos los puntos estan en
  # un mismo lugar
  otra <- con_aviso(
    denue_mapas(2026, 11, "Baja California"), "El SHP de Baja California de noviembre de 2026 tiene la geometr\u00eda da\u00f1ada"
  )
  expect_identical(basename(attr(otra, "fuente")), "denue_02_csv.zip")
  expect_equal(unname(sf::st_coordinates(otra)[, 1]), otra$LONGITUD)
})

test_that("los siete SHP que no se usan estan en el registro y se cambian por su CSV", {
  danados <- denue_danados()
  expect_identical(nrow(danados), 7L)
  expect_identical(as.vector(table(substr(danados$motivo, 1, 4))[c("est\u00e1", "tien")]), c(6L, 1L))
  expect_false(anyDuplicated(denue_llave(danados)) > 0)
  archivos <- denue_archivos()
  expect_true(all(denue_llave(danados) %in% denue_llave(archivos[archivos$formato == "shp", ])))
  for (edicion in unique(danados$edicion)) {
    candidatos <- denue_candidatos(archivos, edicion, "shp")
    malos <- denue_llave(candidatos) %in% denue_llave(danados)
    expect_identical(candidatos$formato, ifelse(malos, "csv", "shp"), info = edicion)
    expect_true(all(grepl("_csv.zip$", candidatos$url[malos])), info = edicion)
    expect_identical(nrow(candidatos), sum(archivos$edicion == edicion & archivos$formato == "shp"), info = edicion)
  }
  expect_true(all(denue_candidatos(archivos, "2026/11", "shp")$formato == "shp"))
})

test_that("un SHP que perdio las letras con acento se lee igual que su tabla", {
  skip_if_not_installed("sf")
  denue_local()
  # Las "A" y las "I" mayusculas con acento perdieron la mitad, como en trece SHP de marzo
  # de 2017 y de 2018
  avisos <- capture_messages(capa <- denue_mapas(2018, "marzo", "Morelos"))
  expect_false(any(grepl("SHP", avisos)))
  expect_identical(basename(attr(capa, "fuente")), "denue_17_0318_shp.zip")
  tabla <- suppressMessages(denue_tablas(2018, "marzo", "Morelos"))
  expect_identical(tabla$NOM_VIAL[2:3], c("MANUEL G\u00d3MEZ MOR\u00cdN", "JOS\u00c9 MAR\u00cdA MOR\u00c1N"))
  datos <- sf::st_drop_geometry(capa)
  expect_identical(datos[names(tabla)], tabla, ignore_attr = c("fuente", "row.names"))
})

test_that("se reponen las letras que perdio una tabla", {
  denue_local()
  # Mayo de 2024: en unas celdas falta la mitad de una letra
  datos <- suppressMessages(denue_tablas(2024, "mayo", "Jalisco"))
  expect_identical(
    datos$NOM_VIAL,
    c("L\u00d3PEZ MATEOS", "PASEO DE ESPA\u00d1A", "R\u00cdO DE LA MUESTRA", "H\u00c9ROE DE PRUEBA", "CA\u00d1\u00d3N", "BENITO JU\u00c1REZ")
  )
  expect_false(any(texto_danado(unlist(datos[vapply(datos, is.character, NA)]))))
})

test_that("la latitud y la longitud da\u00f1adas de un SHP se toman de la geometria", {
  skip_if_not_installed("sf")
  denue_local()
  capa <- con_aviso(
    denue_mapas(2019, 11, "Guanajuato"),
    "El SHP de Guanajuato de noviembre de 2019 trae da\u00f1adas las columnas `LATITUD` y `LONGITUD`"
  )
  expect_equal(capa$LATITUD[1], 21.02112345)
  expect_equal(unname(sf::st_coordinates(capa)[, 1]), capa$LONGITUD)
})

test_that("de un zip con dos capas se lee la que tiene el nombre habitual", {
  skip_if_not_installed("sf")
  denue_local()
  ubicar <- function(archivo) denue_ubicar_shp(zip_indice_local(muestra(archivo)), archivo)$nombre
  expect_identical(ubicar("denue/denue_16_1117_shp.zip"), "conjunto_de_datos/denue_inegi_16_.shp")
  expect_identical(nrow(en_silencio(denue_mapas(2017, 11, "Michoac\u00e1n"))), 4L)
  expect_error(ubicar("denue/denue_01_csv.zip"), "no contiene ninguna capa", fixed = TRUE)
})

test_that("la capa se puede leer extrayendola del zip", {
  skip_if_not_installed("sf")
  previos <- temporales()
  # GDAL no abre como zip un archivo con otra extension
  otra <- withr::local_tempfile(fileext = ".otra")
  file.copy(muestra("denue/denue_06_shp.zip"), otra)
  extraida <- denue_abrir_shp(otra)
  directa <- denue_abrir_shp(muestra("denue/denue_06_shp.zip"))
  expect_equal(sf::st_drop_geometry(extraida), sf::st_drop_geometry(directa))
  expect_identical(sf::st_coordinates(extraida), sf::st_coordinates(directa))
  expect_identical(setdiff(temporales(), previos), character())
})

test_that("el corte por actividad y una seleccion vacia tambien dan una capa", {
  skip_if_not_installed("sf")
  denue_local()
  capa <- en_silencio(denue_mapas(2026, 11, "Jalisco", actividad = "61"))
  expect_identical(basename(attr(capa, "fuente")), "denue_00_61_shp.zip")
  expect_identical(unique(capa$CVE_ENT), "14")
  esperar_un_mapa(capa)
  vacia <- en_silencio(denue_mapas(2010, estado = "Aguascalientes", actividad = "21"))
  expect_s3_class(vacia, "sf")
  expect_identical(dim(vacia), c(0L, 26L))
  # Una entidad sin esa actividad no impide combinar las demas
  dos <- en_silencio(denue_mapas(2012, estado = c("Chiapas", "Colima"), actividad = "931210"))
  expect_identical(nrow(dos), 0L)
})

# Piezas ---------------------------------------------------------------------------

test_that("denue_limpiar() quita las marcas y avisa de un numero ilegible", {
  datos <- data.frame(
    ID = c("1", "2", "3"), LATITUD = c("19.5", NA, "N/A"), LONGITUD = c("-99.1", "x", "-99.3"),
    NOM_ESTAB = c("MUESTRA", "n/a", "No aplicable"), NUMERO_EXT = c("SN", "ninguno", "No aplica"),
    CODIGO_ACT = 461110, stringsAsFactors = FALSE
  )
  expect_warning(
    limpios <- denue_limpiar(datos),
    "La columna `LONGITUD` tiene 1 valor que no es un n\u00famero (por ejemplo, \"x\"): se devuelve como NA.", fixed = TRUE
  )
  expect_identical(limpios$ID, 1:3)
  expect_identical(limpios$LATITUD, c(19.5, NA, NA))
  expect_identical(limpios$NOM_ESTAB, c("MUESTRA", NA, NA))
  expect_identical(limpios$NUMERO_EXT, c("SN", "ninguno", NA))
  expect_identical(limpios$CODIGO_ACT, rep("461110", 3))
  # Un identificador que no cabe en un entero sigue siendo numero
  expect_identical(denue_limpiar(data.frame(ID = "3000000000"))$ID, 3e9)
  expect_identical(denue_texto(c(100000, NA, 12)), c("100000", NA, "12"))
})

test_that("los estratos cortados se completan", {
  estratos <- denue_estratos()
  # A 15 letras y a 15 bytes: "251 y m\u00e1s personas" queda en 14 letras
  expect_identical(denue_completar_estrato(substr(estratos, 1, 15)), estratos)
  expect_identical(denue_completar_estrato("251 y m\u00e1s pers"), estratos[7])
  # Un texto que no esta cortado no cambia
  otros <- c(NA, "No especificado", "251 y m\u00e1s", "NO ESPECIFICADO")
  expect_identical(denue_completar_estrato(otros), otros)
})

test_that("denue_unir() avisa cuando un archivo no trae las mismas columnas", {
  tablas <- list(data.frame(A = 1:2, B = c("x", "y")), data.frame(A = 3L, C = "z"))
  expect_warning(unida <- denue_unir(tablas), "Los archivos no tienen las mismas columnas", fixed = TRUE)
  expect_identical(unida, data.frame(A = 1:3, B = c("x", "y", NA), C = c(NA, NA, "z")))
  expect_warning(denue_unir(tablas, esperado = TRUE), NA)
})

test_that("denue_unir() llena en silencio el consecutivo que solo traen algunos archivos", {
  tablas <- list(data.frame(A = 1:2), data.frame(A = 3L, OID = 1))
  expect_warning(unida <- denue_unir(tablas), NA)
  expect_identical(unida, data.frame(A = 1:3, OID = c(NA, NA, 1)))
})

test_that("denue_separar_encabezado() solo cambia el archivo si hace falta", {
  archivo <- withr::local_tempfile(fileext = ".csv")
  bien <- "\"id\",\"fecha_alta\"\n\"1\",\"2010-07\"\n"
  writeBin(charToRaw(bien), archivo)
  expect_false(denue_separar_encabezado(archivo))
  expect_identical(readBin(archivo, "raw", 100), charToRaw(bien))
  writeBin(charToRaw(sub("alta\"\n", "alta\"", bien, fixed = TRUE)), archivo)
  expect_true(denue_separar_encabezado(archivo))
  expect_identical(readBin(archivo, "raw", 100), charToRaw(bien))
  expect_false(denue_separar_encabezado(archivo))
  # El patron no se busca despues del encabezado
  otro <- "\"id\",\"nombre\"\n\"1\",\"A\"\"5\"\n"
  writeBin(charToRaw(otro), archivo)
  expect_false(denue_separar_encabezado(archivo))
  # No deja archivos
  expect_identical(list.files(dirname(archivo), pattern = "[.]parcial$"), character())
})
