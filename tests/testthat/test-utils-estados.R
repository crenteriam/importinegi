test_that("el catalogo tiene las 32 entidades y el total nacional, sin repetidos", {
  tabla <- inegi_estados()
  expect_identical(tabla$clave, sprintf("%02d", 0:32))
  expect_false(anyDuplicated(tabla$nombre) > 0)
  expect_false(anyDuplicated(tabla$abreviatura) > 0)
  expect_identical(tabla$nombre[tabla$clave == "09"], "Ciudad de M\u00e9xico")
})

test_that("estado_clave() reconoce todos los nombres que aceptaba la serie 1.x", {
  nombres_1x <- c(
    Nacional = "00", Aguascalientes = "01", "Baja California" = "02",
    "Baja California Sur" = "03", Campeche = "04", Coahuila = "05", Colima = "06",
    Chiapas = "07", Chihuahua = "08", CDMX = "09", Durango = "10",
    Guanajuato = "11", Guerrero = "12", Hidalgo = "13", Jalisco = "14",
    Mexico = "15", Michoacan = "16", Morelos = "17", Nayarit = "18",
    "Nuevo Leon" = "19", Oaxaca = "20", Puebla = "21", Queretaro = "22",
    "Quintana Roo" = "23", "San Luis Potosi" = "24", Sinaloa = "25", Sonora = "26",
    Tabasco = "27", Tamaulipas = "28", Tlaxcala = "29", Veracruz = "30",
    Yucatan = "31", Zacatecas = "32"
  )
  for (nombre in names(nombres_1x)) {
    expect_identical(estado_clave(nombre), nombres_1x[[nombre]], info = nombre)
  }
})

test_that("estado_clave() acepta acentos, mayusculas, abreviaturas y nombres oficiales", {
  expect_identical(estado_clave("Nuevo Le\u00f3n"), "19")
  expect_identical(estado_clave("SAN LUIS POTOS\u00cd"), "24")
  expect_identical(estado_clave("  michoac\u00e1n de ocampo "), "16")
  expect_identical(estado_clave("Ciudad de M\u00e9xico"), "09")
  expect_identical(estado_clave("Distrito Federal"), "09")
  expect_identical(estado_clave("D.F."), "09")
  expect_identical(estado_clave("Estado de M\u00e9xico"), "15")
  expect_identical(estado_clave("Veracruz de Ignacio de la Llave"), "30")
  expect_identical(estado_clave("Q. Roo"), "23")
  expect_identical(estado_clave("slp"), "24")
  expect_identical(estado_clave("Estados Unidos Mexicanos"), "00")
})

test_that("estado_clave() acepta la clave numerica", {
  expect_identical(estado_clave(9), "09")
  expect_identical(estado_clave("09"), "09")
  expect_identical(estado_clave("9"), "09")
  expect_identical(estado_clave(32L), "32")
  expect_identical(estado_clave(0), "00")
  expect_error(estado_clave(33), "no es una clave de entidad v\u00e1lida")
})

test_that("estado_clave() no recorta los decimales ni acepta numeros fuera de rango", {
  # as.integer(9.5) es 9: antes se tomaba como la entidad 09, sin aviso
  expect_error(estado_clave(9.5), "`estado = 9.5` no es una clave de entidad v\u00e1lida")
  expect_error(estado_clave(-1), "no es una clave de entidad v\u00e1lida")
  expect_error(estado_clave(Inf), "no es una clave de entidad v\u00e1lida")
  expect_error(estado_clave(1e12), "no es una clave de entidad v\u00e1lida")
  expect_no_warning(try(estado_clave(1e12), silent = TRUE))
  expect_identical(estado_clave(14.0), "14")
  expect_error(estado_clave("9.5"), "No se reconoce la entidad `estado = \"9.5\"`")
})

test_that("estado_clave() responde en espa\u00f1ol a un texto vac\u00edo", {
  # agrep() se detenia con "'pattern' must be a non-empty character string"
  for (vacio in c("", " ", "-", "\u00bf?")) {
    expect_error(estado_clave(vacio), "No se reconoce la entidad `estado = ", fixed = TRUE, info = vacio)
    mensaje <- tryCatch(estado_clave(vacio), error = function(e) conditionMessage(e))
    expect_false(grepl("pattern", mensaje), info = vacio)
    expect_false(grepl("Quisiste decir", mensaje), info = vacio)
  }
})

test_that("estado_clave() sugiere el nombre correcto ante un error de dedo", {
  expect_error(estado_clave("Jalisko"), "No se reconoce la entidad.*Jalisco")
  expect_error(estado_clave("Narnia"), "No se reconoce la entidad `estado = \"Narnia\"`")
  expect_error(estado_clave(NA), "Falta indicar el argumento `estado`")
})

test_that("estado_clave() puede rechazar el total nacional", {
  expect_identical(estado_clave("Nacional", nacional = TRUE), "00")
  expect_error(estado_clave("Nacional", nacional = FALSE), "solo se publica por entidad federativa")
  expect_identical(estado_clave("Colima", nacional = FALSE), "06")
})

test_that("normalizar_texto() quita acentos, puntuacion y espacios de sobra", {
  expect_identical(normalizar_texto("  Quer\u00e9taro   de ARTEAGA. "), "queretaro de arteaga")
  expect_identical(normalizar_texto("Yucat\u00e1n"), "yucatan")
  expect_identical(normalizar_texto("\u00d1AND\u00da"), "nandu")
})

test_that("estados_claves() es la validacion comun de `estado`", {
  expect_identical(estados_claves("Colima"), "06")
  expect_identical(estados_claves(c("jal", 6, "Jalisco", "06")), c("14", "06"))
  expect_identical(estados_claves("nacional"), "00")
  expect_identical(estados_claves(c("Nacional", 0)), "00")
  forma <- "`estado` debe ser una o varias entidades \\(nombre, abreviatura o clave\\) o \"nacional\"\\."
  expect_error(estados_claves(NULL), forma)
  expect_error(estados_claves(character()), forma)
  expect_error(estados_claves(NA), forma)
  expect_error(estados_claves(c("Colima", NA)), forma)
  # "nacional" ya incluye a todas las entidades (regla X-1)
  expect_error(
    estados_claves(c("nacional", "Colima")),
    "`estado = \"nacional\"` ya incluye a todas las entidades y no se combina con otras. Usa `estado = \"nacional\"` para todo el pa\u00eds, o indica solo las entidades que necesitas."
  )
  expect_error(estados_claves(c(14, 0)), "ya incluye a todas las entidades")
  # La funcion que convierte cada valor puede ser la de la familia
  expect_identical(estados_claves(c("a", "b"), resolver = function(valor) if (valor == "a") "01" else "02"), c("01", "02"))
})

test_that("`estado = \"todas\"` remite a \"nacional\" y no sugiere entidades parecidas", {
  for (valor in c("todas", "Todas", "TODOS", "todo")) {
    mensaje <- tryCatch(estado_clave(valor), error = conditionMessage)
    expect_identical(
      mensaje,
      paste0("`estado = \"", valor, "\"` no es una entidad. Para todo el pa\u00eds usa `estado = \"nacional\"`."),
      info = valor
    )
  }
  # El error general escribe "nacional" en minusculas
  expect_error(estado_clave("Atlantida"), "Usa el nombre de la entidad, su clave \\(1 a 32\\) o \"nacional\"\\.")
})

test_that("avisar_archivo_nacional() arma el aviso comun de los archivos nacionales", {
  expect_message(
    avisar_archivo_nacional("este tema", c("06", "01"), "5.2 MB"),
    "El INEGI publica este tema en un solo archivo nacional: se descarga ese archivo \\(5.2 MB\\) y se conservan las filas de Colima, Aguascalientes\\."
  )
  expect_message(
    avisar_archivo_nacional("la ENOE del primer trimestre de 2027", "14"),
    "El INEGI publica la ENOE del primer trimestre de 2027 en un solo archivo nacional: se descarga ese archivo y se conservan las filas de Jalisco\\."
  )
  expect_message(
    avisar_archivo_nacional("estas tablas", "14", "22 MB", archivos = 2),
    "El INEGI publica estas tablas solo en archivos nacionales: se descargan esos archivos \\(22 MB en total\\) y se conservan las filas de Jalisco\\."
  )
})

test_that("el texto UTF-8 sin marca se reconoce aunque la sesion no sea UTF-8", {
  # Asi llega el texto de un script guardado en UTF-8 a una sesion en "C" o en
  # Latin-1: sin marca de codificacion
  sin_marca <- rawToChar(charToRaw(enc2utf8("Ciudad de M\u00e9xico")))
  expect_identical(Encoding(sin_marca), "unknown")
  withr::with_locale(c(LC_CTYPE = "C"), {
    expect_identical(normalizar_texto(sin_marca), "ciudad de mexico")
    expect_identical(estado_clave(sin_marca), "09")
  })
  # El texto en Latin-1 se sigue leyendo en una sesion UTF-8
  expect_identical(normalizar_texto(iconv("Yucat\u00e1n", "UTF-8", "latin1")), "yucatan")
  expect_identical(normalizar_texto(c("Quer\u00e9taro", NA, "ags")), c("queretaro", NA, "ags"))
})
