test_that("validar_opcion() acepta opciones validas y devuelve el valor", {
  expect_identical(validar_opcion("trim1", paste0("trim", 1:4), "trimestre"), "trim1")
  expect_identical(validar_opcion(2010, c(2000, 2010), "year"), 2010)
})

test_that("validar_opcion() lista las opciones disponibles cuando el valor no existe", {
  expect_error(
    validar_opcion("trim5", paste0("trim", 1:4), "trimestre"),
    "`trimestre = \"trim5\"` no es una opci\u00f3n v\u00e1lida.*\"trim1\", \"trim2\", \"trim3\", \"trim4\""
  )
  expect_error(validar_opcion(2015, c(2000, 2010), "year"), "`year = 2015`.*2000, 2010")
})

test_that("los argumentos faltantes producen un mensaje claro y no un error interno", {
  expect_error(validar_opcion(NA, c("a", "b"), "datos"), "Falta indicar el argumento `datos`")
  expect_error(validar_opcion(NULL, c("a", "b"), "datos"), "Falta indicar el argumento `datos`")
  expect_error(validar_escalar(c(1, 2), "year"), "Falta indicar el argumento `year`")
})

test_that("validar_logico() solo acepta TRUE o FALSE", {
  expect_true(validar_logico(TRUE, "integrar"))
  expect_error(validar_logico("si", "integrar"), "`integrar` debe ser TRUE o FALSE")
  expect_error(validar_logico(NA, "integrar"), "`integrar` debe ser TRUE o FALSE")
})

test_that("detener() no muestra la llamada interna", {
  error <- tryCatch(detener("mensaje ", "de prueba"), error = function(e) e)
  expect_null(conditionCall(error))
  expect_identical(conditionMessage(error), "mensaje de prueba")
})

test_that("enumerar() abrevia las listas largas", {
  expect_identical(enumerar(c("a", "b")), "\"a\", \"b\"")
  expect_match(enumerar(1:100, maximo = 3), "^1, 2, 3, \\.\\.\\.$")
})

test_that("validar_year() da los tres errores de `year` con la forma comun", {
  propios <- c(2020L, 2014L, 2014L, 2025L)
  disponibles <- "A\u00f1os disponibles en sig_rnc(): 2014, 2020, 2025."
  # Devuelve el año como entero, tambien si viene como texto
  expect_identical(validar_year(2020, propios, "sig_rnc"), 2020L)
  expect_identical(validar_year("2014", propios, "sig_rnc"), 2014L)
  expect_identical(validar_year(" 2025 ", propios, "sig_rnc"), 2025L)
  expect_identical(validar_year(2025L, propios, "sig_rnc"), 2025L)
  # Falta el año
  for (year in list(NULL, NA, c(2014, 2020), character())) {
    expect_error(
      validar_year(year, propios, "sig_rnc"),
      paste("Falta indicar el a\u00f1o en `year` (un solo valor).", disponibles), fixed = TRUE
    )
  }
  # No es un año: texto, decimales, otro numero de digitos
  expect_error(validar_year("dos mil", propios, "sig_rnc"), paste("`year = \"dos mil\"` no es un a\u00f1o.", disponibles), fixed = TRUE)
  expect_error(validar_year(2020.5, propios, "sig_rnc"), paste("`year = 2020.5` no es un a\u00f1o.", disponibles), fixed = TRUE)
  expect_error(validar_year("2020.0", propios, "sig_rnc"), "no es un a\u00f1o")
  expect_error(validar_year(20, propios, "sig_rnc"), "`year = 20` no es un a\u00f1o")
  expect_error(validar_year(TRUE, propios, "sig_rnc"), "no es un a\u00f1o")
  # No esta disponible, con una nota opcional antes de la lista
  expect_error(validar_year(2019, propios, "sig_rnc"), paste("`year = 2019` no est\u00e1 disponible.", disponibles), fixed = TRUE)
  expect_error(
    validar_year("2019", propios, "sig_rnc", nota = "Usa 2020. "),
    paste("`year = 2019` no est\u00e1 disponible. Usa 2020.", disponibles), fixed = TRUE
  )
  expect_error(
    validar_year(2019, propios, "sig_rnc", nota = function(numero) paste0("Despu\u00e9s de ", numero, " sigue 2020. ")),
    "no est\u00e1 disponible. Despu\u00e9s de 2019 sigue 2020. A\u00f1os disponibles", fixed = TRUE
  )
})
