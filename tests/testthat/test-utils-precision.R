# R/utils-precision.R: la precision de las cifras, que comparten ena() y enaproce().

test_that("precision_concuerda() distingue los indicadores de una cifra de los de otra", {
  juntar <- function(estimacion, inferior, superior, coeficiente) {
    stats::setNames(data.frame(estimacion, inferior, superior, coeficiente), c("ESTIMACION", precision_columnas()))
  }
  suyos <- function(valor, ...) unlist(precision_concuerda(valor, juntar(...)), use.names = FALSE)
  expect_identical(suyos(1000, 1000, 902, 1098, 5), c(TRUE, TRUE))
  # Con los limites redondeados a un decimal, y el inferior cortado en 0
  expect_identical(suyos(12.345, 12.3451, 11.1, 13.6, 5), c(TRUE, TRUE))
  expect_identical(suyos(10, 10, 0, 29.6, 100), c(TRUE, TRUE))
  # Una copia de la cifra en el lugar del coeficiente
  expect_identical(suyos(1000, 1000, 902, 1098, 1000), c(TRUE, FALSE))
  # Los indicadores de otra cifra, el intervalo mal centrado o la estimacion de otro renglon
  expect_identical(suyos(1000, 1000, 4000, 6000, 10), c(FALSE, FALSE))
  expect_identical(suyos(1000, 1000, 902, 1500, 5), c(FALSE, FALSE))
  expect_identical(suyos(1000, 5000, 4510, 5490, 5), c(FALSE, FALSE))
  expect_identical(suyos(NA_real_, 1000, 902, 1098, 5), c(FALSE, FALSE))
})

test_that("los avisos de la precisi\u00f3n concuerdan con el n\u00famero de cifras", {
  mensaje <- function(llamada) sub("\n$", "", testthat::capture_messages(llamada))
  expect_identical(
    mensaje(precision_avisar_ajenos("17", 27)),
    "En 27 filas de la tabla \"17\", los indicadores de precisi\u00f3n que publica el INEGI no corresponden a la cifra: quedan en NA."
  )
  expect_match(mensaje(precision_avisar_ajenos("17", 1)), "^En 1 fila de la tabla \"17\", los indicadores")
  expect_silent(precision_avisar_ajenos("17", 0))

  expect_identical(mensaje(precision_avisar_bajas("53", c(5, 30, 45.2, NA))), paste(
    "Precisi\u00f3n baja en 2 de 3 cifras de la tabla \"53\" (coeficiente de variaci\u00f3n de 30 % o m\u00e1s): el INEGI",
    "pide usarlas con cautela."
  ))
  # En singular, y con separador de miles
  expect_match(mensaje(precision_avisar_bajas("53", 80)), "en 1 de 1 cifra de la .*: el INEGI pide usarla con cautela[.]$")
  expect_match(mensaje(precision_avisar_bajas("53", rep(c(80, 2), c(1200, 300)))), "en 1,200 de 1,500 cifras")
  # Sin cifras imprecisas, o sin coeficientes, no hay aviso
  expect_silent(precision_avisar_bajas("53", c(5, 29.99, NA)))
  expect_silent(precision_avisar_bajas("53", numeric()))
})
