# El codigo de R/ y de las pruebas se escribe en ASCII (reglas T-8 y X-7).
#
# Los acentos y la eñe de las cadenas de texto van como escapes \uXXXX, para
# que el paquete y sus pruebas se comporten igual con cualquier configuracion
# regional. En R/, R CMD check tambien lo revisa, pero al final y sin decir la
# linea; en las pruebas no lo revisa. Esta prueba falla antes y dice donde.
# Los comentarios, incluidos los de roxygen, si pueden llevar acentos y eñe.

no_ascii_en_codigo <- function(archivo) {
  expresiones <- parse(archivo, keep.source = TRUE, encoding = "UTF-8")
  datos <- utils::getParseData(expresiones, includeText = TRUE)
  datos <- datos[datos$terminal & datos$token != "COMMENT", , drop = FALSE]
  ajenos <- datos[grepl("[^\001-\177]", datos$text, useBytes = TRUE), , drop = FALSE]
  if (nrow(ajenos) == 0) character() else paste0(basename(archivo), ":", sort(unique(ajenos$line1)))
}

test_that("el codigo de R/ no tiene caracteres fuera de ASCII", {
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  archivos <- list.files(file.path(raiz, "R"), pattern = "[.][Rr]$", full.names = TRUE)
  expect_gt(length(archivos), 20)
  lineas <- unlist(lapply(archivos, no_ascii_en_codigo))
  expect_identical(lineas, character())
})

test_that("el codigo de las pruebas no tiene caracteres fuera de ASCII", {
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  archivos <- c(
    list.files(file.path(raiz, "tests", "testthat"), pattern = "[.][Rr]$", full.names = TRUE),
    list.files(file.path(raiz, "tests"), pattern = "[.][Rr]$", full.names = TRUE)
  )
  expect_gt(length(archivos), 40)
  lineas <- unlist(lapply(archivos, no_ascii_en_codigo))
  expect_identical(lineas, character())
})

test_that("no_ascii_en_codigo() ignora los comentarios y encuentra el codigo", {
  archivo <- withr::local_tempfile(fileext = ".R")
  lineas <- c(
    "# comentario con e\u00f1e",
    "#' roxygen con a\u00f1o",
    "x <- \"sin acentos\"",
    "y <- \"a\u00f1o\"",
    "z <- \"a\\u00f1o\""
  )
  writeLines(enc2utf8(lineas), archivo, useBytes = TRUE)
  expect_identical(no_ascii_en_codigo(archivo), paste0(basename(archivo), ":4"))
})
