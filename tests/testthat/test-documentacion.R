# La documentacion y el codigo dicen lo mismo.
#
# Estas pruebas leen la ayuda, la vineta, el README y NEWS del codigo fuente y
# revisan cada llamada a una funcion del paquete: sus argumentos deben existir
# y sus valores (año, base, tabla, entidad...) deben ser validos. No descargan
# nada: la red se sustituye (ver revisar_llamada() en helper-documentacion.R).
#
# Limite: no se revisan los valores que solo se conocen al abrir el archivo
# descargado, como `tabla` en cngmd() y cndhf(), cuyas tablas vienen dentro del
# zip de cada tema. Esos valores los cubren las pruebas en vivo.

revisar_fuente <- function(codigo, minimo) {
  exportadas <- getNamespaceExports("importinegi")
  revisadas <- 0
  for (i in seq_along(codigo)) {
    origen <- names(codigo)[i]
    expresiones <- tryCatch(parse(text = codigo[[i]], keep.source = FALSE), error = function(e) e)
    if (inherits(expresiones, "error")) {
      fail(paste0("El codigo de ", origen, " no se puede analizar: ", conditionMessage(expresiones)))
      next
    }
    for (llamada in llamadas_exportadas(expresiones, exportadas)) {
      revisadas <- revisadas + 1
      problema <- revisar_llamada(llamada)
      if (is.null(problema)) {
        succeed()
      } else {
        fail(paste0(origen, ": ", paste(deparse(llamada), collapse = " "), "\n  ", problema))
      }
    }
  }
  # Si la extraccion deja de encontrar llamadas, la prueba no debe pasar en
  # silencio.
  expect_gte(revisadas, minimo)
  invisible(revisadas)
}

test_that("las llamadas de los ejemplos de la ayuda son validas", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  codigo <- codigo_ayuda(raiz)
  # Todas las funciones exportadas tienen ejemplos
  paginas <- sub("^ayuda de ", "", names(codigo))
  expect_identical(setdiff(getNamespaceExports("importinegi"), paginas), character())
  revisar_fuente(codigo, minimo = 60)
})

test_that("las llamadas de la vineta son validas", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  revisar_fuente(codigo_vineta(raiz), minimo = 60)
})

test_that("las llamadas del README son validas", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  codigo <- codigo_readme(raiz)
  skip_if(length(codigo) == 0, "El README no se incluye en esta copia del paquete")
  # El README de la 2.0.0 solo tiene las instrucciones de instalacion
  revisar_fuente(codigo, minimo = 0)
})

test_that("las llamadas equivalentes de NEWS son validas", {
  skip_on_cran()
  raiz <- raiz_fuente()
  skip_if(is.null(raiz), "El codigo fuente del paquete no esta disponible")
  revisar_fuente(codigo_news(raiz), minimo = 10)
})

test_that("la extraccion de llamadas reconoce las anidadas y descarta las menciones", {
  exportadas <- c("enoe", "cpv_censo")
  expresiones <- parse(text = paste(
    "x <- enoe(2024, 'trim1')",
    "lapply(1:2, function(i) importinegi::cpv_censo(2020, estado = i))",
    "enoe()",
    "otra(enoe)",
    sep = "\n"
  ))
  halladas <- llamadas_exportadas(expresiones, exportadas)
  expect_length(halladas, 2)
  expect_identical(vapply(halladas, function(l) as.character(l[[1]]), character(1)), c("enoe", "cpv_censo"))
})

test_that("revisar_llamada() distingue las llamadas validas de las que no lo son", {
  # Valida: llega a pedir el archivo
  expect_null(revisar_llamada(quote(cpv_censo(2020, estado = "Colima"))))
  # Valida: no necesita la red
  expect_null(revisar_llamada(quote(bases_importinegi("cpv_censo", 2020))))
  # Con variables: solo se revisan los nombres de los argumentos
  expect_null(revisar_llamada(quote(cpv_censo(2020, estado = entidad))))
  # Un argumento que no existe
  expect_match(revisar_llamada(quote(cpv_censo(2020, entidad = "Colima"))), "argumentos que no existen")
  # Un valor que la funcion rechaza antes de descargar
  expect_match(revisar_llamada(quote(cpv_censo(2021))), "2021")
  expect_match(revisar_llamada(quote(cpv_censo(2020, base = "inexistente"))), "inexistente")
  expect_match(revisar_llamada(quote(enoe(2024, "trim9"))), "trim9")
})
