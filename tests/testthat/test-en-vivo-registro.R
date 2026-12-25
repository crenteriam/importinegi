# Pruebas en vivo de la consulta del registro: que el sitio del paquete, en
# GitHub, y jsDelivr entreguen el registro publicado y que el paquete lo acepte.
# Necesitan internet. Solo corren si la variable de entorno IMPORTINEGI_EN_VIVO
# vale "true" (ver .github/workflows/pruebas-en-vivo.yaml).
#
# El registro se publica cuando registro/ llega a master
# (publicar-registro.yaml). Mientras una direccion responda que no existe, su
# prueba se salta.

direcciones_en_vivo <- function() {
  attr(registro_paquete(), "direcciones")
}

test_that("EN VIVO: cada direccion entrega un registro que el paquete acepta", {
  en_vivo()
  sin_publicar <- character()
  for (direccion in direcciones_en_vivo()) {
    estado <- httr2::resp_status(httr2::req_perform(
      httr2::req_error(httr2::req_method(httr2::request(direccion), "HEAD"), is_error = function(respuesta) FALSE)
    ))
    if (estado == 404) {
      sin_publicar <- c(sin_publicar, direccion)
      next
    }
    destino <- withr::local_tempfile()
    segundos <- system.time(respondio <- registro_pedir(direccion, destino))[["elapsed"]]
    expect_true(respondio, info = direccion)
    leido <- registro_leer(destino)
    expect_false(is.null(leido), info = direccion)
    cat("[en vivo] registro del ", attr(leido, "generado"), ", ", nrow(leido$archivos), " archivos, en ",
        round(segundos, 1), " s: ", direccion, "\n", sep = "")
  }
  skip_if(length(sin_publicar) > 0, paste("El registro todavia no se publica en", paste(sin_publicar, collapse = ", ")))
})

test_that("EN VIVO: bases_importinegi() usa el registro publicado", {
  en_vivo()
  withr::local_envvar("_R_CHECK_PACKAGE_NAME_" = NA, R_USER_CACHE_DIR = withr::local_tempdir())
  withr::local_options(importinegi.registro = "github")
  memoria_borrar()
  withr::defer(memoria_borrar())
  mensajes <- testthat::capture_messages(bases <- bases_importinegi())
  skip_if(any(grepl("No se pudo consultar", mensajes)), "El registro todavia no se publica")
  # Nunca es anterior al que trae el paquete, y conserva todo lo que este ofrece
  expect_true(attr(bases, "registro") >= attr(registro_paquete(), "generado"))
  del_paquete <- withr::with_options(list(importinegi.registro = "paquete"), bases_importinegi())
  clave <- function(tabla) paste(tabla$proyecto, tabla$year, tabla$modulo, tabla$base)
  expect_identical(setdiff(clave(del_paquete), clave(bases)), character())
  cat("[en vivo] bases_importinegi(): registro del ", attr(bases, "registro"), ", ", nrow(bases), " bases de datos; el paquete trae el del ",
      attr(registro_paquete(), "generado"), "\n", sep = "")
})
