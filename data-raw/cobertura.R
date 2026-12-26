# Cobertura de las pruebas: que archivos del INEGI pide cada corrida.
#
#   Rscript data-raw/cobertura.R [filtro]
#
# Se ejecuta desde la carpeta del paquete. Carga el paquete, anota cada
# solicitud que pasa por inegi_ejecutar() (la unica ruta de descarga) y corre
# las pruebas de tests/testthat, todas o las que coincidan con `filtro`. Al
# terminar escribe una linea por direccion pedida:
#
#   @@|cobertura|<ruta sin el servidor>|<solicitudes>|<completa|parcial>
#
# Sin la variable IMPORTINEGI_EN_VIVO, las pruebas piden los archivos a los
# servidores locales de las muestras: la lista dice que combinaciones de edicion
# y base tienen una prueba sin red. Con IMPORTINEGI_EN_VIVO=true y el filtro
# "en-vivo", dice que archivos reales del INEGI lee la bateria en vivo. La usa
# la opcion "revision" de .github/workflows/pruebas-en-vivo.yaml.

argumentos <- commandArgs(trailingOnly = TRUE)
filtro <- if (length(argumentos) >= 1 && nzchar(argumentos[1])) argumentos[1] else NULL

Sys.setenv(NOT_CRAN = "true")
suppressMessages(pkgload::load_all(".", quiet = TRUE, helpers = FALSE))
# Usa la copia del registro que trae el paquete, no la publicada
options(importinegi.registro = "paquete")

espacio <- asNamespace("importinegi")
bitacora <- new.env()
bitacora$url <- character()
bitacora$parcial <- logical()
original <- get("inegi_ejecutar", envir = espacio)
anotar <- function(solicitud, destino = NULL) {
  bitacora$url <- c(bitacora$url, solicitud$url)
  bitacora$parcial <- c(bitacora$parcial, !is.null(solicitud$headers[["Range"]]))
  original(solicitud, destino)
}
unlockBinding("inegi_ejecutar", espacio)
assign("inegi_ejecutar", anotar, envir = espacio)
lockBinding("inegi_ejecutar", espacio)

resultado <- as.data.frame(testthat::test_dir(
  file.path("tests", "testthat"), filter = filtro, package = "importinegi", load_package = "none",
  reporter = "summary", stop_on_failure = FALSE, stop_on_warning = FALSE
))

cat(sprintf(
  "\n@@|cobertura|RESUMEN|archivos de prueba %d|FAIL %d|ERROR %d|SKIP %d|PASS %d|solicitudes %d\n",
  length(unique(resultado$file)), sum(resultado$failed), sum(resultado$error), sum(resultado$skipped),
  sum(resultado$passed), length(bitacora$url)
))
rutas <- sub("^https?://[^/]+/", "", bitacora$url)
rutas <- sub("[?#].*$", "", rutas)
for (ruta in sort(unique(rutas))) {
  suyas <- rutas == ruta
  cat(sprintf("@@|cobertura|%s|%d|%s\n", ruta, sum(suyas), if (all(bitacora$parcial[suyas])) "parcial" else "completa"))
}
