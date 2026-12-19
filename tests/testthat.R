library(testthat)
library(importinegi)

# La bateria compara textos con acentos. En una sesion que no puede
# representarlos (configuracion regional C o POSIX), R los escribe como
# <U+00F3> y esas comparaciones fallan aunque el paquete devuelva lo mismo.
# Ahi la bateria no corre (regla P-5 del catalogo de reglas).
if (is.na(iconv("\u00f3", from = "UTF-8", to = ""))) {
  message(
    "Las pruebas de importinegi comparan textos con acentos y no corren en esta sesion de R: ",
    "su configuracion regional (", Sys.getlocale("LC_CTYPE"), ") no puede escribirlos. ",
    "Para correrlas, usa una en UTF-8; por ejemplo, LC_ALL=C.UTF-8."
  )
} else {
  test_check("importinegi")
}
