# Compatibilidad de la interfaz publica.
# La version 2.0.0 conserva los nombres de las funciones y de sus argumentos
# de la serie 1.x. Se pueden agregar funciones y argumentos nuevos (al final),
# pero no quitar ni reordenar los existentes. Las excepciones son las cinco
# funciones censo_poblacion_*(), que se eliminaron porque cpv_censo() las sustituye;
# censo_municipal(), que se elimino porque cngmd() la sustituye;
# enigh_nuevaconstruccion(), que se elimino porque enigh_nc() la sustituye;
# sig_marcogeo(), que se elimino porque sig_mg() la sustituye, y
# sig_caminos_descarga() y sig_caminos_extrae(), que se eliminaron porque
# sig_rnc() las sustituye.

interfaz_1x <- list(
  catalogo_inegi          = c("id"),
  enoe                    = c("year", "trimestre", "integrar")
)

test_that("se conservan las funciones exportadas de la serie 1.x", {
  exportadas <- getNamespaceExports("importinegi")
  expect_identical(setdiff(names(interfaz_1x), exportadas), character())
})

test_that("las funciones censo_poblacion_*() ya no se exportan", {
  eliminadas <- c("censo_poblacion_ageb", "censo_poblacion_iter", "censo_poblacion_muestra",
                  "censo_poblacion_rural", "censo_poblacion_urbano")
  expect_identical(intersect(eliminadas, getNamespaceExports("importinegi")), character())
  expect_true("cpv_censo" %in% getNamespaceExports("importinegi"))
})

test_that("censo_municipal() ya no se exporta y cngmd() la sustituye", {
  expect_false("censo_municipal" %in% getNamespaceExports("importinegi"))
  expect_true("cngmd" %in% getNamespaceExports("importinegi"))
  argumentos <- formals(cngmd)
  expect_identical(names(argumentos), c("year", "modulo", "tema", "estado", "tabla"))
  expect_null(argumentos$tema)
  expect_null(argumentos$tabla)
  expect_null(argumentos$estado)
})

test_that("cpv_censo(), cpv_conteo() y cpv_intercensal() tienen los mismos argumentos", {
  expect_true(all(c("cpv_conteo", "cpv_intercensal") %in% getNamespaceExports("importinegi")))
  # Los nombres anteriores, sin el prefijo, ya no se exportan
  expect_identical(intersect(c("censo", "conteo", "intercensal"), getNamespaceExports("importinegi")), character())
  expect_identical(formals(cpv_conteo), formals(cpv_censo))
  expect_identical(names(formals(cpv_censo)), c("year", "base", "estado", "tabla", "nivel"))
  expect_null(formals(cpv_censo)$estado)
  # cpv_intercensal() solo cambia la base por omision: la Encuesta Intercensal no
  # tiene ITER
  argumentos <- formals(cpv_intercensal)
  expect_identical(argumentos$base, "muestra")
  argumentos$base <- formals(cpv_censo)$base
  expect_identical(argumentos, formals(cpv_censo))
})

test_that("se conservan los argumentos de la serie 1.x y su orden", {
  for (nombre in names(interfaz_1x)) {
    esperados <- interfaz_1x[[nombre]]
    actuales  <- names(formals(getExportedValue("importinegi", nombre)))
    expect_identical(actuales[seq_along(esperados)], esperados, info = nombre)
  }
})

test_that("enoe() conserva los argumentos de la serie 1.x y agrega `tabla` y `estado`", {
  argumentos <- formals(enoe)
  expect_identical(names(argumentos), c("year", "trimestre", "integrar", "estado", "tabla"))
  expect_false(argumentos$integrar)
  expect_null(argumentos$tabla)
  expect_null(argumentos$estado)
})

test_that("etoe() tiene los argumentos de enoe(), con `mes` en lugar de `trimestre`, y agrega `poblacion`", {
  expect_true("etoe" %in% getNamespaceExports("importinegi"))
  argumentos <- formals(etoe)
  expect_identical(names(argumentos), c("year", "mes", "integrar", "estado", "tabla", "poblacion"))
  expect_identical(sub("^mes$", "trimestre", names(argumentos)[1:5]), names(formals(enoe)))
  expect_identical(argumentos[c("integrar", "tabla", "estado")], formals(enoe)[c("integrar", "tabla", "estado")])
  # Por omision, los ponderadores de la estimacion de poblacion con base en el Censo 2020
  expect_identical(argumentos$poblacion, "cpv2020")
  expect_identical(names(etoe_versiones())[1], "cpv2020")
})

test_that("enut() se exporta con sus cuatro argumentos", {
  expect_true("enut" %in% getNamespaceExports("importinegi"))
  argumentos <- formals(enut)
  expect_identical(names(argumentos), c("year", "base", "estado", "tabla"))
  # Los mismos de cpv_censo(), en el mismo orden, sin `nivel`
  expect_identical(names(argumentos), setdiff(names(formals(cpv_censo)), "nivel"))
  expect_identical(argumentos$year, quote(expr = ))
  # Por omision, la base general, todo el pais y todas las tablas
  expect_identical(argumentos$base, "general")
  expect_null(argumentos$estado)
  expect_null(argumentos$tabla)
})

test_that("enigh_nuevaconstruccion() ya no se exporta y enigh_nc() la sustituye", {
  expect_false("enigh_nuevaconstruccion" %in% getNamespaceExports("importinegi"))
  expect_true("enigh_nc" %in% getNamespaceExports("importinegi"))
  argumentos <- formals(enigh_nc)
  expect_identical(names(argumentos), c("year", "estado", "tabla"))
  expect_identical(argumentos$tabla, "concentrado")
  expect_null(argumentos$estado)
  # Las tres funciones de la ENIGH tienen los mismos argumentos (regla E-6)
  expect_identical(formals(enigh_nc), formals(enigh_tradicional))
  expect_identical(formals(enigh_nc), formals(enigh_ns))
})

test_that("enigh_ns() tiene los argumentos de las otras funciones de la ENIGH", {
  expect_true("enigh_ns" %in% getNamespaceExports("importinegi"))
  argumentos <- formals(enigh_ns)
  expect_identical(names(argumentos), c("year", "estado", "tabla"))
  expect_identical(argumentos[c("year", "tabla")], formals(enigh_nc)[c("year", "tabla")])
  expect_identical(argumentos$tabla, "concentrado")
  # Por omision, todo el pais, como en enoe()
  expect_null(argumentos$estado)
  expect_identical(argumentos["estado"], formals(enoe)["estado"])
})

test_that("ce() tiene los argumentos de las funciones cpv_*() y agrega `scian`", {
  expect_true("ce" %in% getNamespaceExports("importinegi"))
  argumentos <- formals(ce)
  expect_identical(names(argumentos), c("year", "estado", "tabla", "nivel", "scian"))
  expect_identical(names(argumentos)[1:4], setdiff(names(formals(cpv_censo)), "base"))
  expect_null(argumentos$estado)
  expect_null(argumentos$nivel)
  expect_identical(argumentos$tabla, "resultados")
  # Por omision, la edicion que el registro señala para cada censo (regla I-20)
  expect_null(argumentos$scian)
})

test_that("ca() tiene los argumentos de ce(), y `tabla` es obligatoria", {
  expect_true("ca" %in% getNamespaceExports("importinegi"))
  # Son mas de cien tablas independientes: ninguna es la principal (decision del autor,
  # 28-dic-2026)
  expect_identical(formals(ca), as.pairlist(alist(year = , estado = NULL, tabla = , nivel = NULL)))
  expect_identical(names(formals(ca)), setdiff(names(formals(ce)), "scian"))
})

test_that("ena() tiene los argumentos de ca(), sin `nivel`", {
  expect_true("ena" %in% getNamespaceExports("importinegi"))
  # Cada fila es una cifra con su etiqueta: no hay totales y detalle que separar (decision del
  # autor, 28-dic-2026)
  expect_identical(formals(ena), as.pairlist(alist(year = , estado = NULL, tabla = )))
})

test_that("enaproce() tiene `base` en segundo lugar, y tres argumentos obligatorios", {
  expect_true("enaproce" %in% getNamespaceExports("importinegi"))
  # Ninguna base ni ninguna tabla es la principal (decision del autor, 30-dic-2026)
  expect_identical(formals(enaproce), as.pairlist(alist(year = , base = , estado = NULL, tabla = )))
})

test_that("enigh_tradicional() se exporta con sus tres argumentos", {
  expect_true("enigh_tradicional" %in% getNamespaceExports("importinegi"))
  argumentos <- formals(enigh_tradicional)
  expect_identical(names(argumentos), c("year", "estado", "tabla"))
  expect_identical(argumentos$tabla, "concentrado")
  expect_null(argumentos$estado)
})

test_that("sig_marcogeo() ya no se exporta y sig_mg() la sustituye", {
  expect_false("sig_marcogeo" %in% getNamespaceExports("importinegi"))
  # Nombre que tuvo la funcion durante el desarrollo de la version 2.0.0
  expect_false("sig_marcogeoestadistico" %in% getNamespaceExports("importinegi"))
  expect_true("sig_mg" %in% getNamespaceExports("importinegi"))
  argumentos <- formals(sig_mg)
  # Conserva los argumentos de sig_marcogeo() y agrega `estado`
  expect_identical(names(argumentos), c("year", "capa", "estado", "version"))
  expect_null(argumentos$estado)
  expect_null(argumentos$version)
})

test_that("sig_caminos_descarga() y sig_caminos_extrae() ya no se exportan y sig_rnc() las sustituye", {
  eliminadas <- c("sig_caminos", "sig_caminos_descarga", "sig_caminos_extrae")
  expect_identical(intersect(eliminadas, getNamespaceExports("importinegi")), character())
  expect_true("sig_rnc" %in% getNamespaceExports("importinegi"))
  # Una sola funcion, con los dos argumentos obligatorios
  argumentos <- formals(sig_rnc)
  expect_identical(names(argumentos), c("year", "capa"))
  expect_true(all(vapply(argumentos, function(valor) identical(valor, quote(expr = )), logical(1))))
})

# Regla I-1: el prefijo de la familia y las siglas del proyecto o, en Suelos, su nombre
# (decision del autor, 28-dic-2026).
test_that("las funciones de informacion georreferenciada se llaman sig_ y las siglas o el nombre del proyecto", {
  exportadas <- getNamespaceExports("importinegi")
  expect_identical(
    sort(grep("^sig_", exportadas, value = TRUE)),
    c("sig_cem", "sig_dcah", "sig_geol", "sig_mg", "sig_rnc", "sig_suelos", "sig_topo", "sig_usyv")
  )
})

test_that("sig_cem() no tiene `capa`, y agrega `resolucion` despues de `estado`", {
  # Cada version es una sola capa, que el INEGI publica con varios tamaños de celda. Por
  # omision, 15 metros: el unico que tienen todas las versiones (decision del autor,
  # 27-dic-2026)
  expect_identical(formals(sig_cem), as.pairlist(alist(year = , estado = NULL, resolucion = 15)))
})

test_that("sig_dcah() no tiene `capa`, y `estado` es opcional", {
  # Cada edicion es una sola capa (decision del autor, 25-dic-2026)
  expect_identical(formals(sig_dcah), as.pairlist(alist(year = , estado = NULL)))
})

test_that("sig_geol() no tiene `year` ni `estado`, y `carta` es opcional", {
  # Cada capa tiene una sola edicion, y solo tres se piden por carta (decision del autor,
  # 28-dic-2026)
  expect_identical(formals(sig_geol), as.pairlist(alist(capa = , carta = NULL)))
})

test_that("sig_topo() agrega `estado` y `escala` a los argumentos de sig_rnc()", {
  # `capa` no tiene un valor por omision: son 111, y ninguna es la principal (decision del autor, 1-ene-2027)
  expect_identical(formals(sig_topo), as.pairlist(alist(year = , capa = , estado = NULL, escala = 50000)))
})

test_that("sig_suelos() y sig_usyv() tienen los argumentos de sig_rnc(), los dos obligatorios", {
  # Sin `estado`: ninguna capa trae la clave de la entidad federativa
  expect_identical(formals(sig_suelos), formals(sig_rnc))
  expect_identical(formals(sig_usyv), formals(sig_rnc))
  expect_identical(names(formals(sig_usyv)), c("year", "capa"))
})

# Regla I-14 (decision del autor, 29-nov-2026): en las funciones que tienen los
# dos argumentos, `estado` va antes de `tabla`.
test_that("`estado` va antes de `tabla` en todas las funciones que tienen los dos", {
  exportadas <- getNamespaceExports("importinegi")
  con_los_dos <- character()
  for (nombre in exportadas) {
    argumentos <- names(formals(get(nombre, envir = asNamespace("importinegi"))))
    if (all(c("estado", "tabla") %in% argumentos)) {
      con_los_dos <- c(con_los_dos, nombre)
      expect_lt(match("estado", argumentos), match("tabla", argumentos), label = nombre)
    }
  }
  expect_setequal(
    con_los_dos,
    c("cpv_censo", "cpv_conteo", "cpv_intercensal", "enadid", "enif", "enigh_tradicional", "enigh_nc", "enigh_ns", "enoe", "enut",
      "etoe", "ca", "ce", "ena", "enaproce", "endutih", "cndhe", "cnge", "cngmd", "cngspspe", "cnije", "cntaippdpe")
  )
})

test_that("enasem() no tiene `estado`: ninguna edicion publica la entidad", {
  # Regla E-7 (decision del autor, 29-dic-2026)
  expect_identical(formals(enasem), as.pairlist(alist(year = , tabla = NULL)))
})

test_that("denue_tablas() y denue_mapas() tienen los mismos argumentos", {
  expect_true(all(c("denue_tablas", "denue_mapas") %in% getNamespaceExports("importinegi")))
  argumentos <- formals(denue_tablas)
  expect_identical(names(argumentos), c("year", "mes", "estado", "actividad", "scian"))
  expect_identical(formals(denue_mapas), argumentos)
  # Solo `year` es obligatorio para todas las ediciones; en los años con dos, la
  # funcion pide el mes
  expect_true(all(vapply(argumentos[-1], is.null, logical(1))))
})
